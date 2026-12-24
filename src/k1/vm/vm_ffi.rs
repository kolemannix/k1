use std::any::Any;
use std::cell::Cell;
use std::ffi::c_void;
use std::num::NonZeroU64;
use std::ops::ControlFlow;
use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};

use fxhash::FxHashMap;

use crate::bc::exec::{push_top_frame, run_top_frame};
use crate::bc::lower::get_or_lower_function;
use crate::bc::{FRAME_HEADER_WORDS, PENDING_PC, UnitKind};
use crate::compiler::{Arch, HOST_TARGET};
use crate::debug;
use libffi::{low::*, raw};

use crate::ir::{self, PhysicalFunctionParam, PhysicalFunctionType, ProgramIr};
use crate::kmem::{MSlice, Mem};
use crate::lex::Span;
use crate::parse::NumericWidth;
use crate::typer::types::{
    AggType, HomogeneousAggregate, Layout, PhysicalType, PhysicalTypeEnum, RegisterClass,
    ScalarType,
};
use crate::typer::{Builtin, FunctionId, K1Message, K1Result, TypedProgram};
use crate::vm;
use crate::vm::{Value, Vm};
use crate::vpool::VPool;
use crate::{kbail, kerr};

type CifKey = (MSlice<PhysicalFunctionParam, ProgramIr>, PhysicalType);

#[derive(Clone, Copy)]
pub struct AddressedFunction {
    pub function_id: FunctionId,
    pub entry_pc: Option<u32>,
}

pub struct FfiState {
    mem: Mem<FfiState>,
    cifs: FxHashMap<CifKey, *mut ffi_cif>,
    function_addresses: VPool<Option<NonZeroU64>, FunctionId>,
    pub functions_by_address: FxHashMap<u64, AddressedFunction>,
    closures: Vec<*mut ffi_closure>,
}

impl FfiState {
    pub fn make() -> FfiState {
        FfiState {
            mem: Mem::make(),
            cifs: FxHashMap::default(),
            function_addresses: VPool::make("vm_function_addresses"),
            functions_by_address: FxHashMap::default(),
            closures: Vec::new(),
        }
    }

    fn set_address(&mut self, function_id: FunctionId, address: u64, entry_pc: Option<u32>) {
        self.function_addresses.grow_and_set(function_id, NonZeroU64::new(address));
        let function = AddressedFunction { function_id, entry_pc };
        self.functions_by_address.entry(address).or_insert(function);
    }

    pub fn set_entry_pc(&mut self, function_id: FunctionId, entry_pc: u32) {
        if let Some(address) = self.function_addresses.lookup(function_id) {
            self.functions_by_address.get_mut(&address.get()).unwrap().entry_pc = Some(entry_pc);
        }
    }
}

impl Drop for FfiState {
    fn drop(&mut self) {
        for closure in &self.closures {
            unsafe { closure_free(*closure) }
        }
    }
}

enum CallbackFailure {
    Error(K1Message),
    Exit(i32),
    Panic(Box<dyn Any + Send>),
}

struct ActiveCall {
    k1: *mut TypedProgram,
    vm: *mut Vm,
    frame: *mut u8,
    escape: *mut c_void,
    failure: Option<CallbackFailure>,
}

thread_local! {
    static ACTIVE_CALL: Cell<*mut ActiveCall> = const { Cell::new(core::ptr::null_mut()) };
    static NATIVE_STACK_LIMIT: usize = get_native_stack_limit();
}

const CALLBACK_MIN_NATIVE_STACK: usize = crate::MEGABYTE;

#[cfg(target_os = "macos")]
fn get_native_stack_limit() -> usize {
    unsafe {
        let thread = libc::pthread_self();
        libc::pthread_get_stackaddr_np(thread).addr() - libc::pthread_get_stacksize_np(thread)
    }
}

#[cfg(target_os = "linux")]
fn get_native_stack_limit() -> usize {
    unsafe {
        let mut attributes: libc::pthread_attr_t = core::mem::zeroed();
        let mut limit = core::ptr::null_mut();
        let mut size = 0;
        assert_eq!(libc::pthread_getattr_np(libc::pthread_self(), &mut attributes), 0);
        assert_eq!(libc::pthread_attr_getstack(&attributes, &mut limit, &mut size), 0);
        libc::pthread_attr_destroy(&mut attributes);
        limit.addr()
    }
}

// src/ffi_gateway.c
unsafe extern "C" {
    fn k1_ffi_call(
        cif: *mut ffi_cif,
        address: *mut c_void,
        ret: *mut c_void,
        args: *mut *mut c_void,
        escape: *mut *mut c_void,
    ) -> bool;
    fn k1_callback_entry(
        cif: *mut ffi_cif,
        ret: *mut c_void,
        args: *mut *mut c_void,
        address: *mut c_void,
    );
}

pub fn get_extern_address(
    k1: &mut TypedProgram,
    function_id: FunctionId,
    span: Span,
) -> K1Result<u64> {
    if let Some(address) = k1.vm_ffi.function_addresses.lookup(function_id) {
        return Ok(address.get());
    }
    let function = k1.functions.get(function_id);
    let (linkage, name) = (function.linkage, function.name);
    let address = k1.get_extern_symbol(linkage, name, span)?.addr() as u64;
    k1.vm_ffi.set_address(function_id, address, None);
    Ok(address)
}

pub fn get_function_address(k1: &mut TypedProgram, function_id: FunctionId, span: Span) -> u64 {
    if let Some(address) = k1.vm_ffi.function_addresses.lookup(function_id) {
        return address.get();
    }
    let function = k1.functions.get(function_id);
    let type_id = function.type_id;
    let is_external = function.linkage.is_external();
    let has_body = !is_external && !matches!(function.builtin_type, Some(Builtin::Backend(_)));
    if is_external && let Ok(address) = get_extern_address(k1, function_id, span) {
        return address;
    }
    let cif = match ir::get_unit_fn_type(k1, type_id, span) {
        Ok(fn_type) => get_cif(k1, fn_type, span),
        Err(e) => Err(e),
    };
    let cif = match cif {
        Ok(cif) => cif,
        Err(_) => get_cif(k1, PhysicalFunctionType::nil(), span).unwrap(),
    };
    let (closure, code) = closure_alloc();
    assert!(!closure.is_null(), "out of memory for libffi closures");
    let code = code.as_mut_ptr();
    let status =
        unsafe { raw::ffi_prep_closure_loc(closure, cif, Some(k1_callback_entry), code, code) };
    assert_eq!(status, raw::ffi_status_FFI_OK, "failed to prepare a libffi closure");
    k1.vm_ffi.closures.push(closure);
    let address = code.addr() as u64;
    let entry_pc = if !has_body {
        None
    } else if let Some(info) = k1.bc.functions.get(&function_id) {
        Some(info.code_start)
    } else {
        Some(PENDING_PC)
    };
    k1.vm_ffi.set_address(function_id, address, entry_pc);
    address
}

pub fn call_c_function(
    k1: &mut TypedProgram,
    vm: &mut Vm,
    address: u64,
    fn_type: PhysicalFunctionType,
    frame: *mut u8,
    nargs: usize,
    variadic_pts: &[u32],
) -> K1Result<ControlFlow<i32, Value>> {
    let words = frame as *mut u64;
    let args: &[Value] = unsafe {
        core::slice::from_raw_parts(words.add(FRAME_HEADER_WORDS as usize) as *const Value, nargs)
    };
    // Route libffi marshalling scratch above all live frames
    unsafe { vm.stack.mem.set_cursor(words.add(FRAME_HEADER_WORDS as usize + nargs) as *mut u8) };
    let mut ffi_args_value_storage = vm.stack.mem.new_list(nargs as u32);
    let mut ffi_args_value_ptrs = vm.stack.mem.new_list(nargs as u32);

    let function_params = k1.ir.mem.getn(fn_type.params);

    for (index, vm_value) in args.iter().enumerate() {
        // If aggregate, you already have the pointer that libffi wants
        if function_params.get(index).is_some_and(|param| param.pt.is_agg()) {
            ffi_args_value_ptrs.push(vm_value.as_ptr() as *mut c_void);
        } else {
            // If scalar, _get_ a pointer to it
            ffi_args_value_storage.push(vm_value.bits());

            // Now we have an address to push into the actual args array
            let ffi_arg_addr = ffi_args_value_storage.last_mut().unwrap();
            ffi_args_value_ptrs.push(ffi_arg_addr as *mut _ as *mut c_void)
        }
    }

    let mut cif = unsafe { *get_cif(k1, fn_type, vm.eval_span)? };

    debug!("ffi args were: {:?}", ffi_args_value_storage.as_slice());

    // Return storage:
    // - Scalar (and void): a local word. libffi widens sub-word integral
    //   returns to a full ffi_arg, so this must be >= 8 bytes; a u64 is both
    //   big enough and aligned enough. The value goes back by-value
    // - Aggregate: the frame's sret (libffi writes exactly rtype->size bytes,
    //   and k1 layouts match the C ABI)
    let return_pt = fn_type.return_type;
    let mut scalar_ret_word: u64 = 0;
    let result_storage: *mut u8 = if return_pt.is_agg() {
        unsafe { *words.add(2) as *mut u8 }
    } else {
        &mut scalar_ret_word as *mut u64 as *mut u8
    };

    // Variadic: the fixed params' cached types, then one scalar type per extra arg
    if fn_type.is_variadic {
        let fixed_count = function_params.len();
        let mut variadic_types = vm.stack.mem.new_list(variadic_pts.len() as u32);
        let mut arg_types = vm.stack.mem.new_list::<*mut ffi_type>(nargs as u32);
        for index in 0..fixed_count {
            arg_types.push(unsafe { *cif.arg_types.add(index) });
        }
        for pt in variadic_pts {
            variadic_types.push(scalar_to_ffi_type(k1, PhysicalType::from_u32(*pt)));
            arg_types.push(variadic_types.last_mut().unwrap() as *mut ffi_type);
        }
        let rtype = cif.rtype;
        unsafe {
            prep_cif_var(
                &mut cif,
                ffi_abi_FFI_DEFAULT_ABI,
                fixed_count,
                nargs,
                rtype,
                arg_types.as_mut_ptr(),
            )
            .map_err(|e| kerr!(k1, vm.eval_span, "failed to set up ffi context: {e:?}"))?;
        }
    }

    // Call
    let mut call = ActiveCall {
        k1: &raw mut *k1,
        vm: &raw mut *vm,
        frame,
        escape: core::ptr::null_mut(),
        failure: None,
    };
    let call_ptr = &raw mut call;
    let caller = ACTIVE_CALL.replace(call_ptr);
    let returned = unsafe {
        k1_ffi_call(
            &mut cif,
            core::ptr::with_exposed_provenance_mut(address as usize),
            result_storage as *mut c_void,
            ffi_args_value_ptrs.as_slice_mut().as_mut_ptr(),
            &raw mut (*call_ptr).escape,
        )
    };
    ACTIVE_CALL.set(caller);
    if !returned {
        match call.failure.take().unwrap() {
            CallbackFailure::Error(e) => return Err(e),
            CallbackFailure::Exit(code) => return Ok(ControlFlow::Break(code)),
            CallbackFailure::Panic(payload) => resume_unwind(payload),
        }
    }

    if !return_pt.is_scalar() {
        return Ok(ControlFlow::Continue(Value(0)));
    }
    let result = vm::load_value(return_pt, result_storage.cast_const());
    debug!("ffi result is: {}", result);
    Ok(ControlFlow::Continue(result))
}

#[unsafe(no_mangle)]
unsafe extern "C" fn k1_run_callback(
    ret: *mut u8,
    args: *const *const u8,
    address: *mut c_void,
    escape: *mut *mut c_void,
) -> bool {
    let call = ACTIVE_CALL.get();
    if call.is_null() {
        eprintln!(
            "C called a K1 function pointer from compile-time code on another thread, or after that code ended"
        );
        std::process::abort();
    }
    let (k1, vm, frame) = unsafe { (&mut *(*call).k1, &mut *(*call).vm, (*call).frame) };
    let run = AssertUnwindSafe(|| run_callback(k1, vm, frame, address.addr() as u64, ret, args));
    let failure = match catch_unwind(run) {
        Ok(Ok(ControlFlow::Continue(()))) => return true,
        Ok(Ok(ControlFlow::Break(code))) => CallbackFailure::Exit(code),
        Ok(Err(e)) => CallbackFailure::Error(e),
        Err(payload) => CallbackFailure::Panic(payload),
    };
    unsafe {
        (*call).failure = Some(failure);
        *escape = (*call).escape;
    }
    false
}

fn run_callback(
    k1: &mut TypedProgram,
    vm: &mut Vm,
    caller_frame: *mut u8,
    address: u64,
    ret: *mut u8,
    args: *const *const u8,
) -> K1Result<ControlFlow<i32>> {
    let span = vm.eval_span;
    let native_stack_left = (&raw const span).addr() - NATIVE_STACK_LIMIT.with(|limit| *limit);
    if native_stack_left < CALLBACK_MIN_NATIVE_STACK {
        kbail!(k1, span, "Comptime stack overflow (callbacks from C nested too deeply)");
    }
    let Some(&AddressedFunction { function_id, .. }) = k1.vm_ffi.functions_by_address.get(&address)
    else {
        kbail!(k1, span, "C called a function pointer that belongs to another compile");
    };
    let info = get_or_lower_function(k1, function_id, span)?;
    if info.kind != UnitKind::Body {
        let function = k1.functions.get(function_id);
        let (linkage, name) = (function.linkage, function.name);
        if info.kind == UnitKind::Extern {
            k1.get_extern_symbol(linkage, name, span)?;
        }
        kbail!(k1, span, "'{}' has no address to call at compile time", name);
    }
    let fn_type = k1.ir.function_unit(function_id).unwrap().fn_type;
    get_cif(k1, fn_type, span)?;

    let cursor = vm.stack.mem.cursor();
    let fp = push_top_frame(vm, caller_frame, ret);
    let arg_words = unsafe { (fp as *mut Value).add(FRAME_HEADER_WORDS as usize) };
    for (index, param) in k1.ir.mem.getn(fn_type.params).iter().enumerate() {
        unsafe { arg_words.add(index).write(vm::load_value(param.pt, *args.add(index))) };
    }
    let result = run_top_frame(k1, vm, info, fp, ret);
    vm.stack.mem.set_cursor(cursor);
    result
}

fn get_cif(
    k1: &mut TypedProgram,
    fn_type: PhysicalFunctionType,
    span: Span,
) -> K1Result<*mut ffi_cif> {
    let key = (fn_type.params, fn_type.return_type);
    if let Some(cif) = k1.vm_ffi.cifs.get(&key) {
        return Ok(*cif);
    }
    let param_count = fn_type.params.len() as usize;
    let mut ffi_args_types_storage = k1.vm_ffi.mem.new_list(param_count as u32);
    let mut ffi_args_types_ptrs = k1.vm_ffi.mem.new_list(param_count as u32);
    for fn_param in k1.ir.mem.getn(fn_type.params) {
        let ffi_type: ffi_type = pt_to_ffi_type(k1, fn_param.pt, false)
            .map_err(|msg| kerr!(k1, span, "parameter type is not FFI compatible: {msg}"))?;

        // We need a stable address to each type here; so we push them to
        // a parallel collection
        ffi_args_types_storage.push(ffi_type);
        let type_addr: &mut ffi_type = ffi_args_types_storage.last_mut().unwrap();
        ffi_args_types_ptrs.push(type_addr as *mut ffi_type);
    }
    let atypes: *mut *mut ffi_type = ffi_args_types_ptrs.as_mut_ptr().cast();

    let ffi_ret_type: ffi_type = pt_to_ffi_type(k1, fn_type.return_type, true)
        .map_err(|msg| kerr!(k1, span, "return type is not FFI compatible: {msg}"))?;
    let ffi_ret_type_alloced: *mut ffi_type = k1.vm_ffi.mem.push(ffi_ret_type);

    let cif: *mut ffi_cif = k1.vm_ffi.mem.push(ffi_cif::default());
    unsafe {
        libffi::low::prep_cif(
            cif,
            ffi_abi_FFI_DEFAULT_ABI,
            param_count,
            ffi_ret_type_alloced,
            atypes,
        )
        .map_err(|e| kerr!(k1, span, "failed to set up ffi context: {}", format!("{e:?}")))?;
    }
    k1.vm_ffi.cifs.insert(key, cif);
    Ok(cif)
}

fn scalar_to_ffi_type(k1: &TypedProgram, pt: PhysicalType) -> libffi::low::ffi_type {
    unsafe {
        match pt.expect_scalar() {
            ScalarType::F32 => types::float,
            ScalarType::F64 => types::double,
            ScalarType::Pointer => types::pointer,
            st => match (
                st.width(),
                pt.named_scalar().is_some_and(|id| k1.expect_named_scalar_int_type(id).is_signed()),
            ) {
                (NumericWidth::B8, false) => types::uint8,
                (NumericWidth::B16, false) => types::uint16,
                (NumericWidth::B32, false) => types::uint32,
                (NumericWidth::B64, false) => types::uint64,
                (NumericWidth::B8, true) => types::sint8,
                (NumericWidth::B16, true) => types::sint16,
                (NumericWidth::B32, true) => types::sint32,
                (NumericWidth::B64, true) => types::sint64,
            },
        }
    }
}

/// SysV AMD64 3.2.3 puts any aggregate with a misaligned field in class MEMORY,
/// which is what codegen does for the same types. libffi's model has no offsets
/// and so classifies such a struct by its size, handing it to the callee in a
/// register while the callee reads it off the stack.
///
/// The one classification rule libffi does share is that an aggregate holding a
/// member larger than two eightbytes is MEMORY, so we describe these structs as
/// holding a single oversized member. Their real size and alignment are set
/// here rather than left for `ffi_prep_cif` to derive, so the value copied and
/// the stack consumed still match the type.
fn memory_class_ffi_type(k1: &mut TypedProgram, layout: Layout) -> libffi::low::ffi_type {
    const MAX_REGISTER_AGG_BYTES: u32 = 16;
    let filler_len = MAX_REGISTER_AGG_BYTES + 1;
    let mut element_storage = k1.vm_ffi.mem.new_list(filler_len);
    for _ in 0..filler_len {
        element_storage.push(unsafe { types::uint8 });
    }
    let filler = make_struct_ffi_type(k1, element_storage.as_slice_mut(), filler_len as usize, 1);
    let filler_ptr: *mut ffi_type = k1.vm_ffi.mem.push(filler);
    let mut filler_ptrs = k1.vm_ffi.mem.new_list::<*mut ffi_type>(2);
    filler_ptrs.push(filler_ptr);
    filler_ptrs.push(core::ptr::null_mut());
    ffi_type {
        size: layout.size as usize,
        alignment: layout.align as u16,
        type_: type_tag::STRUCT,
        elements: filler_ptrs.as_mut_ptr(),
    }
}

fn pt_to_ffi_type(
    k1: &mut TypedProgram,
    pt: PhysicalType,
    is_return: bool,
) -> std::result::Result<libffi::low::ffi_type, &'static str> {
    match k1.get_pt_vector_registers(pt, is_return, HOST_TARGET) {
        Some(ha) => vector_registers_ffi_type(k1, ha),
        None => member_ffi_type(k1, pt),
    }
}

fn vector_registers_ffi_type(
    k1: &mut TypedProgram,
    ha: HomogeneousAggregate,
) -> std::result::Result<libffi::low::ffi_type, &'static str> {
    let base = match (ha.lanes, ha.base_size()) {
        (1, _) => scalar_to_ffi_type(k1, PhysicalType::scalar(ha.element)),
        _ if HOST_TARGET.arch() == Arch::Intel => {
            return Err(
                "libffi has no SSEUP class, so it cannot pass a 16+ byte vector in one vector register",
            );
        }
        (_, 8) => unsafe { types::double },
        (_, 16) => ffi_type {
            size: 16,
            alignment: 16,
            type_: raw::FFI_TYPE_LONGDOUBLE,
            elements: core::ptr::null_mut(),
        },
        _ => {
            return Err(
                "a vector smaller than 8 bytes returns in a vector register with widened lanes, which libffi cannot describe",
            );
        }
    };
    if ha.count == 1 {
        return Ok(base);
    }
    if ha.base_size() == 16 && unsafe { types::longdouble.size } != 16 {
        return Err(
            "this host's libffi sizes quad HFA members as its 8-byte long double, so it cannot pass aggregates of 16-byte vectors",
        );
    }
    let mut element_storage = k1.vm_ffi.mem.new_list(ha.count);
    for _ in 0..ha.count {
        element_storage.push(base);
    }
    Ok(make_struct_ffi_type(k1, element_storage.as_slice_mut(), 0, 0))
}

fn member_ffi_type(
    k1: &mut TypedProgram,
    pt: PhysicalType,
) -> std::result::Result<libffi::low::ffi_type, &'static str> {
    if HOST_TARGET.arch() == Arch::Intel && k1.pt_has_misaligned_fields(pt) {
        let layout = k1.get_pt_layout(pt);
        return Ok(memory_class_ffi_type(k1, layout));
    }
    match pt.as_enum() {
        PhysicalTypeEnum::Empty => Ok(unsafe { types::void }),
        PhysicalTypeEnum::Scalar(_) => Ok(scalar_to_ffi_type(k1, pt)),
        PhysicalTypeEnum::Agg(agg_id) => match k1.agg_types.get(agg_id).agg_type {
            AggType::Sum(_e) => {
                let (tag_field, payload_field) = k1.get_sums_struct_layout(agg_id);
                let count = if payload_field.is_some() { 2 } else { 1 };
                let mut element_storage = k1.vm_ffi.mem.new_list(count as u32);

                element_storage.push(scalar_to_ffi_type(k1, tag_field.field_t));
                if let Some(payload) = payload_field {
                    let payload_ffi_type = member_ffi_type(k1, payload.field_t)?;
                    element_storage.push(payload_ffi_type);
                }
                let t = make_struct_ffi_type(k1, element_storage.as_slice_mut(), 0, 0);
                Ok(t)
            }
            AggType::Struct { fields, packed } => {
                if packed {
                    // a packed struct is its exact bytes
                    let size = k1.agg_types.get(agg_id).layout.size;
                    let mut element_storage = k1.vm_ffi.mem.new_list(size);
                    for _ in 0..size {
                        element_storage.push(unsafe { types::uint8 });
                    }
                    let t = make_struct_ffi_type(k1, element_storage.as_slice_mut(), 0, 0);
                    return Ok(t);
                }
                let mut element_storage = k1.vm_ffi.mem.new_list(fields.len());
                for field in k1.mem.getn(fields).iter() {
                    let field_ffi_type = member_ffi_type(k1, field.field_t)?;
                    element_storage.push(field_ffi_type);
                }
                let t = make_struct_ffi_type(k1, element_storage.as_slice_mut(), 0, 0);
                Ok(t)
            }
            AggType::Array { element_pt, len } => {
                // size and alignment get filled in my ffi_prep_cif
                // Arrays should just be represented as repeated structs
                let mut element_storage = k1.vm_ffi.mem.new_list(len);
                let element_ffi_type = member_ffi_type(k1, element_pt)?;
                for _ in 0..len {
                    element_storage.push(element_ffi_type);
                }
                let t = make_struct_ffi_type(k1, element_storage.as_slice_mut(), 0, 0);
                Ok(t)
            }
            AggType::Vector { .. } => {
                let layout = k1.agg_types.get(agg_id).layout;
                if HOST_TARGET.arch() == Arch::Intel && layout.size == 8 {
                    return Ok(unsafe { types::double });
                }
                let mut element_storage = k1.vm_ffi.mem.new_list(layout.size);
                for _ in 0..layout.size {
                    element_storage.push(unsafe { types::uint8 });
                }
                Ok(make_struct_ffi_type(
                    k1,
                    element_storage.as_slice_mut(),
                    layout.size as usize,
                    layout.align as u16,
                ))
            }
            AggType::Union { .. } => Ok(union_ffi_type(k1, pt)),
            AggType::Opaque { .. } => Err(
                "opaque types are only FFI-compatible by pointer; by-value opaque ABI is not representable safely",
            ),
        },
    }
}

fn union_ffi_type(k1: &mut TypedProgram, pt: PhysicalType) -> libffi::low::ffi_type {
    let layout = k1.get_pt_layout(pt);
    if layout.size > 16 {
        return memory_class_ffi_type(k1, layout);
    }
    let (classes, _) = k1.get_pt_eightbyte_classes(pt);
    let mut element_storage = k1.vm_ffi.mem.new_list(layout.size);
    for (i, class) in classes.iter().enumerate() {
        let start = i as u32 * 8;
        if start >= layout.size {
            break;
        }
        let bytes = (layout.size - start).min(8);
        let is_sse = HOST_TARGET.arch() == Arch::Intel && *class == RegisterClass::Float;
        match (is_sse, bytes) {
            (true, 4) => element_storage.push(unsafe { types::float }),
            (true, _) => element_storage.push(unsafe { types::double }),
            (false, 8) => element_storage.push(unsafe { types::uint64 }),
            (false, _) => {
                for _ in 0..bytes {
                    element_storage.push(unsafe { types::uint8 });
                }
            }
        }
    }
    make_struct_ffi_type(
        k1,
        element_storage.as_slice_mut(),
        layout.size as usize,
        layout.align as u16,
    )
}

#[allow(clippy::field_reassign_with_default)]
fn make_struct_ffi_type(
    k1: &mut TypedProgram,
    ffi_type_storage: &mut [ffi_type],
    // Leave 0 for actual Structs; but set for Union emulation
    size: usize,
    // Leave 0 for actual Structs; but set for Union emulation
    alignment: u16,
) -> libffi::low::ffi_type {
    let mut element_ptrs =
        k1.vm_ffi.mem.new_list::<*mut ffi_type>(ffi_type_storage.len() as u32 + 1);

    // Explicit range loop to be really sure the pointers are stable and not tied to some iterator bullshit
    #[allow(clippy::needless_range_loop)]
    for i in 0..ffi_type_storage.len() {
        #[cfg(debug_assertions)]
        {
            let t = ffi_type_storage[i];
            debug!(
                "ffi struct elements {i}: size: {}, align: {}, type: {}",
                t.size, t.alignment, t.type_
            );
            debug!("ffi struct element ptrs: {:?}", element_ptrs.as_slice());
        }
        element_ptrs.push(&mut ffi_type_storage[i])
    }
    element_ptrs.push(core::ptr::null_mut());

    // size and alignment get filled in my ffi_prep_cif
    let my_struct: ffi_type =
        ffi_type { size, alignment, type_: type_tag::STRUCT, elements: element_ptrs.as_mut_ptr() };
    my_struct
}
