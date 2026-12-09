use super::*;
use std::marker::PhantomData;
use std::num::NonZeroU32;

nz_u32_id!(BlockId);
nz_u32_id!(PredEdgeId);

#[inline]
fn ix(id: impl Into<NonZeroU32>) -> usize {
    id.into().get() as usize - 1
}

#[inline]
fn id_at<I: From<NonZeroU32>>(index: usize) -> I {
    I::from(NonZeroU32::new(index as u32 + 1).unwrap())
}

pub struct IrRange<T> {
    start: u32,
    len: u32,
    _t: PhantomData<T>,
}

impl<T> Clone for IrRange<T> {
    fn clone(&self) -> Self {
        *self
    }
}
impl<T> Copy for IrRange<T> {}

impl<T> IrRange<T> {
    pub const EMPTY: IrRange<T> = IrRange { start: 0, len: 0, _t: PhantomData };

    fn make(start: usize, len: usize) -> Self {
        IrRange { start: start as u32, len: len as u32, _t: PhantomData }
    }

    pub fn len(&self) -> u32 {
        self.len
    }

    pub fn is_empty(&self) -> bool {
        self.len == 0
    }

    fn of<'a>(&self, items: &'a [T]) -> &'a [T] {
        &items[self.start as usize..(self.start + self.len) as usize]
    }

    fn of_mut<'a>(&self, items: &'a mut [T]) -> &'a mut [T] {
        &mut items[self.start as usize..(self.start + self.len) as usize]
    }
}

#[derive(Clone, Copy)]
pub struct InstLayout {
    pub block: Option<BlockId>,
    pub prev: Option<InstId>,
    pub next: Option<InstId>,
}

#[derive(Clone, Copy)]
pub struct BlockData {
    pub kind: BlockSourceKind,
    pub first: Option<InstId>,
    pub last: Option<InstId>,
    pub prev: Option<BlockId>,
    pub next: Option<BlockId>,
}

static_assert_size!(InstLayout, 12);
static_assert_size!(IrUnit, 124);

#[derive(Clone, Copy)]
struct PredEdge {
    pred: BlockId,
    next: Option<PredEdgeId>,
}

#[derive(Clone, Copy, Default)]
pub struct UnitBody {
    pub first_block: Option<BlockId>,
    pub last_block: Option<BlockId>,
    pub last_alloca: Option<InstId>,
}

#[derive(Clone, Copy)]
pub enum InstPoint {
    AfterAllocas,
    BlockFront(BlockId),
    After(InstId),
}

#[derive(Clone, Copy)]
pub struct IrUnit {
    pub result_type_id: TypeId,
    pub unit_id: IrUnitId,
    pub fn_type: PhysicalFunctionType,
    pub function_builtin_kind: Option<BackendBuiltin>,
    pub is_debug: bool,
    pub is_optimized: bool,
    pub body: UnitBody,
    pub insts: MSlice<Inst, ProgramIr>,
    pub inst_src: MSlice<Span, ProgramIr>,
    pub inst_comment: MSlice<IrComment, ProgramIr>,
    pub blocks: MSlice<BlockData, ProgramIr>,
    pub calls: MSlice<IrCall, ProgramIr>,
    pub call_args: MSlice<Value, ProgramIr>,
    pub phi_cases: MSlice<PhiCase, ProgramIr>,
    pub switch_cases: MSlice<SwitchCase, ProgramIr>,
    pub cmpxchgs: MSlice<AtomicCmpxchgData, ProgramIr>,
    pub vec_ops: MSlice<VecOpData, ProgramIr>,
}

impl IrUnit {
    pub const INLINE_MAX_INSTS: u32 = 19;
    pub const LOCAL_COPY_MAX_INSTS: u32 = 128;

    pub fn new(
        result_type_id: TypeId,
        unit_id: IrUnitId,
        fn_type: PhysicalFunctionType,
        function_builtin_kind: Option<BackendBuiltin>,
        is_debug: bool,
    ) -> IrUnit {
        IrUnit {
            result_type_id,
            unit_id,
            fn_type,
            function_builtin_kind,
            is_debug,
            is_optimized: false,
            body: UnitBody::default(),
            insts: MSlice::empty(),
            inst_src: MSlice::empty(),
            inst_comment: MSlice::empty(),
            blocks: MSlice::empty(),
            calls: MSlice::empty(),
            call_args: MSlice::empty(),
            phi_cases: MSlice::empty(),
            switch_cases: MSlice::empty(),
            cmpxchgs: MSlice::empty(),
            vec_ops: MSlice::empty(),
        }
    }

    pub fn is_cold(&self, k1: &TypedProgram) -> bool {
        self.fn_type.diverges
            || matches!(self.unit_id, IrUnitId::Function(id) if k1.get_function(id).is_cold())
    }

    pub fn inline_size(&self, k1: &TypedProgram) -> Option<u32> {
        let IrUnitId::Function(function_id) = self.unit_id else { return None };
        let function = k1.get_function(function_id);
        if self.is_cold(k1)
            || function.is_noinline()
            || function.is_reloadable()
            || function.linkage.is_external()
        {
            None
        } else {
            Some(self.inst_count())
        }
    }

    pub fn view(&self, mem: &kmem::Mem<ProgramIr>) -> UnitView<'static> {
        UnitView {
            body: self.body,
            insts: mem.getn(self.insts),
            inst_src: mem.getn(self.inst_src),
            inst_comment: mem.getn(self.inst_comment),
            inst_layout: &[],
            blocks: mem.getn(self.blocks),
            calls: mem.getn(self.calls),
            call_args: mem.getn(self.call_args),
            phi_cases: mem.getn(self.phi_cases),
            switch_cases: mem.getn(self.switch_cases),
            cmpxchgs: mem.getn(self.cmpxchgs),
            vec_ops: mem.getn(self.vec_ops),
        }
    }

    pub fn inst_count(&self) -> u32 {
        self.insts.len()
    }
}

#[derive(Clone, Copy, Default)]
pub struct UnitView<'a> {
    body: UnitBody,
    insts: &'a [Inst],
    inst_src: &'a [Span],
    inst_comment: &'a [IrComment],
    inst_layout: &'a [InstLayout],
    blocks: &'a [BlockData],
    calls: &'a [IrCall],
    call_args: &'a [Value],
    phi_cases: &'a [PhiCase],
    switch_cases: &'a [SwitchCase],
    cmpxchgs: &'a [AtomicCmpxchgData],
    vec_ops: &'a [VecOpData],
}

impl<'a> UnitView<'a> {
    pub const EMPTY: UnitView<'static> = UnitView {
        body: UnitBody { first_block: None, last_block: None, last_alloca: None },
        insts: &[],
        inst_src: &[],
        inst_comment: &[],
        inst_layout: &[],
        blocks: &[],
        calls: &[],
        call_args: &[],
        phi_cases: &[],
        switch_cases: &[],
        cmpxchgs: &[],
        vec_ops: &[],
    };

    #[inline]
    pub fn inst(&self, id: InstId) -> &'a Inst {
        &self.insts[ix(id)]
    }

    #[inline]
    pub fn span(&self, id: InstId) -> Span {
        self.inst_src[ix(id)]
    }

    #[inline]
    pub fn comment(&self, id: InstId) -> IrComment {
        self.inst_comment[ix(id)]
    }

    #[inline]
    pub fn block(&self, b: BlockId) -> &'a BlockData {
        &self.blocks[ix(b)]
    }

    #[inline]
    pub fn call(&self, id: IrCallId) -> &'a IrCall {
        &self.calls[ix(id)]
    }

    #[inline]
    pub fn args(&self, args: IrRange<Value>) -> &'a [Value] {
        args.of(self.call_args)
    }

    #[inline]
    pub fn phi_cases(&self, cases: IrRange<PhiCase>) -> &'a [PhiCase] {
        cases.of(self.phi_cases)
    }

    pub fn get_successor(
        &self,
        b: BlockId,
        is_static: Option<bool>,
        index: usize,
    ) -> Option<BlockId> {
        let last = self.block(b).last?;
        match *self.inst(last) {
            Inst::Jump(target) => [target].get(index).copied(),
            Inst::JumpIf { cond, cons, alt } => match (cond == Value::IsStatic, is_static) {
                (true, Some(taken)) => [if taken { cons } else { alt }].get(index).copied(),
                _ => [cons, alt].get(index).copied(),
            },
            Inst::Switch { cases, default, .. } => {
                let cases = self.switch_cases(cases);
                match cases.get(index) {
                    Some(case) => Some(case.target),
                    None if index == cases.len() => Some(default),
                    None => None,
                }
            }
            _ => None,
        }
    }

    pub fn successors(
        &self,
        b: BlockId,
        is_static: Option<bool>,
    ) -> impl Iterator<Item = BlockId> + '_ {
        (0..).map_while(move |index| self.get_successor(b, is_static, index))
    }

    #[inline]
    pub fn switch_cases(&self, cases: IrRange<SwitchCase>) -> &'a [SwitchCase] {
        cases.of(self.switch_cases)
    }

    #[inline]
    pub fn cmpxchg(&self, id: AtomicCmpxchgId) -> &'a AtomicCmpxchgData {
        &self.cmpxchgs[ix(id)]
    }

    #[inline]
    pub fn vec_op(&self, id: VecOpId) -> &'a VecOpData {
        &self.vec_ops[ix(id)]
    }

    pub fn first_block(&self) -> Option<BlockId> {
        self.body.first_block
    }

    pub fn inst_count(&self) -> usize {
        self.insts.len()
    }

    pub fn block_count(&self) -> usize {
        self.blocks.len()
    }

    pub fn block_insts(&self, b: BlockId) -> InstIter<'a> {
        let block = self.block(b);
        InstIter { layout: self.inst_layout, next: block.first, last: block.last }
    }

    pub fn block_ids(&self) -> BlockIter<'a> {
        BlockIter { blocks: self.blocks, next: self.body.first_block }
    }
}

pub struct InstIter<'a> {
    layout: &'a [InstLayout],
    next: Option<InstId>,
    last: Option<InstId>,
}

impl Iterator for InstIter<'_> {
    type Item = InstId;
    #[inline]
    fn next(&mut self) -> Option<InstId> {
        let id = self.next?;
        self.next = match self.layout {
            [] if Some(id) == self.last => None,
            [] => Some(id + 1),
            layout => layout[ix(id)].next,
        };
        Some(id)
    }
}

pub struct BlockIter<'a> {
    blocks: &'a [BlockData],
    next: Option<BlockId>,
}

impl Iterator for BlockIter<'_> {
    type Item = BlockId;
    #[inline]
    fn next(&mut self) -> Option<BlockId> {
        let id = self.next?;
        self.next = self.blocks[ix(id)].next;
        Some(id)
    }
}

#[derive(Default)]
pub struct ValueSubst {
    values: IdMap<InstId, Value>,
}

impl ValueSubst {
    pub fn resolve(&self, mut v: Value) -> Value {
        while let Value::Inst(id) = v
            && let Some(next) = self.values.get(id)
        {
            v = next;
        }
        v
    }

    pub fn insert(&mut self, from: InstId, to: Value) {
        debug_assert!(!matches!(self.resolve(to), Value::Inst(id) if id == from));
        self.values.insert(from, to);
    }

    pub fn is_empty(&self) -> bool {
        self.values.is_empty()
    }
}

#[derive(Default)]
pub struct UnitBuf {
    pub body: UnitBody,
    pub subst: ValueSubst,
    insts: Vec<Inst>,
    inst_src: Vec<Span>,
    inst_comment: Vec<IrComment>,
    inst_layout: Vec<InstLayout>,
    blocks: Vec<BlockData>,
    calls: Vec<IrCall>,
    call_args: Vec<Value>,
    phi_cases: Vec<PhiCase>,
    switch_cases: Vec<SwitchCase>,
    cmpxchgs: Vec<AtomicCmpxchgData>,
    vec_ops: Vec<VecOpData>,

    first_pred: Vec<Option<PredEdgeId>>,
    pred_edges: Vec<PredEdge>,
    cfg_seen: Vec<bool>,
    cfg_stack: Vec<BlockId>,
}

impl UnitBuf {
    pub fn view(&self) -> UnitView<'_> {
        UnitView {
            body: self.body,
            insts: &self.insts,
            inst_src: &self.inst_src,
            inst_comment: &self.inst_comment,
            inst_layout: &self.inst_layout,
            blocks: &self.blocks,
            calls: &self.calls,
            call_args: &self.call_args,
            phi_cases: &self.phi_cases,
            switch_cases: &self.switch_cases,
            cmpxchgs: &self.cmpxchgs,
            vec_ops: &self.vec_ops,
        }
    }

    fn clear(&mut self) {
        self.body = UnitBody::default();
        self.subst.values.clear();
        self.insts.clear();
        self.inst_src.clear();
        self.inst_comment.clear();
        self.inst_layout.clear();
        self.blocks.clear();
        self.calls.clear();
        self.call_args.clear();
        self.phi_cases.clear();
        self.switch_cases.clear();
        self.cmpxchgs.clear();
        self.vec_ops.clear();
        self.first_pred.clear();
        self.pred_edges.clear();
    }

    pub fn load(&mut self, mem: &kmem::Mem<ProgramIr>, unit: &IrUnit) {
        self.clear();
        let v = unit.view(mem);
        self.body = v.body;
        self.insts.extend_from_slice(v.insts);
        self.inst_src.extend_from_slice(v.inst_src);
        self.inst_comment.extend_from_slice(v.inst_comment);
        self.blocks.extend_from_slice(v.blocks);
        self.calls.extend_from_slice(v.calls);
        self.call_args.extend_from_slice(v.call_args);
        self.phi_cases.extend_from_slice(v.phi_cases);
        self.switch_cases.extend_from_slice(v.switch_cases);
        self.cmpxchgs.extend_from_slice(v.cmpxchgs);
        self.vec_ops.extend_from_slice(v.vec_ops);
        self.inst_layout
            .resize(self.insts.len(), InstLayout { block: None, prev: None, next: None });
        self.first_pred.resize(self.blocks.len(), None);
        for b in v.block_ids() {
            let BlockData { first, last, .. } = *v.block(b);
            let (Some(first), Some(last)) = (first, last) else { continue };
            for i in ix(first)..=ix(last) {
                self.inst_layout[i] = InstLayout {
                    block: Some(b),
                    prev: if i > ix(first) { Some(id_at(i - 1)) } else { None },
                    next: if i < ix(last) { Some(id_at(i + 1)) } else { None },
                };
            }
        }
        for b in v.block_ids() {
            self.record_edges(b);
        }
    }

    #[inline]
    pub fn inst(&self, id: InstId) -> &Inst {
        &self.insts[ix(id)]
    }

    #[inline]
    pub fn inst_mut(&mut self, id: InstId) -> &mut Inst {
        &mut self.insts[ix(id)]
    }

    #[inline]
    pub fn block(&self, b: BlockId) -> &BlockData {
        &self.blocks[ix(b)]
    }

    #[inline]
    pub fn next_inst(&self, id: InstId) -> Option<InstId> {
        self.inst_layout[ix(id)].next
    }

    pub fn inst_count(&self) -> usize {
        self.insts.len()
    }

    pub fn new_inst(&mut self, inst: Inst, span: Span, comment: IrComment) -> InstId {
        let id = id_at(self.insts.len());
        self.insts.push(inst);
        self.inst_src.push(span);
        self.inst_comment.push(comment);
        self.inst_layout.push(InstLayout { block: None, prev: None, next: None });
        id
    }

    pub fn add_call(&mut self, call: IrCall) -> IrCallId {
        self.calls.push(call);
        id_at(self.calls.len() - 1)
    }

    pub fn call(&self, id: IrCallId) -> &IrCall {
        &self.calls[ix(id)]
    }

    pub fn args(&self, args: IrRange<Value>) -> &[Value] {
        args.of(&self.call_args)
    }

    pub fn call_mut(&mut self, id: IrCallId) -> &mut IrCall {
        &mut self.calls[ix(id)]
    }

    pub fn push_args(&mut self, args: &[Value]) -> IrRange<Value> {
        let start = self.call_args.len();
        self.call_args.extend_from_slice(args);
        IrRange::make(start, args.len())
    }

    pub fn push_phi_cases(&mut self, cases: &[PhiCase]) -> IrRange<PhiCase> {
        let start = self.phi_cases.len();
        self.phi_cases.extend_from_slice(cases);
        IrRange::make(start, cases.len())
    }

    pub fn phi_cases_mut(&mut self, cases: IrRange<PhiCase>) -> &mut [PhiCase] {
        cases.of_mut(&mut self.phi_cases)
    }

    pub fn push_switch_cases(&mut self, cases: &[SwitchCase]) -> IrRange<SwitchCase> {
        let start = self.switch_cases.len();
        self.switch_cases.extend_from_slice(cases);
        IrRange::make(start, cases.len())
    }

    pub fn switch_cases_mut(&mut self, cases: IrRange<SwitchCase>) -> &mut [SwitchCase] {
        cases.of_mut(&mut self.switch_cases)
    }

    pub fn add_cmpxchg(&mut self, cas: AtomicCmpxchgData) -> AtomicCmpxchgId {
        self.cmpxchgs.push(cas);
        id_at(self.cmpxchgs.len() - 1)
    }

    pub fn add_vec_op(&mut self, vop: VecOpData) -> VecOpId {
        self.vec_ops.push(vop);
        id_at(self.vec_ops.len() - 1)
    }

    pub fn retain_phi_cases(&mut self, phi: InstId, mut keep: impl FnMut(&Self, PhiCase) -> bool) {
        let Inst::Phi { incomings, .. } = self.insts[ix(phi)] else { panic!("not a phi") };
        let start = incomings.start as usize;
        let mut kept = 0;
        for i in 0..incomings.len as usize {
            let case = self.phi_cases[start + i];
            if keep(self, case) {
                self.phi_cases[start + kept] = case;
                kept += 1;
            }
        }
        let Inst::Phi { incomings, .. } = &mut self.insts[ix(phi)] else { unreachable!() };
        incomings.len = kept as u32;
    }

    fn link_block(&mut self, b: BlockId, prev: Option<BlockId>, next: Option<BlockId>) {
        let data = &mut self.blocks[ix(b)];
        data.prev = prev;
        data.next = next;
        match prev {
            None => self.body.first_block = Some(b),
            Some(p) => self.blocks[ix(p)].next = Some(b),
        }
        match next {
            None => self.body.last_block = Some(b),
            Some(n) => self.blocks[ix(n)].prev = Some(b),
        }
    }

    fn new_block(&mut self, kind: BlockSourceKind) -> BlockId {
        let b = id_at(self.blocks.len());
        self.blocks.push(BlockData { kind, first: None, last: None, prev: None, next: None });
        self.first_pred.push(None);
        b
    }

    pub fn add_block(&mut self, kind: BlockSourceKind) -> BlockId {
        let b = self.new_block(kind);
        self.link_block(b, self.body.last_block, None);
        b
    }

    pub fn insert_block_after(&mut self, after: BlockId, kind: BlockSourceKind) -> BlockId {
        let b = self.new_block(kind);
        let next = self.blocks[ix(after)].next;
        self.link_block(b, Some(after), next);
        b
    }

    pub fn remove_block(&mut self, b: BlockId) {
        let BlockData { prev, next, .. } = self.blocks[ix(b)];
        match prev {
            None => self.body.first_block = next,
            Some(p) => self.blocks[ix(p)].next = next,
        }
        match next {
            None => self.body.last_block = prev,
            Some(n) => self.blocks[ix(n)].prev = prev,
        }
        let data = &mut self.blocks[ix(b)];
        data.prev = None;
        data.next = None;
    }

    fn link_inst(&mut self, b: BlockId, id: InstId, prev: Option<InstId>, next: Option<InstId>) {
        self.inst_layout[ix(id)] = InstLayout { block: Some(b), prev, next };
        match prev {
            None => self.blocks[ix(b)].first = Some(id),
            Some(p) => self.inst_layout[ix(p)].next = Some(id),
        }
        match next {
            None => self.blocks[ix(b)].last = Some(id),
            Some(n) => self.inst_layout[ix(n)].prev = Some(id),
        }
    }

    pub fn push_inst(&mut self, b: BlockId, id: InstId) {
        let last = self.blocks[ix(b)].last;
        self.link_inst(b, id, last, None);
        self.record_edges(b);
    }

    pub fn move_inst_to_end(&mut self, b: BlockId, id: InstId) {
        let last = self.blocks[ix(b)].last;
        self.link_inst(b, id, last, None);
    }

    pub fn push_inst_front(&mut self, b: BlockId, id: InstId) {
        let first = self.blocks[ix(b)].first;
        self.link_inst(b, id, None, first);
    }

    pub fn insert_inst_after(&mut self, after: InstId, id: InstId) {
        let InstLayout { block, next, .. } = self.inst_layout[ix(after)];
        self.link_inst(block.unwrap(), id, Some(after), next);
    }

    pub fn block_end(&self, b: BlockId) -> InstPoint {
        let last = self.blocks[ix(b)].last;
        if self.body.first_block == Some(b) && last == self.body.last_alloca {
            return InstPoint::AfterAllocas;
        }
        match last {
            Some(last) => InstPoint::After(last),
            None => InstPoint::BlockFront(b),
        }
    }

    pub fn insert_inst_at(&mut self, at: InstPoint, id: InstId) {
        match at {
            InstPoint::After(after) => self.insert_inst_after(after, id),
            InstPoint::BlockFront(b) => self.push_inst_front(b, id),
            InstPoint::AfterAllocas => match self.body.last_alloca {
                Some(last_alloca) => self.insert_inst_after(last_alloca, id),
                None => self.push_inst_front(self.body.first_block.unwrap(), id),
            },
        }
    }

    pub fn link_alloca(&mut self, id: InstId) {
        self.insert_inst_at(InstPoint::AfterAllocas, id);
        self.body.last_alloca = Some(id);
    }

    pub fn remove_inst(&mut self, id: InstId) {
        let InstLayout { block, prev, next } = self.inst_layout[ix(id)];
        let b = block.unwrap();
        match prev {
            None => self.blocks[ix(b)].first = next,
            Some(p) => self.inst_layout[ix(p)].next = next,
        }
        match next {
            None => self.blocks[ix(b)].last = prev,
            Some(n) => self.inst_layout[ix(n)].prev = prev,
        }
        if self.body.last_alloca == Some(id) {
            self.body.last_alloca = prev;
        }
        self.inst_layout[ix(id)] = InstLayout { block: None, prev: None, next: None };
    }

    pub fn split_block_at(&mut self, b: BlockId, at: InstId) -> BlockId {
        let kind = self.blocks[ix(b)].kind;
        let after = self.insert_block_after(b, kind);
        let before_last = self.inst_layout[ix(at)].prev;
        let old_last = self.blocks[ix(b)].last;
        self.blocks[ix(b)].last = before_last;
        match before_last {
            None => self.blocks[ix(b)].first = None,
            Some(p) => self.inst_layout[ix(p)].next = None,
        }
        self.inst_layout[ix(at)].prev = None;
        let after_data = &mut self.blocks[ix(after)];
        after_data.first = Some(at);
        after_data.last = old_last;
        let mut cur = Some(at);
        while let Some(id) = cur {
            let layout = &mut self.inst_layout[ix(id)];
            layout.block = Some(after);
            cur = layout.next;
        }
        after
    }

    pub fn for_each_successor(&mut self, b: BlockId, mut f: impl FnMut(&mut Self, BlockId)) {
        let mut index = 0;
        while let Some(target) = self.view().get_successor(b, None, index) {
            f(self, target);
            index += 1;
        }
    }

    pub fn record_edges(&mut self, b: BlockId) {
        self.for_each_successor(b, |u, target| {
            let next = u.first_pred[ix(target)];
            u.pred_edges.push(PredEdge { pred: b, next });
            u.first_pred[ix(target)] = Some(id_at(u.pred_edges.len() - 1));
        });
    }

    pub fn drop_edges(&mut self, b: BlockId) {
        self.for_each_successor(b, |u, target| {
            let mut prev: Option<PredEdgeId> = None;
            let mut cur = u.first_pred[ix(target)];
            while let Some(edge) = cur {
                let PredEdge { pred, next } = u.pred_edges[ix(edge)];
                if pred == b {
                    match prev {
                        None => u.first_pred[ix(target)] = next,
                        Some(p) => u.pred_edges[ix(p)].next = next,
                    }
                } else {
                    prev = Some(edge);
                }
                cur = next;
            }
        });
    }

    pub fn replace_pred(&mut self, b: BlockId, old: BlockId, new: BlockId) {
        let mut cur = self.first_pred[ix(b)];
        while let Some(edge) = cur {
            let e = &mut self.pred_edges[ix(edge)];
            if e.pred == old {
                e.pred = new;
            }
            cur = e.next;
        }
    }

    pub fn preds(&self, b: BlockId) -> PredIter<'_> {
        PredIter { edges: &self.pred_edges, next: self.first_pred[ix(b)] }
    }

    pub fn has_preds(&self, b: BlockId) -> bool {
        self.first_pred[ix(b)].is_some()
    }

    pub fn single_pred(&self, b: BlockId) -> Option<BlockId> {
        let edge = self.pred_edges[ix(self.first_pred[ix(b)]?)];
        if edge.next.is_some() { None } else { Some(edge.pred) }
    }

    pub fn is_pred(&self, b: BlockId, pred: BlockId) -> bool {
        self.preds(b).any(|p| p == pred)
    }

    pub fn mark_reachable(&mut self) {
        self.cfg_seen.clear();
        self.cfg_seen.resize(self.blocks.len(), false);
        self.cfg_stack.clear();
        if let Some(entry) = self.body.first_block {
            self.cfg_stack.push(entry);
        }
        while let Some(b) = self.cfg_stack.pop() {
            if self.cfg_seen[ix(b)] {
                continue;
            }
            self.cfg_seen[ix(b)] = true;
            self.for_each_successor(b, |u, target| u.cfg_stack.push(target));
        }
    }

    pub fn is_reachable(&self, b: BlockId) -> bool {
        self.cfg_seen[ix(b)]
    }

    pub fn clone_payload(&mut self, from: &UnitView, inst: &mut Inst) {
        match inst {
            Inst::Call { call_id } => {
                let mut call = *from.call(*call_id);
                call.args = self.push_args(from.args(call.args));
                *call_id = self.add_call(call);
            }
            Inst::AtomicCmpxchg { id } => *id = self.add_cmpxchg(*from.cmpxchg(*id)),
            Inst::VecOp { id } => *id = self.add_vec_op(*from.vec_op(*id)),
            Inst::Phi { incomings, .. } => {
                *incomings = self.push_phi_cases(from.phi_cases(*incomings))
            }
            Inst::Switch { cases, .. } => {
                *cases = self.push_switch_cases(from.switch_cases(*cases))
            }
            _ => {}
        }
    }

    fn is_addr_unaligned(&self, mut v: Value) -> bool {
        loop {
            let Value::Inst(id) = self.subst.resolve(v) else { return false };
            match self.insts[ix(id)] {
                Inst::StructOffset { unaligned, .. } => return unaligned,
                Inst::ArrayOffset { base, .. } => v = base,
                _ => return false,
            }
        }
    }

    pub fn mark_unaligned(&self, inst: &mut Inst) {
        let unaligned = |addr: Value| self.is_addr_unaligned(addr);
        let now_unaligned = match *inst {
            Inst::Store { dst, .. } => unaligned(dst),
            Inst::Load { src, .. } => unaligned(src),
            Inst::Copy { dst, src, .. } => unaligned(dst) || unaligned(src),
            Inst::Zero { dst, .. } => unaligned(dst),
            Inst::StructOffset { base, .. } => unaligned(base),
            _ => false,
        };
        if now_unaligned {
            match inst {
                Inst::Store { unaligned, .. }
                | Inst::Load { unaligned, .. }
                | Inst::Copy { unaligned, .. }
                | Inst::Zero { unaligned, .. }
                | Inst::StructOffset { unaligned, .. } => *unaligned = true,
                _ => {}
            }
        }
    }

    pub fn map_inst_refs(
        &mut self,
        id: InstId,
        value: &impl Fn(&mut Value),
        block: &impl Fn(&mut BlockId),
    ) {
        let mut inst = self.insts[ix(id)];
        self.map_refs_of(&mut inst, value, block);
        self.insts[ix(id)] = inst;
    }

    pub fn map_refs_of(
        &mut self,
        inst: &mut Inst,
        value: &impl Fn(&mut Value),
        block: &impl Fn(&mut BlockId),
    ) {
        let mut p = PayloadsMut {
            calls: &mut self.calls,
            call_args: &mut self.call_args,
            phi_cases: &mut self.phi_cases,
            switch_cases: &mut self.switch_cases,
            cmpxchgs: &mut self.cmpxchgs,
            vec_ops: &mut self.vec_ops,
        };
        map_refs(inst, &mut p, value, block);
    }
}

pub struct PredIter<'a> {
    edges: &'a [PredEdge],
    next: Option<PredEdgeId>,
}

impl Iterator for PredIter<'_> {
    type Item = BlockId;
    fn next(&mut self) -> Option<BlockId> {
        let edge = self.edges[ix(self.next?)];
        self.next = edge.next;
        Some(edge.pred)
    }
}

struct PayloadsMut<'a> {
    calls: &'a mut [IrCall],
    call_args: &'a mut [Value],
    phi_cases: &'a mut [PhiCase],
    switch_cases: &'a mut [SwitchCase],
    cmpxchgs: &'a mut [AtomicCmpxchgData],
    vec_ops: &'a mut [VecOpData],
}

fn map_refs(
    inst: &mut Inst,
    p: &mut PayloadsMut,
    value: &impl Fn(&mut Value),
    block: &impl Fn(&mut BlockId),
) {
    match inst {
        Inst::Data { .. }
        | Inst::ReloadGlobalAddr { .. }
        | Inst::Alloca { .. }
        | Inst::Fence { .. }
        | Inst::Unreachable => {}
        Inst::Store { dst, value: v, .. } | Inst::AtomicStore { dst, value: v, .. } => {
            value(dst);
            value(v);
        }
        Inst::Load { src, .. } | Inst::AtomicLoad { src, .. } => value(src),
        Inst::AtomicRmw { dst, operand, .. } => {
            value(dst);
            value(operand);
        }
        Inst::AtomicCmpxchg { id } => {
            let cas = &mut p.cmpxchgs[ix(*id)];
            for v in [&mut cas.dst, &mut cas.expected, &mut cas.desired, &mut cas.result] {
                value(v);
            }
        }
        Inst::VecOp { id } => {
            let vop = &mut p.vec_ops[ix(*id)];
            for v in [&mut vop.dst, &mut vop.lhs, &mut vop.rhs] {
                value(v);
            }
        }
        Inst::Copy { dst, src, .. } => {
            value(dst);
            value(src);
        }
        Inst::Zero { dst, .. } => value(dst),
        Inst::StructOffset { base, .. } => value(base),
        Inst::ArrayOffset { base, element_index, .. } => {
            value(base);
            value(element_index);
        }
        Inst::Call { call_id } => {
            let call = &mut p.calls[ix(*call_id)];
            for arg in call.args.of_mut(p.call_args) {
                value(arg);
            }
            if let IrCallee::Indirect(_, v) = &mut call.callee {
                value(v);
            }
            if let Some(v) = &mut call.dst {
                value(v);
            }
        }
        Inst::Jump(target) => block(target),
        Inst::JumpIf { cond, cons, alt } => {
            value(cond);
            block(cons);
            block(alt);
        }
        Inst::Switch { value: v, cases, default, .. } => {
            value(v);
            for case in cases.of_mut(p.switch_cases) {
                block(&mut case.target);
            }
            block(default);
        }
        Inst::Phi { incomings, .. } => {
            for case in incomings.of_mut(p.phi_cases) {
                value(&mut case.value);
                block(&mut case.from);
            }
        }
        Inst::Select { cond, cons, alt, .. } | Inst::FloatFma { a: cond, b: cons, c: alt, .. } => {
            value(cond);
            value(cons);
            value(alt);
        }
        Inst::Ret { v, .. }
        | Inst::BoolNegate { v }
        | Inst::IntUnop { v, .. }
        | Inst::FloatUnop { v, .. }
        | Inst::BitCast { v, .. }
        | Inst::IntTrunc { v, .. }
        | Inst::IntExtU { v, .. }
        | Inst::IntExtS { v, .. }
        | Inst::FloatTrunc { v, .. }
        | Inst::FloatExt { v, .. }
        | Inst::FloatToIntUnsigned { v, .. }
        | Inst::FloatToIntSigned { v, .. }
        | Inst::IntToFloatUnsigned { v, .. }
        | Inst::IntToFloatSigned { v, .. }
        | Inst::PtrToWord { v, .. }
        | Inst::WordToPtr { v } => value(v),
        Inst::IntBinop { lhs, rhs, .. }
        | Inst::IntOverflows { lhs, rhs, .. }
        | Inst::IntCmp { lhs, rhs, .. }
        | Inst::IntCmp3 { lhs, rhs, .. }
        | Inst::FloatBinop { lhs, rhs, .. }
        | Inst::FloatCmp { lhs, rhs, .. } => {
            value(lhs);
            value(rhs);
        }
    }
}

impl ProgramIr {
    pub fn take_unit_buf(&mut self) -> UnitBuf {
        self.unit_bufs.pop().unwrap_or_default()
    }

    pub fn release_unit_buf(&mut self, mut buf: UnitBuf) {
        buf.clear();
        self.unit_bufs.push(buf);
    }

    pub fn live_inst_count(&self) -> usize {
        let mut count = 0;
        for unit in self.units.iter() {
            count += unit.insts.len() as usize;
        }
        for unit in self.exprs.values() {
            count += unit.insts.len() as usize;
        }
        count
    }
}

fn push_slice<T: Copy>(mem: &mut kmem::Mem<ProgramIr>, values: &[T]) -> MSlice<T, ProgramIr> {
    if values.is_empty() { MSlice::empty() } else { mem.pushn(values) }
}

pub fn commit_unit(ir: &mut ProgramIr, u: &mut UnitBuf, unit: &mut IrUnit) {
    let mut inst_map = std::mem::take(&mut ir.compact_inst_map);
    let mut block_map = std::mem::take(&mut ir.compact_block_map);
    inst_map.clear();
    inst_map.resize(u.insts.len(), None);
    block_map.clear();
    block_map.resize(u.blocks.len(), None);

    let substituting = !u.subst.is_empty();
    let mut identity = !substituting;
    let mut inst_count = 0;
    let mut block_count = 0;
    let mut cur_block = u.body.first_block;
    while let Some(b) = cur_block {
        identity &= ix(b) == block_count;
        block_map[ix(b)] = Some(id_at(block_count));
        block_count += 1;
        let mut cur = u.blocks[ix(b)].first;
        while let Some(id) = cur {
            identity &= ix(id) == inst_count;
            inst_map[ix(id)] = Some(id_at(inst_count));
            inst_count += 1;
            if substituting {
                let mut inst = u.insts[ix(id)];
                u.mark_unaligned(&mut inst);
                u.insts[ix(id)] = inst;
            }
            cur = u.inst_layout[ix(id)].next;
        }
        cur_block = u.blocks[ix(b)].next;
    }
    identity &= inst_count == u.insts.len() && block_count == u.blocks.len();
    let u = &*u;

    let mem = &mut ir.mem;
    unit.calls = push_slice(mem, &u.calls);
    unit.call_args = push_slice(mem, &u.call_args);
    unit.phi_cases = push_slice(mem, &u.phi_cases);
    unit.switch_cases = push_slice(mem, &u.switch_cases);
    unit.cmpxchgs = push_slice(mem, &u.cmpxchgs);
    unit.vec_ops = push_slice(mem, &u.vec_ops);

    if identity {
        unit.body = u.body;
        unit.insts = push_slice(mem, &u.insts);
        unit.inst_src = push_slice(mem, &u.inst_src);
        unit.inst_comment = push_slice(mem, &u.inst_comment);
        unit.blocks = push_slice(mem, &u.blocks);
    } else {
        let mut p = PayloadsMut {
            calls: mem.getn_mut(unit.calls),
            call_args: mem.getn_mut(unit.call_args),
            phi_cases: mem.getn_mut(unit.phi_cases),
            switch_cases: mem.getn_mut(unit.switch_cases),
            cmpxchgs: mem.getn_mut(unit.cmpxchgs),
            vec_ops: mem.getn_mut(unit.vec_ops),
        };
        let map_value = |v: &mut Value| {
            *v = u.subst.resolve(*v);
            if let Value::Inst(id) = v {
                *id = inst_map[ix(*id)].expect("live inst refers to a removed inst");
            }
        };
        let map_block = |b: &mut BlockId| {
            *b = block_map[ix(*b)].expect("live inst refers to a removed block");
        };
        let mut insts = mem.new_list(inst_count as u32);
        let mut inst_src = mem.new_list(inst_count as u32);
        let mut inst_comment = mem.new_list(inst_count as u32);
        let mut blocks = mem.new_list(block_count as u32);
        let mut cur_block = u.body.first_block;
        while let Some(b) = cur_block {
            let data = u.blocks[ix(b)];
            let first_inst = insts.len();
            let mut cur = data.first;
            while let Some(id) = cur {
                let i = ix(id);
                let mut inst = u.insts[i];
                map_refs(&mut inst, &mut p, &map_value, &map_block);
                insts.push(inst);
                inst_src.push(u.inst_src[i]);
                inst_comment.push(u.inst_comment[i]);
                cur = u.inst_layout[i].next;
            }
            let last_inst = insts.len();
            let index = blocks.len();
            blocks.push(BlockData {
                kind: data.kind,
                first: if last_inst > first_inst { Some(id_at(first_inst)) } else { None },
                last: if last_inst > first_inst { Some(id_at(last_inst - 1)) } else { None },
                prev: if index > 0 { Some(id_at(index - 1)) } else { None },
                next: if index + 1 < block_count { Some(id_at(index + 1)) } else { None },
            });
            cur_block = data.next;
        }
        unit.body = UnitBody {
            first_block: if block_count > 0 { Some(id_at(0)) } else { None },
            last_block: if block_count > 0 { Some(id_at(block_count - 1)) } else { None },
            last_alloca: u.body.last_alloca.map(|id| inst_map[ix(id)].unwrap()),
        };
        unit.insts = insts.to_slice();
        unit.inst_src = inst_src.to_slice();
        unit.inst_comment = inst_comment.to_slice();
        unit.blocks = blocks.to_slice();
    }

    ir.compact_inst_map = inst_map;
    ir.compact_block_map = block_map;
}

pub struct IdMap<K, V> {
    slots: Vec<Option<V>>,
    keys: Vec<K>,
}

impl<K, V> Default for IdMap<K, V> {
    fn default() -> Self {
        IdMap { slots: Vec::new(), keys: Vec::new() }
    }
}

impl<K: crate::vpool::PoolIndex, V: Copy> IdMap<K, V> {
    #[inline]
    pub fn get(&self, k: K) -> Option<V> {
        self.slots.get(ix(k)).copied().flatten()
    }

    #[inline]
    pub fn contains(&self, k: K) -> bool {
        self.get(k).is_some()
    }

    pub fn insert(&mut self, k: K, v: V) {
        let i = ix(k);
        if i >= self.slots.len() {
            self.slots.resize(i + 1, None);
        }
        if self.slots[i].is_none() {
            self.keys.push(k);
        }
        self.slots[i] = Some(v);
    }

    pub fn is_empty(&self) -> bool {
        self.keys.is_empty()
    }

    pub fn keys(&self) -> &[K] {
        &self.keys
    }

    pub fn clear(&mut self) {
        for k in &self.keys {
            self.slots[ix(*k)] = None;
        }
        self.keys.clear();
    }

    pub fn retain(&mut self, mut keep: impl FnMut(K, V) -> bool) {
        let mut kept = 0;
        for i in 0..self.keys.len() {
            let k = self.keys[i];
            let slot = &mut self.slots[ix(k)];
            if keep(k, slot.unwrap()) {
                self.keys[kept] = k;
                kept += 1;
            } else {
                *slot = None;
            }
        }
        self.keys.truncate(kept);
    }
}
