#include <stdint.h>
#include <stdarg.h>

extern int printf(const char *, ...);

typedef struct { char x; } VerySmall;
// define i8 @very_small(i64 %0, i64 %1) #0
VerySmall very_small(VerySmall a, VerySmall b) {
  VerySmall r = {0};
  r.x += a.x;
  r.x += b.x;
  // printf("very small, a.x=%d, b.x=%d, r.x=%d\n", a.x, b.x, r.x);
  return r;
}

typedef struct { char r; char g; char b; char a; } Small;
Small small(Small a, Small b) {
  Small r = {0};
  r.r += a.r;
  r.g += a.g;
  r.b += a.b;
  r.a += a.a;
  r.r += b.r;
  r.g += b.g;
  r.b += b.b;
  r.a += b.a;
  return r;
}

// 3 bytes: coerced to a non-power-of-two integer (i24) on arm64 returns and
// amd64 params/returns. Regression coverage for alignment handling there.
typedef struct { char r; char g; char b; } Rgb3;
Rgb3 rgb3(Rgb3 a, Rgb3 b) {
  Rgb3 r = {0};
  r.r = a.r + b.r;
  r.g = a.g + b.g;
  r.b = a.b + b.b;
  return r;
}

// 6 bytes: same story with i48
typedef struct { short a; short b; short c; } ThreeShorts;
ThreeShorts three_shorts(ThreeShorts a, ThreeShorts b) {
  ThreeShorts r = {0};
  r.a = a.a + b.a;
  r.b = a.b + b.b;
  r.c = a.c + b.c;
  return r;
}

// C calls back into k1 with a by-value 3-byte struct in and out; exercises
// the k1-side param/return marshalling (i24) against the real ABI
Rgb3 takesRgb3Fn(Rgb3(*fn)(Rgb3)) {
  Rgb3 in = { 1, 2, 3 };
  return fn(in);
}

typedef struct { int inner; } IntWrap;
IntWrap intWrap(IntWrap a, IntWrap b) {
  IntWrap result;
  result.inner = a.inner + b.inner;
  return result;
}
IntWrap intBlob(IntWrap a, IntWrap b) { return intWrap(a, b); }

typedef struct { uint64_t a; uint64_t b; } Medium;
Medium medium(Medium a, Medium b) {
  Medium r = {0};
  r.a += a.a;
  r.b += a.b;
  r.a += b.a;
  r.b += b.b;
  return r;
}

typedef struct { float f1; float f2; short i3[4]; } MixedClassMedium;

typedef struct { Medium med1; Medium med2; } Large;
Large large(Large a, Large b) {
  Large r = {0};
  r.med1.a += a.med1.a;
  r.med1.b += a.med1.b;
  r.med2.a += a.med2.a;
  r.med2.b += a.med2.b;
  r.med1.a += b.med1.a;
  r.med1.b += b.med1.b;
  r.med2.a += b.med2.a;
  r.med2.b += b.med2.b;
  return r;
}

typedef struct { float x; float y; } HFA2;
HFA2 hfa2_add(HFA2 a, HFA2 b) {
  HFA2 r;
  r.x = a.x + b.x;
  r.y = a.y + b.y;
  return r;
}

typedef struct { float x; } HFA1;
typedef struct { HFA1 a; float b; float c; } HFANested3;
HFANested3 hfa_nested3_add(HFANested3 a, HFANested3 b) {
  HFANested3 r;
  r.a.x = a.a.x + b.a.x;
  r.b = a.b + b.b;
  r.c = a.c + b.c;
  return r;
}

typedef struct { double a; double b; double c; double d; } HFA4;
HFA4 hfa4_add(HFA4 x, HFA4 y) {
  HFA4 r;
  r.a = x.a + y.a;
  r.b = x.b + y.b;
  r.c = x.c + y.c;
  r.d = x.d + y.d;
  return r;
}

typedef union { float a[2]; struct { float x; float y; } p; } UnionHFA2;
UnionHFA2 union_hfa2_add(UnionHFA2 a, UnionHFA2 b) {
  UnionHFA2 r;
  r.p.x = a.p.x + b.a[0];
  r.p.y = a.a[1] + b.p.y;
  return r;
}

typedef union { float f; float g[3]; } UnionHFA3;
UnionHFA3 union_hfa3_add(UnionHFA3 a, UnionHFA3 b) {
  UnionHFA3 r;
  r.g[0] = a.g[0] + b.g[0];
  r.g[1] = a.g[1] + b.g[1];
  r.g[2] = a.g[2] + b.g[2];
  return r;
}

typedef struct { UnionHFA2 u; float z; } StructUnionHFA3;
StructUnionHFA3 struct_union_hfa3_add(StructUnionHFA3 a, StructUnionHFA3 b) {
  StructUnionHFA3 r;
  r.u.a[0] = a.u.a[0] + b.u.a[0];
  r.u.a[1] = a.u.a[1] + b.u.a[1];
  r.z = a.z + b.z;
  return r;
}

typedef union { double d; float f[2]; } UnionMixedFloat;
UnionMixedFloat union_mixed_float_swap(UnionMixedFloat a) {
  UnionMixedFloat r;
  r.f[0] = a.f[1];
  r.f[1] = a.f[0];
  return r;
}

enum CXCursorKind {
  UnexposedDecl = 1,
  StructDecl = 2,
};
typedef struct {
  enum CXCursorKind kind;
  int xdata;
  const void *data[3];
} CXCursor;

CXCursor rtCursor(CXCursor in) {
  CXCursor out;
  out.kind = in.kind;
  out.xdata = in.xdata;
  out.data[0] = in.data[0];
  out.data[1] = in.data[1];
  out.data[2] = in.data[2];
  // printf("rtCursor, kind=%d, xdata=%d, data[0]=%p, data[1]=%p, data[2]=%p\n", in.kind, in.xdata, in.data[0], in.data[1], in.data[2]);
  return out;
}


typedef struct {
  const void *data;
  unsigned private_flags;
} CXString;

CXString getFileName(void *SFile) {
  CXString s;
  s.data = (void*)3;
  s.private_flags = 21;
  return s;
}


typedef struct {
  const void *ptr_data[2];
  unsigned int_data;
} CXSourceLocation;

CXSourceLocation getCursorLocation(CXCursor c) {
  CXSourceLocation locn;
  locn.ptr_data[0] = (void*)1;
  locn.ptr_data[1] = (void*)2;
  locn.int_data = 42;
  return locn;
}

int takesFn(int(*fn)(uint64_t, uint64_t, uint64_t, uint64_t)) {
  int result = fn(1,2,3,4);
  return result;
}
typedef int8_t (*narrowFn)(int8_t, uint16_t);
struct fnOps { narrowFn narrow; };
static int8_t addNarrow(int8_t a, uint16_t b) { return (int8_t)(a + b); }
int takesNarrowFn(narrowFn fn) { return fn(-7, 2); }
int callsFnOps(const struct fnOps* ops) { return ops->narrow(-7, 2); }
narrowFn getCFn(void) { return addNarrow; }
struct vaHolder { va_list args; int count; };
int sumVaList(int count, va_list args) {
  int sum = 0;
  for (int i = 0; i < count; i++) sum += va_arg(args, int);
  return sum;
}
int callsWithVaList(int (*fn)(int, va_list), int count, ...) {
  va_list args;
  va_start(args, count);
  int result = fn(count, args);
  va_end(args);
  return result;
}
int callsWithVaHolder(int (*fn)(struct vaHolder *), int count, ...) {
  struct vaHolder holder = { .count = count };
  va_start(holder.args, count);
  int result = fn(&holder);
  va_end(holder.args);
  return result;
}
struct emptyMember {};
struct holdsEmpty { struct emptyMember e; int a; int b; };
struct holdsEmpty holdsEmptyAdd(struct holdsEmpty s, int n) { s.a += n; s.b += n; return s; }
struct paddedTail { int64_t a; __int128 pad[0]; };
struct paddedTail paddedTailAdd(struct paddedTail s, int64_t n) { s.a += n; return s; }
struct takesFnStructArg { uint64_t a; uint64_t b; uint64_t c; uint64_t d; };
int takesFnStruct(int(*fn)(struct takesFnStructArg)) {
  struct takesFnStructArg in;
  in.a = 1;
  in.b = 2;
  in.c = 3;
  in.d = 4;
  int result = fn(in);
  return result;
}

enum Tag {
  TA,
  TB,
  TC
};

typedef struct {
  enum Tag tag;
  union {
    int a;
    long b;
    void *c;
  } data;
} TagUnion;

int TagUnion_iszero(TagUnion x) {
  switch (x.tag) {
    case TA: return x.data.a == 0;
    case TB: return x.data.b == 0;
    case TC: return x.data.c == (void*)0;
  }
}

// Packed structs: unaligned fields. 5 bytes (registers), 11 bytes (pair), 19 bytes (memory).
// On SysV AMD64 unaligned fields force class MEMORY; on AAPCS64 composites are byte images either way.
typedef struct __attribute__((packed)) { uint8_t a; uint32_t b; } Packed5;
uint64_t packed5_sum(Packed5 p) { return (uint64_t)p.a + (uint64_t)p.b; }
Packed5 packed5_make(uint8_t a, uint32_t b) {
  Packed5 p;
  p.a = a;
  p.b = b;
  return p;
}

typedef struct __attribute__((packed)) { uint8_t a; uint64_t b; uint16_t c; } Packed11;
uint64_t packed11_sum(Packed11 p) { return (uint64_t)p.a + p.b + (uint64_t)p.c; }
Packed11 packed11_bump(Packed11 p) {
  Packed11 r;
  r.a = p.a + 1;
  r.b = p.b + 1;
  r.c = p.c + 1;
  return r;
}

typedef struct __attribute__((packed)) { uint8_t tag; uint64_t x; uint64_t y; uint16_t z; } Packed19;
uint64_t packed19_sum(Packed19 p) { return (uint64_t)p.tag + p.x + p.y + (uint64_t)p.z; }
Packed19 packed19_swap(Packed19 p) {
  Packed19 r;
  r.tag = p.tag;
  r.x = p.y;
  r.y = p.x;
  r.z = p.z;
  return r;
}

const int abi_readonly = 7;
int abi_counter = 100;
_Thread_local int abi_tls_counter = 5;
int abi_link_name_source = 33;

int abi_counter_get(void) { return abi_counter; }
int abi_tls_counter_get(void) { return abi_tls_counter; }

typedef float V2F __attribute__((vector_size(8)));
typedef float V4F __attribute__((vector_size(16)));
typedef float V8F __attribute__((vector_size(32)));
typedef int32_t V2I __attribute__((vector_size(8)));
typedef int32_t V4I __attribute__((vector_size(16)));
typedef uint8_t V4B __attribute__((vector_size(4)));

V2F v2_madd(V2F a, V2F b) { return a * 2.0f + b; }
V2I v2i_madd(V2I a, V2I b) { return a * 2 + b; }
V4F v4_madd(V4F a, V4F b) { return a * 2.0f + b; }
V4I v4i_madd(V4I a, V4I b) { return a * 2 + b; }
V8F v8_madd(V8F a, V8F b) { return a * 2.0f + b; }
V4B v4b_add(V4B a, V4B b) { return a + b; }

float v4_after_floats(float a, float b, float c, float d, float e, float f, float g, V4F v) {
  return a + b + c + d + e + f + g + v[0] + v[3] * 10.0f;
}

typedef struct { V4F a; } WrapV4;
WrapV4 wrap_v4_reverse(WrapV4 w) {
  WrapV4 r = { { w.a[3], w.a[2], w.a[1], w.a[0] } };
  return r;
}

typedef struct { V8F a; } WrapV8;
WrapV8 wrap_v8_reverse(WrapV8 w) {
  WrapV8 r;
  for (int i = 0; i < 8; i++) r.a[i] = w.a[7 - i];
  return r;
}

typedef struct { V4F a; V4F b; } Sv2;
Sv2 sv2_shuffle(Sv2 s) {
  Sv2 r = { s.b, s.a + s.b };
  return r;
}

float sv2_after_vectors(V4F a, V4F b, V4F c, V4F d, V4F e, V4F f, V4F g, Sv2 s) {
  return a[0] + g[1] + s.a[2] * 10.0f + s.b[3] * 100.0f;
}

typedef struct { V2F a; V2F b; V2F c; } S3v2;
S3v2 s3v2_rotate(S3v2 s) {
  S3v2 r = { s.b, s.c, s.a };
  return r;
}

typedef struct { V2F a; double b; } V2Double;
V2Double v2_double_swap(V2Double s) {
  V2Double r = { { s.a[1], s.a[0] }, s.b * 2.0 };
  return r;
}

typedef struct { V2F a; float b; float c; } V2Floats;
V2Floats v2_floats_mix(V2Floats s) {
  V2Floats r = { { s.c, s.b }, s.a[0], s.a[1] };
  return r;
}

float hfa2_after_floats(float a, float b, float c, float d, float e, float f, float g, HFA2 h, float z) {
  return a + b + c + d + e + f + g + h.x * 10.0f + h.y * 100.0f + z * 1000.0f;
}
