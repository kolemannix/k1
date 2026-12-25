// file.cpp
#include <stdint.h>
#include <stddef.h>
#include <stdbool.h>
#include <stdarg.h>

typedef struct cinput_i2 {
  int x; int y;
} cinput_i2;

union cinput_Union1_u {
  int x;
  float f;
  long l;
};
typedef union cinput_Union1_u cinput_Union1_t;

struct foo {
  char _char;
  unsigned char _unsigned_char;
  // char16_t _char16_t;
  size_t _sizet;
  int _int;
  int* _int_p;
  bool _bool;
  float _float;
  long long _longlong;
  long _long;
  cinput_i2 _i2;
  struct cinput_i2 _struct_i2;
  struct { int x; int y; } _struct_anon;
  cinput_Union1_t _union_1;
  union cinput_Union1_u _union_union1;
  union {
    int x; float y; char c[4];
  } _union_anon;
  float _muh_floats[];
};

typedef int cinput_pair[2];
void myFunction(char incompleteArray[], int sized[2], int grid[2][3], cinput_pair named, int visit(int)) {
  return;
}

int cinput_sum(int lhs, unsigned int rhs) {
  return lhs + rhs;
}

int cinput_unnamed_param(int, unsigned int named, float loop);
size_t cinput_copy(void *ptr, size_t size, cinput_i2 i2);

int cinput_format(char *out, const char *fmt, ...);
typedef int (*cinput_logger)(int level, const char *fmt, ...);
typedef void (*cinput_on_done)(int code);
typedef void cinput_handler(int code);
cinput_handler cinput_on_event;
struct cinput_fwd_user { struct cinput_fwd *next; };
struct cinput_members { enum cinput_kind { cinput_kind_a } kind; struct { int x; } *anon_p; };
struct cinput_c11 { union { int a; float b; }; int c; };
int cinput_sum(int lhs, unsigned int rhs);
int cinput_unprototyped();
struct __attribute__((packed)) cinput_wire { char tag; int value; };
struct cinput_overaligned { char tag; int value __attribute__((aligned(16))); };
struct cinput_reg { unsigned char tag; unsigned char kind : 3; int : 2; enum cinput_mode { cinput_mode_on = 1 } mode : 2; unsigned wide : 20; unsigned char low : 6; int tail; };
struct cinput_signed_bits { int level : 4; };

enum Color {
  Color_Red = 577,
  Color_Green = -10,
  // Color_Blue should get excluded due to explicit exclusion
  Color_Blue = 42
};

enum Size { 
  Size_Small,
  Size_Medium,
  Size_Large
};

enum __attribute__((__packed__)) Packed {
  Packed_First,
  Packed_Last = 255
};

// should get excluded due to dunder
struct my__internal {};

// should get mangled; loop_c
struct cinput_loop {};

struct cinput_custom_name {};

struct opaq {
  char b[100];
  int x;
};

struct cinput_tail { int n; double data[]; };
int cinput_vformat(va_list *saved, const char *fmt, va_list args);

// should have correct link name
int cinput_main(void) {
  return 0;
}

extern const int cinput_readonly;
extern int cinput_counter;
extern _Thread_local int cinput_tls_counter;
extern const char cinput_version[];
extern const int cinput_table[4];
extern int cinput_grid[2][3];
// should be omitted: internal linkage
static int cinput_header_local;

#define CINPUT_ANSWER 42
#define CINPUT_HEX 0xFF
#define CINPUT_SHIFTED (1u << 4)
#define CINPUT_COMBO (CINPUT_ANSWER + CINPUT_SHIFTED * 2)
#define CINPUT_NEG (-7)
#define CINPUT_OCTAL 017
#define CINPUT_BIGMASK 0xFFFFFFFFFFFFFFFFULL
#define CINPUT_ALIAS CINPUT_ANSWER
#define CINPUT_CHAR 'A'
#define CINPUT_FLOAT 2.5
#define CINPUT_FLOATF 1.5f
#define CINPUT_STR "hello\tworld"
#define CINPUT_STR2 "ab" "cd"
#define CINPUT_INVERTED (~CINPUT_HEX)
#define CINPUT_NEGREF (-CINPUT_ANSWER)
#define CINPUT_STRALIAS CINPUT_STR
#define CINPUT_FLOATALIAS CINPUT_FLOAT
// the rest should all be skipped
#define CINPUT_GUARD
#define CINPUT_FNLIKE(x) ((x) + 1)
#define CINPUT_ATTR __attribute__((deprecated))
#define CINPUT_CAST ((unsigned long)5)
#define CINPUT_DANGLING (CINPUT_NOT_EMITTED + 1)
#define CINPUT_STRMATH (CINPUT_STR + 1)
