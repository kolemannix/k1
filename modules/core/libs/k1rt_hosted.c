#ifdef __FILC__
#include <stdfil.h>
void _k1_print_backtrace(int max_count) {
  (void)max_count;
  zdump_stack();
}
#else
#include <execinfo.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define K1_BT_NAME_WIDTH_MAX 60

struct _k1_frame {
  char name[256];
  char where[256];
};

struct _k1_frames {
  struct _k1_frame *items;
  int len;
  int cap;
};

static void _k1_frames_push(struct _k1_frames *frames, const char *name, size_t name_len,
                            const char *where, size_t where_len) {
  if (frames->len == frames->cap) {
    int cap = frames->cap == 0 ? 64 : frames->cap * 2;
    struct _k1_frame *items = realloc(frames->items, (size_t)cap * sizeof(*items));
    if (items == NULL) return;
    frames->items = items;
    frames->cap = cap;
  }
  const char *id = memchr(name, '#', name_len);
  if (id != NULL) name_len = (size_t)(id - name);
  struct _k1_frame *frame = &frames->items[frames->len];
  frames->len += 1;
  snprintf(frame->name, sizeof(frame->name), "%.*s", (int)name_len, name);
  snprintf(frame->where, sizeof(frame->where), "%.*s", (int)where_len, where);
}

#ifdef __APPLE__
#include <unistd.h>

static void _k1_symbolize_atos(void **frames, int count, struct _k1_frames *out) {
  char cmd[4096];
  int off = snprintf(cmd, sizeof(cmd), "atos -i -p %d", (int)getpid());
  for (int i = 0; i < count; i++) {
    int n = snprintf(cmd + off, sizeof(cmd) - (size_t)off, " 0x%llx",
                     (unsigned long long)((uintptr_t)frames[i] - 1));
    if (n < 0 || off + n + 16 >= (int)sizeof(cmd)) break;
    off += n;
  }
  snprintf(cmd + off, sizeof(cmd) - (size_t)off, " 2>/dev/null");
  FILE *pipe = popen(cmd, "r");
  if (pipe == NULL) return;
  const char *self_image = getprogname();
  char line[1024];
  while (fgets(line, sizeof(line), pipe) != NULL) {
    size_t len = strcspn(line, "\n");
    if (len == 0) continue;
    line[len] = '\0';
    char *in = strstr(line, " (in ");
    char *image = in == NULL ? NULL : in + 5;
    char *image_end = image == NULL ? NULL : strchr(image, ')');
    if (image_end == NULL) {
      _k1_frames_push(out, line, len, "", 0);
      continue;
    }
    size_t name_len = (size_t)(in - line);
    size_t image_len = (size_t)(image_end - image);
    char *location = strstr(image_end, " (");
    char *location_end = location == NULL ? NULL : strrchr(location, ')');
    if (location_end != NULL) {
      _k1_frames_push(out, line, name_len, location + 2, (size_t)(location_end - location - 2));
    } else if (strlen(self_image) == image_len && strncmp(image, self_image, image_len) == 0) {
      _k1_frames_push(out, line, name_len, "", 0);
    } else {
      _k1_frames_push(out, line, name_len, image, image_len);
    }
  }
  pclose(pipe);
}
#else
#include "vendor/libbacktrace/backtrace.h"

static struct backtrace_state *_k1_bt_state;

struct _k1_bt_ctx {
  int remaining;
  struct _k1_frames *frames;
};

static void _k1_bt_error(void *data, const char *msg, int errnum) {
  (void)data;
  (void)msg;
  (void)errnum;
}

/* Names the symbol table holds for a pc; the string is owned by the
   backtrace state and outlives this callback */
static void _k1_bt_syminfo(void *data, uintptr_t pc, const char *symname, uintptr_t symval,
                           uintptr_t symsize) {
  (void)pc;
  (void)symval;
  (void)symsize;
  *(const char **)data = symname;
}

static int _k1_bt_frame(void *data, uintptr_t pc, const char *filename, int lineno,
                        const char *function) {
  struct _k1_bt_ctx *ctx = data;
  if (ctx->remaining <= 0) return 1;
  ctx->remaining -= 1;
  const char *name = function;
  if (name == NULL) {
    backtrace_syminfo(_k1_bt_state, pc, _k1_bt_syminfo, _k1_bt_error, &name);
  }
  char pc_text[32];
  if (name == NULL) {
    snprintf(pc_text, sizeof(pc_text), "0x%lx", (unsigned long)pc);
    name = pc_text;
  }
  char where[512];
  int where_len = 0;
  if (filename != NULL) {
    const char *slash = strrchr(filename, '/');
    where_len = snprintf(where, sizeof(where), "%s:%d", slash == NULL ? filename : slash + 1, lineno);
  }
  if (where_len < 0) where_len = 0;
  if (where_len >= (int)sizeof(where)) where_len = (int)sizeof(where) - 1;
  _k1_frames_push(ctx->frames, name, strlen(name), where, (size_t)where_len);
  return 0;
}
#endif

static void _k1_frames_print(struct _k1_frames *frames) {
  if (frames->len == 0) return;
  int outermost = frames->len - 1;
  for (int i = 0; i < frames->len; i++) {
    if (strcmp(frames->items[i].name, "main") == 0) {
      outermost = i;
      break;
    }
  }
  int width = 0;
  for (int i = 0; i <= outermost; i++) {
    int len = (int)strlen(frames->items[i].name);
    if (len > width && len <= K1_BT_NAME_WIDTH_MAX) width = len;
  }
  fputs("backtrace, most recent call last:\n", stderr);
  for (int i = outermost; i >= 0; i--) {
    struct _k1_frame *frame = &frames->items[i];
    if (frame->where[0] == '\0') {
      fprintf(stderr, "  %s\n", frame->name);
    } else {
      fprintf(stderr, "  %-*s  %s\n", width, frame->name, frame->where);
    }
  }
  fputc('\n', stderr);
}

void _k1_print_backtrace(int max_count) {
  struct _k1_frames frames = {NULL, 0, 0};
  void *addresses[max_count];
  int count = backtrace(addresses, max_count);
  if (count <= 1) return;
#ifdef __APPLE__
  _k1_symbolize_atos(addresses + 1, count - 1, &frames);
#else
  if (_k1_bt_state == NULL) {
    _k1_bt_state = backtrace_create_state(NULL, 1, _k1_bt_error, NULL);
  }
  if (_k1_bt_state != NULL) {
    struct _k1_bt_ctx ctx = {max_count, &frames};
    for (int i = 1; i < count && ctx.remaining > 0; i++) {
      backtrace_pcinfo(_k1_bt_state, (uintptr_t)addresses[i] - 1, _k1_bt_frame, _k1_bt_error, &ctx);
    }
  }
#endif
  if (frames.len == 0) {
    char **symbols = backtrace_symbols(addresses + 1, count - 1);
    if (symbols != NULL) {
      for (int i = 0; i < count - 1; i++) {
        _k1_frames_push(&frames, symbols[i], strlen(symbols[i]), "", 0);
      }
      free(symbols);
    }
  }
  _k1_frames_print(&frames);
  free(frames.items);
}
#endif
