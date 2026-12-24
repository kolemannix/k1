#ifdef __FILC__
#include <stdfil.h>
void _k1_print_backtrace(int max_count) {
  (void)max_count;
  zdump_stack();
}
int _k1_capture_backtrace(void **addresses, int max_count) {
  (void)addresses;
  (void)max_count;
  return 0;
}
void _k1_symbolize(void **addresses, int count, void *on_frame, void *data) {
  (void)addresses;
  (void)count;
  (void)on_frame;
  (void)data;
}
#else
#include <execinfo.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define K1_BT_NAME_WIDTH_MAX 60

typedef void (*_k1_frame_fn)(void *data, int address_index, const char *name, const char *where);

struct _k1_symbolizer {
  _k1_frame_fn on_frame;
  void *data;
  int address_index;
  int frame_count;
};

static void _k1_report_frame(struct _k1_symbolizer *out, const char *name, size_t name_len,
                             const char *where, size_t where_len) {
  const char *id = memchr(name, '#', name_len);
  if (id != NULL) name_len = (size_t)(id - name);
  char name_text[256];
  char where_text[256];
  snprintf(name_text, sizeof(name_text), "%.*s", (int)name_len, name);
  snprintf(where_text, sizeof(where_text), "%.*s", (int)where_len, where);
  out->frame_count += 1;
  out->on_frame(out->data, out->address_index, name_text, where_text);
}

#ifdef __APPLE__
#include <unistd.h>

static void _k1_symbolize_atos(void **frames, int count, struct _k1_symbolizer *out) {
  char cmd[4096];
  int first_index = out->address_index;
  int off = snprintf(cmd, sizeof(cmd), "atos -i -p %d", (int)getpid());
  int i = 0;
  for (; i < count; i++) {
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
    if (len == 0) {
      out->address_index += 1;
      continue;
    }
    line[len] = '\0';
    char *in = strstr(line, " (in ");
    char *image = in == NULL ? NULL : in + 5;
    char *image_end = image == NULL ? NULL : strchr(image, ')');
    if (image_end == NULL) {
      _k1_report_frame(out, line, len, "", 0);
      continue;
    }
    size_t name_len = (size_t)(in - line);
    size_t image_len = (size_t)(image_end - image);
    char *location = strstr(image_end, " (");
    char *location_end = location == NULL ? NULL : strrchr(location, ')');
    if (location_end != NULL) {
      _k1_report_frame(out, line, name_len, location + 2, (size_t)(location_end - location - 2));
    } else if (strlen(self_image) == image_len && strncmp(image, self_image, image_len) == 0) {
      _k1_report_frame(out, line, name_len, "", 0);
    } else {
      _k1_report_frame(out, line, name_len, image, image_len);
    }
  }
  pclose(pipe);
  if (i > 0 && i < count) {
    out->address_index = first_index + i;
    _k1_symbolize_atos(frames + i, count - i, out);
  }
}
#else
#include "vendor/libbacktrace/backtrace.h"

static struct backtrace_state *_k1_bt_state;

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
  _k1_report_frame(data, name, strlen(name), where, (size_t)where_len);
  return 0;
}
#endif

struct _k1_frame {
  char name[256];
  char where[256];
};

struct _k1_frames {
  struct _k1_frame *items;
  int len;
  int cap;
};

static void _k1_frames_push(void *data, int address_index, const char *name, const char *where) {
  (void)address_index;
  struct _k1_frames *frames = data;
  if (frames->len == frames->cap) {
    int cap = frames->cap == 0 ? 64 : frames->cap * 2;
    struct _k1_frame *items = realloc(frames->items, (size_t)cap * sizeof(*items));
    if (items == NULL) return;
    frames->items = items;
    frames->cap = cap;
  }
  struct _k1_frame *frame = &frames->items[frames->len];
  frames->len += 1;
  snprintf(frame->name, sizeof(frame->name), "%s", name);
  snprintf(frame->where, sizeof(frame->where), "%s", where);
}

static void _k1_frames_print(struct _k1_frame *frames, int len) {
  if (len == 0) return;
  int outermost = len - 1;
  for (int i = 0; i < len; i++) {
    if (strcmp(frames[i].name, "main") == 0) {
      outermost = i;
      break;
    }
  }
  int width = 0;
  for (int i = 0; i <= outermost; i++) {
    int name_len = (int)strlen(frames[i].name);
    if (name_len > width && name_len <= K1_BT_NAME_WIDTH_MAX) width = name_len;
  }
  fputs("backtrace, most recent call last:\n", stderr);
  for (int i = outermost; i >= 0; i--) {
    struct _k1_frame *frame = &frames[i];
    if (frame->where[0] == '\0') {
      fprintf(stderr, "  %s\n", frame->name);
    } else {
      fprintf(stderr, "  %-*s  %s\n", width, frame->name, frame->where);
    }
  }
  fputc('\n', stderr);
}

int _k1_capture_backtrace(void **addresses, int max_count) {
  return backtrace(addresses, max_count);
}

void _k1_symbolize(void **addresses, int count, _k1_frame_fn on_frame, void *data) {
  if (count <= 0) return;
  struct _k1_symbolizer out = {on_frame, data, 0, 0};
#ifdef __APPLE__
  _k1_symbolize_atos(addresses, count, &out);
#else
  if (_k1_bt_state == NULL) {
    _k1_bt_state = backtrace_create_state(NULL, 1, _k1_bt_error, NULL);
  }
  if (_k1_bt_state != NULL) {
    for (int i = 0; i < count; i++) {
      out.address_index = i;
      backtrace_pcinfo(_k1_bt_state, (uintptr_t)addresses[i] - 1, _k1_bt_frame, _k1_bt_error, &out);
    }
  }
#endif
  if (out.frame_count == 0) {
    char **symbols = backtrace_symbols(addresses, count);
    if (symbols != NULL) {
      for (int i = 0; i < count; i++) {
        out.address_index = i;
        _k1_report_frame(&out, symbols[i], strlen(symbols[i]), "", 0);
      }
      free(symbols);
    }
  }
}

void _k1_print_backtrace(int max_count) {
  void *addresses[max_count];
  int count = backtrace(addresses, max_count);
  if (count <= 1) return;
  struct _k1_frames frames = {NULL, 0, 0};
  _k1_symbolize(addresses + 1, count - 1, _k1_frames_push, &frames);
  _k1_frames_print(frames.items, frames.len);
  free(frames.items);
}
#endif
