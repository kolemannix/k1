OS := $(shell uname -s)
DYLIB_EXT := $(if $(filter Darwin, $(OS)),dylib,so)
# Keep in sync with MAC_SDK_VERSION in src/k1/compiler.rs
MINVER := $(if $(filter Darwin, $(OS)),-mmacosx-version-min=15.0.0,)

HEADERS := ffc.h $(wildcard ryu/*) $(wildcard musl/*)

BT_DIR := vendor/libbacktrace
BT_SRCS := atomic.c dwarf.c elf.c fileline.c mmap.c mmapio.c posix.c sort.c state.c
# The k1 target CC builds Linux objects for, from the arch its triple names
CC_ARCH := $(firstword $(subst -, ,$(shell $(CC) -dumpmachine 2>/dev/null)))
LINUX_TARGET := $(patsubst aarch64,arm64,$(patsubst x86_64,intel64,$(CC_ARCH)))-linux
LINUX_BT_OBJS := $(BT_SRCS:%.c=bt-$(LINUX_TARGET)-%.o)
ifneq ($(OS),Darwin)
BT_OBJS := $(LINUX_BT_OBJS)
endif
# The archive k1 links into this host's own executables
HOST_ARCHIVE := $(if $(filter Darwin, $(OS)),libk1rt.a,libk1rt-$(LINUX_TARGET).a)

# The LLVM we are building against, not whichever one sits in this checkout:
# a checkout may hold an LLVM built for another host (or none at all)
REPO_LLVM := $(abspath $(dir $(lastword $(MAKEFILE_LIST)))../../../llvm/install-llvm)
LLVM_PREFIX := $(if $(LLVM_SYS_231_PREFIX),$(LLVM_SYS_231_PREFIX),$(REPO_LLVM))
LLVM_BIN := $(LLVM_PREFIX)/bin
CLANG_RESOURCE_DIR = $(shell $(LLVM_BIN)/clang -print-resource-dir)

.PHONY: all build clean filc wasm nocrt linux

build: $(HOST_ARCHIVE) libk1rt.$(DYLIB_EXT) libk1rt-freestanding.a

clean:
	rm -f *.o libk1rt*.a libk1rt.so libk1rt.dylib

k1rt.o: k1rt.c $(HEADERS)
	$(CC) $(MINVER) -O2 -fPIC -c k1rt.c -o k1rt.o

k1rt_hosted.o: k1rt_hosted.c
	$(CC) $(MINVER) -O2 -fPIC -c k1rt_hosted.c -o k1rt_hosted.o

libk1rt.a: k1rt.o k1rt_hosted.o
	ar rcs libk1rt.a k1rt.o k1rt_hosted.o

libk1rt.$(DYLIB_EXT): k1rt.c k1rt_hosted.c $(HEADERS) $(BT_OBJS)
	$(CC) $(MINVER) -O2 -fPIC -shared k1rt.c k1rt_hosted.c $(BT_OBJS) -o libk1rt.$(DYLIB_EXT)

k1rt-freestanding.o: k1rt.c $(HEADERS)
	$(CC) $(MINVER) -O2 -ffreestanding -fno-stack-protector -U_FORTIFY_SOURCE -D_FORTIFY_SOURCE=0 -c k1rt.c -o k1rt-freestanding.o

libk1rt-freestanding.a: k1rt-freestanding.o
	ar rcs libk1rt-freestanding.a k1rt-freestanding.o

# wasm64 variant for `k1 build --target wasm64-*` builds; needs the repo LLVM's clang
wasm: libk1rt-wasm.a

k1rt-wasm.o: k1rt.c $(HEADERS)
	$(LLVM_BIN)/clang --target=wasm64 -O2 -ffreestanding -nostdinc \
	  -isystem $(CLANG_RESOURCE_DIR)/include -isystem freestanding-include \
	  -fno-stack-protector -U_FORTIFY_SOURCE -D_FORTIFY_SOURCE=0 \
	  -mbulk-memory -msign-ext -mnontrapping-fptoint -c k1rt.c -o k1rt-wasm.o

libk1rt-wasm.a: k1rt-wasm.o
	$(LLVM_BIN)/llvm-ar rcs libk1rt-wasm.a k1rt-wasm.o

# Hosted runtime for the Linux target CC compiles for; off Linux, CC names a C
# compiler for Linux, such as `zig cc -target aarch64-linux-gnu.2.34`
linux: libk1rt-$(LINUX_TARGET).a

LINUX_OBJS := k1rt-$(LINUX_TARGET).o k1rt_hosted-$(LINUX_TARGET).o $(LINUX_BT_OBJS)

k1rt-$(LINUX_TARGET).o: k1rt.c $(HEADERS)
	$(CC) -O2 -fPIC -c k1rt.c -o $@

k1rt_hosted-$(LINUX_TARGET).o: k1rt_hosted.c
	$(CC) -O2 -fPIC -c k1rt_hosted.c -o $@

bt-$(LINUX_TARGET)-%.o: $(BT_DIR)/%.c
	$(CC) -O2 -fPIC -I$(BT_DIR) -c $< -o $@

libk1rt-$(LINUX_TARGET).a: $(LINUX_OBJS)
	$(LLVM_BIN)/llvm-ar rcs $@ $(LINUX_OBJS)

# OS-free compute runtime (float fmt, ffc, mem shims) for freestanding
# x86_64-linux consumers of k1 libraries; needs the repo LLVM's clang
nocrt: libk1rt-nocrt.a

NOCRT_CFLAGS := --target=x86_64-unknown-linux-gnu -O2 -ffreestanding -nostdinc \
  -isystem $(CLANG_RESOURCE_DIR)/include -isystem freestanding-include \
  -fno-stack-protector -U_FORTIFY_SOURCE -D_FORTIFY_SOURCE=0 -DK1_NOCRT \
  -fno-asynchronous-unwind-tables

k1rt-core-nocrt.o: k1rt.c $(HEADERS)
	$(LLVM_BIN)/clang $(NOCRT_CFLAGS) -c k1rt.c -o k1rt-core-nocrt.o

libk1rt-nocrt.a: k1rt-core-nocrt.o
	$(LLVM_BIN)/llvm-ar rcs libk1rt-nocrt.a k1rt-core-nocrt.o

# Fil-C variant for `k1 build --filc` builds; requires K1_FILC pointing at a Fil-C
# installation (Linux/x86_64 only)
filc: libk1rt-intel64-linux-filc.a

libk1rt-intel64-linux-filc.a: k1rt.c k1rt_hosted.c $(HEADERS)
	$(K1_FILC)/build/bin/clang -O2 -c k1rt.c -o k1rt-filc.o
	$(K1_FILC)/build/bin/clang -O2 -c k1rt_hosted.c -o k1rt_hosted-filc.o
	ar rcs $@ k1rt-filc.o k1rt_hosted-filc.o
