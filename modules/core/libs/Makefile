OS := $(shell uname -s)
DYLIB_EXT := $(if $(filter Darwin, $(OS)),dylib,so)
# Keep in sync with MAC_SDK_VERSION in src/k1/compiler.rs
MINVER := $(if $(filter Darwin, $(OS)),-mmacosx-version-min=15.0.0,)

HEADERS := ffc.h $(wildcard ryu/*) $(wildcard musl/*)

BT_DIR := vendor/libbacktrace
BT_SRCS := atomic.c backtrace.c dwarf.c elf.c fileline.c mmap.c mmapio.c posix.c print.c simple.c sort.c state.c
ifneq ($(OS),Darwin)
BT_OBJS := $(BT_SRCS:%.c=bt-%.o)
endif
# The archive k1 links into this host's own executables
HOST_ARCHIVE := $(if $(filter Darwin, $(OS)),libk1rt.a,libk1rt-linux.a)

# The LLVM we are building against, not whichever one sits in this checkout:
# a checkout may hold an LLVM built for another host (or none at all)
REPO_LLVM := $(abspath $(dir $(lastword $(MAKEFILE_LIST)))../../../llvm/install-llvm)
LLVM_PREFIX := $(if $(LLVM_SYS_231_PREFIX),$(LLVM_SYS_231_PREFIX),$(REPO_LLVM))
LLVM_BIN := $(LLVM_PREFIX)/bin
CLANG_RESOURCE_DIR = $(shell $(LLVM_BIN)/clang -print-resource-dir)

.PHONY: all build clean filc wasm nocrt linux

build: $(HOST_ARCHIVE) libk1rt.$(DYLIB_EXT) libk1rt-freestanding.a

clean:
	rm -f *.o libk1rt.a libk1rt.so libk1rt.dylib libk1rt-freestanding.a libk1rt-linux-filc.a libk1rt-wasm.a libk1rt-nocrt.a libk1rt-linux.a

k1rt.o: k1rt.c $(HEADERS)
	$(CC) $(MINVER) -O2 -fPIC -c k1rt.c -o k1rt.o

k1rt_hosted.o: k1rt_hosted.c
	$(CC) $(MINVER) -O2 -fPIC -c k1rt_hosted.c -o k1rt_hosted.o

bt-%.o: $(BT_DIR)/%.c
	$(CC) -O2 -fPIC -I$(BT_DIR) -c $< -o $@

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

# Hosted runtime for intel64-linux targets, built the same on every host; needs
# the repo LLVM's clang and `just linux-sysroot`
linux: libk1rt-linux.a

LINUX_SYSROOT := intel64-linux-sysroot
LINUX_CC := $(LLVM_BIN)/clang --target=x86_64-unknown-linux-gnu --sysroot=$(LINUX_SYSROOT) -O2 -fPIC
LINUX_OBJS := k1rt-linux.o k1rt_hosted-linux.o $(BT_SRCS:%.c=bt-linux-%.o)

k1rt-linux.o: k1rt.c $(HEADERS) $(LINUX_SYSROOT)/glibc-version
	$(LINUX_CC) -c k1rt.c -o k1rt-linux.o

k1rt_hosted-linux.o: k1rt_hosted.c $(LINUX_SYSROOT)/glibc-version
	$(LINUX_CC) -c k1rt_hosted.c -o k1rt_hosted-linux.o

bt-linux-%.o: $(BT_DIR)/%.c $(LINUX_SYSROOT)/glibc-version
	$(LINUX_CC) -I$(BT_DIR) -c $< -o $@

libk1rt-linux.a: $(LINUX_OBJS)
	$(LLVM_BIN)/llvm-ar rcs libk1rt-linux.a $(LINUX_OBJS)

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
filc: libk1rt-linux-filc.a

libk1rt-linux-filc.a: k1rt.c k1rt_hosted.c $(HEADERS)
	$(K1_FILC)/build/bin/clang -O2 -c k1rt.c -o k1rt-filc.o
	$(K1_FILC)/build/bin/clang -O2 -c k1rt_hosted.c -o k1rt_hosted-filc.o
	ar rcs libk1rt-linux-filc.a k1rt-filc.o k1rt_hosted-filc.o
