#include <cstddef>
#include <new>

extern "C" {
void *mi_new(size_t n);
void *mi_new_nothrow(size_t n);
void *mi_new_aligned(size_t n, size_t align);
void *mi_new_aligned_nothrow(size_t n, size_t align);
void mi_free(void *p);
void mi_free_size(void *p, size_t n);
void mi_free_aligned(void *p, size_t align);
void mi_free_size_aligned(void *p, size_t n, size_t align);
}

// === C++ new/delete (LLVM, lld) on the mimalloc heap Rust uses ===
void *operator new(size_t n) { return mi_new(n); }
void *operator new[](size_t n) { return mi_new(n); }
void *operator new(size_t n, const std::nothrow_t &) noexcept { return mi_new_nothrow(n); }
void *operator new[](size_t n, const std::nothrow_t &) noexcept { return mi_new_nothrow(n); }
void *operator new(size_t n, std::align_val_t al) { return mi_new_aligned(n, size_t(al)); }
void *operator new[](size_t n, std::align_val_t al) { return mi_new_aligned(n, size_t(al)); }
void *operator new(size_t n, std::align_val_t al, const std::nothrow_t &) noexcept {
  return mi_new_aligned_nothrow(n, size_t(al));
}
void *operator new[](size_t n, std::align_val_t al, const std::nothrow_t &) noexcept {
  return mi_new_aligned_nothrow(n, size_t(al));
}

void operator delete(void *p) noexcept { mi_free(p); }
void operator delete[](void *p) noexcept { mi_free(p); }
void operator delete(void *p, const std::nothrow_t &) noexcept { mi_free(p); }
void operator delete[](void *p, const std::nothrow_t &) noexcept { mi_free(p); }
void operator delete(void *p, size_t n) noexcept { mi_free_size(p, n); }
void operator delete[](void *p, size_t n) noexcept { mi_free_size(p, n); }
void operator delete(void *p, std::align_val_t al) noexcept { mi_free_aligned(p, size_t(al)); }
void operator delete[](void *p, std::align_val_t al) noexcept { mi_free_aligned(p, size_t(al)); }
void operator delete(void *p, size_t n, std::align_val_t al) noexcept {
  mi_free_size_aligned(p, n, size_t(al));
}
void operator delete[](void *p, size_t n, std::align_val_t al) noexcept {
  mi_free_size_aligned(p, n, size_t(al));
}
void operator delete(void *p, std::align_val_t al, const std::nothrow_t &) noexcept {
  mi_free_aligned(p, size_t(al));
}
void operator delete[](void *p, std::align_val_t al, const std::nothrow_t &) noexcept {
  mi_free_aligned(p, size_t(al));
}
