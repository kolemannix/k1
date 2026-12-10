#!/bin/sh
set -e

dst=${1:-$HOME/.k1}
echo "Installing k1 binaries in $dst"
mkdir -p "$dst/bin"

rm -f "$dst/bin/k1" "$dst/bin/k1lsp" "$dst/bin/k1_test" "$dst/bin/k1bindgen"
cp k1 k1lsp k1_test k1bindgen "$dst/bin/"

rm -rf "$dst/modules" "$dst/test_src" "$dst/lib"
cp -r modules/. "$dst/modules"
cp -r lib/. "$dst/lib"
cp -r test_src/. "$dst/test_src"

if [ "$(uname)" = Darwin ]; then
  xattr -dr com.apple.quarantine "$dst"
fi

echo "k1 installed at $dst"
case ":$PATH:" in
  *":$dst/bin:"*) ;;
  *)
    echo "Add it to your PATH:"
    echo "  export PATH=\"$dst/bin:\$PATH\"" ;;
esac
