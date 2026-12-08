#!/bin/sh
# Tries thirdparty/update-wxpdfdoc.sh out without network access: builds a
# fake wxPdfDocument repository from the vendored copy itself, adds what the
# script must leave out (samples, the barcode code, brotli's encoder, its
# binary dictionary, dot files, an untracked build product), runs the script
# on it into a scratch directory, and checks that the result is exactly the
# vendored copy again and that VENDORED.md names the fake repository's
# commit.
#
# What it can't check is that the copy matches the real fork: the fake
# repository is made from the copy. The build and test_PdfExport do that.
#
# Usage: check-update-wxpdfdoc.sh <wxMaxima source dir> <scratch dir>

set -eu

srcdir="$1"
work="$2"
vendored="$srcdir/thirdparty/wxpdfdoc"

rm -rf "$work"
mkdir -p "$work"
fake="$work/fake-wxpdfdoc"
out="$work/out"

cp -R "$vendored" "$fake"
rm "$fake/VENDORED.md"
# Things a real wxpdfdoc checkout has that must not be copied
mkdir -p "$fake/samples" "$fake/lib/fonts" "$fake/thirdparty/woff2/brotli/enc" \
         "$fake/thirdparty/zint"
echo "int main() {}" > "$fake/samples/minimal.cpp"
echo "<font/>" > "$fake/lib/fonts/courier.xml"
echo "/* encoder */" > "$fake/thirdparty/woff2/brotli/enc/encode.c"
echo "binary" > "$fake/thirdparty/woff2/brotli/common/dictionary.bin"
echo "/* zint */" > "$fake/thirdparty/zint/zint.h"
echo "/* needs zint */" > "$fake/src/pdfbarcode.cpp"
echo "/* needs zint */" > "$fake/src/pdfbarcodezint.cpp"
echo "build/" > "$fake/thirdparty/woff2/.gitignore"
echo "*.o" > "$fake/src/.gitignore"

(
    cd "$fake"
    git init -q
    git add -A
    git -c user.name=test -c user.email=test@invalid -c commit.gpgsign=false commit -q -m "fake wxpdfdoc"
)
# An untracked file is a build product: it must not be copied either.
echo "object code" > "$fake/src/pdfdc.o"
commit=$(git -C "$fake" rev-parse HEAD)

sh "$srcdir/thirdparty/update-wxpdfdoc.sh" --source "$fake" --dest "$out"

status=0
# VENDORED.md names a different commit by design; compare everything else.
# With git rather than diff(1), which the Windows ARM job's shell lacks.
mv "$out/VENDORED.md" "$work/VENDORED.md"
cp -R "$vendored" "$work/expected"
rm "$work/expected/VENDORED.md"
if ! git diff --no-index --stat --exit-code -- "$work/expected" "$out"; then
    echo "FAIL: the script's copy differs from thirdparty/wxpdfdoc (see above)." >&2
    status=1
fi
if ! grep -q "^- Commit: $commit " "$work/VENDORED.md"; then
    echo "FAIL: VENDORED.md doesn't name commit $commit:" >&2
    cat "$work/VENDORED.md" >&2
    status=1
fi
for section in "Repository:" "Ref:" "Version: wxPdfDocument"; do
    if ! grep -q -- "^- $section" "$work/VENDORED.md"; then
        echo "FAIL: VENDORED.md lacks \"$section\"" >&2
        status=1
    fi
done
[ "$status" -eq 0 ] && echo "update-wxpdfdoc.sh reproduces thirdparty/wxpdfdoc."
exit "$status"
