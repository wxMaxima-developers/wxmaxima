#!/bin/sh
# Refreshes the vendored copy of wxPdfDocument in thirdparty/wxpdfdoc.
#
# wxMaxima's PDF export is drawn with wxPdfDocument. It used to be a git
# submodule, but GitHub's automatic "Source code" archives never contain
# submodules, so everyone building from one of those got a wxMaxima without
# PDF export. The library is therefore copied into the source tree instead --
# only the parts thirdparty/CMakeLists.txt compiles, plus the licences: no samples,
# documentation, build systems, font definition files (the export only uses
# the system's fonts and the compiled-in core font metrics) or the zint
# barcode library.
#
# Usage, from anywhere inside the wxMaxima source tree:
#
#   thirdparty/update-wxpdfdoc.sh [--repo URL] [--ref REF] [--source DIR] [--dest DIR]
#
#   --repo URL    the git repository to take wxPdfDocument from
#                 (default: our fork, https://github.com/wxMaxima-developers/wxpdfdoc.git)
#   --ref REF     the branch, tag or commit to take (default: main)
#   --source DIR  an existing checkout to copy from instead of cloning;
#                 its checked-out commit is what gets recorded
#   --dest DIR    where to put the copy (default: thirdparty/wxpdfdoc of the
#                 source tree this is run in; test/check-update-wxpdfdoc.sh
#                 uses it to try the script out on a scratch directory)
#
# The script replaces thirdparty/wxpdfdoc completely and records where the
# copy came from in thirdparty/wxpdfdoc/VENDORED.md. Review the result with
# git diff and commit it; then build and run test_PdfExport. Never edit the
# vendored files by hand: a fix belongs into the fork (and from there
# upstream), followed by a run of this script.
#
# .github/workflows/update_wxpdfdoc.yml runs this script (by hand, or on a
# schedule once that is switched on) and opens a pull request with the result.

set -eu

repo="https://github.com/wxMaxima-developers/wxpdfdoc.git"
ref="main"
source_dir=""
dest=""

while [ $# -gt 0 ]; do
    case "$1" in
        --repo) repo="$2"; shift 2 ;;
        --ref) ref="$2"; shift 2 ;;
        --source) source_dir="$2"; shift 2 ;;
        --dest) dest="$2"; shift 2 ;;
        -h|--help) sed -n '2,34p' "$0"; exit 0 ;;
        *) echo "Unknown argument: $1" >&2; exit 2 ;;
    esac
done

if [ -z "$dest" ]; then
    dest="$(git rev-parse --show-toplevel)/thirdparty/wxpdfdoc"
fi

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT INT TERM

if [ -z "$source_dir" ]; then
    source_dir="$tmp/clone"
    # A full clone rather than --depth 1: REF may be a commit id, which a
    # shallow clone of a branch can't check out.
    git clone --quiet "$repo" "$source_dir"
    git -C "$source_dir" checkout --quiet "$ref"
else
    source_dir=$(cd "$source_dir" && pwd)
    repo=$(git -C "$source_dir" config --get remote.origin.url || echo "$source_dir")
    ref=$(git -C "$source_dir" describe --tags --exact-match HEAD 2>/dev/null \
          || git -C "$source_dir" symbolic-ref --short -q HEAD \
          || git -C "$source_dir" rev-parse HEAD)
fi
commit=$(git -C "$source_dir" rev-parse HEAD)
commit_date=$(git -C "$source_dir" log -1 --format=%cs HEAD)
version=$(sed -n 's/^#define PDFDOC_VERSION_STRING *"\(.*\)"/\1/p' \
          "$source_dir/include/wx/pdfdoc_version.h" || true)

# Only what is tracked in git, so that build products or stray files of a
# --source checkout never end up in our tree.
copy() {
    for path in "$@"; do
        git -C "$source_dir" ls-files -- "$path" | while IFS= read -r f; do
            mkdir -p "$(dirname "$tmp/out/$f")"
            cp "$source_dir/$f" "$tmp/out/$f"
        done
    done
}

mkdir -p "$tmp/out"
copy LICENCE.txt readme.md CHANGELOG.md include src
# The WOFF2 decoder and the brotli decompressor it needs. Brotli's encoder
# and its binary dictionary files (dictionary.c compiles the dictionary in)
# aren't used.
copy thirdparty/woff2/LICENSE thirdparty/woff2/README.md \
     thirdparty/woff2/include thirdparty/woff2/src \
     thirdparty/woff2/brotli/include thirdparty/woff2/brotli/common/*.c \
     thirdparty/woff2/brotli/common/*.h thirdparty/woff2/brotli/dec

# The barcode code needs the zint library, which isn't vendored and nothing
# here uses. Its headers stay: only a program asking for barcodes includes
# them.
rm -f "$tmp/out/src/pdfbarcode.cpp" "$tmp/out/src/pdfbarcodezint.cpp"
# Dot files (.gitignore and the like) would end up in the release tarball;
# see the source_tarball_has_no_dotfiles ctest.
find "$tmp/out" -name '.*' -exec rm -rf {} +

cat > "$tmp/out/VENDORED.md" <<EOF
# Vendored copy of wxPdfDocument

This directory is a copy of a part of wxPdfDocument, made by
\`thirdparty/update-wxpdfdoc.sh\`. Don't edit it by hand: change the
repository below and run that script again.

- Repository: $repo
- Ref: $ref
- Commit: $commit ($commit_date)
- Version: ${version:-unknown}

Only what \`thirdparty/CMakeLists.txt\` compiles is copied, plus the licences:
\`include/\`, \`src/\` (without the barcode code, which needs the zint
library) and the WOFF2 decoder with brotli's decompressor from
\`thirdparty/woff2/\`. Left out are the samples, documentation, build
systems, font definition files and the zint library.

wxPdfDocument is licensed under the wxWindows Library Licence
(\`LICENCE.txt\`); see also \`THIRD-PARTY-NOTICES-wxPdfDoc.txt\` in
wxMaxima's top directory.
EOF

rm -rf "$dest"
mv "$tmp/out" "$dest"
echo "thirdparty/wxpdfdoc now holds $repo at $commit${version:+ ($version)}."
