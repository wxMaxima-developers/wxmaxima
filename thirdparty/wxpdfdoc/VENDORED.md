# Vendored copy of wxPdfDocument

This directory is a copy of a part of wxPdfDocument, made by
`thirdparty/update-wxpdfdoc.sh`. Don't edit it by hand: change the
repository below and run that script again.

- Repository: https://github.com/wxMaxima-developers/wxpdfdoc.git
- Ref: claude/wx34-fallback-families
- Commit: fc5c8212d1273a43f8301159d7480a0caf0ad0c8 (2026-12-14)
- Version: wxPdfDocument 1.4.1

Only what `thirdparty/CMakeLists.txt` compiles is copied, plus the licences:
`include/`, `src/` (without the barcode code, which needs the zint
library) and the WOFF2 decoder with brotli's decompressor from
`thirdparty/woff2/`. Left out are the samples, documentation, build
systems, font definition files and the zint library.

wxPdfDocument is licensed under the wxWindows Library Licence
(`LICENCE.txt`); see also `THIRD-PARTY-NOTICES-wxPdfDoc.txt` in
wxMaxima's top directory.
