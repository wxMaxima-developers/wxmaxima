# Vendored copy of wxPdfDocument

This directory is a copy of a part of wxPdfDocument, made by
`thirdparty/update-wxpdfdoc.sh`. Don't edit it by hand: change the
repository below and run that script again.

- Repository: https://github.com/utelle/wxpdfdoc.git
- Ref: wxmaxima-features
- Commit: acfc06180e46825a9ec2211511cdb06a185da717 (2026-12-01)
- Version: wxPdfDocument 1.4.1

Only what `thirdparty/CMakeLists.txt` compiles is copied, plus the licences:
`include/`, `src/` (without the barcode code, which needs the zint
library) and the WOFF2 decoder with brotli's decompressor from
`thirdparty/woff2/`. Left out are the samples, documentation, build
systems, font definition files and the zint library.

wxPdfDocument is licensed under the wxWindows Library Licence
(`LICENCE.txt`); see also `THIRD-PARTY-NOTICES-wxPdfDoc.txt` in
wxMaxima's top directory.
