# -*- mode: cmake -*-
#
# Runs wxoutputtofile() through a real Maxima in a batch run and checks that
# the files it asks for get written, in the format their extension names,
# and contain the output of the cell that ran the command -- not the whole
# worksheet, and not nothing. test_WorksheetExport checks the rendering in
# detail; this checks the way there: the Lisp command, its options, and
# wxMaxima acting on the request in the cell whose output it is.
#
# Parameters (-D on the cmake -P command line):
#   WXMAXIMA - path to the wxmaxima executable
#   WORKDIR  - directory holding outputtofile.wxm
#   PDF      - ON if this wxMaxima can write PDFs (WXM_USE_WXPDFDOC)

cmake_minimum_required(VERSION 3.16)

set(svg "${WORKDIR}/outputtofile_out.svg")
set(png "${WORKDIR}/outputtofile_out.png")
set(pdf "${WORKDIR}/outputtofile_plot.pdf")
set(nolabels "${WORKDIR}/outputtofile_nolabels.svg")
set(widthpng "${WORKDIR}/outputtofile_width.png")
set(tex "${WORKDIR}/outputtofile_out.tex")
set(csv "${WORKDIR}/outputtofile_matrix.csv")
set(gif "${WORKDIR}/outputtofile_anim.gif")
file(REMOVE "${svg}" "${png}" "${pdf}" "${nolabels}" "${widthpng}" "${tex}" "${csv}" "${gif}")
execute_process(
  COMMAND "${WXMAXIMA}" --batch --exit-on-error outputtofile.wxm
  WORKING_DIRECTORY "${WORKDIR}"
  RESULT_VARIABLE result
  OUTPUT_VARIABLE output
  ERROR_VARIABLE output)
if(NOT result EQUAL 0)
  message(FATAL_ERROR "The batch run failed (${result}):\n${output}")
endif()

foreach(f "${svg}" "${png}" "${nolabels}" "${widthpng}" "${tex}" "${csv}" "${gif}")
  if(NOT EXISTS "${f}")
    message(FATAL_ERROR "wxoutputtofile() wrote no ${f}:\n${output}")
  endif()
endforeach()

file(READ "${png}" head LIMIT 4 HEX)
if(NOT head STREQUAL "89504e47") # "\x89PNG"
  message(FATAL_ERROR "outputtofile_out.png is no PNG")
endif()

# The SVG shows the integral's result: atan's arguments contain a 3.
# What it must not show is anything of the plot cell below it, which
# hadn't been evaluated yet when the command ran.
file(READ "${svg}" svgtext)
if(NOT svgtext MATCHES "<svg")
  message(FATAL_ERROR "outputtofile_out.svg is no SVG")
endif()
if(NOT svgtext MATCHES "atan")
  message(FATAL_ERROR "outputtofile_out.svg doesn't show the cell's output:\n${svgtext}")
endif()
if(svgtext MATCHES "<image")
  message(FATAL_ERROR "outputtofile_out.svg contains an image, though its cell has none")
endif()

# showlabels=false: the same result, without the "(%o1)" in front of it
if(NOT svgtext MATCHES "%o1")
  message(FATAL_ERROR "outputtofile_out.svg shows no label, though labels are on")
endif()
file(READ "${nolabels}" nolabelstext)
if(NOT nolabelstext MATCHES "atan")
  message(FATAL_ERROR "outputtofile_nolabels.svg doesn't show the cell's output:\n${nolabelstext}")
endif()
if(nolabelstext MATCHES "%o1")
  message(FATAL_ERROR "outputtofile_nolabels.svg shows a label, though showlabels=false")
endif()

if(PDF)
  if(NOT EXISTS "${pdf}")
    message(FATAL_ERROR "wxoutputtofile() wrote no PDF of the plot:\n${output}")
  endif()
  file(READ "${pdf}" head LIMIT 5 HEX)
  if(NOT head STREQUAL "255044462d") # "%PDF-"
    message(FATAL_ERROR "outputtofile_plot.pdf is no PDF")
  endif()
  # The plot is an image in the PDF
  file(STRINGS "${pdf}" image REGEX "/Subtype */Image")
  if(NOT image)
    message(FATAL_ERROR "outputtofile_plot.pdf has no image: the plot is missing")
  endif()
endif()
message(STATUS "wxoutputtofile() wrote the cells' output")

# width=321: a PNG's width is the big-endian number at bytes 16-19 (IHDR).
# A width wxMaxima didn't understand would be ignored with a warning, so
# this also checks that Maxima hands the option over as written.
file(READ "${widthpng}" pngwidth OFFSET 16 LIMIT 4 HEX)
if(NOT pngwidth STREQUAL "00000141") # 321
  message(FATAL_ERROR "outputtofile_width.png is 0x${pngwidth} pixels wide, not 321")
endif()

# The formats of the "Copy as" menu that aren't pictures
file(READ "${tex}" textex)
if(NOT textex MATCHES "^\\\\\\[.*atan.*\\\\\\]")
  message(FATAL_ERROR "outputtofile_out.tex isn't the integral as an equation:\n${textex}")
endif()
if(textex MATCHES "%o1")
  message(FATAL_ERROR "outputtofile_out.tex shows a label, though showlabels=false")
endif()
file(READ "${csv}" textcsv)
if(NOT textcsv MATCHES "1[,\t]2.*3[,\t]4")
  message(FATAL_ERROR "outputtofile_matrix.csv isn't the matrix:\n${textcsv}")
endif()
file(READ "${gif}" head LIMIT 6 HEX)
if(NOT head STREQUAL "474946383961") # "GIF89a"
  message(FATAL_ERROR "outputtofile_anim.gif is no GIF")
endif()
