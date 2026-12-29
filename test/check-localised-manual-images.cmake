# Checks wxm_localise_manual_images() (info/LocaliseManualImages.cmake), which
# points a translated manual at its own screenshots in info/<lang>/, and
# wxm_sync_html_manual_images(), which does the same to an HTML manual.
#
# Run as: cmake -DSOURCE_DIR=<source dir> -DWORK_DIR=<scratch dir> -P <this file>
cmake_minimum_required(VERSION 3.16)
include("${SOURCE_DIR}/info/LocaliseManualImages.cmake")

set(dir "${WORK_DIR}/localised-manual-images")
file(REMOVE_RECURSE "${dir}")
file(MAKE_DIRECTORY "${dir}/de")
# The German set has two of the images; Logo.png stays English.
file(WRITE "${dir}/de/Window.png" "")
file(WRITE "${dir}/de/Input-Cell.png" "")

set(md "${dir}/wxmaxima.de.md")
# Like po4a's output: one id on the same line, one wrapped onto the next,
# one reference without an id, and an image the set doesn't have.
file(WRITE "${md}" "![Fenster](./Window.png){ id=img_Window }
![Eingabezelle](./Input-Cell.png){
id=img_Input-Cell }
Siehe ![](./Window.png) und ![Logo](./Logo.png){ id=img_Logo }
Nicht ./WindowXpng: ![x](./WindowXpng)
")

set(expected "![Fenster](de/Window.png){ id=de_img_Window }
![Eingabezelle](de/Input-Cell.png){
id=de_img_Input-Cell }
Siehe ![](de/Window.png) und ![Logo](./Logo.png){ id=img_Logo }
Nicht ./WindowXpng: ![x](./WindowXpng)
")

wxm_localise_manual_images("${md}" de "${dir}/de")
file(READ "${md}" result)
if(NOT result STREQUAL expected)
  message(FATAL_ERROR "Rewritten manual:\n${result}\nexpected:\n${expected}")
endif()

# Running it a second time (every configure does) must change nothing.
wxm_localise_manual_images("${md}" de "${dir}/de")
file(READ "${md}" result)
if(NOT result STREQUAL expected)
  message(FATAL_ERROR "A second run changed the manual again:\n${result}")
endif()

# A language without a screenshot set is left alone.
file(WRITE "${md}" "![Fenster](./Window.png){ id=img_Window }\n")
wxm_localise_manual_images("${md}" fr "${dir}/fr")
file(READ "${md}" result)
if(NOT result STREQUAL "![Fenster](./Window.png){ id=img_Window }\n")
  message(FATAL_ERROR "A language without images was changed:\n${result}")
endif()


# wxm_sync_html_manual_images(): the same rule on a manual pandoc has already
# made, for the committed HTML manuals the screenshots workflow updates.
file(MAKE_DIRECTORY "${dir}/sv")
file(WRITE "${dir}/sv/Window.png" "")
set(html "${dir}/wxmaxima.sv.html")
# Window.png was added to the set after the manual was made; Input-Cell.png
# was removed from it (one reference with a figure id, one without); Logo.png
# never was in it; Window.pngX isn't a picture of it.
set(stale "<figure id=\"img_Window\">
<img src=\"./Window.png\"
alt=\"Fenster\" />
</figure>
<figure id=\"sv_img_Input-Cell\">
<img src=\"sv/Input-Cell.png\" alt=\"Cell\" />
</figure>
<p>See <img src=\"sv/Input-Cell.png\" /> and <img src=\"./Logo.png\" /></p>
<p><img src=\"./Window.pngX\" /></p>
")
set(expected "<figure id=\"sv_img_Window\">
<img src=\"sv/Window.png\"
alt=\"Fenster\" />
</figure>
<figure id=\"img_Input-Cell\">
<img src=\"./Input-Cell.png\" alt=\"Cell\" />
</figure>
<p>See <img src=\"./Input-Cell.png\" /> and <img src=\"./Logo.png\" /></p>
<p><img src=\"./Window.pngX\" /></p>
")
file(WRITE "${html}" "${stale}")

# Checking only reports
wxm_sync_html_manual_images("${html}" sv "${dir}/sv" ON changed)
file(READ "${html}" result)
if(NOT result STREQUAL stale)
  message(FATAL_ERROR "Checking changed the manual:\n${result}")
endif()
list(SORT changed)
if(NOT changed STREQUAL "Input-Cell.png;Window.png")
  message(FATAL_ERROR "Out-of-step pictures reported: \"${changed}\"")
endif()

wxm_sync_html_manual_images("${html}" sv "${dir}/sv" OFF changed)
file(READ "${html}" result)
if(NOT result STREQUAL expected)
  message(FATAL_ERROR "Synchronised HTML manual:\n${result}\nexpected:\n${expected}")
endif()

# Once in step there is nothing left to do
wxm_sync_html_manual_images("${html}" sv "${dir}/sv" ON changed)
if(changed)
  message(FATAL_ERROR "A synchronised manual is still reported: \"${changed}\"")
endif()

file(REMOVE_RECURSE "${dir}")
message(STATUS "Pictures of HTML manuals: OK")
