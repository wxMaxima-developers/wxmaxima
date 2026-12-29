# Keeps the committed translated HTML manuals (info/wxmaxima.<lang>.html)
# pointing at the pictures info/<lang>/ really has; see
# wxm_sync_html_manual_images() in LocaliseManualImages.cmake for why.
#
# Run as: cmake -DINFO_DIR=<source dir>/info [-DCHECK=ON] -P <this file>
#
# Without CHECK it rewrites the manuals that are out of step (the screenshots
# workflow does this before committing new pictures). With CHECK it changes
# nothing and fails, naming each manual and picture, if one is out of step.
cmake_minimum_required(VERSION 3.16)
include("${CMAKE_CURRENT_LIST_DIR}/LocaliseManualImages.cmake")
if(NOT CHECK)
	set(CHECK OFF)
endif()

file(GLOB manuals "${INFO_DIR}/wxmaxima.*.html")
set(out_of_step "")
foreach(manual ${manuals})
	get_filename_component(file "${manual}" NAME)
	string(REGEX REPLACE "^wxmaxima\\.(.*)\\.html$" "\\1" lang "${file}")
	wxm_sync_html_manual_images("${manual}" "${lang}" "${INFO_DIR}/${lang}" ${CHECK} changed)
	foreach(picture ${changed})
		list(APPEND out_of_step "${file}: ${picture}")
	endforeach()
endforeach()

if(out_of_step)
	list(JOIN out_of_step "\n  " list)
	if(CHECK)
		message(FATAL_ERROR "These manuals name a picture of info/<lang>/ that "
			"doesn't exist, or the English one where info/<lang>/ has its own:\n  ${list}\n"
			"Run cmake -DINFO_DIR=info -P info/SyncManualPictures.cmake to fix them.")
	endif()
	message(STATUS "Updated the picture references:\n  ${list}")
endif()
