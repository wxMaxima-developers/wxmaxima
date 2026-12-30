// -*- mode: c++; c-file-style: "linux"; c-basic-offset: 2; indent-tabs-mode: nil -*-
//
//  Copyright (C) 2004-2015 Andrej Vodopivec <andrej.vodopivec@gmail.com>
//            (C) 2014-2015 Gunter Königsmann <wxMaxima@physikbuch.de>
//
//  This program is free software; you can redistribute it and/or modify
//  it under the terms of the GNU General Public License as published by
//  the Free Software Foundation; either version 2 of the License, or
//  (at your option) any later version.
//
//  This program is distributed in the hope that it will be useful,
//  but WITHOUT ANY WARRANTY; without even the implied warranty of
//  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
//  GNU General Public License for more details.
//
//
//  You should have received a copy of the GNU General Public License
//  along with this program; if not, write to the Free Software
//  Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA
//
//  SPDX-License-Identifier: GPL-2.0+

/*! \file
  This file declares the class Image

  Image stores compressed images and handles scaling and uncompressing them.
*/
#include "precomp.h"
#include "cells/Cell.h"
#include "Compat.h"
#include <algorithm>
#include <wx/image.h>
#include <wx/rawbmp.h>

#include <wx/fs_arc.h>
#include <wx/buffer.h>
#include <wx/filefn.h>
#include <Image.h>
#include <algorithm>
#include <cmath>
#include <vector>
#include <string>
#include <string_view>
#include <utility>
#include <functional>
#include <wx/log.h>
#include "StringUtils.h"
#include "Dirstructure.h"
#include "SvgBitmap.h"
#include "SvgSize.h"
#include <wx/mstream.h>
#include <wx/regex.h>
#include <wx/stdpaths.h>
#include <wx/txtstrm.h>
#include <wx/wfstream.h>
#include <wx/zstream.h>
#include <wx/sstream.h>
#include <wx/bmpbndl.h>

namespace {
/*! Collects what wxWidgets logs while a worker thread reads an image, so that
  a failure can say why (e.g. "PNG: image is corrupted" from wxImage's
  decoder).

  On one of BackgroundQueue's worker threads the messages go to that thread's
  own log target (wxLog::SetThreadActiveTarget()) and to nothing else, so
  nothing a worker logs touches state the threads share. The workers used
  wxLogNull for this before, which switches logging off process-wide: the
  thread sanitizer reported two image-loading threads racing inside it (a CI
  run of PR #2771). That race was inside wxWidgets, which isn't instrumented,
  so whether it was real was not settled; a worker now simply doesn't call it.

  On the main thread (Configuration::UseThreads() off) it does nothing at all,
  and Messages() stays empty: the only way to capture there would be
  wxLog::SetActiveTarget(), which flushes the current target first -- and if
  that is wxLogGui with a message pending, the flush is a modal message box
  (the unit tests hung on exactly that). There, wxWidgets' messages go to the
  log as they always did.

  Before this, each loader made a wxLogBuffer it never installed as a log
  target, so the reason it read back was always empty.
*/
class ImageLoadLog : public wxLog {
public:
  ImageLoadLog()
    : m_active(!wxThread::IsMain()),
      m_previousTarget(m_active ? wxLog::SetThreadActiveTarget(this) : nullptr) {}
  ~ImageLoadLog() override { Stop(); }
  ImageLoadLog(const ImageLoadLog &) = delete;
  ImageLoadLog &operator=(const ImageLoadLog &) = delete;

  //! Hands the thread's log back to whoever had it. Messages logged afterwards
  //! are not collected. Calling it twice does nothing.
  void Stop() {
    if (!m_active)
      return;
    m_active = false;
    wxLog::SetThreadActiveTarget(m_previousTarget);
  }
  //! Everything collected so far, one message per line.
  const wxString &Messages() const { return m_messages; }

protected:
  /* The message as it was logged. DoLogTextAtLevel() would get it formatted
     for a log file, with a time stamp and "Warning: " in front, which is what
     the "Cannot render" placeholder used to show ("Error: Cannot render x.png:
     11:16:46: Warning: Unknown image data format."). */
  void DoLogRecord(wxLogLevel level, const wxString &msg,
                   const wxLogRecordInfo &WXUNUSED(info)) override {
    if ((level == wxLOG_Debug) || (level == wxLOG_Trace))
      return;
    if (!m_messages.IsEmpty())
      m_messages << wxS("\n");
    m_messages << msg;
  }

private:
  bool m_active;
  wxLog *m_previousTarget;
  wxString m_messages;
};
/*! An image's file extension, or an empty string if it can't be one

  It comes from the worksheet's file (a .wxm states it as free text) and ends
  up in the names of the files an export writes and in the HTML code naming
  them. There a slash would lead to another directory, and a quote would end
  the attribute.
*/
wxString CheckedExtension(const wxString &extension) {
  const bool valid = std::all_of(extension.begin(), extension.end(), [](const wxUniChar &c) {
    return c.IsAscii() && wxIsalnum(c);
  });
  return valid ? extension : wxString();
}
} // namespace

std::optional<int> wxm::StatedResolution(const wxImage &image) {
  // The image handlers state it as ResolutionX/ResolutionY (PNG, BMP and
  // TIFF in pixels per centimetre, JPEG usually per inch) with a unit; a
  // file without a unit only states an aspect ratio.
  if (!image.HasOption(wxIMAGE_OPTION_RESOLUTIONX) ||
      !image.HasOption(wxIMAGE_OPTION_RESOLUTIONUNIT))
    return std::nullopt;
  double resolution = 0;
  if (!image.GetOption(wxIMAGE_OPTION_RESOLUTIONX).ToCDouble(&resolution))
    return std::nullopt;
  switch (image.GetOptionInt(wxIMAGE_OPTION_RESOLUTIONUNIT)) {
  case wxIMAGE_RESOLUTION_INCHES:
    break;
  case wxIMAGE_RESOLUTION_CM:
    resolution *= 2.54;
    break;
  default:
    return std::nullopt;
  }
  // Programs that don't care write 0 or 1; anything that tiny or this huge
  // would make the image unusably large or small.
  if ((resolution < 10) || (resolution > 10000))
    return std::nullopt;
  return static_cast<int>(std::lround(resolution));
}

Image::Image(Configuration *config) {
  m_configuration = config;
  InvalidBitmap();
}

Image::Image(Configuration *config, const wxMemoryBuffer &image, const wxString &type) {
  m_configuration = config;
  m_scaledBitmap.Create(1, 1);
  m_compressedImage = image;
  m_extension = CheckedExtension(type);

  ImageLoadLog errorAggregator;
  if (m_compressedImage.GetDataLen() > 0) {
    if (IsSvg()) {
      // Rendered by SvgBundle() when drawn, at whatever size it is drawn
      // at; only its own size is needed here (GH #2087).
      wxMemoryInputStream memIn(m_compressedImage.GetData(), m_compressedImage.GetDataLen());
      wxZlibInputStream gzipInput(memIn, wxZLIB_GZIP);
      wxStringOutputStream stringOut;
      stringOut.Write(gzipInput);
      m_ppi = m_configuration->GetPPI().x;
      const wxSize size =
        wxm::SvgIntrinsicSize(stringOut.GetString(), m_ppi);
      if (size.IsFullySpecified()) {
        m_originalWidth = size.x;
        m_originalHeight = size.y;
      }
      else
        InvalidBitmap(_("Could not parse the SVG image data."));
    } else {
      wxImage Image;
      wxMemoryInputStream istream(m_compressedImage.GetData(),
                                  m_compressedImage.GetDataLen());
      Image.LoadFile(istream);
      if(Image.IsOk())
      {
        m_originalWidth = Image.GetWidth();
        m_originalHeight = Image.GetHeight();
        // The resolution the image states, or else the screen's, as an image
        // the user loaded from a file gets in LoadImage_Backgroundtask().
        // This constructor reads the images of a .wxm; it used to leave m_ppi
        // at its default of 72, which showed them 4/3 as large as the same
        // image from a .wxmx on a 96 ppi screen.
        m_ppi = wxm::StatedResolution(Image).value_or(m_configuration->GetPPI().x);
      }
      else
      {
        InvalidBitmap(errorAggregator.Messages());
      }
    }
  } else
    InvalidBitmap(_("Image data had zero length!"));
}

Image::Image(Configuration *config, const wxBitmap &bitmap) {
  m_configuration = config;
  LoadImage(bitmap);
}

// constructor which loads an image
Image::Image(Configuration *config, const wxString &image,
             const AttachmentSource &attachments, bool remove)
{
  m_configuration = config;
  m_ppi = m_configuration->GetPPI().x;
  LoadImage(image, attachments, remove);
}

Image::Image(Configuration *config, const Image &image) {
  // The worker threads might still be reading what is copied below.
  if (image.m_loadImageTask)
    image.m_loadImageTask->Wait();
  if (image.m_loadGnuplotSourceTask)
    image.m_loadGnuplotSourceTask->Wait();
  m_configuration = config;
  m_scaledBitmap.Create(1, 1);
  m_maxWidth = image.m_maxWidth;
  m_maxHeight = image.m_maxHeight;
  m_userScale = image.m_userScale;
  m_fitToWindow = image.m_fitToWindow;
  m_originalWidth = image.m_originalWidth;
  m_originalHeight = image.m_originalHeight;
  m_compressedImage = image.m_compressedImage;
  // An invalid image's copy shows the same placeholder, and keeps its data
  m_isInvalid = image.m_isInvalid;
  m_invalidBitmapMessage = image.m_invalidBitmapMessage;
  m_loadFailureKind = image.m_loadFailureKind;
  m_imageName = image.m_imageName;
  m_fromWxFS = image.m_fromWxFS;
  m_ppi = image.m_ppi;
  m_extension = image.m_extension;
  m_svgBundle = image.m_svgBundle;
  // The gnuplot files belong to the original, which deletes them. So the copy
  // gets their contents only, and writes files of its own if it needs any --
  // which is what happens to a worksheet's gnuplot source, too. Whether the
  // source may be run without asking doesn't change by copying it.
  m_gnuplotSource_Compressed = image.m_gnuplotSource_Compressed;
  m_gnuplotData_Compressed = image.m_gnuplotData_Compressed;
  // Without a copy of the original's files the copy can't write any
  m_hasGnuplotSource = m_gnuplotSource_Compressed.GetDataLen() > 20;
  m_gnuplotSourceName = image.m_gnuplotSourceName;
  m_gnuplotDataName = image.m_gnuplotDataName;
  m_gnuplotSource = m_gnuplotSourceName;
  m_gnuplotData = m_gnuplotDataName;
  m_gnuplotFromWorksheet = true;
  m_gnuplotRunApproved = !image.GnuplotSourceNeedsApproval();
}

Image::~Image() {
  // Make sure no worker thread is still touching this object before we tear it
  // down: request a stop (which drops the task if it has not started yet) and
  // then wait for it to actually finish.
  if(m_loadImageTask) {
    m_loadImageTask->RequestStop();
    m_loadImageTask->Wait();
  }
  if(m_loadGnuplotSourceTask) {
    m_loadGnuplotSourceTask->RequestStop();
    m_loadGnuplotSourceTask->Wait();
  }
  // Only files we wrote ourselves, or Maxima's own temp files, are ours to
  // delete: a worksheet's gnuplot file names come from whoever wrote it.
  const auto removeIfOurs = [this](const wxString &file) {
    if (file.IsEmpty() || !wxFileExists(file))
      return;
    if (!m_gnuplotFilesAreOurs && (m_gnuplotFromWorksheet || !IsSafePath(file)))
      return;
    if (!wxRemoveFile(file))
      wxLogMessage(_("Failed to delete gnuplot file %s"), file.utf8_str());
  };
  removeIfOurs(m_gnuplotSource);
  if (!m_gnuplotSource.IsEmpty())
    removeIfOurs(m_gnuplotSource + wxS(".popout"));
  removeIfOurs(m_gnuplotData);
}

wxMemoryBuffer Image::ReadCompressedImage(const stop_token& stopToken, wxInputStream *data) {
  wxMemoryBuffer retval;
  std::vector<char> buf(8192);

  while (data->CanRead() && !stopToken.stop_requested()) {
    data->Read(buf.data(), buf.size());
    retval.AppendData(buf.data(), data->LastRead());
  }

  return retval;
}

wxBitmap Image::GetUnscaledBitmap() {
  if(m_loadImageTask)
    m_loadImageTask->Wait();

  if (m_isInvalid)
    return InvalidImagePlaceholder(wxSize(m_originalWidth, m_originalHeight));

  if (IsSvg()) {
    return SvgBitmapAt(wxSize(m_originalWidth, m_originalHeight));
  } else {
    wxMemoryInputStream istream(m_compressedImage.GetData(),
                                m_compressedImage.GetDataLen());
    wxImage img(istream, wxBITMAP_TYPE_ANY);
    wxBitmap bmp;
    if (img.Ok())
      bmp = wxBitmap(img);
    return bmp;
  }
}

wxBitmap Image::BitmapAt(wxSize size) {
  if (m_loadImageTask)
    m_loadImageTask->Wait();
  if ((size.x < 1) || (size.y < 1))
    return wxBitmap();
  if (m_isInvalid)
    return InvalidImagePlaceholder(size);
  if (IsSvg())
    return SvgBitmapAt(size);
  if (m_compressedImage.GetDataLen() == 0)
    return wxBitmap();
  wxMemoryInputStream istream(m_compressedImage.GetData(),
                              m_compressedImage.GetDataLen());
  wxImage img(istream, wxBITMAP_TYPE_ANY);
  if (!img.IsOk())
    return wxBitmap();
  if (img.GetSize() != size)
    img.Rescale(size.x, size.y, wxIMAGE_QUALITY_HIGH);
  // No depth argument: an explicit one drops the alpha channel (GH #2227).
  return wxBitmap(img);
}

const wxMemoryBuffer Image::GetCompressedImage() const {
  if(m_loadImageTask)
    m_loadImageTask->Wait();
  return m_compressedImage;
}

std::size_t Image::GetOriginalWidth() const {
  if(m_loadImageTask)
    m_loadImageTask->Wait();

  return m_originalWidth;
}

std::size_t Image::GetOriginalHeight() const {
  if(m_loadImageTask)
    m_loadImageTask->Wait();

  return m_originalHeight;
}

void Image::GnuplotSource(const wxString& gnuplotFilename, const wxString& dataFilename,
                          const AttachmentSource &attachments) {
  if(m_loadGnuplotSourceTask)
  {
    m_loadGnuplotSourceTask->RequestStop();
    m_loadGnuplotSourceTask->Wait();
  }
  m_gnuplotSource = gnuplotFilename;
  m_gnuplotData = dataFilename;
  m_gnuplotSourceName = wxFileName(gnuplotFilename).GetFullName();
  m_gnuplotDataName = wxFileName(dataFilename).GetFullName();
  // Maxima's output names files on disk; a worksheet names its attachments
  m_gnuplotFromWorksheet = !attachments.IsEmpty();
  m_gnuplotFilesAreOurs = false;
  m_gnuplotSource_Compressed.Clear();
  m_gnuplotData_Compressed.Clear();
  // While Maxima's files exist the plot can be popped out, whether or not we
  // keep a copy for the worksheet file.
  m_hasGnuplotSource = !m_gnuplotFromWorksheet && wxFileExists(gnuplotFilename);

  const std::size_t limit = GnuplotSizeLimit(m_configuration);
  if (!m_gnuplotFromWorksheet) {
    // Asking the file system is cheap, unlike reading and compressing a file
    // too big to keep: plot2d writes all its data into the gnuplot source.
    const auto fileSize = [](const wxString &file) -> std::size_t {
      if (file.IsEmpty() || !wxFileExists(file))
        return 0;
      const wxULongLong size = wxFileName::GetSize(file);
      return (size == wxInvalidSize) ? 0 : static_cast<std::size_t>(size.GetValue());
    };
    const std::size_t size = fileSize(gnuplotFilename) + fileSize(dataFilename);
    if (size > limit) {
      wxLogMessage(_("The gnuplot source of a plot is %.1f MB, more than the %.1f MB "
                     "per plot that are kept: it is not saved with the worksheet."),
                   size / 1e6, limit / 1e6);
      return;
    }
  }
  // Loading/compressing the gnuplot source and data is low priority: it is the
  // image bitmap (loaded at high priority) that the worksheet layout needs.
  if(m_configuration->UseThreads())
    m_loadGnuplotSourceTask = BackgroundQueue::Add(
      BackgroundTask::Priority::Low,
      [this, gnuplotFilename, dataFilename,
       attachments, limit](stop_token stopToken) mutable {
        LoadGnuplotSource_Backgroundtask(stopToken,
                                         gnuplotFilename, dataFilename,
                                         attachments, limit);
      });
  else
    LoadGnuplotSource_Backgroundtask({},
      m_gnuplotSource, m_gnuplotData, attachments, limit);
}

std::size_t Image::GnuplotSizeLimit(const Configuration *config) {
  const long megabytes = config->MaxGnuplotMegabytes();
  if (megabytes <= 0)
    return 0;
  return static_cast<std::size_t>(megabytes) * 1000 * 1000;
}

void Image::LoadGnuplotSource_Backgroundtask(
  const stop_token& stopToken,
  const wxString& gnuplotFile, const wxString& dataFile, const AttachmentSource& attachments,
  std::size_t limit)
{
  if (stopToken.stop_requested()) return;
  std::string source;
  std::string data;
  if(attachments.IsEmpty())
  {
    if (!ReadWholeFile(gnuplotFile, limit, stopToken, source))
      return;
    if (!dataFile.IsEmpty() &&
        !ReadWholeFile(dataFile, limit - source.size(), stopToken, data))
      return;
  }
  else
  {
    const wxMemoryBuffer sourceBytes = attachments.Read(gnuplotFile);
    const wxMemoryBuffer dataBytes = attachments.Read(dataFile);
    if (sourceBytes.GetDataLen() + dataBytes.GetDataLen() > limit)
      return;
    source.assign(static_cast<const char *>(sourceBytes.GetData()), sourceBytes.GetDataLen());
    data.assign(static_cast<const char *>(dataBytes.GetData()), dataBytes.GetDataLen());
  }
  // Compressed into buffers of our own first: a task that is stopped half-way
  // leaves nothing half-done behind.
  wxMemoryBuffer compressedSource;
  wxMemoryBuffer compressedData;
  if (!source.empty() &&
      !CompressGnuplotFile(HideDataFileName(source), stopToken, compressedSource))
    return;
  if (!data.empty() && !CompressGnuplotFile(data, stopToken, compressedData))
    return;
  m_gnuplotSource_Compressed = std::move(compressedSource);
  m_gnuplotData_Compressed = std::move(compressedData);
  if (m_gnuplotSource_Compressed.GetDataLen() > 20)
    m_hasGnuplotSource = true;
}

bool Image::ReadWholeFile(const wxString &file, std::size_t limit,
                          const stop_token &stopToken, std::string &contents) {
  contents.clear();
  wxFileInputStream in(file);
  if (!in.IsOk())
    return true;
  std::vector<char> buf(1 << 16);
  while (in.CanRead()) {
    if (stopToken.stop_requested())
      return false;
    in.Read(buf.data(), buf.size());
    contents.append(buf.data(), in.LastRead());
    // The file may have grown since its size was checked
    if (contents.size() > limit)
      return false;
  }
  return true;
}

std::string Image::HideDataFileName(const std::string &source) {
  // A RegEx that matches the name of the data file: WriteGnuplotFiles() puts
  // the name of the data file it writes in its place.
  static const char marker[] = "maxout_";
  if (source.find(marker) == std::string::npos)
    return source;
  wxRegEx replaceDataFileName(wxS("'[^']*maxout_[^']*_[_0-9]*\\.data'"));
  std::string result;
  result.reserve(source.size());
  std::size_t pos = 0;
  while (pos < source.size()) {
    std::size_t end = source.find('\n', pos);
    end = (end == std::string::npos) ? source.size() : end + 1;
    // The regex is slow, and lines of data, of which there may be a million,
    // never name the data file.
    if (std::string_view(source).substr(pos, end - pos).find(marker) != std::string_view::npos) {
      wxString line = wxString::FromUTF8(source.data() + pos, end - pos);
      if (replaceDataFileName.Matches(line)) {
        replaceDataFileName.Replace(&line, wxS("'<DATAFILENAME>'"));
        result += line.utf8_string();
        pos = end;
        continue;
      }
    }
    result.append(source, pos, end - pos);
    pos = end;
  }
  return result;
}

bool Image::CompressGnuplotFile(const std::string &contents, const stop_token &stopToken,
                                wxMemoryBuffer &compressed) {
  wxMemoryOutputStream mstream;
  const int zlib_flags =
    wxZlibOutputStream::CanHandleGZip() ? wxZLIB_GZIP : wxZLIB_ZLIB;
  // The default level, not wxZ_BEST_COMPRESSION: on plot data the best one
  // took six times as long for 1.4% less.
  wxZlibOutputStream zstream(mstream, wxZ_DEFAULT_COMPRESSION, zlib_flags);
  constexpr std::size_t chunk = 1 << 16;
  for (std::size_t pos = 0; pos < contents.size(); pos += chunk) {
    // Destroying the image, or giving it new gnuplot files, mustn't wait for
    // the rest of a long file to be compressed.
    if (stopToken.stop_requested())
      return false;
    zstream.Write(contents.data() + pos, std::min(chunk, contents.size() - pos));
  }
  if (!zstream.Close())
    return false;
  compressed.Clear();
  compressed.AppendData(mstream.GetOutputStreamBuffer()->GetBufferStart(),
                        mstream.GetOutputStreamBuffer()->GetBufferSize());
  return true;
}

void Image::CompressedGnuplotSource(wxString gnuplotFilename, wxString dataFilename,
                                     const AttachmentSource &attachments) {
  if(m_loadGnuplotSourceTask)
  {
    m_loadGnuplotSourceTask->RequestStop();
    m_loadGnuplotSourceTask->Wait();
  }
  m_gnuplotSource = std::move(gnuplotFilename);
  m_gnuplotData = std::move(dataFilename);
  // Only ever read from a worksheet: from its attachments, if there are any,
  // and else from nowhere.
  m_gnuplotFromWorksheet = true;
  m_gnuplotFilesAreOurs = false;
  m_hasGnuplotSource = false;
  if(m_configuration->UseThreads())
    m_loadGnuplotSourceTask = BackgroundQueue::Add(
      BackgroundTask::Priority::Low,
      [this, gnuplotSource = m_gnuplotSource,
       data = m_gnuplotData, attachments](stop_token stopToken) mutable {
        LoadCompressedGnuplotSource_Backgroundtask(
          stopToken, gnuplotSource, data, attachments);
      });
  else
    LoadCompressedGnuplotSource_Backgroundtask({},
      m_gnuplotSource,
      m_gnuplotData,
      attachments);
  // Store the filenames without the ".gz".
  if(m_gnuplotSource.EndsWith(".gz"))
    m_gnuplotSource = m_gnuplotSource.Left(m_gnuplotSource.Length()-3);
  if(m_gnuplotData.EndsWith(".gz"))
    m_gnuplotData = m_gnuplotData.Left(m_gnuplotData.Length()-3);
  m_gnuplotSourceName = wxFileName(m_gnuplotSource).GetFullName();
  m_gnuplotDataName = wxFileName(m_gnuplotData).GetFullName();
}

void Image::LoadCompressedGnuplotSource_Backgroundtask(
  const stop_token& stopToken,
  const wxString& sourcefile,
  const wxString& datafile,
  const AttachmentSource& attachments
  ) {
  if (stopToken.stop_requested()) return;
  // Read the gnuplot source. A file that isn't there keeps what we had.
  {
    const wxMemoryBuffer source = attachments.Read(sourcefile);
    if (source.GetDataLen() > 0)
      m_gnuplotSource_Compressed = source;
  }
  if (stopToken.stop_requested()) return;
  // Read the gnuplot data
  m_gnuplotData_Compressed = attachments.Read(datafile);
  if (m_gnuplotSource_Compressed.GetDataLen() > 20)
    m_hasGnuplotSource = true;
}

const wxMemoryBuffer Image::GetCompressedGnuplotSource()
{
  if(m_loadGnuplotSourceTask)
    m_loadGnuplotSourceTask->Wait();
  return m_gnuplotSource_Compressed;
}

const wxMemoryBuffer Image::GetCompressedGnuplotData()
{
  if(m_loadGnuplotSourceTask)
    m_loadGnuplotSourceTask->Wait();
  return m_gnuplotData_Compressed;
}

wxString Image::GnuplotData() {
  if(m_loadGnuplotSourceTask)
    m_loadGnuplotSourceTask->Wait();
  if (m_gnuplotData.IsEmpty())
    return {};
  if ((m_gnuplotFromWorksheet || !wxFileExists(m_gnuplotData)) &&
      !m_gnuplotFilesAreOurs && !WriteGnuplotFiles())
    return {};
  return m_gnuplotData;
}

wxString Image::GnuplotSource() {
  if(m_loadGnuplotSourceTask)
    m_loadGnuplotSourceTask->Wait();
  if (m_gnuplotSource.IsEmpty())
    return {};
  if ((m_gnuplotFromWorksheet || !wxFileExists(m_gnuplotSource)) &&
      !m_gnuplotFilesAreOurs && !WriteGnuplotFiles())
    return {};
  return m_gnuplotSource;
}

wxString Image::GnuplotSourceName() {
  if(m_loadGnuplotSourceTask)
    m_loadGnuplotSourceTask->Wait();
  if (m_gnuplotSource.IsEmpty() || (m_gnuplotSource_Compressed.GetDataLen() <= 1))
    return {};
  return m_gnuplotSourceName;
}

wxString Image::GnuplotDataName() {
  if(m_loadGnuplotSourceTask)
    m_loadGnuplotSourceTask->Wait();
  if (m_gnuplotData.IsEmpty() || (m_gnuplotData_Compressed.GetDataLen() <= 1))
    return {};
  return m_gnuplotDataName;
}

wxString Image::GnuplotQuoted(wxString path) {
  // In a single-quoted gnuplot string the only special character is the
  // quote itself, which is doubled. A name with a quote in it (O'Brien's
  // home directory) would otherwise end the string early.
  path.Replace(wxS("'"), wxS("''"));
  return wxS("'") + path + wxS("'");
}

namespace {
/*! Decompresses a gnuplot file we cached into a file, line by line

  \param transform is applied to each line before it is written.
*/
bool WriteDecompressed(const wxMemoryBuffer &compressed, const wxString &file,
                       const std::function<void(wxString &)> &transform) {
  wxFileOutputStream output(file);
  if (!output.IsOk())
    return false;
  wxTextOutputStream textOut(output);
  wxMemoryInputStream mstream(compressed.GetData(), compressed.GetDataLen());
  wxZlibInputStream zstream(mstream);
  if (!zstream.IsOk())
    return false;
  wxTextInputStream textIn(zstream);
  while (zstream.IsOk() && !zstream.Eof()) {
    wxString line = textIn.ReadLine();
    transform(line);
    textOut << line + wxS("\n");
  }
  textOut.Flush();
  return output.Close();
}
} // namespace

bool Image::WriteGnuplotFiles() {
  if (m_gnuplotSource_Compressed.GetDataLen() <= 1) {
    wxLogMessage(_("No gnuplot source!"));
    return false;
  }
  // Fresh names, made by CreateTempFileName() (that is: created exclusively),
  // in a directory only this user can enter. Neither the names a worksheet
  // gives nor predictable names in the shared temp dir: there another user
  // could have planted a file of their own, which gnuplot would then run.
  const wxString dir = Dirstructure::PrivateTempDir();
  const wxString source = wxFileName::CreateTempFileName(dir + wxS("gnuplot_"));
  if (source.IsEmpty())
    return false;
  wxString data;
  if (m_gnuplotData_Compressed.GetDataLen() > 1) {
    data = wxFileName::CreateTempFileName(dir + wxS("gnuplotdata_"));
    if (data.IsEmpty() ||
        !WriteDecompressed(m_gnuplotData_Compressed, data, [](wxString &) {})) {
      if (!data.IsEmpty())
        wxRemoveFile(data);
      wxRemoveFile(source);
      return false;
    }
  } else if (!m_gnuplotData.IsEmpty())
    wxLogMessage(_("No gnuplot data!"));

  const wxString quotedData = GnuplotQuoted(data);
  if (!WriteDecompressed(m_gnuplotSource_Compressed, source,
                         [&quotedData](wxString &line) {
                           line.Replace(wxS("'<DATAFILENAME>'"), quotedData);
                         })) {
    wxRemoveFile(source);
    if (!data.IsEmpty())
      wxRemoveFile(data);
    return false;
  }
  m_gnuplotSource = source;
  m_gnuplotData = std::move(data);
  m_gnuplotFilesAreOurs = true;
  return true;
}

wxSize Image::ToImageFile(const wxString& filename) {
  if(m_loadImageTask)
    m_loadImageTask->Wait();
  wxFileName fn(filename);
  wxString ext = fn.GetExt();
  if (m_isInvalid) {
    // What the worksheet shows. The image's own data is what wxMaxima
    // couldn't read, which would stop a LaTeX run, say. A PNG whatever the
    // extension, as browsers and viewers go by the contents.
    const wxImage placeholder = GetUnscaledBitmap().ConvertToImage();
    if (!placeholder.IsOk() || !placeholder.SaveFile(filename, wxBITMAP_TYPE_PNG))
      return wxDefaultSize;
    return placeholder.GetSize();
  }
  if (filename.Lower().EndsWith(GetExtension().Lower())) {
    wxFile file(filename, wxFile::write);
    if (!file.IsOpened())
      return wxDefaultSize;

    file.Write(m_compressedImage.GetData(), m_compressedImage.GetDataLen());
    if (file.Close())
      return wxSize(m_originalWidth, m_originalHeight);
    else
      return wxDefaultSize;
  }

  if ((filename.Lower().EndsWith(".svg")) && (m_extension == "svgz")) {
    // Unzip the .svgz image
    wxString svgContents_string;
    wxMemoryInputStream istream(m_compressedImage.GetData(),
                                m_compressedImage.GetDataLen());
    wxZlibInputStream zstream(istream);
    if (!zstream.IsOk())
      return wxDefaultSize;
    wxTextInputStream textIn(zstream);
    wxString line;
    // IsOk(): see LoadGnuplotSource - don't spin on a read error.
    while (zstream.IsOk() && !zstream.Eof()) {
      line = textIn.ReadLine();
      svgContents_string += line + wxS("\n");
    }
    wxFile file(filename, wxFile::write);
    if (!file.IsOpened())
      return wxDefaultSize;
    wxFileOutputStream output(file);
    wxTextOutputStream text(output);
    text << svgContents_string;
    if (file.Close())
      return wxSize(m_originalWidth, m_originalHeight);
    else
      return wxDefaultSize;
  } else {
    wxBitmap bitmap = GetUnscaledBitmap();
    wxImage image = bitmap.ConvertToImage();
    wxBitmapType mimetype = wxBITMAP_TYPE_ANY;
    if ((ext.Lower() == wxS("jpg")) || (ext.Lower() == wxS("jpeg")))
      mimetype = wxBITMAP_TYPE_JPEG;
    else if (ext.Lower() == wxS("png"))
      mimetype = wxBITMAP_TYPE_PNG;
    else if (ext.Lower() == wxS("pcx"))
      mimetype = wxBITMAP_TYPE_PCX;
    else if (ext.Lower() == wxS("pnm"))
      mimetype = wxBITMAP_TYPE_PNM;
    else if ((ext.Lower() == wxS("tif")) || (ext.Lower() == wxS("tiff")))
      mimetype = wxBITMAP_TYPE_TIFF;
    else if (ext.Lower() == wxS("xpm"))
      mimetype = wxBITMAP_TYPE_XPM;
    else if (ext.Lower() == wxS("ico"))
      mimetype = wxBITMAP_TYPE_ICO;
    else if (ext.Lower() == wxS("cur"))
      mimetype = wxBITMAP_TYPE_CUR;
    else
      return wxDefaultSize;

    if (!image.SaveFile(filename, mimetype))
      return wxDefaultSize;
    return image.GetSize();
  }
}

wxBitmap Image::GetBitmap(double scale) {
  if(m_loadImageTask)
    m_loadImageTask->Wait();
  // Recalculate contains its own WaitForLoad object.
  Recalculate(scale);

  if (m_isInvalid)
    return InvalidImageBitmap();

  // Let's see if we have cached the scaled bitmap with the right size.
  // Guard the size query: GetWidth() on an invalid bitmap asserts in wxWidgets.
  if (m_scaledBitmap.IsOk() && (m_scaledBitmap.GetWidth() == m_width))
    return m_scaledBitmap;

  // Seems like we need to create a new scaled bitmap.
  if (IsSvg()) {
    // The bundle renders from the vector data at exactly this size, so the
    // image stays sharp at any zoom factor.
    m_scaledBitmap = SvgBitmapAt(wxSize(m_width, m_height));
    if (m_scaledBitmap.IsOk())
      return m_scaledBitmap;
    InvalidBitmap(_("Could not render the SVG image."));
    Recalculate(scale);
    return InvalidImageBitmap();
  } else {
    wxImage img;
    wxString errorMessage;
    if (m_compressedImage.GetDataLen() > 0) {
      wxMemoryInputStream istream(m_compressedImage.GetData(),
                                  m_compressedImage.GetDataLen());

      ImageLoadLog errorAggregator;
      img = wxImage(istream, wxBITMAP_TYPE_ANY);
      errorMessage = errorAggregator.Messages();
    }

    if (img.Ok())
      m_scaledBitmap = wxBitmap(img);
    else
    {
      InvalidBitmap(errorMessage);
      wxLogMessage("GetBitmap(): %s", errorMessage.mb_str());
      Recalculate(scale);
      return InvalidImageBitmap();
    }
  }

  // Make sure we stay within sane defaults
  if (m_width < 1)
    m_width = 1;
  if (m_height < 1)
    m_height = 1;

  // Create a scaled bitmap and return it.
  if (m_scaledBitmap.IsOk()) {
    wxImage img = m_scaledBitmap.ConvertToImage();
    // GIF and XPM mark their transparent pixels with a mask colour rather than
    // an alpha channel. A mask only takes effect where a caller explicitly
    // asks for it (DrawBitmap(..., true), Blit(..., useMask=true)); ImgCell
    // and AnimationCell Blit() without it, so the mask colour -- usually black
    // or near-black -- used to be painted where the image is meant to be
    // transparent (GH #2227). Turning the mask into alpha here makes the
    // transparency travel with the pixels themselves, which every DC honours,
    // and lets the bicubic rescale below blend the edges instead of smearing
    // the mask colour into a dark fringe around them.
    if (img.HasMask() && !img.HasAlpha())
      img.InitAlpha();
    img.Rescale(m_width, m_height, wxIMAGE_QUALITY_BICUBIC);
    // Forcing depth=24 here (as this used to) discards any alpha channel
    // Rescale() just carried over from the source image, turning previously
    // transparent pixels into solid, opaque -- typically black, since that is
    // what most encoders leave in the RGB channels of a fully transparent
    // pixel -- ones (GH #2227). Every other wxBitmap(img, ...) call in this
    // file (GetUnscaledBitmap(), the non-rescaled path a few lines above)
    // already omits the depth argument for exactly this reason; do the same
    // here so a scaled bitmap's alpha channel survives identically to an
    // unscaled one's.
    m_scaledBitmap = wxBitmap(img);
  } else
    m_scaledBitmap = wxBitmap(1, 1);
  return m_scaledBitmap;
}

void Image::InvalidBitmap(const wxString &message) {
  m_originalWidth = m_width = 1200 * m_ppi / 96;
  m_originalHeight = m_height = 900 * m_ppi / 96;
  m_isInvalid = true;
  m_invalidBitmapMessage = message;
  // A placeholder drawn before shows the old message
  m_placeholderSize = wxDefaultSize;
  // Do NOT discard m_compressedImage here. Those bytes are the only copy of the
  // original image; if the current wxWidgets build simply cannot decode this
  // format we still want ToXML()/GetCompressedImage() to write the untouched
  // bytes back out, so that opening and re-saving a worksheet on such a machine
  // does not silently turn the image into a zero-length file. Rendering is
  // unaffected: while m_isInvalid is set every bitmap this class hands out is
  // the placeholder InvalidImagePlaceholder() draws, and no decode is
  // re-attempted. m_isInvalid is never reset: a reloaded image is a new Image.
}

void Image::RecordDataUnavailable(const wxString &message) {
  m_loadFailureKind = LoadFailureKind::DataUnavailable;
  InvalidBitmap(message);
}

void Image::RecordDecodeFailure(const wxString &message, bool missingCodec) {
  m_loadFailureKind =
    missingCodec ? LoadFailureKind::MissingCodec : LoadFailureKind::DecodeFailed;
  InvalidBitmap(message);
}

wxBitmap Image::InvalidImagePlaceholder(wxSize size) const {
  size = LimitedSize(size.x, size.y, false);
  wxString fileSystemMessage;
  if(m_fromWxFS)
    fileSystemMessage = _("\nImage was loaded from a .wxmx file");
  // The strings themselves, not utf8_str(): a char* argument is read in the
  // locale's encoding, which on MS Windows isn't UTF-8.
  wxString error;
  if (m_imageName != wxEmptyString)
  {
    if(m_invalidBitmapMessage.IsEmpty())
      error =
        wxString::Format(_("Error: Cannot render %s."), m_imageName)  + fileSystemMessage;
    else
      error =
        wxString::Format(_("Error: Cannot render %s:\n%s"), m_imageName, m_invalidBitmapMessage) + fileSystemMessage;
  }
  else
  {
    if(m_invalidBitmapMessage.IsEmpty())
      error = wxString::Format(_("Error: Cannot render the image.")) + fileSystemMessage;
    else
      error = wxString::Format(_("Error: Cannot render the image:\n%s"), m_invalidBitmapMessage) + fileSystemMessage;
  }

  wxBitmap bitmap;
  bitmap.Create(size.x, size.y);
  {
    wxMemoryDC dc;
    dc.SelectObject(bitmap);
    dc.SetPen(*wxBLACK_PEN);
    dc.SetBrush(*wxWHITE_BRUSH);
    dc.Clear();

    dc.DrawRectangle(0, 0, size.x - 1, size.y - 1);
    dc.DrawLine(0, 0, size.x - 1, size.y - 1);
    dc.DrawLine(0, size.y - 1, size.x - 1, 0);

    wxCoord width = 0, height = 0;
    dc.GetTextExtent(error, &width, &height);
    dc.DrawText(error, (size.x - width) / 2, (size.y - height) / 2);
  }
  // Deliberately leaves m_compressedImage alone: until 2026-12 the
  // placeholder replaced it here, so saving the worksheet after the image had
  // been drawn once wrote the placeholder instead of the image.
  return bitmap;
}

wxBitmap Image::InvalidImageBitmap() {
  const wxSize size = LimitedSize(m_width, m_height, false);
  m_width = size.x;
  m_height = size.y;
  if (!m_scaledBitmap.IsOk() || (m_placeholderSize != size) ||
      (m_scaledBitmap.GetSize() != size)) {
    m_scaledBitmap = InvalidImagePlaceholder(size);
    m_placeholderSize = size;
  }
  return m_scaledBitmap;
}

void Image::LoadImage(const wxBitmap &bitmap) {
  if(m_loadImageTask)
    m_loadImageTask->Wait();
  // Convert the bitmap to a png image we can use as m_compressedImage
  wxImage image = bitmap.ConvertToImage();
  wxMemoryOutputStream stream;
  image.SaveFile(stream, wxBITMAP_TYPE_PNG);
  m_compressedImage.AppendData(stream.GetOutputStreamBuffer()->GetBufferStart(),
                               stream.GetOutputStreamBuffer()->GetBufferSize());

  // Set the info about the image.
  m_extension = wxS("png");
  m_originalWidth = image.GetWidth();
  m_originalHeight = image.GetHeight();
  m_scaledBitmap.Create(1, 1);
  m_width = 1;
  m_height = 1;
}

wxString Image::GetExtension() const {
  if(m_loadImageTask)
    m_loadImageTask->Wait();
  return m_extension;
}

void Image::LoadImage(wxString image, const AttachmentSource &attachments,
                      bool remove) {
  if(m_loadImageTask)
  {
    m_loadImageTask->RequestStop();
    m_loadImageTask->Wait();
  }
  m_fromWxFS = !attachments.IsEmpty();
  m_extension = CheckedExtension(wxFileName(image).GetExt().Lower());
  m_imageName = image;
  m_compressedImage.Clear();
  m_scaledBitmap.Create(1, 1);
  // Read on the GUI thread, not in the task: Configuration::GetPPI() asks a
  // DC, which on GTK creates a wxDisplay -- a GUI call whose (non-atomic)
  // refcounts raced between several workers loading images at once
  // ("DecRef: invalid ref data count", then heap corruption).
  const int ppi = m_configuration->GetPPI().x;
  const wxString workingDirectory = m_configuration->GetWorkingDirectory();
  // Loading the image is high priority: the worksheet layout needs its size and
  // normally wants to draw it right away. We want as many images as we have
  // worker threads to load before any lower-priority work (gnuplot sources) runs.
  if(m_configuration->UseThreads())
    m_loadImageTask = BackgroundQueue::Add(
      BackgroundTask::Priority::High,
      [this, image = std::move(image), attachments, remove, ppi,
       workingDirectory](stop_token stopToken) mutable {
        LoadImage_Backgroundtask(stopToken, image, attachments, remove,
                                 ppi, workingDirectory);
      });
  else
    LoadImage_Backgroundtask({}, image, attachments, remove,
                             ppi, workingDirectory);
}

void Image::LoadImage_Backgroundtask(const stop_token& stopToken,
                                     const wxString& image, const AttachmentSource& attachments,
                                     bool remove, int ppi,
                                     const wxString& workingDirectory) {
  ImageLoadLog errorAggregator;
  // A fresh attempt starts with a clean slate: if this Image is being
  // reloaded after a previous attempt failed (e.g. a config change), a
  // successful reload must not leave the earlier failure recorded.
  m_loadFailureKind = LoadFailureKind::None;

  if (stopToken.stop_requested()) return;

  // Why no data could be read, if none could. Every one of these cases used
  // to end in the same "No usable image data was found.", which made an
  // empty file, a missing one and an unreadable one look alike.
  wxString noDataReason;
  if (!attachments.IsEmpty()) {
    m_compressedImage = attachments.Read(image);
  } else {
    wxFile file;
    // Support relative and absolute paths.
    wxString fileName = image;
    if (wxFileExists(workingDirectory + wxS("/") + image))
      fileName = workingDirectory + wxS("/") + image;
    // wxFile::Open() reports its own failure through wxLogSysError(), which
    // never reaches the user (see AGENTS.md on wxLogXXX). The reason has to
    // end up in the placeholder image instead, so we look for it ourselves.
    if (!wxFileExists(fileName))
      noDataReason = _("The file does not exist.");
    else if (!wxIsReadable(fileName))
      noDataReason = _("The file is not readable.");
    else {
      if (!file.Open(fileName))
        noDataReason = _("The file cannot be opened.");
    }

    if (file.IsOpened()) {
      std::unique_ptr<wxInputStream> strm (new wxFileInputStream(file));
      bool ok = strm->IsOk();
      if (ok) {
        m_compressedImage = ReadCompressedImage(stopToken, strm.get());
        if (m_compressedImage.GetDataLen() == 0)
          noDataReason = _("The file is empty.");
      }
      else
        noDataReason = _("The file cannot be read.");

      file.Close();
      if (ok && remove && IsSafePath(image)) {
        if(!wxRemoveFile(image))
        {
          wxMilliSleep(300);
          if(!wxRemoveFile(image))
          {
            wxMilliSleep(300);
            wxRemoveFile(image);
          }
        }
      }
    }
  }

  if (stopToken.stop_requested()) return;

  wxImage Image;
  if (m_compressedImage.GetDataLen() > 0) {
    // A gzip-compressed SVG whose file name did not end in ".svgz" (e.g. a
    // ".svg.gz" file, whose extension is "gz") would otherwise be treated as a
    // raster image and fail to decode. Detect a gzipped SVG by its content and
    // handle it as a .svgz so it renders correctly (rather than only surviving
    // as opaque bytes) after a save/load round-trip.
    if ((m_extension != wxS("svg")) && (m_extension != wxS("svgz")) &&
        (m_compressedImage.GetDataLen() > 2)) {
      const unsigned char *bytes =
        static_cast<const unsigned char *>(m_compressedImage.GetData());
      if ((bytes[0] == 0x1f) && (bytes[1] == 0x8b)) { // gzip magic number
        wxMemoryInputStream istream(m_compressedImage.GetData(),
                                    m_compressedImage.GetDataLen());
        wxZlibInputStream zstream(istream);
        if (zstream.IsOk()) {
          char head[512] = {}; // flawfinder: ignore -- Read() below is bounded by sizeof(head)-1
          zstream.Read(head, sizeof(head) - 1);
          if (wxString::FromUTF8(head, zstream.LastRead()).Contains(wxS("<svg")))
            m_extension = wxS("svgz");
        }
      }
    }
    if ((m_extension == "svg") || (m_extension == "svgz")) {
      wxString svgContents_string;

      // Read the svg file's data into the system's memory
      if (m_extension == "svg") {
        // We can read the file from memory without much ado...
        svgContents_string =
          wxString::FromUTF8(static_cast<char *>(m_compressedImage.GetData()),
                             m_compressedImage.GetDataLen());

        // ...but we want to compress the in-memory image for saving memory
        wxMemoryOutputStream mstream;
        wxZlibOutputStream zstream(mstream, wxZ_BEST_COMPRESSION, wxZLIB_GZIP);
        wxTextOutputStream textOut(zstream);
        textOut << svgContents_string;
        textOut.Flush();
        zstream.Close();
        m_compressedImage.Clear();
        m_compressedImage.AppendData(
          mstream.GetOutputStreamBuffer()->GetBufferStart(),
          mstream.GetOutputStreamBuffer()->GetBufferSize());
        m_extension += "z";
        m_imageName += "z";
      } else {
        // Unzip the .svgz image
        wxMemoryInputStream istream(m_compressedImage.GetData(),
                                    m_compressedImage.GetDataLen());
        wxZlibInputStream zstream(istream);
        wxTextInputStream textIn(zstream);
        wxString line;
        while (zstream.IsOk() && (!zstream.Eof())) {
          line = textIn.ReadLine();
          svgContents_string += line + wxS("\n");
        }
      }
      // Only the size is needed now; the SVG itself is parsed by SvgBundle(),
      // on the GUI thread, the first time the image is drawn.
      const wxSize size =
        wxm::SvgIntrinsicSize(svgContents_string, ppi);
      if (size.IsFullySpecified()) {
        m_originalWidth = size.x;
        m_originalHeight = size.y;
      } else {
        // Every SVG renderer wxWidgets can use is compiled in whenever SVG
        // support is: there is no "missing codec" case, a file without a
        // usable root element is always a real failure.
        RecordDecodeFailure(_("Could not parse the SVG image data."),
                             /* missingCodec = */ false);
      }
    } else {
      wxMemoryInputStream istream(m_compressedImage.GetData(),
                                  m_compressedImage.GetDataLen());
      Image.LoadFile(istream);
      m_originalWidth = 700;
      m_originalHeight = 300;

      if (Image.Ok()) {
        m_originalWidth = Image.GetWidth();
        m_originalHeight = Image.GetHeight();
        // A file Maxima made for us (remove) is a plot, which gnuplot's
        // png and jpeg terminals mark as 96 ppi whatever size they were
        // asked for: it stays at the screen's resolution, as it always was.
        // A file the user chose is shown at the size it says it has.
        if (!remove)
          m_ppi = wxm::StatedResolution(Image).value_or(m_ppi);
      } else {
        const wxString errorMessage = errorAggregator.Messages();
        errorAggregator.Stop(); // so the message below reaches the log window
        // A null handler means this wxWidgets build has no decoder registered
        // for the format at all (e.g. WebP/TIFF support not compiled in) --
        // not our bug. A registered handler that still failed to decode the
        // actual bytes is a real failure.
        bool missingCodec =
          (wxImage::FindHandler(m_extension, wxBITMAP_TYPE_ANY) == nullptr);
        RecordDecodeFailure(errorMessage, missingCodec);
        wxLogMessage("LoadImage(): %s", errorMessage.mb_str());
      }
    }
  } else {
    RecordDataUnavailable(noDataReason.IsEmpty()
                            ? _("No usable image data was found.")
                            : noDataReason);
  }
}

wxSize Image::LimitedSize(double width, double height, bool paper) {
  // Cairo's limit for the sides of a bitmap is 32767 pixels.
  constexpr double maxSide = 32000;
  // Much more than any screen shows; paper is measured in printer's dots.
  const double maxPixels = paper ? 150e6 : 50e6;
  // Also catches NaN
  if (!(width >= 1) || !(height >= 1))
    return wxSize(1, 1);
  // Keeps the product below finite
  width = std::min(width, 1e100);
  height = std::min(height, 1e100);
  const double shrink = std::min({1.0, maxSide / width, maxSide / height,
                                  std::sqrt(maxPixels / (width * height))});
  return wxSize(std::max(1, static_cast<int>(width * shrink)),
                std::max(1, static_cast<int>(height * shrink)));
}

void Image::Recalculate(double scale) {
  // Only the bitmap's size matters here. Not waiting for the gnuplot source
  // too, which is compressed in the background: that took seconds for a
  // plot with a lot of data, and the worksheet stood still meanwhile.
  if(m_loadImageTask)
    m_loadImageTask->Wait();
  wxCoord width = m_originalWidth;
  wxCoord height = m_originalHeight;

  // We want the image to get bigger if the user zooms in - and
  // if a high printing resolution requires us to scale everything up.
  // To also take care of the user's printing-scale,
  // the scale is passed by a parameter.

  // Ensure a minimum size for images.
  if (scale < 0.01)
    scale = 0.01;

  // pre-scale the image according to the current output's ppi and the image's
  // ppi;
  scale *= m_configuration->GetPPI().x;
  scale /= m_ppi;

  if ((width < 1) || (height < 1)) {
    m_width = 700;
    m_height = 300;
    return;
  }

  // In the page view an image may be as tall as a page, as on paper.
  int viewPortHeight = m_configuration->GetLayoutCanvasSize().y - 1;
  int viewPortWidth = m_configuration->GetLineWidth();

  if (viewPortHeight < 10)
    viewPortHeight = 10;
  if (viewPortWidth < 10)
    viewPortWidth = 10;

  if (m_fitToWindow) {
    if (scale * width > .99 * viewPortWidth)
      scale = .99 * viewPortWidth / width;

    // Shrink to .9* the canvas height, if needed
    if (scale * height > .9 * viewPortHeight) {
      if (scale > .9 * viewPortHeight / height)
        scale = .9 * viewPortHeight / height;
    }
  }

  // The user's own scale factor (wxplot_scale) comes after fitting the image
  // into the window: Its whole point is to allow a plot to be wider than the
  // window, or smaller than it would be shown otherwise.
  scale *= m_userScale;

  // Shrink to be smaller than the maximum size.
  if ((m_maxWidth > 0) &&
      (scale * width > static_cast<double>(m_maxWidth) * m_configuration->GetPPI().x))
    scale = static_cast<double>(m_maxWidth) * m_configuration->GetPPI().x / width;
  if ((m_maxHeight > 0) &&
      (scale * height > static_cast<double>(m_maxHeight) * m_configuration->GetPPI().y))
    scale = static_cast<double>(m_maxHeight) * m_configuration->GetPPI().y / height;

  // Set the width of the scaled image
  const wxSize size = LimitedSize(scale * width, scale * height,
                                  m_configuration->PaperLayout());
  m_width = size.x;
  m_height = size.y;

  if ((m_height < 1) || (m_width < 1)) {
    m_height = 1;
    m_width = 1;
  }
  // Clear this cell's image cache if it doesn't contain an image of the size
  // we need right now. Guard the size query: GetWidth() on an invalid bitmap
  // (e.g. a not-yet-rendered or broken image) asserts in wxWidgets, which under
  // a GUI assert handler hangs (this was a libFuzzer timeout on "<img/>").
  if (!m_scaledBitmap.IsOk() || (m_scaledBitmap.GetWidth() != m_width))
    ClearCache();
}

#include <wx/stdpaths.h>
#include <wx/filename.h>

bool Image::IsSafePath(const wxString &path) {
  if (path.IsEmpty())
    return false;

  wxFileName fn(path);
  fn.MakeAbsolute();
  wxString absolutePath = fn.GetFullPath();

  wxString tempDir = wxStandardPaths::Get().GetTempDir();
  wxFileName tempFn = wxFileName::DirName(tempDir);
  tempFn.MakeAbsolute();
  // With the trailing separator, so that /tmp doesn't match /tmpfoo
  wxString absoluteTempDir = tempFn.GetFullPath();

  if (absolutePath.StartsWith(absoluteTempDir))
    return true;

  return false;
}

const wxString Image::GetBadImageToolTip() {
  return _(
    "The image could not be displayed. It may be broken, in a wrong format "
    "or "
    "be the result of gnuplot not being able to write the image or not being "
    "able to understand what maxima wanted to plot.\n"
    "One example of the latter would be: Gnuplot refuses to plot entirely "
    "empty images");
}

wxBitmap Image::SvgBitmapAt(wxSize size) {
  // An SVG file can claim any size, and rendering it takes that much memory.
  size = LimitedSize(size.x, size.y, true);
  if (!SvgBundle().IsOk())
    return wxBitmap();
  wxBitmap bitmap = SvgBundle().GetBitmap(size);
  // GetBitmap() marks the bitmap as drawn at size / (the bundle's default
  // size) on a HiDPI screen, which would make it occupy the default size on
  // the worksheet whatever size we asked for. Our sizes are in pixels already.
  if (bitmap.IsOk())
    bitmap.SetScaleFactor(1);
  return bitmap;
}

std::string Image::SvgText() const {
  if (m_loadImageTask)
    m_loadImageTask->Wait();
  if (!IsSvg())
    return {};
  // Every SVG is stored gzip-compressed (as .svgz), see IsSvg().
  wxMemoryInputStream istream(m_compressedImage.GetData(),
                              m_compressedImage.GetDataLen());
  wxZlibInputStream zstream(istream);
  if (!zstream.IsOk())
    return {};
  wxMemoryOutputStream svg;
  zstream.Read(svg);
  std::string text(svg.GetLength(), '\0');
  if (!text.empty())
    svg.CopyTo(text.data(), text.size());
  return text;
}

const wxBitmapBundle &Image::SvgBundle() {
  if (m_svgBundle.IsOk() || !IsSvg())
    return m_svgBundle;
  const std::string svg = SvgText();
  if (svg.empty())
    return m_svgBundle;
  m_svgBundle = wxBitmapBundle::FromSVG(
    svg.c_str(), wxSize(m_originalWidth, m_originalHeight));
  return m_svgBundle;
}
