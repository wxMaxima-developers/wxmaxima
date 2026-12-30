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

#ifndef IMAGE_H
#define IMAGE_H

#include <atomic>
#include <memory>
#include <string>
#include <thread>
#include "AttachmentSource.h"
#include "BackgroundQueue.h"
#include "precomp.h"
#include "Compat.h"
#include "Configuration.h"
#include <wx/image.h>
#include <wx/buffer.h>
#include <wx/zipstrm.h>
#include <wx/wfstream.h>
#include <wx/bmpbndl.h>
#include <optional>

namespace wxm {
/*! The resolution an image file states, in pixels per inch

  std::nullopt if it states none, states it without a unit, or states one
  below 10 or above 10000 ppi, which no real image has.
*/
std::optional<int> StatedResolution(const wxImage &image);
} // namespace wxm

/*! Manages an auto-scaling image

  This class keeps two versions of an image:
  - The image in its original compressed format. This way the image can losslessly
  be exported later on
  - A bitmap version of the image that is scaled down to a size that makes sense
  with the current viewport.

  Storing images this way has many advantages:
  - It allows us to restrict scaling operations to only once on actually drawing
  the image after a resize of the wxMaxima window.
  - We can keep (and therefore export and save) jpeg photos in their original
  format instead of using the .png compression that is superior for line art -
  but not for depicting real-live images.
  - We save time on saving the .wxmx file since image compression, if done good,
  might need a good deal of time and this class never needs to compress images
  itself.
  - It allows images to keep their metadata, if needed
  - and if we have big images (big plots or for example photographs) we don't need
  to store them in their uncompressed form.
  - One could even delete the cached scaled images for all cells that currently
  are off-screen in order to save memory.
*/
class Image final
{
public:
  //! A constructor that generates an empty image. See LoadImage()
  explicit Image(Configuration *config);

  //! A constructor that loads the compressed file from a wxMemoryBuffer
  Image(Configuration *config, const wxMemoryBuffer &image, const wxString &type);

  /*! A constructor that loads a bitmap

    This constructor actually has to do some compression since we got
    the bitmap in an uncompressed form.
  */
  Image(Configuration *config, const wxBitmap &bitmap);

  /*! A constructor that loads an image

    \param config The pointer to the current configuration storage for the worksheet
    \param image The name of the file
    \param attachments Where to load it from: a .wxmx file, the attachments of
    a self-contained XML document, or empty for the file system.
    \param remove true = Delete the file after loading it
  */
  Image(Configuration *config, const wxString &image,
        const AttachmentSource &attachments, bool remove = true);

  Image(Configuration *config, const Image &image);
  Image(const Image &image) = delete;

  ~Image();


  void SetConfiguration(Configuration *config){
    if(m_loadImageTask)
      m_loadImageTask->Wait();
    m_configuration = config; }
  //! Return the image's resolution
  int GetPPI() const {
    if(m_loadImageTask)
      m_loadImageTask->Wait();
    return m_ppi;}
  //! Set the image's resolution
  void SetPPI(int ppi) {
    if(m_loadImageTask)
      m_loadImageTask->Wait();
    m_ppi = ppi;}

  /*! Marks the image as one that can't be shown, and why

    It is then shown as a placeholder saying so, made by
    InvalidImagePlaceholder(). Its data stays as it is: it is what a saved
    worksheet keeps, and another wxMaxima may well be able to show it.
  */
  void InvalidBitmap(const wxString &message = wxEmptyString);
  //! The placeholder an invalid image is shown as, at this size
  wxBitmap InvalidImagePlaceholder(wxSize size) const;
  //! The placeholder at the size GetBitmap() shows, cached in m_scaledBitmap
  wxBitmap InvalidImageBitmap();

  wxString m_invalidBitmapMessage;
  //! The image couldn't be read or decoded: it is shown as a placeholder
  bool m_isInvalid = false;
  //! The size of the placeholder m_scaledBitmap holds; wxDefaultSize if none
  wxSize m_placeholderSize = wxDefaultSize;

  //! Why the most recent load attempt left this image invalid, if it did.
  enum class LoadFailureKind {
    None,
    //! Raw data could never be obtained at all (file not found, empty wxmx
    //! entry, ...). Always a real failure: there was nothing to even attempt
    //! rendering, regardless of what --debug says.
    DataUnavailable,
    //! Data was read fine, but this wxWidgets build has no decoder registered
    //! for the format at all (e.g. WebP/TIFF support not compiled in). Not
    //! our bug -- never counted towards a batch-mode failure.
    MissingCodec,
    //! Data was read fine and a decoder exists for the format (or it's an
    //! SVG, parsed by our own vendored code, which has no "missing decoder"
    //! concept) -- but decoding/parsing it still failed. A real bug.
    //!
    //! Only meaningful to react to under --debug: plain batch mode's
    //! contract is "evaluate correctly", not "render correctly" -- see
    //! GH #2178.
    DecodeFailed,
  };
  //! Blocks until this image's background load task (if any) has finished,
  //! then reports why it ended up invalid, if it did. Reflects only the
  //! CURRENT state -- an image that failed once but was then reloaded
  //! successfully (e.g. a stale embedded copy later replaced by a fresh
  //! evaluation) reports LoadFailureKind::None.
  LoadFailureKind GetLoadFailureKind() const {
    if (m_loadImageTask)
      m_loadImageTask->Wait();
    return m_loadFailureKind;
  }
  /*! Whether this image couldn't be read or decoded

    It is then drawn, printed and exported as a placeholder that says so.
    GetCompressedImage() still returns its data unchanged.
  */
  bool IsInvalid() const {
    if (m_loadImageTask)
      m_loadImageTask->Wait();
    return m_isInvalid;
  }

  /*! Sets the name of the gnuplot source and data file of this image

    Causes the files to be cached if they are not way too long; As the files
    are text-only they profit from being compressed and are stored in the
    memory in their compressed form.
  */
  void GnuplotSource(const wxString& gnuplotFilename, const wxString& dataFilename,
                     const AttachmentSource &attachments);

  /*! Loads the compressed gnuplot source and data file for this image

   */
  void CompressedGnuplotSource(wxString gnuplotFilename, wxString dataFilename,
                               const AttachmentSource &attachments = {});

/*! Returns the gnuplot source file name of this image

  If maxima has deleted the temporary file in the meantime or if it comes from
  a worksheet (a .wxmx, .xml or the clipboard) the file is created by this
  function, under a fresh name in Dirstructure::PrivateTempDir(). The name a
  worksheet gives is never used as a path: it could name any file.

  If the file cannot be created (for example if no gnuplot source exists/
  is known) this function returns wxEmptyString.
*/
  wxString GnuplotSource();
  /*! Returns the gnuplot data file name of this image

    If maxima has deleted the temporary file in the meantime or if it comes from
    a .wxmx file and has never been created from maxima the file is created by this
    function.

    If the file cannot be created (for example if no gnuplot source exists/
    is known) this function returns wxEmptyString.
  */
  wxString GnuplotData();

  /*! The name the gnuplot source is saved under in a .wxmx

    Its file name without the directory, or an empty string if there is no
    gnuplot source. Unlike GnuplotSource() it creates no file.
  */
  wxString GnuplotSourceName();
  //! The name the gnuplot data is saved under in a .wxmx, see GnuplotSourceName()
  wxString GnuplotDataName();

  /*! True if the gnuplot source came from a worksheet, not from our Maxima

    A worksheet can come from anybody, and running its gnuplot source can run
    any program: gnuplot has system() and friends.
  */
  bool GnuplotSourceFromWorksheet() const { return m_gnuplotFromWorksheet; }
  //! True if the gnuplot source is from a worksheet and the user hasn't OK'd running it
  bool GnuplotSourceNeedsApproval() const
    { return m_gnuplotFromWorksheet && !m_gnuplotRunApproved; }
  //! The user agreed to run this image's gnuplot source
  void ApproveGnuplotSource() { m_gnuplotRunApproved = true; }

  //! Returns the gnuplot source of this image, gzipped
  const wxMemoryBuffer GetCompressedGnuplotSource();
  //! Returns the gnuplot data of this image, gzipped
  const wxMemoryBuffer GetCompressedGnuplotData();

  /*! This size, or the biggest one of the same shape we make a bitmap of

    How big an image is shown depends on numbers a worksheet file contains (the
    scale, the resolution, an SVG's own size), which can be anything: without
    a limit they could overflow an int or ask for more memory than there is.

    \param paper Laid out for paper, where a page can have more pixels than
    on any screen?
  */
  static wxSize LimitedSize(double width, double height, bool paper);

  /*! Temporarily forget the scaled image in order to save memory

    Will recreate the scaled image as soon as needed.
  */
  void ClearCache()
    {
      if(m_loadImageTask)
        m_loadImageTask->Wait();
      // Querying the size of an invalid bitmap trips a wxWidgets assertion (and,
      // under a GUI assert handler, hangs). A not-yet-rendered cache is already
      // "clear", so only shrink a bitmap that actually exists.
      if (m_scaledBitmap.IsOk() &&
          ((m_scaledBitmap.GetWidth() > 1) || (m_scaledBitmap.GetHeight() > 1)))
        m_scaledBitmap.Create(1, 1);
      m_placeholderSize = wxDefaultSize;
      // An SVG bundle holds the parsed document plus the last bitmap it
      // rendered, at full size. SvgBundle() makes a new one when needed.
      m_svgBundle = wxBitmapBundle();
    }

  //! True while this SVG image keeps its parsed document and a rendering in memory
  bool HoldsSvgRendering() const { return m_svgBundle.IsOk(); }
  //! Returns the file name extension of the current image
  wxString GetExtension() const;
  /*! The largest width this image is shown with, in inches

    Set by "Restrict Maximum size" in the image's right-click menu, and saved
    as the maxWidth attribute of its \<img\>. A value <= 0 means: no limit.
  */
  double GetMaxWidth() const {
    if(m_loadImageTask)
      m_loadImageTask->Wait();
    return m_maxWidth;}
  //! The largest height this image is shown with, in inches; <= 0: no limit
  double GetMaxHeight() const {
    if(m_loadImageTask)
      m_loadImageTask->Wait();
    return m_maxHeight;}
  //! Sets the largest width this image is shown with, in inches; <= 0: no limit
  void   SetMaxWidth(double inches){
    if(m_loadImageTask)
      m_loadImageTask->Wait();
    m_maxWidth = inches;
  }
  //! Sets the largest height this image is shown with, in inches; <= 0: no limit
  void   SetMaxHeight(double inches){
    if(m_loadImageTask)
      m_loadImageTask->Wait();
    m_maxHeight = inches;
  }

  /*! The factor the user wants this image displayed larger or smaller with

    Set from the variable wxplot_scale for plots. It applies after the image
    has been shrunk to fit the window, so a factor above 1 makes a plot wider
    than the window, if that is what the user asked for.
  */
  double GetUserScale() const { return m_userScale; }
  //! Sets the factor GetUserScale() returns; values <= 0 are ignored
  void SetUserScale(double scale) {
    if (scale > 0)
      m_userScale = scale;
  }
  /*! Is this image shrunk to fit into the window?

    false for a plot made with wxplot_scale:'native, which is then shown at
    the size wxplot_size asked gnuplot for, even if that is wider than the
    window: The way to get a wide waveform with readable text.
  */
  bool GetFitToWindow() const { return m_fitToWindow; }
  //! Sets what GetFitToWindow() returns
  void SetFitToWindow(bool fit) { m_fitToWindow = fit; }

  //! "Loads" an image from a bitmap
  void LoadImage(const wxBitmap &bitmap);

  //! Saves the image in its original form, or as .png if it originates in a bitmap
  wxSize ToImageFile(const wxString& filename);

  //! Returns the bitmap being displayed with custom scale
  wxBitmap GetBitmap(double scale = 1.0);

  //! Returns the image in its unscaled form (an invalid one's placeholder)
  wxBitmap GetUnscaledBitmap();

  /*! The image rendered at exactly this size, in pixels

    An SVG image is rendered at that size, so it stays sharp however large it
    is; any other image is decoded and rescaled with high quality. Keeps an
    alpha channel. Doesn't touch the cached bitmap GetBitmap() returns, nor
    use the configuration, so an image used only for this (the plot viewer's)
    doesn't depend on the worksheet's layout at all. An invalid image gives
    its placeholder; an invalid bitmap if the image can't be rendered or size
    is empty.
  */
  wxBitmap BitmapAt(wxSize size);

  //! Can be called to specify a specific scale
  void Recalculate(double scale = 1.0);

  //! The width of the scaled image
  long m_width = 1;
  //! The height of the scaled image
  long m_height = 1;

  //! Returns the original image in its compressed form
  const wxMemoryBuffer GetCompressedImage() const;

  //! Returns the original width
  std::size_t GetOriginalWidth() const;

  //! Returns the original height
  std::size_t GetOriginalHeight() const;



  //! The image in its original compressed form
  wxMemoryBuffer m_compressedImage;

  //! Can this image be exported in SVG format?
  bool CanExportSVG() const {
    if(m_loadImageTask)
      m_loadImageTask->Wait();
    return IsSvg();}

  /*! The SVG source of this image, uncompressed

    Empty if this isn't an SVG image or its data can't be decompressed.
    Lets programs that take vector graphics get the original, scalable plot.
  */
  std::string SvgText() const;

  //! The tooltip to use wherever an image that's not Ok is shown.
  static const wxString GetBadImageToolTip();

  //! Returns true if the path is in a safe (temporary) directory for deletion
  static bool IsSafePath(const wxString &path);

  /*! True if this image has a gnuplot source it can be popped out with

    Either Maxima's gnuplot files still exist, or we have a copy of them.
    Safe to ask while the copy is still being made.
  */
  bool HasGnuplotSource() const {return m_hasGnuplotSource;}

  /*! The most gnuplot source + data, in bytes, an image keeps a copy of

    Configuration::MaxGnuplotMegabytes() in bytes. Keeping a copy means
    compressing it, and saving it with the worksheet; a plot with more is
    still shown, and can be popped out as long as Maxima's files exist.
  */
  static std::size_t GnuplotSizeLimit(const Configuration *config);

  /*! Replaces the name of Maxima's data file in a gnuplot source by a placeholder

    WriteGnuplotFiles() puts the name of the file it writes the data to in its
    place.
  */
  static std::string HideDataFileName(const std::string &source);

  /*! Gzips (or zlib-compresses) a gnuplot file

    \return false if stopToken asked to stop before it was done; compressed
    is then unchanged.
  */
  static bool CompressGnuplotFile(const std::string &contents, const stop_token &stopToken,
                                  wxMemoryBuffer &compressed);
private:
  /*! Reads a file into memory

    \return false if it is longer than limit bytes, or stopToken asked to
    stop. A file that can't be opened reads as empty.
  */
  static bool ReadWholeFile(const wxString &file, std::size_t limit,
                            const stop_token &stopToken, std::string &contents);
  /*! See HasGnuplotSource()

    Atomic: the worker thread that loads the gnuplot source sets it while the
    worksheet asks whether a plot can be popped out.
  */
  std::atomic<bool> m_hasGnuplotSource = false;
  bool m_fromWxFS = false;
  //! A zipped version of the gnuplot commands that produced this image.
  wxMemoryBuffer m_gnuplotSource_Compressed;
  //! A zipped version of the gnuplot data needed in order to create this image.
  wxMemoryBuffer m_gnuplotData_Compressed;
  //! The width of the unscaled image
  std::size_t m_originalWidth = 640;
  //! The height of the unscaled image
  std::size_t m_originalHeight = 480;
  //! The bitmap, scaled down to the screen size
  wxBitmap m_scaledBitmap;
  //! The file extension for the current image type
  wxString m_extension;
  //! The gnuplot source file for this image, if any.
  wxString m_gnuplotSource;
  //! The gnuplot data file for this image, if any.
  wxString m_gnuplotData;
  //! The name m_gnuplotSource had in Maxima's temp dir or in the worksheet
  wxString m_gnuplotSourceName;
  //! The name m_gnuplotData had in Maxima's temp dir or in the worksheet
  wxString m_gnuplotDataName;
  //! Did the gnuplot source come from a worksheet (not from Maxima)?
  bool m_gnuplotFromWorksheet = false;
  /*! Did we write m_gnuplotSource and m_gnuplotData ourselves?

    Then they are in our private temp dir, and ours to delete.
  */
  bool m_gnuplotFilesAreOurs = false;
  //! Has the user agreed to run a worksheet's gnuplot source?
  bool m_gnuplotRunApproved = false;
  /*! Writes the gnuplot source and data to files of our own

    \return false if they couldn't be written.
  */
  bool WriteGnuplotFiles();
public:
  //! A file name as a single-quoted gnuplot string
  static wxString GnuplotQuoted(wxString path);
private:
  //! The high-priority background task that loads this image, if any.
  mutable std::shared_ptr<BackgroundTask> m_loadImageTask;
  /*! Runs on a worker thread, so it must not touch the GUI: ppi and
      workingDirectory are read from the configuration by LoadImage(). */
  void LoadImage_Backgroundtask(const stop_token& stopToken,
                                const wxString& image, const AttachmentSource& attachments,
                                bool remove, int ppi,
                                const wxString& workingDirectory);
  //! The low-priority background task that loads/compresses the gnuplot
  //! source and data behind this image, if any.
  std::shared_ptr<BackgroundTask> m_loadGnuplotSourceTask;
  void LoadGnuplotSource_Backgroundtask(
    const stop_token& stopToken,
    const wxString& gnuplotFile, const wxString& dataFile, const AttachmentSource& attachments,
    std::size_t limit);


  void LoadCompressedGnuplotSource_Backgroundtask(const stop_token& stopToken,
                                                  const wxString& sourcefile,
                                                  const wxString& datafile,
                                                  const AttachmentSource& attachments
    );
  //! Loads an image from a file
  void LoadImage(wxString image, const AttachmentSource &attachments, bool remove = true);
  //! Reads the compressed image into a memory buffer
  wxMemoryBuffer ReadCompressedImage(const stop_token& stopToken, wxInputStream *data);
  //! We never even got this image's bytes.
  void RecordDataUnavailable(const wxString &message);
  /*! We got this image's bytes but could not decode/render them.

    \param missingCodec true if this wxWidgets build simply has no decoder
    registered for the format (not our bug); false if a decoder exists (or
    the format is SVG, parsed by our own vendored code) and still failed (a
    real bug).
  */
  void RecordDecodeFailure(const wxString &message, bool missingCodec);
  LoadFailureKind m_loadFailureKind = LoadFailureKind::None;
  Configuration *m_configuration = nullptr;
  /*! The largest width this image is shown with, in inches (see GetMaxWidth())

    A double: until 2026-12 it was an int, so a limit of 2.5 inches from a
    file, or from the dialog's centimetres, was cut down to 2 inches.
  */
  double m_maxWidth = -1;
  //! The largest height this image is shown with, in inches
  double m_maxHeight = -1;
  //! The factor the user wants this image scaled with (see GetUserScale())
  double m_userScale = 1.0;
  //! Shrink this image to fit into the window? (see GetFitToWindow())
  bool m_fitToWindow = true;
  //! The name of the image, if known.
  wxString m_imageName;
  //! The image resolution
  double m_ppi = 72;
  //! Is this an SVG image? Loading stores every SVG gzip-compressed, as .svgz
  bool IsSvg() const { return m_extension == wxS("svgz"); }
  /*! The SVG image, ready to be rendered at any size.

    Made the first time it is needed rather than while loading: loading runs
    in a background thread, and wxWidgets' LunaSVG backend sets up its font
    cache on first use without guarding it against two threads doing so at
    once. Rendering happens on the GUI thread anyway.
  */
  const wxBitmapBundle &SvgBundle();
  //! The SVG rendered at size pixels; an invalid bitmap if it can't be
  wxBitmap SvgBitmapAt(wxSize size);
  //! The SVG, once SvgBundle() has parsed it
  wxBitmapBundle m_svgBundle;
};

#endif // IMAGE_H
