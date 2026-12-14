///////////////////////////////////////////////////////////////////////////////
// Name:        pdffontmanager.cpp
// Purpose:
// Author:      Ulrich Telle
// Created:     2008-08-10
// Copyright:   (c) Ulrich Telle
// Licence:     wxWindows licence
///////////////////////////////////////////////////////////////////////////////

/// \file pdffontmanager.cpp Implementation of the wxPdfFontManager class

// For compilers that support precompilation, includes <wx.h>.
#include <wx/wxprec.h>

#ifdef __BORLANDC__
#pragma hdrstop
#endif

#ifndef WX_PRECOMP
#include <wx/wx.h>
#endif

// includes
#include <map>

#include <wx/dir.h>
#include <wx/dynarray.h>
#include <wx/filefn.h>
#include <wx/filename.h>
#include <wx/filesys.h>
#include <wx/font.h>
#if wxUSE_FONTENUM
#include <wx/fontenum.h>
#endif
#include <wx/hashmap.h>
#include <wx/thread.h>
#include <wx/xml/xml.h>

#include <map>

#include "wx/pdfencoding.h"
#include "wx/pdffontmanager.h"
#include "wx/pdffontdata.h"
#include "wx/pdffontdatacore.h"
#include "wx/pdffontdataopentype.h"
#include "wx/pdffontextended.h"
#include "wx/pdffontdatatruetype.h"
#include "wx/pdffontdatatype0.h"
#include "wx/pdffontdatatype1.h"
#include "wx/pdffontextended.h"
#include "wx/pdffontparsertruetype.h"
#include "wx/pdffontparsertype1.h"
#include "wx/pdfutility.h"

#if defined(__WXMSW__)
  #include <wx/msw/registry.h>
//  #include "wx/msw/private.h"
#elif defined(__WXGTK__)
  #include <fontconfig/fontconfig.h>

  // Define some FontConfig symbols if they are missing
  #ifndef FC_WEIGHT_BOOK
    #define FC_WEIGHT_BOOK 75
  #endif
  #ifndef FC_FULLNAME
    #define FC_FULLNAME "fullname"
  #endif
#elif defined(__WXMAC__)
  #include "wx/pdffontmacosx.h"
#else
#endif

// Include core font data
#include "pdfcorefontdata.inc"

// Include CJK font data
#include "pdfcjkfontdata.inc"

// wxPdfFontManager is a singleton.
// Critical sections are used to make access to it thread safe if necessary.
#if wxUSE_THREADS
static wxCriticalSection gs_csFontManager;
static wxCriticalSection gs_csFontData;
#endif

// To make reference counting and encoding conversion thread safe
// some methods of the wxFontData class use the critical section
// associated with the font manager.

wxMBConv* wxPdfFontData::ms_winEncoding = NULL;

wxMBConv*
wxPdfFontData::GetWinEncodingConv()
{
#if wxUSE_THREADS
  wxCriticalSectionLocker locker(gs_csFontData);
#endif
  if (ms_winEncoding == NULL)
  {
    static wxCSConv winEncoding(wxFONTENCODING_CP1252);
    ms_winEncoding = &winEncoding;
  }
  return ms_winEncoding;
}

int
wxPdfFontData::IncrementRefCount()
{
#if wxUSE_THREADS
  wxCriticalSectionLocker locker(gs_csFontData);
#endif
  return ++m_refCount;
}

// --- Font List

int
wxPdfFontData::DecrementRefCount()
{
#if wxUSE_THREADS
  wxCriticalSectionLocker locker(gs_csFontData);
#endif
  return --m_refCount;
}

class wxPdfFontListEntry
{
public:
  wxPdfFontListEntry(wxPdfFontData* fontData) : m_fontData(fontData)
  {
    if (m_fontData != NULL)
    {
      m_fontData->IncrementRefCount();
    }
  }

  ~wxPdfFontListEntry()
  {
    if (m_fontData != NULL && m_fontData->DecrementRefCount() == 0)
    {
      delete m_fontData;
    }
  }

  wxPdfFontListEntry(const wxPdfFontListEntry& p) : m_fontData(p.m_fontData)
  {
    if (m_fontData != NULL)
    {
      m_fontData->IncrementRefCount();
    }
  }

  wxPdfFontListEntry& operator=(const wxPdfFontListEntry& p)
  { // DO NOT CHANGE THE ORDER OF THESE STATEMENTS!
    // (This order properly handles self-assignment)
    // (This order also properly handles recursion)
    wxPdfFontData* const prevFontData = m_fontData;
    m_fontData = p.m_fontData;
    if (m_fontData != NULL)
    {
      m_fontData->IncrementRefCount();
    }
    if (prevFontData != NULL && prevFontData->DecrementRefCount() == 0)
    {
      delete prevFontData;
    }
    return *this;
  }

  wxPdfFontData* GetFontData() const
  {
    return m_fontData;
  }

  wxPdfFontData* operator->()
  {
    return m_fontData;
  }

  wxPdfFontData& operator*()
  {
    return *m_fontData;
  }

private:
  wxPdfFontData* m_fontData;
};

// --- Encoding checker

// Include codepage data
#include "pdfcodepagedata.inc"

// Class representing a font encoding checker
class WXDLLIMPEXP_PDFDOC wxPdfCodepageChecker : public wxPdfEncodingChecker
{
public:
  /// Default constructor
  wxPdfCodepageChecker(const wxString& encoding, int tableSize, const wxUniRangeDesc* cpTable)
  {
    m_encoding = encoding;
    m_tableSize = tableSize;
    m_cpTable = cpTable;
  }

  /// Destructor
  virtual ~wxPdfCodepageChecker()
  {
  }

  /// Get the name of the encoding
  /**
  * \return the name of the encoding
  */
  virtual bool IsIncluded(wxUint32 unicode) const
  {
    bool isIncluded = false;
    if (unicode < 0x00010000)
    {
      unsigned short code = unicode & 0x0000ffff;
      int lb = 0;
      int hb = m_tableSize - 1;
      int mid = (lb + hb) / 2;
      while (mid != lb)
      {
        if (code >= m_cpTable[mid].uni1)
        {
          lb = mid;
        }
        else
        {
          hb = mid;
        }
        mid = (lb + hb) / 2;
      }
      isIncluded = (code <= m_cpTable[mid].uni2);
    }
    return isIncluded;
  }

private:
  int                   m_tableSize;        ///< Size of the mapping table
  const wxUniRangeDesc* m_cpTable;          ///< Table for code page
};

// Class representing a font encoding checker
class WXDLLIMPEXP_PDFDOC wxPdfCjkChecker : public wxPdfEncodingChecker
{
public:
  /// Default constructor
  wxPdfCjkChecker(const wxString& encoding, const unsigned char* cjkTable)
  {
    m_encoding = encoding;
    m_cjkTable = cjkTable;
  }

  /// Destructor
  virtual ~wxPdfCjkChecker()
  {
  }

  /// Check whether a given Unicode character is included in the encoding
  /**
  * \return true if the Unicode character is included, false otherwise
  */
  virtual bool IsIncluded(wxUint32 unicode) const
  {
    bool isIncluded = false;
    if (unicode < 0x00010000)
  {
    int charPos = unicode / 8;
    unsigned char bitPos = 1 << (7 - (unicode % 8));
    isIncluded = ((m_cjkTable[charPos] & bitPos) != 0);
  }
  return isIncluded;
  }

private:
  const unsigned char* m_cjkTable;         ///< Table for CJK encodings
};

// --- Font Manager Base

WX_DEFINE_ARRAY_PTR(wxPdfFontListEntry*, wxPdfFontList);

/// Hashmap class for mapping font families
WX_DECLARE_STRING_HASH_MAP(wxArrayInt, wxPdfFontFamilyMap);

/// Hashmap class for mapping font names to font list entries
WX_DECLARE_STRING_HASH_MAP(int, wxPdfFontNameMap);

/// Hashmap class for mapping alias names to family names
WX_DECLARE_STRING_HASH_MAP(wxString, wxPdfFontAliasMap);

/// Hashmap class for mapping encodings
WX_DECLARE_STRING_HASH_MAP(wxPdfEncoding*, wxPdfEncodingMap);

/// Hashmap class for mapping encoding checkers
WX_DECLARE_STRING_HASH_MAP(wxPdfEncodingChecker*, wxPdfEncodingCheckerMap);

class wxPdfFontManagerBase
{
public:
  /// Default constructor
  wxPdfFontManagerBase();

  /// Default destructor
  ~wxPdfFontManagerBase();

  void AddSearchPath(const wxString& path);

  void AddSearchPath(const wxArrayString& pathArray);

  bool SetDefaultEmbed(bool embed);

  bool GetDefaultEmbed() const;

  bool SetDefaultSubset(bool subset);

  bool GetDefaultSubset() const;

  wxPdfFont RegisterFont(const wxString& fontFileName, const wxString& aliasName = wxEmptyString, int fontIndex = 0);

#if wxUSE_UNICODE
  wxPdfFont RegisterFont(const wxFont& font, const wxString& aliasName = wxEmptyString);

  wxPdfFont RegisterFont(const char* fontData, size_t fontDataSize, const wxString& aliasName = wxEmptyString);

  int RegisterFontCollection(const wxString& fontCollectionFileName);
#endif

  bool RegisterFontCJK(const wxString& family);

#if wxUSE_UNICODE
  int RegisterSystemFonts();

  int RegisterFontDirectory(const wxString& directory, bool recursive = false);
#endif

  wxPdfFont GetFont(const wxString& fontName, int fontStyle = wxPDF_FONTSTYLE_REGULAR) const;

  wxPdfFont GetFont(const wxString& fontName, const wxString& fontStyle) const;

  wxPdfFont GetFont(size_t fontIndex) const;

  wxPdfFont GetFontForWxFont(const wxFont& font);

  size_t GetFontCount() const;

  bool InitializeFontData(const wxPdfFont& font);

  bool RegisterEncoding(const wxPdfEncoding& encoding);

  const wxPdfEncoding* GetEncoding(const wxString& encodingName);

  bool FindFile(const wxString& fileName, wxString& fullFileName) const;

  static wxString ConvertStyleToString(int fontStyle);

  void SetEmbeddableFontReplacement(const wxString& fontFamily, const wxString& replacementFamily);

  wxString GetEmbeddableFontReplacement(const wxString& fontFamily) const;

  wxPdfFont GetEmbeddableFont(const wxPdfFont& font, int fontStyle, bool useBuiltInReplacements);

  wxPdfFont GetEmbeddableFont(const wxString& fontFamily, int fontStyle);

#if wxUSE_UNICODE
  wxPdfFont FindFallbackFont(wxUint32 unicodeChar, int fontStyle);
#endif

private:
#if wxUSE_UNICODE
#if defined(__WXGTK__)
  wxPdfFont FindFallbackFontFontconfig(wxUint32 unicodeChar, const wxString& chr, int fontStyle);
#else
  wxPdfFont FindFallbackFontByFamily(const wxString& chr, int fontStyle);
#endif
#endif

  void InitializeCoreFonts();

  /// Collect the replacement families to try for a font that cannot be embedded
  void AddReplacementCandidates(const wxString& fontFamily, wxArrayString& candidates, bool useBuiltInReplacements = true) const;

  /// Find an embeddable font of the given family, registering it from the system if necessary
  wxPdfFont FindEmbeddableFamilyMember(const wxString& fontFamily, int fontStyle);

  /// Locate a font family via the operating system and register it
  wxPdfFont RegisterSystemFontFamily(const wxString& fontFamily, int fontStyle);

#if wxUSE_UNICODE
  void InitializeCjkFonts();
#endif

  void InitializeEncodingChecker();

  bool RegisterEncoding(const wxString& encoding);

  void SetFontBaseEncoding(wxPdfFontData* fontData);

  bool RegisterFontCJK(const wxString& fontFileName, const wxString& fontStyle, const wxString& alias);

  wxPdfFontData* LoadFontFromXML(const wxString& fontFileName);

  bool IsRegistered(wxPdfFontData* fontData);

  bool AddFont(wxPdfFontData* fontData);

  bool AddFont(wxPdfFontData* fontData, wxPdfFont& font);

  wxPathList         m_searchPaths;

  wxPdfFontNameMap   m_fontNameMap;
  wxPdfFontFamilyMap m_fontFamilyMap;
  wxPdfFontAliasMap  m_fontAliasMap;
  wxPdfFontList      m_fontList;

  bool               m_defaultEmbed;
  bool               m_defaultSubset;

  /// User defined embeddable replacements, maps lower case family names to replacement families
  wxPdfFontAliasMap  m_embeddableReplacementMap;

  /// Fonts located via the operating system for wxFont objects whose face name
  /// denotes a standard font, maps "face name|style" (lower case) to the font
  std::map<wxString, wxPdfFont> m_systemFontForStandardFontMap;

  wxPdfEncodingMap*        m_encodingMap;
  wxPdfEncodingCheckerMap* m_encodingCheckerMap;

  /// Cache of FindFallbackFont() results: (style << 32 | code point) -> index in m_fontList, or -1
  std::map<wxUint64, int>  m_fallbackCache;
};

wxPdfFontManagerBase::wxPdfFontManagerBase()
{
  m_defaultEmbed = true;
  m_defaultSubset = true;
  {
    // Since InitializeCoreFonts uses locking, too, it is necessary
    // to create a new context, thus locking only the access of the
    // search path member.
#if wxUSE_THREADS
    wxCriticalSectionLocker locker(gs_csFontManager);
#endif
    m_searchPaths.Add(wxS("fonts"));
    m_searchPaths.AddEnvList(wxS("WXPDF_FONTPATH"));
  }
  m_encodingMap = new wxPdfEncodingMap();
  m_encodingCheckerMap = new wxPdfEncodingCheckerMap();
  InitializeEncodingChecker();
  InitializeCoreFonts();
#if wxUSE_UNICODE
  InitializeCjkFonts();
#endif
}

wxPdfFontManagerBase::~wxPdfFontManagerBase()
{
#if wxUSE_THREADS
  wxCriticalSectionLocker locker(gs_csFontManager);
#endif
  m_fontNameMap.clear();
  m_fontFamilyMap.clear();
  m_fontAliasMap.clear();
  size_t n = m_fontList.GetCount();
  size_t j;
  for (j = 0; j < n; ++j)
  {
    delete m_fontList[j];
  }
  m_fontList.clear();

  wxPdfEncodingMap::iterator encoding;
  for (encoding = m_encodingMap->begin();
       encoding != m_encodingMap->end(); ++encoding)
  {
    wxPdfEncoding* foundEncoding = encoding->second;
    delete foundEncoding;
  }
  delete m_encodingMap;

  wxPdfEncodingCheckerMap::iterator checker;
  for (checker = m_encodingCheckerMap->begin();
       checker != m_encodingCheckerMap->end(); ++checker)
  {
    delete checker->second;
  }
  delete m_encodingCheckerMap;
}

void
wxPdfFontManagerBase::AddSearchPath(const wxString& path)
{
#if wxUSE_THREADS
  wxCriticalSectionLocker locker(gs_csFontManager);
#endif
  m_searchPaths.Add(path);
}

void
wxPdfFontManagerBase::AddSearchPath(const wxArrayString& pathArray)
{
#if wxUSE_THREADS
  wxCriticalSectionLocker locker(gs_csFontManager);
#endif
  m_searchPaths.Add(pathArray);
}

bool
wxPdfFontManagerBase::FindFile(const wxString& fileName, wxString& fullFileName) const
{
  bool ok = false;
  wxFileName myFileName(fileName);
  fullFileName = wxEmptyString;
  if (myFileName.IsOk())
  {
    if (myFileName.IsRelative())
    {
      // Check whether the file is relative to the current working directory
      if (!(myFileName.MakeAbsolute() && myFileName.FileExists()))
      {
        // File not found, search in given search paths
#if wxUSE_THREADS
        wxCriticalSectionLocker locker(gs_csFontManager);
#endif
        wxString foundFileName = m_searchPaths.FindAbsoluteValidPath(fileName);
        if (!foundFileName.IsEmpty())
        {
          myFileName.Assign(foundFileName);
        }
      }
    }
    if (myFileName.FileExists() && myFileName.IsFileReadable())
    {
      // File exists and is accessible
      fullFileName = myFileName.GetFullPath();
      ok = true;
    }
    else
    {
      wxLogDebug(wxString(wxS("wxPdfFontManagerBase::FindFile: ")) +
                 wxString::Format(_("File '%s' does not exist."), fileName.c_str()));
    }
  }
  else
  {
    wxLogDebug(wxString(wxS("wxPdfFontManagerBase::FindFile: ")) +
               wxString::Format(_("File name '%s' is invalid."), fileName.c_str()));
  }
  return ok;
}

bool
wxPdfFontManagerBase::SetDefaultEmbed(bool embed)
{
#if wxUSE_THREADS
  wxCriticalSectionLocker locker(gs_csFontManager);
#endif
  bool previous = m_defaultEmbed;
  m_defaultEmbed = embed;
  return previous;
}

bool
wxPdfFontManagerBase::GetDefaultEmbed() const
{
#if wxUSE_THREADS
  wxCriticalSectionLocker locker(gs_csFontManager);
#endif
  return m_defaultEmbed;
}

bool
wxPdfFontManagerBase::SetDefaultSubset(bool subset)
{
#if wxUSE_THREADS
  wxCriticalSectionLocker locker(gs_csFontManager);
#endif
  bool previous = m_defaultSubset;
  m_defaultSubset = subset;
  return previous;
}

bool
wxPdfFontManagerBase::GetDefaultSubset() const
{
#if wxUSE_THREADS
  wxCriticalSectionLocker locker(gs_csFontManager);
#endif
  return m_defaultSubset;
}

wxPdfFont
wxPdfFontManagerBase::RegisterFont(const wxString& fontFileName, const wxString& aliasName, int fontIndex)
{
#if !wxUSE_UNICODE
  wxUnusedVar(fontIndex);
#endif
  wxPdfFont font;
  wxString fullFontFileName;
  if (FindFile(fontFileName, fullFontFileName))
  {
    wxFileName fileName(fullFontFileName);
    wxString ext = fileName.GetExt().Lower();
    if (ext.IsSameAs(wxS("ttf")) || ext.IsSameAs(wxS("otf")) || ext.IsSameAs(wxS("ttc")) ||
        ext.IsSameAs(wxS("woff")) || ext.IsSameAs(wxS("woff2")))
    {
#if wxUSE_UNICODE
      // TrueType font, OpenType font, or TrueType collection
      wxPdfFontParserTrueType fontParser;
      wxPdfFontData* fontData = fontParser.IdentifyFont(fileName.GetFullPath(), fontIndex);
      if (fontData != NULL)
      {
        fontData->SetAlias(aliasName);
        if (!AddFont(fontData, font))
        {
          delete fontData;
          wxLogDebug(wxString(wxS("wxPdfFontManagerBase::RegisterFont: ")) +
                     wxString::Format(_("Font file '%s' already registered."), fontFileName.c_str()));
        }
      }
#else
      wxLogError(wxString(wxS("wxPdfFontManagerBase::RegisterFont: ")) +
                 wxString::Format(_("Format of font file '%s' not supported."), fontFileName.c_str()));
#endif
    }
    else if (/* ext.IsSameAs(wxS("pfa")) || */ ext.IsSameAs(wxS("pfb")) || ext.IsEmpty())
    {
      // TODO: allow Type1 fonts in PFA format (this requires encoding the binary section)
#if wxUSE_UNICODE
      // Type1 font
      wxPdfFontParserType1 fontParser;
      wxPdfFontData* fontData = fontParser.IdentifyFont(fileName.GetFullPath(), fontIndex);
      if (fontData != NULL)
      {
        fontData->SetAlias(aliasName);
        SetFontBaseEncoding(fontData);
        if (!AddFont(fontData, font))
        {
          delete fontData;
          wxLogDebug(wxString(wxS("wxPdfFontManagerBase::RegisterFont: ")) +
                     wxString::Format(_("Font file '%s' already registered."), fontFileName.c_str()));
        }
      }
#else
      wxLogError(wxString(wxS("wxPdfFontManagerBase::RegisterFont: ")) +
                 wxString::Format(_("Format of font file '%s' not supported."), fontFileName.c_str()));
#endif
    }
    else if (ext.IsSameAs(wxS("xml")))
    {
      // wxPdfDocument font description file
      wxPdfFontData* fontData = LoadFontFromXML(fullFontFileName);
      if (fontData != NULL)
      {
        fontData->SetAlias(aliasName);
        SetFontBaseEncoding(fontData);
        if (!AddFont(fontData, font))
        {
          delete fontData;
          wxLogDebug(wxString(wxS("wxPdfFontManagerBase::RegisterFont: ")) +
                     wxString::Format(_("Font file '%s' already registered."), fontFileName.c_str()));
        }
      }
    }
    else
    {
      wxLogError(wxString(wxS("wxPdfFontManagerBase::RegisterFont: ")) +
                 wxString::Format(_("Format of font file '%s' not supported."), fontFileName.c_str()));
    }
  }
  else
  {
    wxLogError(wxString(wxS("wxPdfFontManagerBase::RegisterFont: ")) +
               wxString::Format(_("Font file '%s' does not exist or is not readable."), fontFileName.c_str()));
  }
  return font;
}

#if wxUSE_UNICODE
wxPdfFont
wxPdfFontManagerBase::RegisterFont(const wxFont& font, const wxString& aliasName)
{
  wxPdfFont regFont;
#if defined(__WXMSW__)
  wxPdfFontParserTrueType fontParser;
  wxPdfFontData* fontData = fontParser.IdentifyFont(font);
  if (fontData != NULL)
  {
    fontData->SetAlias(aliasName);
    if (!AddFont(fontData, regFont))
    {
      delete fontData;
      if (!font.GetFaceName().StartsWith(wxS(".")))
      {
        wxLogDebug(wxString(wxS("wxPdfFontManagerBase::RegisterFont: ")) +
                   wxString::Format(_("wxFont '%s' already registered."), font.GetFaceName().c_str()));
      }
    }
  }
#elif defined(__WXGTK__)
#if 0
  // TODO: Do we need to load the fontconfig library?
  FcConfig* fc = FcInitLoadConfigAndFonts();
  if (fc == NULL)
  {
    wxLogError(wxString(wxS("wxPdfFontManagerBase::RegisterFont: ")) +
               wxString(_("FontConfig init failed.")));
    return 0;
  }
#endif

  wxString fontFileName = wxEmptyString;
  int fontFileIndex = 0;
  int slant = -1;
  int weight = -1;
  int width = -1;
  wxString fontDesc = font.GetNativeFontInfoUserDesc();
  wxString faceName = font.GetFaceName();
  const wxScopedCharBuffer faceNameBuffer = faceName.ToUTF8();
  const char* fontFamily = faceNameBuffer;

  // Check font slant
  if (fontDesc.Find(wxS("Oblique")) != wxNOT_FOUND)
    slant = FC_SLANT_OBLIQUE;
  else if (fontDesc.Find(wxS("Italic")) != wxNOT_FOUND)
    slant = FC_SLANT_ITALIC;
  else
    slant = FC_SLANT_ROMAN;

  // Check font weight
  if (fontDesc.Find(wxS("Book")) != wxNOT_FOUND)
    weight = FC_WEIGHT_BOOK;
  else if (fontDesc.Find(wxS("Medium")) != wxNOT_FOUND)
    weight = FC_WEIGHT_MEDIUM;
#ifdef FC_WEIGHT_ULTRALIGHT
  else if (fontDesc.Find(wxS("Ultra-Light")) != wxNOT_FOUND)
    weight = FC_WEIGHT_ULTRALIGHT;
#endif
  else if (fontDesc.Find(wxS("Light")) != wxNOT_FOUND)
    weight = FC_WEIGHT_LIGHT;
  else if (fontDesc.Find(wxS("Semi-Bold")) != wxNOT_FOUND)
    weight = FC_WEIGHT_DEMIBOLD;
#ifdef FC_WEIGHT_ULTRABOLD
  else if (fontDesc.Find(wxS("Ultra-Bold")) != wxNOT_FOUND)
    weight = FC_WEIGHT_ULTRABOLD;
#endif
  else if (fontDesc.Find(wxS("Bold")) != wxNOT_FOUND)
    weight = FC_WEIGHT_BOLD;
  else if (fontDesc.Find(wxS("Heavy")) != wxNOT_FOUND)
    weight = FC_WEIGHT_BLACK;
  else
    weight = FC_WEIGHT_NORMAL;

  // Check font width
  if (fontDesc.Find(wxS("Ultra-Condensed")) != wxNOT_FOUND)
    width = FC_WIDTH_ULTRACONDENSED;
  else if (fontDesc.Find(wxS("Extra-Condensed")) != wxNOT_FOUND)
    width = FC_WIDTH_EXTRACONDENSED;
  else if (fontDesc.Find(wxS("Semi-Condensed")) != wxNOT_FOUND)
    width = FC_WIDTH_SEMICONDENSED;
  else if (fontDesc.Find(wxS("Condensed")) != wxNOT_FOUND)
    width = FC_WIDTH_CONDENSED;
  else if (fontDesc.Find(wxS("Ultra-Expanded")) != wxNOT_FOUND)
    width = FC_WIDTH_ULTRAEXPANDED;
  else if (fontDesc.Find(wxS("Extra-Expanded")) != wxNOT_FOUND)
    width = FC_WIDTH_EXTRAEXPANDED;
  else if (fontDesc.Find(wxS("Semi-Expanded")) != wxNOT_FOUND)
    width = FC_WIDTH_SEMIEXPANDED;
  else if (fontDesc.Find(wxS("Expanded")) != wxNOT_FOUND)
    width = FC_WIDTH_EXPANDED;
  else
    width = FC_WIDTH_NORMAL;

  FcResult res;
  FcPattern* matchPattern;
  matchPattern = FcPatternBuild(NULL,
                                FC_FAMILY, FcTypeString, (FcChar8*) fontFamily,
                                NULL);
  if (slant != -1)
    FcPatternAddInteger(matchPattern, FC_SLANT, slant);
  if (weight != -1)
    FcPatternAddInteger(matchPattern, FC_WEIGHT, weight);
  if (width != -1)
    FcPatternAddInteger(matchPattern, FC_WIDTH, width);

  FcConfigSubstitute (NULL, matchPattern, FcMatchPattern);
  FcDefaultSubstitute (matchPattern);

  FcPattern* resultPattern = FcFontMatch (NULL, matchPattern, &res);
  if (resultPattern)
  {
    FcChar8* fileName;
    int id = 0;
    if (FcPatternGetString (resultPattern, FC_FILE, 0, &fileName) == FcResultMatch)
    {
      fontFileName = wxString::FromUTF8((char*) fileName);
    }
    else
    {
    }
    if (FcPatternGetInteger (resultPattern, FC_INDEX, 0, &id) == FcResultMatch)
    {
      fontFileIndex = id;
    }
    FcPatternDestroy (resultPattern);
  }
  FcPatternDestroy (matchPattern);

  if (!fontFileName.IsEmpty())
  {
    regFont = RegisterFont(fontFileName, aliasName, fontFileIndex);
  }
  else
  {
    wxLogWarning(wxString(wxS("wxPdfFontManagerBase::RegisterFont: ")) +
                 wxString::Format(_("Font file name not found for wxFont '%s'."), fontDesc.c_str()));
  }
#elif defined(__WXMAC__)
#if wxPDFMACOSX_HAS_CORE_TEXT
  wxPdfFontParserTrueType fontParser;
  wxPdfFontData* fontData = fontParser.IdentifyFont(font);
  if (fontData != NULL)
  {
    fontData->SetAlias(aliasName);
    if (!AddFont(fontData, regFont))
    {
      delete fontData;
      if (!font.GetFaceName().StartsWith(wxS(".")))
      {
        wxLogDebug(wxString(wxS("wxPdfFontManagerBase::RegisterFont: ")) +
                   wxString::Format(_("wxFont '%s' already registered."), font.GetFaceName().c_str()));
      }
    }
  }
#elif wxPDFMACOSX_HAS_ATSU_TEXT
  wxString fontFileName = wxEmptyString;

#if wxOSX_USE_ATSU_TEXT
  wxUint32 atsuFontID = font.MacGetATSUFontID();
#endif

  FSSpec fileSpecification;
  FSRef fileReference;
  if (::ATSFontGetFileSpecification(::FMGetATSFontRefFromFont(atsuFontID), &fileSpecification) == noErr)
  {
    if (::FSpMakeFSRef(&fileSpecification, &fileReference) == noErr)
    {
      fontFileName = wxMacFSRefToPath(&fileReference);
    }
  }

  if (!fontFileName.IsEmpty())
  {
    regFont = RegisterFont(fontFileName, aliasName, 0);
  }
  else
  {
    wxString fontDesc = font.GetNativeFontInfoUserDesc();
    wxLogWarning(wxString(wxS("wxPdfFontManagerBase::RegisterFont: ")) +
                 wxString::Format(_("Font file name not found for wxFont '%s'."), fontDesc.c_str()));
  }
#else
  wxLogError(wxString(wxS("wxPdfFontManagerBase::RegisterFont: ")) +
             wxString(_("Method 'RegisterFont' for wxFont instances is not available for platform WXMAC.")));
#endif
#else
  wxLogError(wxString(wxS("wxPdfFontManagerBase::RegisterFont: ")) +
             wxString(_("Method 'RegisterFont' for wxFont instances is not available for your platform.")));
#endif
  return regFont;
}

wxPdfFont
wxPdfFontManagerBase::RegisterFont(const char* fontBuffer, size_t fontBufferSize, const wxString& aliasName)
{
  wxPdfFont regFont;
  wxPdfFontParserTrueType fontParser;
  wxPdfFontData* fontData = fontParser.IdentifyFont(fontBuffer, fontBufferSize);
  if (fontData)
  {
    fontData->SetAlias(aliasName);
    if (!AddFont(fontData, regFont))
    {
      wxLogDebug(wxString(wxS("wxPdfFontManagerBase::RegisterFont: ")) +
                 wxString::Format(_("wxFont '%s' already registered."), fontData->GetName().c_str()));
      delete fontData;
    }
  }
  return regFont;
}

int
wxPdfFontManagerBase::RegisterFontCollection(const wxString& fontCollectionFileName)
{
  int count = 0;
  wxString fullFontCollectionFileName;
  if (FindFile(fontCollectionFileName, fullFontCollectionFileName))
  {
    wxFileName fileName(fullFontCollectionFileName);
    if (fileName.IsOk() && fileName.GetExt().Lower().IsSameAs(wxS("ttc")))
    {
      wxPdfFontParserTrueType fontParser;
      int fontCount = fontParser.GetCollectionFontCount(fullFontCollectionFileName);
      int j;
      for (j = 0; j < fontCount; ++j)
      {
        wxPdfFont registeredFont = RegisterFont(fileName.GetFullPath(), wxEmptyString, j);
        if (registeredFont.IsValid())
        {
          ++count;
        }
      }
    }
    else
    {
      wxLogWarning(wxString(wxS("wxPdfFontManagerBase::RegisterFontCollection: ")) +
                   wxString::Format(_("Font collection file '%s' has not the file extension '.ttc'."), fontCollectionFileName.c_str()));
    }
  }
  else
  {
    wxLogError(wxString(wxS("wxPdfFontManagerBase::RegisterFontCollection: ")) +
               wxString::Format(_("Font collection file '%s' does not exist or is not readable."), fontCollectionFileName.c_str()));
  }
  return count;
}
#endif

bool
wxPdfFontManagerBase::RegisterFontCJK(const wxString& family)
{
  bool ok = false;
  wxPdfFontFamilyMap::const_iterator familyIter = m_fontFamilyMap.find(family.Lower());
  if (familyIter == m_fontFamilyMap.end())
  {
    wxString fontFileName = family.Lower() + wxString(wxS(".xml"));
    wxString fullFontFileName;
    if (FindFile(fontFileName, fullFontFileName))
    {
      ok = RegisterFontCJK(fullFontFileName, wxS(""), family);
      if (ok)
      {
        // Add all available styles (bold, italic and bold-italic)
        // For all styles the same font metric file is used.
        RegisterFontCJK(fullFontFileName, wxS(",Bold"), family);
        RegisterFontCJK(fullFontFileName, wxS(",Italic"), family);
        RegisterFontCJK(fullFontFileName, wxS(",BoldItalic"), family);
      }
    }
    else
    {
      wxLogError(wxString(wxS("wxPdfFontManagerBase::RegisterFontCJK: ")) +
                 wxString::Format(_("CJK Font file '%s' for CJK family '%s' does not exist or is not readable."), fontFileName.c_str(), family.c_str()));
    }
  }
  else
  {
    wxLogDebug(wxString(wxS("wxPdfFontManagerBase::RegisterFontCJK: ")) +
               wxString::Format(_("CJK family '%s' already registered."), family.c_str()));
    ok = true;
  }
  return ok;
}

#if wxUSE_UNICODE
int
wxPdfFontManagerBase::RegisterSystemFonts()
{
  int count = 0;
#if defined(__WXMSW__)
  wxString strFont;
  if (wxGetOsVersion() == wxOS_WINDOWS_NT)
  {
    strFont = wxS("HKEY_LOCAL_MACHINE\\Software\\Microsoft\\Windows NT\\CurrentVersion\\Fonts");
  }
  else
  {
    strFont = wxS("HKEY_LOCAL_MACHINE\\Software\\Microsoft\\Windows\\CurrentVersion\\Fonts");
  }

  wxRegKey* fontRegKey = new wxRegKey(strFont);
  fontRegKey->Open(wxRegKey::Read);
  // Retrieve the number of SubKeys and enumerate them
  size_t nSubKeys = 0, nMaxKeyLen = 0;
  size_t nValues = 0, nMaxValueLen = 0;
  fontRegKey->GetKeyInfo(&nSubKeys, &nMaxKeyLen, &nValues, &nMaxValueLen);
  wxString fontDirectory = wxGetOSDirectory();
  if (!wxEndsWithPathSeparator(fontDirectory))
  {
    fontDirectory += wxS("\\");
  }
  fontDirectory += wxS("Fonts\\");
  wxString strValueName;
  wxString strValueData;
  wxString fontFileName;
  long nIndex;
  fontRegKey->GetFirstValue(strValueName, nIndex);
  size_t i;
  for (i = 0; i < nValues; ++i)
  {
    // suppress possible error messages
    wxLogNull nolog;

    fontRegKey->QueryValue(strValueName, fontFileName);
    if (fontFileName.Find(wxS('\\')) == wxNOT_FOUND)
    {
      fontFileName.Prepend(fontDirectory);
    }
    if (fontFileName.Lower().EndsWith(wxS(".ttc")))
    {
      count += RegisterFontCollection(fontFileName);
    }
    else
    {
      wxPdfFont registeredFont = RegisterFont(fontFileName);
      if (registeredFont.IsValid())
      {
        ++count;
      }
    }
    fontRegKey->GetNextValue(strValueName, nIndex);
  }
  fontRegKey->Close();
  delete fontRegKey;
#elif defined(__WXGTK__)
#if 0
  // TODO: Do we need to load the fontconfig library?
  FcConfig* fc = FcInitLoadConfigAndFonts();
  if (fc == NULL)
  {
    wxLogError(wxString(wxS("wxPdfFontManagerBase::RegisterSystemFonts: ")) +
               wxString(_("FontConfig init failed.")));
    return 0;
  }
#endif
  FcPattern* pat = FcPatternBuild(NULL,
                                  FC_OUTLINE, FcTypeBool, 1,
                                  FC_SCALABLE, FcTypeBool, 1,
                                  NULL);
  FcObjectSet* os = FcObjectSetBuild (FC_FAMILY,
                                      FC_STYLE,
                                      FC_FULLNAME,
                                      FC_FILE,
                                      FC_INDEX,
                                      NULL);
  // TODO: Add FC_OUTLINE, FC_WEIGHT, FC_SLANT ?
  FcFontSet* fs = FcFontList(0, pat, os);
  FcObjectSetDestroy(os);
  FcPatternDestroy(pat);
  if (fs != NULL)
  {
    int j;
    for (j = 0; j < fs->nfont; ++j)
    {
      FcChar8* file;
      if (FcPatternGetString(fs->fonts[j], FC_FILE, 0, &file) == FcResultMatch)
      {
        int fontFileIndex = 0;
        int id = 0;
        if (FcPatternGetInteger (fs->fonts[j], FC_INDEX, 0, &id) == FcResultMatch)
        {
          fontFileIndex = id;
        }
        wxString fontFileName = wxString::FromUTF8((char*) file);
        wxPdfFont registeredFont = RegisterFont(fontFileName, wxEmptyString, fontFileIndex);
        if (registeredFont.IsValid())
        {
          ++count;
        }
      }
    }
    FcFontSetDestroy(fs);
  }
#elif defined(__WXMAC__)
  count += RegisterFontDirectory(wxS("/System/Library/Fonts"));
  count += RegisterFontDirectory(wxS("/Library/Fonts"));
#else
  wxLogWarning(wxString(wxS("wxPdfFontManagerBase::RegisterSystemFonts: ")) +
               wxString(_("Method is not available for your platform.")));
#endif
  return count;
}

class wxPdfFontDirTraverser : public wxDirTraverser
{
public:
  wxPdfFontDirTraverser(wxPdfFontManagerBase* fontManager)
    : m_fontManager(fontManager), m_count(0)
  {
  }

  virtual wxDirTraverseResult OnFile(const wxString& fileName)
  {
    wxFileName fontFileName(fileName);
    wxString ext = fontFileName.GetExt().Lower();
    if (ext.IsSameAs(wxS("ttf")) || ext.IsSameAs(wxS("otf")) ||
        /* ext.IsSameAs(wxS("pfa")) || */ ext.IsSameAs(wxS("pfb")))
    {
      wxPdfFont registeredFont = m_fontManager->RegisterFont(fontFileName.GetFullPath());
      if (registeredFont.IsValid())
      {
        ++m_count;
      }
    }
    else if (ext.IsSameAs(wxS("ttc")))
    {
      m_count += m_fontManager->RegisterFontCollection(fontFileName.GetFullPath());
    }
    return wxDIR_CONTINUE;
  }

  virtual wxDirTraverseResult OnDir(const wxString& WXUNUSED(dirname))
  {
    return wxDIR_CONTINUE;
  }

  int GetCount() const
  {
    return m_count;
  }

private:
  wxPdfFontManagerBase* m_fontManager;
  int                   m_count;
};

int
wxPdfFontManagerBase::RegisterFontDirectory(const wxString& directory, bool recursive)
{
  int count = 0;
  if (wxDir::Exists(directory))
  {
    wxDir fontDir(directory);
    if (fontDir.IsOpened())
    {
      wxPdfFontDirTraverser fontDirTraverser(this);
      int flags = (recursive) ? wxDIR_FILES | wxDIR_DIRS : wxDIR_FILES;
      fontDir.Traverse(fontDirTraverser, wxEmptyString, flags);
      count = fontDirTraverser.GetCount();
    }
    else
    {
      wxLogWarning(wxString(wxS("wxPdfFontManagerBase::RegisterFontDirectory: ")) +
                   wxString::Format(_("Directory '%s' could not be opened."),directory.c_str()));
    }
  }
  else
  {
    wxLogWarning(wxString(wxS("wxPdfFontManagerBase::RegisterFontDirectory: ")) +
                 wxString::Format(_("Directory '%s' does not exist."),directory.c_str()));
  }
  return count;
}
#endif

#if wxUSE_UNICODE

// Converts a Unicode code point into a wxString, taking into account that
// wxString uses UTF-16 on platforms with a 16 bit wchar_t (wxMSW).
static wxString
CodePointToString(wxUint32 unicodeChar)
{
  wxString chr;
#if SIZEOF_WCHAR_T == 2
  if (unicodeChar > 0xFFFF)
  {
    wchar_t pair[2];
    pair[0] = (wchar_t) (0xD800 + ((unicodeChar - 0x10000) >> 10));
    pair[1] = (wchar_t) (0xDC00 + ((unicodeChar - 0x10000) & 0x3FF));
    chr = wxString(pair, 2);
  }
  else
#endif
  {
    chr = wxString(wxUniChar(unicodeChar));
  }
  return chr;
}

wxPdfFont
wxPdfFontManagerBase::FindFallbackFont(wxUint32 unicodeChar, int fontStyle)
{
  const int style = fontStyle & (wxPDF_FONTSTYLE_BOLDITALIC | wxPDF_FONTSTYLE_WEIGHT_MASK);
  const wxUint64 cacheKey = (((wxUint64) (wxUint32) style) << 32) | unicodeChar;
  int cachedIndex = -2; // -2: not cached, -1: cached negative result
  {
#if wxUSE_THREADS
    wxCriticalSectionLocker locker(gs_csFontManager);
#endif
    std::map<wxUint64, int>::const_iterator cached = m_fallbackCache.find(cacheKey);
    if (cached != m_fallbackCache.end())
    {
      cachedIndex = cached->second;
    }
  }
  if (cachedIndex == -1)
  {
    return wxPdfFont();
  }
  if (cachedIndex >= 0)
  {
    wxPdfFont font = GetFont((size_t) cachedIndex);
    font.SetEmbed(m_defaultEmbed);
    font.SetSubset(m_defaultSubset);
    return font;
  }

  const wxString chr = CodePointToString(unicodeChar);
  wxPdfFont found;
  {
    // Searching involves trying fonts that may turn out to be unsuitable or
    // broken; such failures are expected and must not bother the user.
    wxLogNull noLog;
#if defined(__WXGTK__)
    // fontconfig knows all installed fonts and their coverage
    found = FindFallbackFontFontconfig(unicodeChar, chr, style);
#else
    found = FindFallbackFontByFamily(chr, style);
#endif
  }

  int foundIndex = -1;
  {
#if wxUSE_THREADS
    wxCriticalSectionLocker locker(gs_csFontManager);
#endif
    if (found.IsValid())
    {
      wxPdfFontNameMap::const_iterator fontIter = m_fontNameMap.find(found.GetName().Lower());
      if (fontIter != m_fontNameMap.end())
      {
        foundIndex = (int) fontIter->second;
      }
    }
    m_fallbackCache[cacheKey] = foundIndex;
  }
  if (found.IsValid())
  {
    found.SetEmbed(m_defaultEmbed);
    found.SetSubset(m_defaultSubset);
  }
  return found;
}

#if defined(__WXGTK__)
wxPdfFont
wxPdfFontManagerBase::FindFallbackFontFontconfig(wxUint32 unicodeChar, const wxString& chr, int fontStyle)
{
  wxPdfFont found;

  // Map the requested style to fontconfig's slant and weight values
  int slant = (fontStyle & wxPDF_FONTSTYLE_ITALIC) ? FC_SLANT_ITALIC : FC_SLANT_ROMAN;
  int weight = FC_WEIGHT_NORMAL;
  if (fontStyle & wxPDF_FONTSTYLE_THIN)            weight = FC_WEIGHT_THIN;
  else if (fontStyle & wxPDF_FONTSTYLE_EXTRALIGHT) weight = FC_WEIGHT_EXTRALIGHT;
  else if (fontStyle & wxPDF_FONTSTYLE_LIGHT)      weight = FC_WEIGHT_LIGHT;
  else if (fontStyle & wxPDF_FONTSTYLE_MEDIUM)     weight = FC_WEIGHT_MEDIUM;
  else if (fontStyle & wxPDF_FONTSTYLE_SEMIBOLD)   weight = FC_WEIGHT_DEMIBOLD;
  else if (fontStyle & wxPDF_FONTSTYLE_EXTRABOLD)  weight = FC_WEIGHT_EXTRABOLD;
  else if (fontStyle & wxPDF_FONTSTYLE_HEAVY)      weight = FC_WEIGHT_BLACK;
  else if (fontStyle & wxPDF_FONTSTYLE_EXTRAHEAVY) weight = FC_WEIGHT_BLACK;
  else if (fontStyle & wxPDF_FONTSTYLE_BOLD)       weight = FC_WEIGHT_BOLD;

  // Ask fontconfig for the installed fonts ordered by how well they match a
  // font containing the character in the requested style. This is the same
  // mechanism Pango (and thus wxGTK) uses to find a font for missing glyphs.
  FcCharSet* charSet = FcCharSetCreate();
  FcCharSetAddChar(charSet, (FcChar32) unicodeChar);
  FcPattern* pattern = FcPatternCreate();
  FcPatternAddCharSet(pattern, FC_CHARSET, charSet);
  FcPatternAddBool(pattern, FC_SCALABLE, FcTrue);
  FcPatternAddInteger(pattern, FC_SLANT, slant);
  FcPatternAddInteger(pattern, FC_WEIGHT, weight);
  FcConfigSubstitute(NULL, pattern, FcMatchPattern);
  FcDefaultSubstitute(pattern);

  FcResult result;
  FcFontSet* fontSet = FcFontSort(NULL, pattern, FcTrue, NULL, &result);
  if (fontSet != NULL)
  {
    // The sorted list contains all fonts; only the first few that actually
    // contain the character are worth registering and checking.
    int tries = 0;
    for (int j = 0; j < fontSet->nfont && tries < 5 && !found.IsValid(); ++j)
    {
      FcPattern* candidate = fontSet->fonts[j];
      FcCharSet* candidateCharSet = NULL;
      if (FcPatternGetCharSet(candidate, FC_CHARSET, 0, &candidateCharSet) != FcResultMatch ||
          !FcCharSetHasChar(candidateCharSet, (FcChar32) unicodeChar))
      {
        continue;
      }
#ifdef FC_COLOR
      // Colour (bitmap) fonts like emoji fonts can't be embedded as outline fonts
      FcBool isColour = FcFalse;
      if (FcPatternGetBool(candidate, FC_COLOR, 0, &isColour) == FcResultMatch && isColour)
      {
        continue;
      }
#endif
      FcChar8* file = NULL;
      if (FcPatternGetString(candidate, FC_FILE, 0, &file) != FcResultMatch)
      {
        continue;
      }
      wxString fileName = wxString::FromUTF8((const char*) file);
      wxString ext = wxFileName(fileName).GetExt().Lower();
      if (!ext.IsSameAs(wxS("ttf")) && !ext.IsSameAs(wxS("otf")) && !ext.IsSameAs(wxS("ttc")))
      {
        continue;
      }
      int fontIndex = 0;
      if (FcPatternGetInteger(candidate, FC_INDEX, 0, &fontIndex) != FcResultMatch)
      {
        fontIndex = 0;
      }

      ++tries;
      wxPdfFont font = RegisterFont(fileName, wxEmptyString, fontIndex);
      if (font.IsValid() && InitializeFontData(font) && wxPdfFontExtended(font).CanShow(chr))
      {
        found = font;
      }
    }
    FcFontSetDestroy(fontSet);
  }
  FcPatternDestroy(pattern);
  FcCharSetDestroy(charSet);
  return found;
}
#else // !__WXGTK__

wxPdfFont
wxPdfFontManagerBase::FindFallbackFontByFamily(const wxString& chr, int fontStyle)
{
  wxPdfFont found;
#if wxUSE_FONTENUM
  // Platforms without fontconfig have no simple API to ask for "a font containing
  // this character", so a list of well-known font families with a large Unicode
  // coverage (Greek, mathematical symbols, ...) is tried instead, in this order.
  // Most of them are preinstalled on the respective platform.
  // Plain ASCII literals: wxS() is a narrow literal in some wxWidgets builds
  // (MSYS2's wxWidgets 3.4) and a wide one in others, so it can't fill a
  // wxChar array portably.
  static const char* const fallbackFamilies[] =
  {
#if defined(__WXMSW__)
    "Segoe UI", "Cambria Math", "Segoe UI Symbol", "Arial Unicode MS",
    "Segoe UI Historic", "Nirmala UI", "Microsoft YaHei", "Yu Gothic",
    "Malgun Gothic", "Ebrima", "Gadugi", "Leelawadee UI",
#elif defined(__WXMAC__)
    "Helvetica Neue", "Lucida Grande", "STIX Two Math", "Apple Symbols",
    "Arial Unicode MS", "Menlo", "PingFang SC", "Hiragino Sans",
    "Apple SD Gothic Neo",
#endif
    "DejaVu Sans", "Noto Sans", "Noto Sans Math", "Noto Sans Symbols",
    "Noto Sans Symbols 2", "FreeSerif", "STIX Two Math", "Symbola",
    NULL
  };

  const bool bold = (fontStyle & wxPDF_FONTSTYLE_BOLD) != 0;
  const bool italic = (fontStyle & wxPDF_FONTSTYLE_ITALIC) != 0;
  for (int j = 0; fallbackFamilies[j] != NULL && !found.IsValid(); ++j)
  {
    const wxString family = wxString::FromAscii(fallbackFamilies[j]);
    if (!wxFontEnumerator::IsValidFacename(family))
    {
      continue;
    }
    // Prefer a font that is already registered, e.g. by RegisterSystemFonts()
    wxPdfFont font = GetFont(family, fontStyle);
    if (!font.IsValid())
    {
      wxFont wxfont(wxFontInfo(12).FaceName(family).Bold(bold).Italic(italic));
      if (wxfont.IsOk())
      {
        font = RegisterFont(wxfont, wxEmptyString);
      }
    }
    if (font.IsValid() && InitializeFontData(font) && wxPdfFontExtended(font).CanShow(chr))
    {
      found = font;
    }
  }
#else
  wxUnusedVar(chr);
  wxUnusedVar(fontStyle);
#endif
  return found;
}
#endif // __WXGTK__

#endif // wxUSE_UNICODE

wxPdfFont
wxPdfFontManagerBase::GetFont(const wxString& fontName, int fontStyle) const
{
#if wxUSE_THREADS
  wxCriticalSectionLocker locker(gs_csFontManager);
#endif
  wxString lcFontName = fontName.Lower();
  int searchStyle = (fontStyle & ~wxPDF_FONTSTYLE_DECORATION_MASK) & wxPDF_FONTSTYLE_MASK;
  wxPdfFontData* fontData = NULL;

  // 0. Determine whether a family alias exists
  wxPdfFontFamilyMap::const_iterator familyAliasIter = m_fontFamilyMap.end();
  wxPdfFontAliasMap::const_iterator aliasIter = m_fontAliasMap.find(lcFontName);
  if (aliasIter != m_fontAliasMap.end())
  {
    familyAliasIter = m_fontFamilyMap.find(aliasIter->second);
  }

  // Check whether font name equals font family
  wxPdfFontFamilyMap::const_iterator familyIter = m_fontFamilyMap.find(lcFontName);
  if (familyIter == m_fontFamilyMap.end())
  {
    // 1. Use family alias (may be empty)
    familyIter = familyAliasIter;
  }

  if (familyIter != m_fontFamilyMap.end())
  {
    // 2. Check whether the family contains a font with the requested style
    size_t n = familyIter->second.GetCount();
    size_t j;
    do
    {
      for (j = 0; j < n && fontData == NULL; ++j)
      {
        fontData = m_fontList[familyIter->second[j]]->GetFontData();
        if (fontData->GetStyle() != searchStyle)
        {
          fontData = NULL;
        }
      }
      n = 0;
      // Search in alias font family if not already searched
      if (fontData == NULL && familyAliasIter != familyIter)
      {
        if (familyAliasIter != m_fontFamilyMap.end())
        {
          familyIter = familyAliasIter;
          n = familyIter->second.GetCount();
        }
      }
    }
    while (n > 0);
  }

  if (fontData == NULL)
  {
    // 3. Check whether a font is registered under the given name
    wxPdfFontNameMap::const_iterator fontIter = m_fontNameMap.find(lcFontName);
    if (fontIter != m_fontNameMap.end())
    {
      wxPdfFontData* candidate = m_fontList[fontIter->second]->GetFontData();
      // only accept if no specific style was requested or the candidate's style matches
      if (searchStyle == wxPDF_FONTSTYLE_REGULAR || candidate->GetStyle() == searchStyle)
      {
        fontData = candidate;
      }
    }

    // Fallback for granular weights: if a specific weight was requested, but not found,
    // try to find the closest standard weight (Bold for Medium and above, Regular otherwise)
    if (fontData == NULL && (searchStyle & wxPDF_FONTSTYLE_WEIGHT_MASK) > wxPDF_FONTSTYLE_BOLD && !fontName.StartsWith(wxS(".")))
    {
      const int weight = searchStyle & wxPDF_FONTSTYLE_WEIGHT_MASK;
      // Map Medium and above to Bold; map anything lighter than Medium to Regular
      const int fallbackStyle = (searchStyle & wxPDF_FONTSTYLE_ITALIC) | (weight >= wxPDF_FONTSTYLE_MEDIUM ? wxPDF_FONTSTYLE_BOLD : wxPDF_FONTSTYLE_REGULAR);
      familyIter = m_fontFamilyMap.find(lcFontName);
      if (familyIter == m_fontFamilyMap.end())
        familyIter = familyAliasIter;
      if (familyIter != m_fontFamilyMap.end())
      {
        // First, search within the font family (including aliases)
        size_t n = familyIter->second.GetCount();
        size_t j;
        do
        {
          for (j = 0; j < n && fontData == NULL; ++j)
          {
            wxPdfFontData* data = m_fontList[familyIter->second[j]]->GetFontData();
            if (data->GetStyle() == fallbackStyle)
              fontData = data;
          }
          n = 0;
          if (fontData == NULL && familyAliasIter != familyIter && familyAliasIter != m_fontFamilyMap.end())
          {
            familyIter = familyAliasIter;
            n = familyIter->second.GetCount();
          }
        } while (n > 0);
      }
      if (fontData == NULL)
      {
        // If still not found, check if a font was registered directly under this name with the fallback style
        wxPdfFontNameMap::const_iterator foundFontIter = m_fontNameMap.find(lcFontName);
        if (foundFontIter != m_fontNameMap.end())
        {
          wxPdfFontData* candidate = m_fontList[foundFontIter->second]->GetFontData();
          if (candidate->GetStyle() == fallbackStyle)
            fontData = candidate;
        }
      }
    }

    if (fontData == NULL && !fontName.StartsWith(wxS(".")))
    {
      wxString style = ConvertStyleToString(searchStyle);
      wxLogDebug(wxS("wxPdfFontManagerBase::GetFont: Font '%s' with style '%s' not found."),
                 fontName.c_str(), style.c_str());
    }
  }
  wxPdfFont font(fontData, fontStyle);
  font.SetEmbed(m_defaultEmbed);
  font.SetSubset(m_defaultSubset);
  return font;
}

wxPdfFont
wxPdfFontManagerBase::GetFont(const wxString& fontName, const wxString& fontStyle) const
{
  // TODO: The following utility method checks only the one-letter style codes
  // Should long forms (like "italic" or "bold") be accepted as well?
  int style = wxPdfUtility::MapFontStyle2StyleFlags(fontStyle);
  return GetFont(fontName, style);
}

wxPdfFont
wxPdfFontManagerBase::GetFontForWxFont(const wxFont& font)
{
  if (!font.IsOk())
  {
    return wxPdfFont();
  }
  wxString faceName = font.GetFaceName();
  int fontStyle = wxPdfUtility::MapFontWeight2FontStyle(font.GetWeight());
  fontStyle |= wxPdfUtility::MapFont2FontStyle(font);

  wxPdfFont regFont = GetFont(faceName, fontStyle);
  if (!regFont.IsValid())
  {
    // Not registered yet: locate it via the operating system. The face name is
    // used as alias, so that the font is found by that name next time.
#if wxUSE_UNICODE
    return RegisterFont(font, faceName);
#else
    return regFont;
#endif
  }
  if (!regFont.GetType().IsSameAs(wxS("core")))
  {
    return regFont;
  }

  // The face name denotes a standard font (like "Arial", an alias of Helvetica).
  // A wxFont stands for the font the system renders on screen, which - unlike the
  // standard font - can be embedded and supports Unicode, so prefer that one.
  wxString key = faceName.Lower() + wxString::Format(wxS("|%d"), fontStyle);
  {
#if wxUSE_THREADS
    wxCriticalSectionLocker locker(gs_csFontManager);
#endif
    std::map<wxString, wxPdfFont>::const_iterator cached = m_systemFontForStandardFontMap.find(key);
    if (cached != m_systemFontForStandardFontMap.end())
    {
      return cached->second.IsValid() ? cached->second : regFont;
    }
  }
#if wxUSE_UNICODE
  // No alias here: the face name already is the name or alias of the standard font
  wxPdfFont systemFont = RegisterFont(font, wxEmptyString);
  if (systemFont.IsValid() && systemFont.GetType().IsSameAs(wxS("core")))
  {
    systemFont = wxPdfFont();
  }
#else
  wxPdfFont systemFont;
#endif
  {
#if wxUSE_THREADS
    wxCriticalSectionLocker locker(gs_csFontManager);
#endif
    m_systemFontForStandardFontMap[key] = systemFont;
  }
  return systemFont.IsValid() ? systemFont : regFont;
}

wxPdfFont
wxPdfFontManagerBase::GetFont(size_t fontIndex) const
{
#if wxUSE_THREADS
  wxCriticalSectionLocker locker(gs_csFontManager);
#endif
  wxPdfFont font;
  if (fontIndex < m_fontList.GetCount())
  {
    font = wxPdfFont(m_fontList[fontIndex]->GetFontData());
  }
  return font;
}

size_t
wxPdfFontManagerBase::GetFontCount() const
{
#if wxUSE_THREADS
  wxCriticalSectionLocker locker(gs_csFontManager);
#endif
  return m_fontList.GetCount();
}

bool
wxPdfFontManagerBase::InitializeFontData(const wxPdfFont& font)
{
  bool ok = false;
  if (font.m_fontData != NULL)
  {
    ok = font.m_fontData->IsInitialized();
    if (!ok)
    {
#if wxUSE_THREADS
      wxCriticalSectionLocker locker(gs_csFontManager);
#endif
      ok = font.m_fontData->Initialize();
    }
  }
  return ok;
}

bool
wxPdfFontManagerBase::RegisterEncoding(const wxPdfEncoding& encoding)
{
  bool ok = true;
  wxString encodingName = encoding.GetEncodingName().Lower();
  if (m_encodingMap->find(encodingName) == m_encodingMap->end())
  {
#if wxUSE_THREADS
    wxCriticalSectionLocker locker(gs_csFontManager);
#endif
    wxPdfEncoding* addedEncoding = new wxPdfEncoding(encoding);
    if (addedEncoding->IsOk())
    {
      addedEncoding->InitializeEncodingMap();
      (*m_encodingMap)[encodingName] = addedEncoding;
    }
    else
    {
      ok = false;
    }
  }
  return ok;
}

void
wxPdfFontManagerBase::SetFontBaseEncoding(wxPdfFontData* fontData)
{
  if (fontData != NULL)
  {
    wxString fontType = fontData->GetType();
    wxString encoding = fontData->GetEncoding();
    if (encoding.IsEmpty())
    {
      encoding = wxS("iso-8859-1");
    }
    if (fontType.IsSameAs(wxS("TrueType")) || fontType.IsSameAs(wxS("Type1")))
    {
      if (RegisterEncoding(encoding))
      {
        wxPdfEncodingMap::const_iterator beIter = m_encodingMap->find(encoding);
        wxPdfEncoding* baseEncoding = (beIter != m_encodingMap->end()) ? beIter->second : NULL;
        fontData->SetEncoding(baseEncoding);
      }
    }
    else if (fontType.IsSameAs(wxS("Type0")))
    {
      wxPdfEncodingCheckerMap::const_iterator ecIter = m_encodingCheckerMap->find(encoding);
      wxPdfEncodingChecker* encodingChecker = (ecIter != m_encodingCheckerMap->end()) ? ecIter->second : NULL;
      fontData->SetEncodingChecker(encodingChecker);
    }
  }
}

const wxPdfEncoding*
wxPdfFontManagerBase::GetEncoding(const wxString& encodingName)
{
#if wxUSE_THREADS
  wxCriticalSectionLocker locker(gs_csFontManager);
#endif
  wxPdfEncoding* foundEncoding = NULL;
  if (RegisterEncoding(encodingName))
  {
    wxPdfEncodingMap::const_iterator encoding = m_encodingMap->find(encodingName.Lower());
    if (encoding != m_encodingMap->end())
    {
      foundEncoding = encoding->second;
    }
  }
  return foundEncoding;
}

wxString
wxPdfFontManagerBase::ConvertStyleToString(int fontStyle)
{
  return wxPdfUtility::MapFontStyle2String(fontStyle);
}

// --- Embeddable font replacements

namespace
{

/// Check whether a font can actually be embedded
bool
IsEmbeddable(const wxPdfFont& font)
{
  return font.IsValid() && (font.EmbedSupported() || font.EmbedRequired());
}

/// Normalize a family name for comparison (case and blanks/hyphens are ignored)
wxString
NormalizeFamilyName(const wxString& family)
{
  wxString normalized;
  for (wxString::const_iterator ch = family.begin(); ch != family.end(); ++ch)
  {
    wxUniChar c = *ch;
    if (c != wxS(' ') && c != wxS('-') && c != wxS('_'))
    {
      normalized += c;
    }
  }
  return normalized.Lower();
}

/// Built-in embeddable replacements for the Adobe standard fonts
/**
* The free fonts are listed first, since they have the same metrics as the
* standard fonts (Liberation and Croscore fonts are metric-compatible with
* Arial/Times New Roman/Courier New which in turn are metric-compatible with
* Helvetica/Times/Courier). The system fonts at the end of each list are
* available on most Windows and macOS installations.
*
* Symbol and ZapfDingbats use a font specific encoding: text for them is
* translated to Unicode when a replacement is used (see
* wxPdfFontDetails::SetCharacterMap()), and a replacement is only accepted
* if it contains the characters the encoding denotes (see GetEmbeddableFont()).
*
* For Symbol and ZapfDingbats the metric-compatible fonts (URW and the
* original fonts) come before the Unicode fonts with different widths.
*
* Where to get the free fonts, if the operating system doesn't provide them
* (see also the documentation page "fontreplacement" in pdfdocdef.h):
* \li Liberation: https://github.com/liberationfonts/liberation-fonts
* \li Croscore (Arimo, Tinos, Cousine): https://fonts.google.com
* \li URW base 35 (Nimbus, Standard Symbols PS, D050000L): https://github.com/ArtifexSoftware/urw-base35-fonts
* \li TeX Gyre: https://www.gust.org.pl/projects/e-foundry/tex-gyre
* \li GNU FreeFont: https://www.gnu.org/software/freefont/
* \li OpenSymbol: part of LibreOffice, https://www.libreoffice.org
* \li Noto Sans Symbols 2: https://fonts.google.com/noto
* \li DejaVu: https://dejavu-fonts.github.io
*/
struct wxPdfEmbeddableReplacementDesc
{
  const wxStringCharType* family;          ///< family of the standard font (lower case)
  const wxStringCharType* replacements[9]; ///< replacement families, terminated by NULL
};

const wxPdfEmbeddableReplacementDesc gs_embeddableReplacements[] =
{
  { wxS("helvetica"), { wxS("Liberation Sans"), wxS("Arimo"), wxS("Nimbus Sans"), wxS("Nimbus Sans L"),
                        wxS("TeX Gyre Heros"), wxS("FreeSans"), wxS("Arial"), wxS("Helvetica"), NULL } },
  { wxS("times"),     { wxS("Liberation Serif"), wxS("Tinos"), wxS("Nimbus Roman"), wxS("Nimbus Roman No9 L"),
                        wxS("TeX Gyre Termes"), wxS("FreeSerif"), wxS("Times New Roman"), wxS("Times"), NULL } },
  { wxS("courier"),   { wxS("Liberation Mono"), wxS("Cousine"), wxS("Nimbus Mono PS"), wxS("Nimbus Mono L"),
                        wxS("TeX Gyre Cursor"), wxS("FreeMono"), wxS("Courier New"), wxS("Courier"), NULL } },
  { wxS("symbol"),    { wxS("Standard Symbols PS"), wxS("Standard Symbols L"), wxS("Symbol"), wxS("OpenSymbol"), NULL } },
  { wxS("zapfdingbats"), { wxS("D050000L"), wxS("Dingbats"), wxS("Zapf Dingbats"),
                        wxS("Noto Sans Symbols 2"), wxS("DejaVu Sans"), NULL } },
  { NULL,             { NULL } }
};


} // anonymous namespace

void
wxPdfFontManagerBase::SetEmbeddableFontReplacement(const wxString& fontFamily, const wxString& replacementFamily)
{
#if wxUSE_THREADS
  wxCriticalSectionLocker locker(gs_csFontManager);
#endif
  wxString family = fontFamily.Lower();
  if (replacementFamily.IsEmpty())
  {
    m_embeddableReplacementMap.erase(family);
  }
  else
  {
    m_embeddableReplacementMap[family] = replacementFamily;
  }
}

wxString
wxPdfFontManagerBase::GetEmbeddableFontReplacement(const wxString& fontFamily) const
{
#if wxUSE_THREADS
  wxCriticalSectionLocker locker(gs_csFontManager);
#endif
  wxPdfFontAliasMap::const_iterator it = m_embeddableReplacementMap.find(fontFamily.Lower());
  return (it != m_embeddableReplacementMap.end()) ? it->second : wxString();
}

void
wxPdfFontManagerBase::AddReplacementCandidates(const wxString& fontFamily, wxArrayString& candidates, bool useBuiltInReplacements) const
{
  if (fontFamily.IsEmpty())
  {
    return;
  }
  // User defined replacement first
  wxString replacement = GetEmbeddableFontReplacement(fontFamily);
  if (!replacement.IsEmpty() && candidates.Index(replacement, false) == wxNOT_FOUND)
  {
    candidates.Add(replacement);
  }
  if (!useBuiltInReplacements)
  {
    return;
  }
  // Built-in replacements
  wxString family = fontFamily.Lower();
  for (size_t j = 0; gs_embeddableReplacements[j].family != NULL; ++j)
  {
    if (family.IsSameAs(gs_embeddableReplacements[j].family))
    {
      const wxStringCharType* const* names = gs_embeddableReplacements[j].replacements;
      for (size_t k = 0; names[k] != NULL; ++k)
      {
        wxString name(names[k]);
        if (candidates.Index(name, false) == wxNOT_FOUND)
        {
          candidates.Add(name);
        }
      }
      break;
    }
  }
}

wxPdfFont
wxPdfFontManagerBase::RegisterSystemFontFamily(const wxString& fontFamily, int fontStyle)
{
  wxPdfFont regFont;
#if wxUSE_UNICODE && (defined(__WXMSW__) || defined(__WXGTK__) || (defined(__WXMAC__) && (wxPDFMACOSX_HAS_CORE_TEXT || wxPDFMACOSX_HAS_ATSU_TEXT)))
  // An explicit size avoids querying the GUI's default font (which would require
  // a display connection on wxGTK); the size is irrelevant for the font file.
  wxFontInfo fontInfo(12);
  fontInfo.FaceName(fontFamily);
  if (fontStyle & wxPDF_FONTSTYLE_ITALIC)
  {
    fontInfo.Italic();
  }
  int weight = wxPdfUtility::MapFontStyle2FontWeight(fontStyle);
#if wxCHECK_VERSION(3,1,2)
  fontInfo.Weight(weight);
#else
  if (weight >= 600)
  {
    fontInfo.Bold();
  }
  else if (weight <= 300)
  {
    fontInfo.Light();
  }
#endif
  wxFont font(fontInfo);
  if (font.IsOk())
  {
    // No alias is passed: if the platform falls back to another family,
    // that family must not become known under the requested name.
    wxPdfFont candidate = RegisterFont(font, wxEmptyString);
    if (candidate.IsValid() &&
        NormalizeFamilyName(candidate.GetFamily()).IsSameAs(NormalizeFamilyName(fontFamily)))
    {
      regFont = candidate;
    }
  }
#else
  wxUnusedVar(fontFamily);
  wxUnusedVar(fontStyle);
#endif
  return regFont;
}

wxPdfFont
wxPdfFontManagerBase::FindEmbeddableFamilyMember(const wxString& fontFamily, int fontStyle)
{
  wxPdfFont font = GetFont(fontFamily, fontStyle);
  if (!IsEmbeddable(font))
  {
    // Not registered (with this style) or registered as a non-embeddable font
    // (for example "Arial" is an alias of the standard font Helvetica):
    // ask the operating system for the real font.
    font = RegisterSystemFontFamily(fontFamily, fontStyle);
    if (IsEmbeddable(font))
    {
      // Prefer the registered family member with exactly the requested style
      wxPdfFont exactFont = GetFont(fontFamily, fontStyle);
      if (IsEmbeddable(exactFont) &&
          NormalizeFamilyName(exactFont.GetFamily()).IsSameAs(NormalizeFamilyName(fontFamily)))
      {
        font = exactFont;
      }
    }
  }
  if (IsEmbeddable(font))
  {
    font.SetEmbed(true);
    return font;
  }
  return wxPdfFont();
}

wxPdfFont
wxPdfFontManagerBase::GetEmbeddableFont(const wxPdfFont& font, int fontStyle, bool useBuiltInReplacements)
{
  if (!font.IsValid())
  {
    return wxPdfFont();
  }
  if (IsEmbeddable(font))
  {
    wxPdfFont embeddedFont = font;
    embeddedFont.SetEmbed(true);
    return embeddedFont;
  }

  int searchStyle = (font.GetStyle() | fontStyle) & (wxPDF_FONTSTYLE_ITALIC | wxPDF_FONTSTYLE_WEIGHT_MASK);
  wxArrayString candidates;
  AddReplacementCandidates(font.GetFamily(), candidates, useBuiltInReplacements);
  if (font.m_fontData != NULL)
  {
    AddReplacementCandidates(font.m_fontData->GetAlias(), candidates, useBuiltInReplacements);
  }

  // Text for Symbol and ZapfDingbats is written in their font specific encoding
  // and translated to Unicode for a replacement font. A candidate that only has
  // a font specific encoding itself (like the Symbol font of Windows) can't show
  // the translated text, so the replacement has to contain the Unicode character
  // the encoding maps "a" to (alpha resp. a dingbat).
  wxString probe;
  wxString family = font.GetFamily().Lower();
  if (family.IsSameAs(wxS("symbol")) || family.IsSameAs(wxS("zapfdingbats")))
  {
    wxPdfEncoding encoding;
    if (encoding.SetEncoding(family))
    {
      probe = wxString(wxUniChar(encoding.GetCMap()[(size_t) 'a']));
    }
  }

  for (size_t j = 0; j < candidates.GetCount(); ++j)
  {
    wxPdfFont replacement = FindEmbeddableFamilyMember(candidates[j], searchStyle);
    if (replacement.IsValid() && !probe.IsEmpty() &&
        !(InitializeFontData(replacement) && wxPdfFontExtended(replacement).CanShow(probe)))
    {
      replacement = wxPdfFont();
    }
    if (replacement.IsValid())
    {
      return replacement;
    }
  }
  return wxPdfFont();
}

wxPdfFont
wxPdfFontManagerBase::GetEmbeddableFont(const wxString& fontFamily, int fontStyle)
{
  int searchStyle = fontStyle & (wxPDF_FONTSTYLE_ITALIC | wxPDF_FONTSTYLE_WEIGHT_MASK);
  wxPdfFont font = GetFont(fontFamily, searchStyle);
  if (font.IsValid())
  {
    return GetEmbeddableFont(font, searchStyle, true);
  }
  // The family is not registered: try the replacements, then the family itself
  wxArrayString candidates;
  AddReplacementCandidates(fontFamily, candidates);
  if (candidates.Index(fontFamily, false) == wxNOT_FOUND)
  {
    candidates.Add(fontFamily);
  }
  for (size_t j = 0; j < candidates.GetCount(); ++j)
  {
    wxPdfFont replacement = FindEmbeddableFamilyMember(candidates[j], searchStyle);
    if (replacement.IsValid())
    {
      return replacement;
    }
  }
  return wxPdfFont();
}

// --- wxPdfFontManagerBase (private)

void
wxPdfFontManagerBase::InitializeCoreFonts()
{
  wxPdfFontDataCore* coreFontData;
  if (!RegisterEncoding(wxS("winansi")) ||
      !RegisterEncoding(wxS("iso-8859-1")))
  {
    wxLogDebug(wxString(wxS("wxPdfFontManagerBase::InitializeCoreFonts: ")) +
               wxString::Format(_("Registering encodings for core fonts failed.")));
  }
  int j;
  for (j = 0; gs_coreFontTable[j].name[0] != 0; ++j)
  {
    const wxPdfCoreFontDesc& coreFontDesc = gs_coreFontTable[j];
    wxString family(coreFontDesc.family);
    bool isWinAnsi = !(family.IsSameAs(wxS("Symbol")) || family.IsSameAs(wxS("ZapfDingbats")));
    wxString encoding = (isWinAnsi) ? wxS("winansi") : wxS("iso-8859-1");

    wxPdfEncodingMap::const_iterator beIter = m_encodingMap->find(encoding);
    wxPdfEncoding* baseEncoding = (beIter != m_encodingMap->end()) ? beIter->second : NULL;

    coreFontData = new wxPdfFontDataCore(coreFontDesc.family, coreFontDesc.alias, coreFontDesc.name,
                                         coreFontDesc.cwArray, coreFontDesc.kpArray,
                                         wxPdfFontDescription(coreFontDesc.ascent, coreFontDesc.descent,
                                                              coreFontDesc.capHeight, coreFontDesc.flags,
                                                              coreFontDesc.bbox, coreFontDesc.italicAngle,
                                                              coreFontDesc.stemV, coreFontDesc.missingWidth,
                                                              coreFontDesc.xHeight, coreFontDesc.underlinePosition,
                                                              coreFontDesc.underlineThickness));
    coreFontData->SetEncoding(baseEncoding);
    AddFont(coreFontData);
  }
}

#if wxUSE_UNICODE
void
wxPdfFontManagerBase::InitializeCjkFonts()
{
  const wxStringCharType* fontStyles[4] = { wxS(""), wxS(",Bold"), wxS(",Italic"), wxS(",BoldItalic") };
  wxString fontName;
  wxString fontAlias;
  wxPdfFontDataType0* cjkFontData;
  bool ok;
  int j, k;
  for (j = 0; gs_cjkFontTable[j].name[0] != 0; ++j)
  {
    const wxPdfCjkFontDesc& cjkFontDesc = gs_cjkFontTable[j];
    wxPdfEncodingCheckerMap::const_iterator ecIter = m_encodingCheckerMap->find(cjkFontDesc.encoding);
    wxPdfEncodingChecker* encodingChecker = (ecIter != m_encodingCheckerMap->end()) ? ecIter->second : NULL;
    for (k = 0; k < 4; ++k)
    {
      cjkFontData = new wxPdfFontDataType0(cjkFontDesc.family, cjkFontDesc.name,
                                           cjkFontDesc.encoding, cjkFontDesc.ordering,
                                           cjkFontDesc.supplement, cjkFontDesc.cmap,
                                           cjkFontDesc.cwArray,
                                           wxPdfFontDescription(cjkFontDesc.ascent, cjkFontDesc.descent,
                                                                cjkFontDesc.capHeight, cjkFontDesc.flags,
                                                                cjkFontDesc.bbox, cjkFontDesc.italicAngle,
                                                                cjkFontDesc.stemV, cjkFontDesc.missingWidth,
                                                                cjkFontDesc.xHeight, cjkFontDesc.underlinePosition,
                                                                cjkFontDesc.underlineThickness));
      fontName = cjkFontDesc.name;
      fontName += fontStyles[k];
      cjkFontData->SetName(fontName);
      fontAlias = cjkFontDesc.family;
      cjkFontData->SetFamily(fontAlias);
      cjkFontData->SetAlias(fontAlias);
      cjkFontData->SetStyle(fontStyles[k]);
      cjkFontData->SetEncodingChecker(encodingChecker);
      ok = AddFont(cjkFontData);
      if (!ok)
      {
        delete cjkFontData;
      }
    }
  }
}
#endif

void
wxPdfFontManagerBase::InitializeEncodingChecker()
{
  int j;
  for (j = 0; gs_encodingTableData[j].m_encodingName != NULL; ++j)
  {
    wxString encodingName(gs_encodingTableData[j].m_encodingName);
    wxPdfEncodingChecker* encodingChecker;
    if (gs_encodingTableData[j].m_encodingTable != NULL)
    {
      encodingChecker = new wxPdfCodepageChecker(gs_encodingTableData[j].m_encodingName,
                                                 gs_encodingTableData[j].m_encodingTableSize,
                                                 gs_encodingTableData[j].m_encodingTable);
    }
    else
    {
      encodingChecker = new wxPdfCjkChecker(gs_encodingTableData[j].m_encodingName,
                                            gs_encodingTableData[j].m_encodingBase);
    }
    (*m_encodingCheckerMap)[encodingName] = encodingChecker;
  }
}

bool
wxPdfFontManagerBase::RegisterEncoding(const wxString& encoding)
{
  bool ok = true;
  wxString encodingName = encoding.Lower();
  if (m_encodingMap->find(encodingName) == m_encodingMap->end())
  {
    wxPdfEncoding* addedEncoding = new wxPdfEncoding();
    if (addedEncoding->SetEncoding(encoding))
    {
      addedEncoding->InitializeEncodingMap();
      (*m_encodingMap)[encodingName] = addedEncoding;
    }
    else
    {
      wxLogDebug(wxString(wxS("wxPdfFontManagerBase::RegisterEncoding: ")) +
                 wxString::Format(_("Encoding '%s' is unknown."), encoding.c_str()));
      delete addedEncoding;
      ok = false;
    }
  }
  return ok;
}

bool
wxPdfFontManagerBase::RegisterFontCJK(const wxString& fontFileName, const wxString& fontStyle, const wxString& alias)
{
  bool ok = false;
  wxPdfFontData* fontData;
  fontData = LoadFontFromXML(fontFileName);
  if (fontData != NULL)
  {
    wxString fontName = fontData->GetName();
    fontName += fontStyle;
    fontData->SetName(fontName);
    fontData->SetFamily(alias);
    fontData->SetAlias(alias);
    fontData->SetStyleFromName();
    SetFontBaseEncoding(fontData);
    ok = AddFont(fontData);
    if (!ok)
    {
      wxLogDebug(wxString(wxS("wxPdfFontManagerBase::RegisterFontCJK: ")) +
                 wxString::Format(_("CJK font '%s' already registered."), fontName.c_str()));
    }
  }
  return ok;
}

wxPdfFontData*
wxPdfFontManagerBase::LoadFontFromXML(const wxString& fontFileName)
{
  wxPdfFontData* fontData = NULL;
  wxFileName fileName(fontFileName);
  wxFileSystem fs;

  // Open font metrics XML file
  wxFSFile* xmlFontMetrics = fs.OpenFile(wxFileSystem::FileNameToURL(fileName));
  if (xmlFontMetrics != NULL)
  {
    // Load the XML file
    wxXmlDocument fontMetrics;
    bool loaded = fontMetrics.Load(*xmlFontMetrics->GetStream());
    delete xmlFontMetrics;
    if (loaded)
    {
      if (fontMetrics.IsOk() && fontMetrics.GetRoot()->GetName().IsSameAs(wxS("wxpdfdoc-font-metrics")))
      {
        wxString fontType;
        wxXmlNode* root = fontMetrics.GetRoot();
        if (root->GetAttribute(wxS("type"), &fontType))
        {
          if (fontType.IsSameAs(wxS("TrueType")))
          {
            fontData = new wxPdfFontDataTrueType();
          }
          else if (fontType.IsSameAs(wxS("Type1")))
          {
            fontData = new wxPdfFontDataType1();
          }
#if wxUSE_UNICODE
          else if (fontType.IsSameAs(wxS("TrueTypeUnicode")))
          {
            fontData = new wxPdfFontDataTrueTypeUnicode();
          }
          else if (fontType.IsSameAs(wxS("OpenTypeUnicode")))
          {
            fontData = new wxPdfFontDataOpenTypeUnicode();
          }
          else if (fontType.IsSameAs(wxS("Type0")))
          {
            fontData = new wxPdfFontDataType0();
          }
#endif
          else
          {
            // Unknown font type
            wxLogError(wxString(wxS("wxPdfFontManagerBase::LoadFontFromXML: ")) +
                       wxString::Format(_("Unknown font type '%s' in font file '%s'."), fontType.c_str(), fontFileName.c_str()));
          }
          if (fontData != NULL)
          {
            fontData->SetFilePath(fileName.GetPath());
            if (!fontData->LoadFontMetrics(root))
            {
              wxLogError(wxString(wxS("wxPdfFontManagerBase::LoadFontFromXML: ")) +
                         wxString::Format(_("Loading of font metrics failed for font file '%s'."), fontFileName.c_str()));
              delete fontData;
              fontData = NULL;
            }
          }
        }
        else
        {
          // Font type not specified
          wxLogError(wxString(wxS("wxPdfFontManagerBase::LoadFontFromXML: ")) +
                     wxString::Format(_("Font type not specified for font '%s'."), fontFileName.c_str()));
        }
      }
      else
      {
        // Not a font metrics file
        wxLogError(wxString(wxS("wxPdfFontManagerBase::LoadFontFromXML: ")) +
                   wxString::Format(_("Font metrics file '%s' invalid."), fontFileName.c_str()));
      }
    }
    else
    {
      // Font metrics file loading failed
      wxLogError(wxString(wxS("wxPdfFontManagerBase::LoadFontFromXML: ")) +
                 wxString::Format(_("Loading of font metrics file '%s' failed."), fontFileName.c_str()));
    }
  }
  else
  {
    // Font metrics XML file not found
    wxLogError(wxString(wxS("wxPdfFontManagerBase::LoadFontFromXML: ")) +
               wxString::Format(_("Font metrics file '%s' not found."), fontFileName.c_str()));
  }
  return fontData;
}

bool
wxPdfFontManagerBase::IsRegistered(wxPdfFontData* fontData)
{
#if wxUSE_THREADS
  wxCriticalSectionLocker locker(gs_csFontManager);
#endif
  wxString fontName = fontData->GetName();
  wxPdfFontNameMap::const_iterator font = m_fontNameMap.find(fontName.Lower());
  return (font != m_fontNameMap.end());
}

bool
wxPdfFontManagerBase::AddFont(wxPdfFontData* fontData)
{
  wxPdfFont font;
  return AddFont(fontData, font);
}

bool
wxPdfFontManagerBase::AddFont(wxPdfFontData* fontData, wxPdfFont& font)
{
  bool ok = false;
#if wxUSE_THREADS
  wxCriticalSectionLocker locker(gs_csFontManager);
#endif
  wxString fontName = fontData->GetName().Lower();
  wxString family = fontData->GetFamily().Lower();
  wxString alias = fontData->GetAlias().Lower();

  wxPdfFontNameMap::const_iterator fontIter = m_fontNameMap.find(fontName.Lower());
  if (fontIter == m_fontNameMap.end())
  {
    // Font not yet registered
    wxArrayString fullNames = fontData->GetFullNames();
    size_t pos = m_fontList.GetCount();
    wxPdfFontListEntry* fontEntry = new wxPdfFontListEntry(fontData);
    m_fontList.Add(fontEntry);
    font = wxPdfFont(fontData);
    ok = true;

    // Register Postscript font name
    m_fontNameMap[fontName] = pos;

    // Register all full font names
    size_t j;
    for (j = 0; j < fullNames.GetCount(); ++j)
    {
      m_fontNameMap[fullNames[j].Lower()] = pos;
    }

    // Register font in family
    if (!family.IsEmpty())
    {
      m_fontFamilyMap[family].Add(pos);
    }
    else if (!alias.IsEmpty())
    {
      m_fontFamilyMap[alias].Add(pos);
    }
  }
  else
  {
    font = wxPdfFont(m_fontList[fontIter->second]->GetFontData());
  }

  // Register family alias
  if (!alias.IsEmpty() && !alias.IsSameAs(family))
  {
    // Check whether the alias is already assigned and - if so - to the same family
    wxPdfFontAliasMap::const_iterator aliasIter = m_fontAliasMap.find(alias);
    if (aliasIter != m_fontAliasMap.end())
    {
      if (!aliasIter->second.IsSameAs(family))
      {
        wxLogError(wxString(wxS("wxPdfFontManagerBase::AddFont: ")) +
                   wxString::Format(_("Family alias '%s' for family '%s' already assigned to family '%s'."),
                   alias.c_str(), family.c_str(), aliasIter->second.c_str()));
      }
    }
    else
    {
      // alias not previously assigned, remember assignment
      m_fontAliasMap[alias] = family;
    }
  }
  return ok;
}

// --- wxPdfFontManager

wxPdfFontManager* wxPdfFontManager::ms_fontManager = NULL;

wxPdfFontManager::wxPdfFontManager()
{
  m_fontManagerBase = new wxPdfFontManagerBase();
}

wxPdfFontManager::~wxPdfFontManager()
{
  delete m_fontManagerBase;
}

wxPdfFontManager*
wxPdfFontManager::GetFontManager()
{
  return ms_fontManager;
}


void
wxPdfFontManager::AddSearchPath(const wxString& path)
{
  m_fontManagerBase->AddSearchPath(path);
}

void
wxPdfFontManager::AddSearchPath(const wxArrayString& pathArray)
{
  m_fontManagerBase->AddSearchPath(pathArray);
}

bool
wxPdfFontManager::SetDefaultEmbed(bool embed)
{
  return m_fontManagerBase->SetDefaultEmbed(embed);
}

bool
wxPdfFontManager::GetDefaultEmbed()
{
  return m_fontManagerBase->GetDefaultEmbed();
}

bool
wxPdfFontManager::SetDefaultSubset(bool subset)
{
  return m_fontManagerBase->SetDefaultSubset(subset);
}

bool
wxPdfFontManager::GetDefaultSubset()
{
  return m_fontManagerBase->GetDefaultSubset();
}

wxPdfFont
wxPdfFontManager::RegisterFont(const wxString& fontFileName, const wxString& aliasName, int fontIndex)
{
  return m_fontManagerBase->RegisterFont(fontFileName, aliasName, fontIndex);
}

wxPdfFont
wxPdfFontManager::RegisterFont(const wxFont& font, const wxString& aliasName)
{
#if wxUSE_UNICODE
  return m_fontManagerBase->RegisterFont(font, aliasName);
#else
  wxUnusedVar(font);
  wxUnusedVar(aliasName);
  return wxPdfFont();
#endif
}

wxPdfFont
wxPdfFontManager::RegisterFont(const char* fontData, size_t fontDataSize, const wxString& aliasName)
{
#if wxUSE_UNICODE
  return m_fontManagerBase->RegisterFont(fontData, fontDataSize, aliasName);
#else
  wxUnusedVar(fontData);
  wxUnusedVar(fontDataSize);
  wxUnusedVar(aliasName);
  return wxPdfFont();
#endif
}

int
wxPdfFontManager::RegisterFontCollection(const wxString& fontCollectionFileName)
{
#if wxUSE_UNICODE
  return m_fontManagerBase->RegisterFontCollection(fontCollectionFileName);
#else
  wxUnusedVar(fontCollectionFileName);
  return 0;
#endif
}

bool
wxPdfFontManager::RegisterFontCJK(const wxString& family)
{
  return m_fontManagerBase->RegisterFontCJK(family);
}

int
wxPdfFontManager::RegisterSystemFonts()
{
#if wxUSE_UNICODE
  return m_fontManagerBase->RegisterSystemFonts();
#else
  return 0;
#endif
}

int
wxPdfFontManager::RegisterFontDirectory(const wxString& directory, bool recursive)
{
#if wxUSE_UNICODE
  return m_fontManagerBase->RegisterFontDirectory(directory, recursive);
#else
  wxUnusedVar(directory);
  wxUnusedVar(recursive);
  return 0;
#endif
}

wxPdfFont
wxPdfFontManager::GetFont(const wxString& fontName, int fontStyle) const
{
  return m_fontManagerBase->GetFont(fontName, fontStyle);
}

wxPdfFont
wxPdfFontManager::GetFont(const wxString& fontName, const wxString& fontStyle) const
{
  return m_fontManagerBase->GetFont(fontName, fontStyle);
}

wxPdfFont
wxPdfFontManager::GetFont(size_t fontIndex) const
{
  return m_fontManagerBase->GetFont(fontIndex);
}

wxPdfFont
wxPdfFontManager::GetFontForWxFont(const wxFont& font)
{
  return m_fontManagerBase->GetFontForWxFont(font);
}

wxPdfFont
wxPdfFontManager::FindFallbackFont(wxUint32 unicodeChar, int fontStyle)
{
#if wxUSE_UNICODE
  return m_fontManagerBase->FindFallbackFont(unicodeChar, fontStyle);
#else
  wxUnusedVar(unicodeChar);
  wxUnusedVar(fontStyle);
  return wxPdfFont();
#endif
}

size_t
wxPdfFontManager::GetFontCount() const
{
  return m_fontManagerBase->GetFontCount();
}

bool
wxPdfFontManager::InitializeFontData(const wxPdfFont& font)
{
  bool ok = false;
  if (font.IsValid())
  {
    ok = m_fontManagerBase->InitializeFontData(font);
  }
  return ok;
}

bool
wxPdfFontManager::RegisterEncoding(const wxPdfEncoding& encoding)
{
  return m_fontManagerBase->RegisterEncoding(encoding);
}

const wxPdfEncoding*
wxPdfFontManager::GetEncoding(const wxString& encodingName)
{
  return m_fontManagerBase->GetEncoding(encodingName);
}

void
wxPdfFontManager::SetEmbeddableFontReplacement(const wxString& fontFamily, const wxString& replacementFamily)
{
  m_fontManagerBase->SetEmbeddableFontReplacement(fontFamily, replacementFamily);
}

wxString
wxPdfFontManager::GetEmbeddableFontReplacement(const wxString& fontFamily) const
{
  return m_fontManagerBase->GetEmbeddableFontReplacement(fontFamily);
}

wxPdfFont
wxPdfFontManager::GetEmbeddableFont(const wxPdfFont& font, int fontStyle, bool useBuiltInReplacements)
{
  return m_fontManagerBase->GetEmbeddableFont(font, fontStyle, useBuiltInReplacements);
}

wxPdfFont
wxPdfFontManager::GetEmbeddableFont(const wxString& fontFamily, int fontStyle)
{
  return m_fontManagerBase->GetEmbeddableFont(fontFamily, fontStyle);
}

// A module to allow initialization/cleanup of wxPdfDocument
// singletons without calling these functions from app.cpp.

class WXDLLIMPEXP_PDFDOC wxPdfDocumentModule : public wxModule
{
DECLARE_DYNAMIC_CLASS(wxPdfDocumentModule)
public:
  wxPdfDocumentModule() {}
  bool OnInit();
  void OnExit();
};

IMPLEMENT_DYNAMIC_CLASS(wxPdfDocumentModule, wxModule)

/*
 * Initialization/cleanup module
 */

bool wxPdfDocumentModule::OnInit()
{
  wxPdfFontManager::ms_fontManager = new wxPdfFontManager();
  return true;
}

void wxPdfDocumentModule::OnExit()
{
  delete wxPdfFontManager::ms_fontManager;
  wxPdfFontManager::ms_fontManager = NULL;
}
