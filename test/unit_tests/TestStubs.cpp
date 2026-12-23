#include <algorithm>
#include "Cell.cpp"
#include "CellImpl.h"
#include "FontVariantCache.h"
#include "CellIterators.h"
#include "CellList.cpp"
#include "CellPtr.cpp"
#include "TextStyle.cpp"
#include "FontVariantCache.cpp"
#include "TextExtentCache.cpp"
#include "TypstMarkup.cpp"

#if !DISABLE_CELLPOINTER_STUBS
#include "CellPointers.cpp"
#include "UrlDetection.cpp"

// The two halves of the split cell-pointer registry - mirrors how the
// WorksheetDocument and the Worksheet own them in the real app.
DocumentCellPointers documentPointers;
ViewCellPointers viewPointers(nullptr);
#endif

bool Configuration::m_debugMode = false;
bool Configuration::m_use_threads = false;
Configuration::PerformanceStats Configuration::g_stats;
wxColor Configuration::DefaultBackgroundColor() { return *wxWHITE; }

Configuration::Configuration(wxDC *dc, InitOpt) {
  m_renderContext.SetRecalcDC(dc);
#if !DISABLE_CELLPOINTER_STUBS
  SetDocumentCellPointers(&documentPointers);
  SetViewCellPointers(&viewPointers);
#endif
}
Configuration::~Configuration() {}
bool Configuration::InUpdateRegion(wxRect) const { return true; }
wxCoord Configuration::Scale_Px(double) const { return 1; }
//! The resolution the stubbed screen reports; a test may change it
int g_stubPPI = 72;
wxSize Configuration::GetPPI() const { return wxSize(g_stubPPI, g_stubPPI); }
AFontSize Configuration::Scale_Px(AFontSize) const { return AFontSize(10.0); }
wxFontStyle Configuration::IsItalic(long) const { return {}; }
wxColour Configuration::GetColor(TextStyle) { return {}; }
bool Configuration::HideMarkerForThisMessage(const wxString &) { return false; }
wxBrush Configuration::GetTooltipBrush() const { return *wxWHITE_BRUSH; }
void Configuration::NotifyOfCellRedraw(const Cell *) {}
// No page view here: the layout gets the canvas as it is.
wxSize Configuration::GetLayoutCanvasSize() const { return GetCanvasSize(); }
// No page view here either: text is measured as the DC measures it.
wxSize Configuration::TextExtent(wxDC *dc, const wxString &text, wxCoord *descent) const {
  wxCoord width = 0, height = 0, desc = 0;
  dc->GetTextExtent(text, &width, &height, &desc);
  if (descent)
    *descent = desc;
  return {width, height};
}
wxSize Configuration::TextExtent(wxDC *dc, const wxFont &font,
                                 const wxString &text, wxCoord *descent) const {
  if (!dc->GetFont().IsSameAs(font))
    dc->SetFont(font);
  return TextExtent(dc, text, descent);
}
void Configuration::TextExtent(wxDC *dc, const wxString &text, wxCoord *width,
                               wxCoord *height, wxCoord *descent) const {
  const wxSize extent = TextExtent(dc, text, descent);
  if (width)
    *width = extent.x;
  if (height)
    *height = extent.y;
}
void Configuration::DrawText(wxDC *dc, const wxString &text, wxCoord x,
                             wxCoord y) const {
  dc->DrawText(text, x, y);
}
// The canvas width, so a test can make room for an image by setting it; 1, as
// this stub always used to return, while it is unset.
long Configuration::GetLineWidth() const {
  return std::max<long>(1, GetCanvasSize().x);
}

// ... (rest of commented out code)

GroupCell::GroupCell(Configuration *config, GroupType groupType, const wxString &) :
  Cell(this, config), m_groupType(groupType)
{
  m_type = MC_TYPE_GROUP;
}
GroupCell::GroupCell(const GroupCell &cell) : GroupCell(cell.m_configuration, cell.m_groupType) {}
GroupCell::GroupCell(GroupCell *WXUNUSED(cell1), const GroupCell &cell) : GroupCell(cell.m_configuration, cell.m_groupType) {}
GroupCell::~GroupCell() {}
wxString GroupCell::ToString() const { return {}; }
bool GroupCell::NeedsRecalculation(AFontSize) const { return {}; }
void GroupCell::Draw(wxDC *, wxDC *) {}
wxRect GroupCell::GetRect(bool) const { return {}; }
bool GroupCell::Recalculate() const { return false; }
void GroupCell::Hide(bool) {}
wxString GroupCell::ToXML() const { return {}; }
wxString GroupCell::ToTeX() const { return {}; }
wxString GroupCell::ToTypst() const { return {}; }
wxString GroupCell::ToRTF() const { return {}; }
Cell::Range GroupCell::GetInnerCellsInRect(const wxRect &) const { return {}; }
const wxString GroupCell::GetToolTip(wxPoint) const { return {}; }
wxString GroupCell::GetLinkAt(wxPoint) { return {}; }
bool GroupCell::AddEnding() { return {}; }
bool GroupCell::FirstLineOnlyEditor() const { return false; }
void GroupCell::SetCurrentPoint(wxPoint) const {}
void GroupCell::MarkNeedsRecalculate() {}
wxCoord GroupCell::GetMaxDrop() const { return {}; }
wxCoord GroupCell::GetCenterList() const { return {}; }
#if wxUSE_ACCESSIBILITY
wxAccStatus GroupCell::GetName(int, wxString *) const { return {}; }
wxAccStatus GroupCell::GetDescription(int, wxString *) const { return {}; }
wxAccStatus GroupCell::GetLocation(wxRect &, int) { return {}; }
wxAccStatus GroupCell::GetRole(int, wxAccRole *) const { return {}; }
#endif
DEFINE_CELL(GroupCell)
