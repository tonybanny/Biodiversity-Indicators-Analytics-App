"""Build inst/extdata/case_study/Liberia_biodiversity_case_study.xlsx — a real-data case study
that doubles as an annotated import template. Inputs are exported from the data library by
data-raw/build_case_study_liberia.R (writes /tmp/cs/*.csv)."""
import csv, datetime, pathlib
from openpyxl import Workbook
from openpyxl.styles import Font, PatternFill, Alignment, Border, Side
from openpyxl.utils import get_column_letter
from openpyxl.worksheet.table import Table, TableStyleInfo
from openpyxl.comments import Comment

IN = pathlib.Path("/tmp/cs"); OUT = pathlib.Path("inst/extdata/case_study/Liberia_biodiversity_case_study.xlsx")
TODAY = datetime.date.today().isoformat()
F = "Arial"
H = Font(name=F, bold=True, color="FFFFFF", size=10); HF = PatternFill("solid", fgColor="0B6E4F")
B = Font(name=F, size=10); BB = Font(name=F, size=10, bold=True); BLUE = Font(name=F, size=10, color="0000FF")
EDIT = PatternFill("solid", fgColor="FFF2CC"); LIT = PatternFill("solid", fgColor="E2EFDA")
WRAP = Alignment(wrap_text=True, vertical="top")
def rd(n):
    with open(IN / n, encoding="utf-8") as f: return list(csv.DictReader(f))
data, meta, modelled = rd("lbr_data.csv"), rd("lbr_meta.csv"), rd("lbr_modelled.csv")

# Literature / portal values for Liberia not in open databases (verified sources)
LIT_ROWS = [
  dict(country="Liberia", region="", indicator="forest_protected", indicator_name="Forest area within legally protected areas", year="2019", value="10.5",
       lower="", upper="", unit="% of forest area", source="UNEP Digital Information & Community Forestry (DICF) country profile, citing FDA Liberia (2019): 449,861 ha of forested landscape in 5 protected areas",
       theme="Conservation Responses", dpsir="Response", data_origin="literature"),
  dict(country="Liberia", region="", indicator="Forest area inside gazetted protected areas", indicator_name="Forest area inside gazetted protected areas", year="2019", value="449861",
       lower="", upper="", unit="ha", source="UNEP DICF country profile, citing FDA Liberia (2019)", theme="Conservation Responses", dpsir="Response", data_origin="literature"),
  dict(country="Liberia", region="", indicator="Forest area in proposed protected areas", indicator_name="Forest area in proposed protected areas", year="2019", value="746417",
       lower="", upper="", unit="ha", source="UNEP DICF country profile, citing FDA Liberia (2019): 17.2% of forested area proposed for protection", theme="Conservation Responses", dpsir="Response", data_origin="literature"),
]
COLS = ["country", "region", "indicator", "indicator_name", "year", "value", "lower", "upper", "unit", "source", "theme", "dpsir", "data_origin"]

wb = Workbook()
def header(ws, cols, row=1):
    for j, c in enumerate(cols, 1):
        x = ws.cell(row=row, column=j, value=c); x.font = H; x.fill = HF; x.alignment = Alignment(vertical="center", wrap_text=True)
def widths(ws, w):
    for j, v in enumerate(w, 1): ws.column_dimensions[get_column_letter(j)].width = v
def table(ws, ref, name):
    t = Table(displayName=name, ref=ref); t.tableStyleInfo = TableStyleInfo(name="TableStyleLight9", showRowStripes=True); ws.add_table(t)

# ---------------- README ----------------
ws = wb.active; ws.title = "README"
lines = [
 ("Liberia — biodiversity indicator case study (real data) and import template", "title"),
 (f"Built {TODAY} from the platform's internal data library and published literature. Liberia was not among the platform's 40 default countries.", ""),
 ("", ""),
 ("WHAT THIS FILE IS", "h"),
 ("1. A ready-to-import case study: upload this workbook in Data Hub > Import. The platform reads the sheet named 'Data' automatically.", ""),
 ("2. A template: replace the rows on 'Data' with your own country's values, keeping the column names. Delete rows you do not need.", ""),
 ("3. Policies: upload the same workbook in Policy & Impact > Bulk upload policies — the sheet named 'Policies' is used.", ""),
 ("", ""),
 ("LEGEND", "h"),
 ("Yellow header cells on 'Data' and 'Policies' = columns you edit when re-using the template.", "edit"),
 ("Green rows on 'Data' = values transcribed from literature/portals (not from a machine-readable database).", "lit"),
 ("Blue text = hard-coded input values. Black text on 'Indicators' and 'QA_notes' = formulas that update when you edit 'Data'.", "blue"),
 ("", ""),
 ("HOW TO RE-USE AS A TEMPLATE (5 steps)", "h"),
 ("Step 1. country: any common spelling or ISO2/ISO3 code (e.g. 'Liberia', 'LR', 'LBR').", ""),
 ("Step 2. indicator: a platform indicator id (e.g. forest_pct) or exact catalogue name. A NEW name creates a custom indicator — then fill unit, theme and dpsir.", ""),
 ("Step 3. year + value: one row per country-indicator-year (long format). lower/upper only if your source reports uncertainty.", ""),
 ("Step 4. source: full citation; it is carried into charts, reports and exports. region: leave blank for national values; give a county/province name for sub-national data.", ""),
 ("Step 5. Upload, review the Validation tab (ranges, units, gaps, outliers), name the dataset and click Import. Your rows take precedence over library and live-API data for the same country-indicator.", ""),
 ("", ""),
 ("SHEETS", "h"),
 ("Data — observations in the platform's long format (importable).", ""),
 ("Indicators — metadata for every indicator on 'Data' with live counts and latest values (formulas).", ""),
 ("Sources — citations, licences and access routes for every source used.", ""),
 ("Policies — dated Liberian policy and legal events (importable; used by interrupted-time-series analysis).", ""),
 ("Data_dictionary — every column, its rules and examples.", ""),
 ("QA_notes — coverage checks, known caveats, and indicators still awaiting data for Liberia, with where to obtain them.", ""),
 ("", ""),
 ("CAVEATS", "h"),
 ("Values are as published by each source at the stated vintage; some (e.g. UN SDG mirror, 2020 vintage) have newer releases. EPI and ND-GAIN are single-year snapshots.", ""),
 ("FAO FRA deforestation values are period averages placed at period mid-points (1995, 2005, 2012, 2017).", ""),
]
for i, (t, k) in enumerate(lines, 1):
    c = ws.cell(row=i, column=1, value=t); c.font = B; c.alignment = Alignment(wrap_text=True, vertical="top")
    if k == "title": c.font = Font(name=F, bold=True, size=14, color="0B6E4F")
    elif k == "h": c.font = Font(name=F, bold=True, size=11, color="0B6E4F")
    elif k == "edit": c.fill = EDIT
    elif k == "lit": c.fill = LIT
    elif k == "blue": c.font = BLUE
ws.column_dimensions["A"].width = 150

# ---------------- Data ----------------
ws = wb.create_sheet("Data"); header(ws, COLS)
for j, c in enumerate(COLS, 1):
    if c in ("country", "region", "indicator", "year", "value", "lower", "upper", "unit", "source", "theme", "dpsir"):
        ws.cell(row=1, column=j).fill = PatternFill("solid", fgColor="B8860B")
rows = data + LIT_ROWS
num = {"year", "value", "lower", "upper"}
for i, r in enumerate(rows, 2):
    for j, c in enumerate(COLS, 1):
        v = r.get(c, "")
        if v in ("", None): v = None
        elif c in num: v = int(v) if c == "year" else float(v)
        x = ws.cell(row=i, column=j, value=v); x.font = BLUE if c in num else B
        if c == "value": x.number_format = "#,##0.####"
    if r["data_origin"] == "literature":
        for j in range(1, len(COLS) + 1): ws.cell(row=i, column=j).fill = LIT
ws.cell(row=1, column=3).comment = Comment("Platform id or catalogue name. Unknown names create a custom indicator.", "Platform")
ws.cell(row=1, column=13).comment = Comment("Informational only (ignored on import): library provider or 'literature'.", "Platform")
ws.freeze_panes = "A2"; ws.auto_filter.ref = f"A1:{get_column_letter(len(COLS))}{len(rows)+1}"
widths(ws, [10, 10, 16, 42, 7, 13, 9, 9, 22, 48, 26, 9, 12])
NDATA = len(rows) + 1

# ---------------- Indicators ----------------
ws = wb.create_sheet("Indicators")
icol = ["indicator", "name", "theme", "dpsir", "unit", "direction", "observations (formula)", "first year (formula)", "last year (formula)",
        "latest value (formula)", "publisher", "original code", "vintage", "licence", "method note", "GBF targets", "SDG", "url"]
header(ws, icol)
dirmap = {"1": "Higher is better", "1.0": "Higher is better", "-1": "Lower is better", "-1.0": "Lower is better"}
metas = sorted(meta, key=lambda m: (m["theme"], m["name"]))
extra = [dict(indicator_id="forest_protected", name="Forest area within legally protected areas", theme="Conservation Responses", dpsir="Response",
              unit="% of forest area", dir="1", publisher="UNEP DICF / FDA Liberia", original_code="SDG 15.2.1 sub-indicator", vintage="2019", licence="see source",
              method="Literature value (fills a gap: not in the UN SDG mirror for Liberia)", gbf="T3", sdg="15.2.1", url="https://dicf.unepgrid.ch/"),
         dict(indicator_id="Forest area inside gazetted protected areas", name="Forest area inside gazetted protected areas (custom)", theme="Conservation Responses",
              dpsir="Response", unit="ha", dir="1", publisher="UNEP DICF / FDA Liberia", original_code="", vintage="2019", licence="see source",
              method="Custom indicator example: created automatically on import", gbf="T3", sdg="", url="https://dicf.unepgrid.ch/"),
         dict(indicator_id="Forest area in proposed protected areas", name="Forest area in proposed protected areas (custom)", theme="Conservation Responses",
              dpsir="Response", unit="ha", dir="1", publisher="UNEP DICF / FDA Liberia", original_code="", vintage="2019", licence="see source",
              method="Custom indicator example: created automatically on import", gbf="T3", sdg="", url="https://dicf.unepgrid.ch/")]
R = f"Data!$C$2:$C${NDATA}"; Y = f"Data!$E$2:$E${NDATA}"; V = f"Data!$F$2:$F${NDATA}"
for i, m in enumerate(metas + extra, 2):
    vals = [m["indicator_id"], m["name"], m["theme"], m["dpsir"], m["unit"], dirmap.get(m.get("dir", ""), "Context-dependent"),
            f"=COUNTIF({R},A{i})", f"=_xlfn.MINIFS({Y},{R},A{i})", f"=_xlfn.MAXIFS({Y},{R},A{i})",
            f"=IFERROR(SUMIFS({V},{R},A{i},{Y},I{i})/COUNTIFS({R},A{i},{Y},I{i}),\"\")",
            m.get("publisher", ""), m.get("original_code", ""), m.get("vintage", ""), m.get("licence", ""), m.get("method", ""),
            m.get("gbf", ""), m.get("sdg", ""), m.get("url", "")]
    for j, v in enumerate(vals, 1):
        x = ws.cell(row=i, column=j, value=v if v != "" else None); x.font = B
    ws.cell(row=i, column=10).number_format = "#,##0.###"
ws.freeze_panes = "C2"; ws.auto_filter.ref = f"A1:R{len(metas)+len(extra)+1}"
widths(ws, [18, 44, 26, 10, 22, 16, 12, 10, 10, 14, 36, 22, 20, 14, 40, 12, 9, 40])
NIND = len(metas) + len(extra) + 1

# ---------------- Sources ----------------
ws = wb.create_sheet("Sources")
scol = ["source", "citation", "licence", "accessed / mirror", "url", "indicators (count)"]
header(ws, scol)
SRC = [
 ("World Bank WDI", "World Bank (2026). World Development Indicators. Washington, DC: The World Bank.", "CC BY 4.0", "Gapminder open-numbers mirror of WDI (refreshed Oct 2026)", "https://databank.worldbank.org/source/world-development-indicators", "wdi"),
 ("UN SDG Global Database", "United Nations Statistics Division (2020). Global SDG Indicators Database.", "UN terms of use", "open-numbers SDG mirror (2020 vintage)", "https://unstats.un.org/sdgs/dataportal", "sdg"),
 ("Ocean Health Index", "Ocean Health Index (2025). Global assessment scores 2012-2025. NCEAS, UC Santa Barbara.", "CC BY 4.0", "github.com/OHI-Science/ohi-global", "https://oceanhealthindex.org/", "ohi"),
 ("FAO FRA 2020 / IUCN / Meijer et al.", "FAO (2020) Global Forest Resources Assessment 2020; IUCN (2020) Red List v2020-1; Meijer L.J.J. et al. (2021) Science Advances 7:eaaz5803 — via Our World in Data dataset archive.", "CC BY 4.0 / IUCN terms", "github.com/owid/owid-datasets", "https://ourworldindata.org/", "owid"),
 ("Yale EPI 2024", "Block S. et al. (2024) 2024 Environmental Performance Index. Yale Center for Environmental Law & Policy (Table ES-1).", "CC BY-NC-SA 4.0", "transcribed from report table", "https://epi.yale.edu/", "ind:epi"),
 ("ND-GAIN 2023", "University of Notre Dame Global Adaptation Initiative. ND-GAIN Country Index, vulnerability scores for 2023.", "see source", "transcribed from ranking page", "https://gain-new.crc.nd.edu/ranking/vulnerability", "ind:nd_vuln"),
 ("UNEP DICF / FDA Liberia", "UNEP Digital Information for Community Forestry — Liberia country profile (protected areas as of 2019, citing Forestry Development Authority).", "see source", "web page", "https://dicf.unepgrid.ch/node/95", "literature"),
 ("FDA Liberia", "Forestry Development Authority (n.d.) National Forest Forum brief: Conservation — five protected areas totalling 475,390 ha; ten proposed protected areas totalling 899,849 ha.", "see source", "PDF", "https://www.fda.gov.lr/", "context"),
]
for i, s in enumerate(SRC, 2):
    for j, v in enumerate(s[:5], 1): ws.cell(row=i, column=j, value=v).font = B
    f = (f'=COUNTIFS(Data!$C$2:$C${NDATA},"{s[5][4:]}")' if s[5].startswith("ind:") else
         f'=COUNTIFS(Data!$M$2:$M${NDATA},"{s[5]}")' if s[5] != "context" else 0)
    ws.cell(row=i, column=6, value=f).font = B
    for j in range(1, 7): ws.cell(row=i, column=j).alignment = WRAP
widths(ws, [26, 70, 18, 30, 40, 12])

# ---------------- Policies ----------------
ws = wb.create_sheet("Policies")
pcol = ["country", "year", "title", "type", "description", "url"]
header(ws, pcol)
for j in range(1, 7): ws.cell(row=1, column=j).fill = PatternFill("solid", fgColor="B8860B")
POL = [
 (2002, "National Environmental Policy", "Strategy & plan", "National Environmental Policy of Liberia, listed in the FDA gazettement package history of conservation instruments.", "https://fda.gov.lr/"),
 (2003, "Act for the Establishment of a Protected Forest Area Network", "Protected areas", "Legal basis for a national network of protected forest areas.", "https://fda.gov.lr/"),
 (2003, "Act for the Extension of the Sapo National Park", "Protected areas", "Extends Sapo National Park, Liberia's first national park.", "https://www.clientearth.org/latest/documents/liberia-law-database/"),
 (2006, "National Forestry Reform Law", "Legislation", "Sustainable management, conservation and protection of forest land; '3Cs' approach (commercial, community, conservation).", "https://leap.unep.org/en/countries/lr/national-legislation/national-forestry-reform-law-2006"),
 (2009, "Community Rights Law with Respect to Forest Lands", "Legislation", "Recognises community ownership of forest resources (approved 16 October 2009).", "https://faolex.fao.org/en/documents/LEX-FAOC143892/community-rights-law-of-2009-lbr-2009"),
 (2014, "Liberia-Norway Letter of Intent on forests (REDD+)", "Finance & markets", "Norway pledges US$150 million to support development that reduces deforestation and forest degradation.", "https://www.forest-trends.org/"),
 (2016, "Gola Forest National Park established", "Protected areas", "Second national park, Gbarpolu and Grand Cape Mount counties.", "https://savetheelephants.org/news/liberia-threatened-species-find-lasting-home-in-liberia-guinea-forest"),
 (2016, "National Wildlife Conservation and Protected Area Management Law", "Legislation", "Adopted 5 October 2016; amplifies conservation provisions of the 2006 forestry law.", "https://dicf.unepgrid.ch/node/95"),
 (2017, "Regulation to the Community Rights Law (amended)", "Legislation", "FDA regulation published 17 May 2017.", "https://www.forest-trends.org/wp-content/uploads/2023/09/Liberia-FDA-forest-lands-regulation.pdf"),
 (2017, "Grebo-Krahn National Park Act", "Protected areas", "Establishes the 961 km² Grebo-Krahn National Park (approved 9 October 2017); about 300 western chimpanzees.", "https://news.mongabay.com/2017/09/liberian-park-protects-critically-endangered-western-chimpanzees/"),
 (2018, "Land Rights Act", "Legislation", "Recognises customary land ownership by communities (19 September 2018).", "https://faolex.fao.org/en/documents/LEX-FAOC182407/land-rights-act-lbr-2018"),
]
for i, (y, t, ty, d, u) in enumerate(POL, 2):
    for j, v in enumerate(["Liberia", y, t, ty, d, u], 1):
        x = ws.cell(row=i, column=j, value=v); x.font = BLUE if j == 2 else B; x.alignment = WRAP
widths(ws, [10, 7, 46, 18, 70, 50])
table(ws, f"A1:F{len(POL)+1}", "Policies")

# ---------------- Data dictionary ----------------
ws = wb.create_sheet("Data_dictionary")
header(ws, ["column", "required", "type", "rule", "example"])
DD = [
 ("country", "yes", "text", "Country name (any common spelling) or ISO2/ISO3 code. 'World' accepted.", "Liberia / LR / LBR"),
 ("region", "no", "text", "Sub-national unit (county, province, district). Blank = national value.", "Grand Gedeh"),
 ("indicator", "yes", "text", "Platform indicator id or exact catalogue name; a new name creates a custom indicator.", "forest_pct"),
 ("indicator_name", "no", "text", "Human-readable name, for your reference (ignored on import).", "Forest area"),
 ("year", "yes", "integer", "Four-digit year; dates are truncated to the year.", "2020"),
 ("value", "yes", "number", "Numeric value in the stated unit; thousand separators are removed.", "79.1"),
 ("lower / upper", "no", "number", "Published uncertainty bounds only — the platform never invents them.", "0.22 / 0.33"),
 ("unit", "recommended", "text", "Checked against the catalogue unit; mismatches are flagged in Validation.", "% of land area"),
 ("source", "recommended", "text", "Full citation; carried into charts, reports and exports.", "World Bank WDI (2026)"),
 ("theme", "new indicators", "text", "One of the 13 platform themes (see 'Indicators').", "Conservation Responses"),
 ("dpsir", "new indicators", "text", "Driver | Pressure | State | Impact | Response.", "Response"),
 ("data_origin", "no", "text", "Informational provenance tag (ignored on import).", "wdi / literature"),
]
for i, r in enumerate(DD, 2):
    for j, v in enumerate(r, 1): x = ws.cell(row=i, column=j, value=v); x.font = B; x.alignment = WRAP
widths(ws, [16, 14, 10, 80, 26])

# ---------------- QA notes ----------------
ws = wb.create_sheet("QA_notes")
ws["A1"] = "Coverage checks (formulas)"; ws["A1"].font = Font(name=F, bold=True, size=12, color="0B6E4F")
qa = [("Observations on Data", f"=COUNTA(Data!$F$2:$F${NDATA})"),
      ("Indicators on Data", f"=COUNTA(Indicators!$A$2:$A${NIND})"),
      ("Indicators with ≥10 years of data", f'=COUNTIF(Indicators!$G$2:$G${NIND},">=10")'),
      ("Single-year snapshots", f"=COUNTIF(Indicators!$G$2:$G${NIND},1)"),
      ("Earliest year", f"=MIN(Data!$E$2:$E${NDATA})"), ("Latest year", f"=MAX(Data!$E$2:$E${NDATA})"),
      ("Literature-sourced rows", f'=COUNTIF(Data!$M$2:$M${NDATA},"literature")'),
      ("Rows missing a value (should be 0)", f'=COUNTBLANK(Data!$F$2:$F${NDATA})'),
      ("Policy events", "=COUNTA(Policies!$A$2:$A$200)")]
for i, (k, f) in enumerate(qa, 2):
    ws.cell(row=i, column=1, value=k).font = BB; ws.cell(row=i, column=2, value=f).font = B
r0 = len(qa) + 3
ws.cell(row=r0, column=1, value="Caveats").font = Font(name=F, bold=True, size=12, color="0B6E4F")
cav = ["UN SDG series come from a 2020-vintage mirror; check unstats.un.org for newer releases before formal reporting.",
       "OHI scores use assessment year; each assessment uses the most recent data available to it (not strictly the same calendar year).",
       "Threatened-species counts (WDI EN.*.THRD.NO) are snapshots of the IUCN Red List and should not be read as trends.",
       "Deforestation (FAO FRA 2020) values are annual averages for 1990-2000, 2000-2010, 2010-2015 and 2015-2020, placed at mid-points.",
       "EPI 2024 and ND-GAIN 2023 are single-year scores; the platform shows them as points, not trends.",
       "Literature values (green rows) were transcribed by hand; verify against the cited source before formal citation."]
for k, t in enumerate(cav, r0 + 1):
    x = ws.cell(row=k, column=1, value="• " + t); x.font = B
r1 = r0 + len(cav) + 2
ws.cell(row=r1, column=1, value="Indicators with no open data for Liberia yet (the platform shows no values — fill them with this template)").font = Font(name=F, bold=True, size=12, color="0B6E4F")
header(ws, ["indicator", "name", "theme", "unit", "data status / where to obtain real data"], row=r1 + 1)
for k, m in enumerate(modelled, r1 + 2):
    for j, v in enumerate([m["id"], m["name"], m["theme"], m["unit"], m["model_method"]], 1):
        x = ws.cell(row=k, column=j, value=v); x.font = B; x.alignment = WRAP
widths(ws, [38, 40, 26, 22, 110])
ws.column_dimensions["B"].width = 40

OUT.parent.mkdir(parents=True, exist_ok=True)
wb.save(OUT); print("saved", OUT, len(rows), "rows,", NIND - 1, "indicators,", len(POL), "policies,", len(modelled), "awaiting data")
