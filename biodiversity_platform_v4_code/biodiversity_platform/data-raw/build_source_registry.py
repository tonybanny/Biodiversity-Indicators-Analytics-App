"""Convert the user-supplied portal registry (Biodiversity_Data_Portals_UKEU_Global.xlsx)
into inst/extdata/source_registry.csv: one row per source/indicator entry, with the URL
extracted, a theme, the platform indicator ids it informs, and whether its data are already
in the internal data library. Run: python3 data-raw/build_source_registry.py (from project root)."""
import csv, re, openpyxl, pathlib
SRC = pathlib.Path("data-raw/Biodiversity_Data_Portals_UKEU_Global.xlsx")
OUT = pathlib.Path("inst/extdata/source_registry.csv")
wb = openpyxl.load_workbook(SRC, read_only=True)

KEYS = [  # (regex, indicator ids)
    (r"living planet", "lpi;g_lpi;fw_lpi"), (r"red list", "rli;g_rli;rl_assessed"),
    (r"protected area|protected planet|wdpa", "pa_total;pa_land;mpa;g_pa"), (r"key biodiversity area|\bkba", "kba_terr;kba_fw;kba_mtn;kba_mar"),
    (r"ocean health", "ohi;marine_bio;coastal_qual"), (r"species habitat index", "shi"), (r"species protection index", "spi"),
    (r"intactness", "bii"), (r"ecosystem integrity", "eii"), (r"forest landscape integrity", "flii"),
    (r"deforest|forest (area|cover|loss)|tree cover", "forest_pct;forest_km2;defor;g_defor"), (r"forest.*(certif|fsc|pefc)|certif", "forest_cert;cert"),
    (r"sustainable forest management", "forest_mgmt"), (r"mangrove", "mangrove"), (r"coral", "coral"), (r"seagrass", "seagrass"),
    (r"wetland", "wetland"), (r"fish(eries)? stock|overfish", "fish_stocks;overfishing"), (r"marine trophic|catch", "fish_capture"),
    (r"invasive|alien", "ias;g_ias_records"), (r"plastic|marine litter|debris", "plastic_density;plastic_ocean;g_plastic"),
    (r"nitrogen|nutrient", "n_dep;n_surplus"), (r"pesticide", "pesticide"), (r"ecological footprint", "eco_fp;biocap"),
    (r"material footprint", "material_fp"), (r"official development assistance|\boda\b|biodiversity finance|funding", "bio_oda;g_cons_fund;cons_spend"),
    (r"pollinat|\bbee", "poll_idx;bee_div;poll_dep"), (r"genetic", "gen_he;ne500;pgr_access"), (r"breed", "breeds_risk"),
    (r"farmland bird|wild bird|bird", "bird_idx;farm_bird"), (r"butterfl", "butterfly"), (r"mountain green", "mgci"),
    (r"land degradation|degraded land", "land_degraded;soil_degr"), (r"water quality", "water_quality"), (r"eutroph|chlorophyll", "eutroph"),
    (r"temperature|warming", "temp_anom;g_temp"), (r"acidif|\bph\b", "g_ph"), (r"gbif|occurrence record", "gbif_records"),
    (r"oecm|other effective", "oecm"), (r"protconn|connectivity|connectedness", "protconn;habitat_conn;river_conn"),
    (r"management effectiveness|pame", "pame"), (r"subsid", "harmful_sub"), (r"restor", "restoration"), (r"urban green|green space", "urban_green"),
    (r"organic", "organic"), (r"peat", "peat"), (r"habitat condition|habitat extent", "eii;bii"), (r"endemic", "endemic"),
    (r"awareness|attitude", "env_edu;citizen_sci"), (r"citizen science|volunteer", "citizen_sci"), (r"soil carbon|soil organic", "soc"),
    (r"carbon stock|biomass", "forest_carbon;forest_biomass"), (r"water stress|withdrawal", "water_stress;fw_withdraw"),
    (r"emission|greenhouse", "ghg_total;co2_pc"), (r"vulnerab", "nd_vuln"), (r"environmental performance", "epi"),
]
LIB = [  # registry source text -> library feed
    (r"world bank|wdi", "In library: World Bank WDI"), (r"iucn", "In library: IUCN Red List (RLI, threatened & endemic species)"),
    (r"unep.?wcmc|protected planet", "In library: protected-area coverage (WDI ER.* series, UNEP-WCMC)"),
    (r"birdlife|key biodiversity", "In library: KBA coverage (UN SDG 14.5.1/15.1.2/15.4.1)"), (r"\bfao\b|forest resources assessment", "In library: FAO FRA / FAOSTAT"),
    (r"ocean health|ohi", "In library: Ocean Health Index"), (r"wwf|zsl|living planet", "In library: Living Planet Report 2024 (global)"),
    (r"yale|environmental performance", "In library: EPI 2024"), (r"notre dame|nd-gain", "In library: ND-GAIN 2023"),
    (r"unstats|sdg global database|united nations statistics", "In library: UN SDG Global Database"),
    (r"nasa|giss", "In library: NASA GISTEMP"), (r"noaa", "In library: NOAA Mauna Loa CO2"), (r"copernicus", "In library: Copernicus ocean pH (global)"),
    (r"copernicus|c3s|era5", "Related indicator in library (global temperature from NASA GISTEMP)"),
]
def url_of(*txt):
    for t in txt:
        m = re.search(r"https?://\S+", t or "")
        if m: return m.group(0).rstrip(").,;")
    for t in txt:  # bare domains like 'bipindicators.net'
        m = re.search(r"\b([a-z0-9-]+\.)+(org|net|int|gov|uk|eu|com|fr|mg|edu|io)(/\S*)?", (t or "").lower())
        if m: return "https://" + m.group(0).rstrip(").,;")
    return ""
def theme_ids(text):
    t = (text or "").lower(); ids = []
    for rx, v in KEYS:
        if re.search(rx, t): ids += v.split(";")
    return ";".join(dict.fromkeys(ids))
LIB_IDS = set()
_man = pathlib.Path("inst/extdata/library/library_manifest.csv")
if _man.exists():
    with _man.open(encoding="utf-8") as f: LIB_IDS = {r["indicator_id"] for r in csv.DictReader(f)}
def lib_status(text, ids):
    t = (text or "").lower(); hit = set(ids.split(";")) & LIB_IDS if ids else set()
    if hit:
        ONLY = {"In library: NASA GISTEMP": {"g_temp"}, "In library: NOAA Mauna Loa CO2": {"g_co2"},
                "In library: Copernicus ocean pH (global)": {"g_ph"},
                "Related indicator in library (global temperature from NASA GISTEMP)": {"g_temp"}}
        for rx, v in LIB:
            if re.search(rx, t) and (v not in ONLY or hit & ONLY[v]): return v + " [" + ", ".join(sorted(hit)) + "]"
        return "Related indicator in library from another source [" + ", ".join(sorted(hit)) + "]"
    return "Portal: download or request manually, then import via Data Hub"

rows = []
uk = list(wb["Biodiversity_Databases_UK"].iter_rows(values_only=True))
for r in uk[2:]:
    if not r or not r[1]: continue
    txt = " ".join(str(x) for x in r if x)
    rows.append(dict(scope="UK & Europe", source=str(r[1]).strip(), originator=str(r[2] or "").strip(), period=str(r[3] or "").strip(),
                     data_type=str(r[4] or "").strip(), elements=str(r[5] or "").strip(), habitat=str(r[6] or "").strip(),
                     description=str(r[7] or "").strip(), url=url_of(r[8], r[9]), link_text=str(r[8] or "").strip(),
                     access=str(r[10] or "Open/unspecified").strip(), indicator_ids=theme_ids(txt), library_status=lib_status(txt, theme_ids(txt))))
g = list(wb["Biodiversity_Databases_Global2"].iter_rows(values_only=True))
last = ""
for r in g[1:]:
    if not r or not any(r): continue
    src = (r[0] or "").strip()
    link = str(r[1] or "").strip(); desc = str(r[2] or "").strip()
    if not src:
        src = "Madagascar PNAE national indicators" if "pnae.mg" in link else "(source not named)"
    txt = " ".join([src, link, desc])
    rows.append(dict(scope="Global", source=src, originator=src, period="", data_type="Indicator", elements="", habitat="",
                     description=desc, url=url_of(link), link_text=link, access="Open/unspecified",
                     indicator_ids=theme_ids(txt), library_status=lib_status(txt, theme_ids(txt))))
# de-duplicate identical entries
seen = set(); out = []
for i, r in enumerate(rows):
    k = (r["source"], r["link_text"], r["description"][:200])
    if k in seen: continue
    seen.add(k); r = {"registry_id": len(out) + 1, **r}; out.append(r)
OUT.parent.mkdir(parents=True, exist_ok=True)
with OUT.open("w", newline="", encoding="utf-8") as f:
    w = csv.DictWriter(f, fieldnames=list(out[0].keys())); w.writeheader(); w.writerows(out)
n_lib = sum(not r["library_status"].startswith("Portal") for r in out)
n_ind = sum(bool(r["indicator_ids"]) for r in out)
print(f"{len(out)} registry entries ({len(rows)} before de-duplication); {n_ind} linked to platform indicators; {n_lib} already in the data library")
