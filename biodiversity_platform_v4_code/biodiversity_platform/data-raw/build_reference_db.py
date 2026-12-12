"""Convert Biodiversity_Indicators_Global_Reference_Database.xlsx (all six sheets) into
inst/extdata/reference/*.csv and add the platform crosswalk:
  readme.csv, master_register.csv (+ platform_ids), data_sources.csv (+ access status),
  organisations.csv, framework_crosswalk.csv, definitions.csv
Run from the project root: python3 data-raw/build_reference_db.py"""
import csv, pathlib, openpyxl
SRC = pathlib.Path("data-raw/Biodiversity_Indicators_Global_Reference_Database.xlsx")
OUT = pathlib.Path("inst/extdata/reference"); OUT.mkdir(parents=True, exist_ok=True)
wb = openpyxl.load_workbook(SRC, read_only=True, data_only=True)
def rows(name, header_row=0):
    r = [[("" if v is None else str(v).strip()) for v in row] for row in wb[name].iter_rows(values_only=True)]
    hdr = r[header_row]; body = [x for x in r[header_row + 1:] if any(x)]
    return hdr, body
def write(fname, hdr, body):
    with (OUT / fname).open("w", newline="", encoding="utf-8") as f:
        w = csv.writer(f); w.writerow(hdr); w.writerows(body)

# Register ID -> platform indicator ids (manual crosswalk, reviewed against the register text)
MAP = {
 "G001": "g_lpi;lpi;fw_lpi", "G002": "rli;g_rli", "G003": "rle", "G004": "eai;forest_pct", "G005": "ehi", "G006": "bii",
 "G007": "bhi", "G008": "shi", "G009": "farm_bird;bird_idx", "G010": "ssii", "G011": "breeds_risk", "G012": "pgr_access;cwr_exsitu",
 "G013": "mti", "G014": "fish_stocks;g_fish_stocks", "G015": "wetland;wetland_km2;surface_water;water_body_pct",
 "G016": "forest_pct;forest_km2;g_forest", "G017": "flii", "G018": "pa_total;pa_land;mpa;g_pa;kba_terr;kba_fw;kba_mtn;kba_mar",
 "G019": "pame", "G020": "protconn;habitat_conn", "G021": "restoration", "G022": "ias;ias_legis;g_ias_records",
 "G023": "n_dep;n_surplus;eutroph;fert", "G024": "pesticide", "G025": "eco_fp;biocap", "G026": "water_fp;fw_withdraw;water_stress",
 "G027": "mti;fish_capture", "G028": "mangrove", "G029": "coral", "G030": "ohi;marine_bio;coastal_qual;ohi_spp;ohi_cw;ohi_cs;ohi_cp;ohi_fis",
 "G031": "bio_awareness;env_edu", "G032": "cons_spend;bio_oda;g_cons_fund", "G033": "harmful_sub;ffs_gdp", "G034": "spatial_plan",
 "G035": "forest_carbon;soc;poll_dep;ohi_cp;ohi_cs", "G036": "ipl_rights;icca", "G037": "ncs_invest", "G038": "urban_green",
 "G039": "", "G040": "", "G041": "", "G042": "rle", "G043": "forest_pct;intact_land;mangrove;wetland;eai", "G044": "ne500",
 "G045": "forest_carbon;soc;poll_dep;ohi_cp", "G046": "nbsap_align", "G047": "cons_spend", "G048": "green_bonds;pes;offsets",
 "G049": "spatial_plan", "G050": "restoration", "G051": "pa_total;pa_land;mpa;oecm;g_pa", "G052": "fish_stocks;g_fish_stocks",
 "G053": "ias;g_ias_records;ias_legis", "G054": "n_surplus;fert;eutroph", "G055": "pesticide",
 "G056": "temp_anom;g_temp;clim_velocity;cri;nd_vuln", "G057": "wildlife_trade;fish_capture;ecotourism",
 "G058": "sust_ag;organic;forest_cert;forest_mgmt", "G059": "forest_carbon;soc;poll_dep;ohi_cp", "G060": "urban_green",
 "G061": "abs_permits;nagoya", "G062": "nbsap_align;seea_impl", "G063": "biz_disclosure", "G064": "food_loss;material_fp;dmc_pc;eco_fp",
 "G065": "harmful_sub;ffs_gdp;env_tax", "G066": "bio_oda;g_cons_fund", "G067": "cons_tech",
 "G068": "gbif_records;research_pubs;rl_assessed;citizen_sci", "G069": "ipl_rights;icca", "G070": "gender_bio",
 "G071": "bird_idx;butterfly;farm_bird", "G072": "rli", "G073": "", "G074": "forest_pct;agri_land;wetland", "G075": "breeds_risk",
 "G076": "pa_total;pa_land", "G077": "", "G078": "mti", "G079": "fragmentation", "G080": "river_conn;dams",
 "G081": "forest_biomass;forest_carbon", "G082": "temp_forest", "G083": "n_surplus", "G084": "sust_ag;organic", "G085": "eco_fp;biocap",
 "G086": "bio_awareness;env_edu", "G087": "butterfly;bird_idx", "G088": "pa_land;pame", "G089": "restoration;intact_land",
 "G090": "gen_he;ne500", "G091": "n_dep;ias;eutroph", "G092": "lpi", "G093": "eii", "G094": "wetland;seagrass;bird_idx",
 "G095": "rli;thr_mam;thr_bird", "G096": "wetland;wetland_km2", "G097": "ias", "G098": "rle", "G099": "water_quality;river_conn",
 "G100": "msa;bii", "G101": "bio_fp;eco_fp", "G102": "", "G103": "kba_terr;kba_fw;kba_mtn;kba_mar", "G104": "", "G105": "spi",
 "G106": "forest_cert;cert;forest_mgmt", "G107": "poll_idx;bee_div;poll_dep", "G108": "soil_bio;soc",
 "G109": "plastic_density;plastic_ocean;plastic_mismanaged;g_plastic;g_microplastic", "G110": "water_quality", "G111": "g_ph;g_sea_level",
 "G112": "seea_impl",
}
hdr, body = rows("Master Register")
write("master_register.csv", hdr + ["Platform indicator ids"], [b + [MAP.get(b[0], "")] for b in body])
h2, b2 = rows("Read Me"); write("readme.csv", h2, b2)
h3, b3 = rows("Organisations & Sources"); write("organisations.csv", h3, b3)
h4, b4 = rows("Framework Crosswalk"); write("framework_crosswalk.csv", h4, b4)
h5, b5 = rows("Definitions"); write("definitions.csv", h5, b5)

# Data sources: header row is the 4th row; add the access we established for each source
ACCESS = {
 "Bird species distribution data": ("Licensed portal (BirdLife Data Zone); no open national bulk table", "KBA protection coverage via UN SDG 14.5.1/15.1.2/15.4.1 (BirdLife is co-custodian)", "kba_terr;kba_fw;kba_mtn;kba_mar"),
 "Global Wetlands Map (GWM v3)": ("Gridded raster (CIFOR portal, not reachable from the build server)", "Substituted by JRC surface-water extent (UN SDG 6.6.1) in the library", "surface_water;water_body_pct;wetland_km2"),
 "Global bioclimatic indicators from reanalysis (1979–2018)": ("Copernicus CDS (account + API)", "Substituted by NASA GISTEMP global temperature and WDI precipitation", "g_temp;precip"),
 "Essential Climate Variables / climate model projections (SS-DBEM)": ("Copernicus CDS (account + API)", "Global sea level (NOAA/EPA) and CO2 (NOAA) added as climate ECVs", "g_sea_level;g_co2"),
 "European Breeding Bird Atlas (EBBA1 / EBBA2)": ("Europe-only atlas (grid occupancy), request-based", "Not converted to national series; upload via Data Hub for European studies", ""),
 "Fish catch and abundance in European seas": ("EEA Datahub (European seas only)", "Global equivalents in the library: WDI capture/aquaculture, OHI fisheries, FAO fish stocks", "fish_capture;aquaculture;ohi_fis;g_fish_stocks"),
 "EU ecological productivity change due to land use (2000–2019)": ("EEA indicator (EU only)", "Not converted (EU-only); global land-use pressure from Human Footprint", "human_fp;intact_land"),
 "Ecological footprint of European countries": ("EEA indicator (based on GFN accounts)", "IN LIBRARY: Ecological Footprint and Biocapacity per capita (NFBA 2025 edition, data year 2022)", "eco_fp;biocap"),
 "Global and European sea-level rise": ("EEA indicator; global series also published by US EPA/NOAA", "IN LIBRARY: global mean sea level 1993-2023 (EPA/NOAA)", "g_sea_level"),
 "Flood mapping in the EU": ("Modelled hazard rasters (EU only)", "Not converted; climate-hazard context via Climate Risk Index and ND-GAIN", "cri;nd_vuln"),
 "World Settlement Footprint (WSF) Evolution / urbanisation trend": ("DLR geoservice rasters (registration)", "Substituted by WDI urban land area (CIESIN) in the library", "urban_land;urban"),
 "Forest trends and carbon / forest carbon stocks": ("Great Britain only", "Global forest biomass/carbon via FAO FRA (UN SDG 15.2.1) in the library", "forest_biomass"),
 "IBAT biodiversity screening datasets": ("Commercial licence", "Not accessible openly; underlying KBA, WDPA and Red List indicators are in the library", "kba_terr;pa_total;rli"),
 "Global Fishing Effort": ("IMAS metadata portal (download not reachable from the build server)", "Fishing pressure proxies in the library: WDI capture production, OHI fisheries", "fish_capture;ohi_fis"),
 "Key Biodiversity Areas (KBA) database / Digital Observatory for Protected Areas (DOPA)": ("KBA data by request; summary statistics via UN SDG", "IN LIBRARY: KBA protection coverage (terrestrial, freshwater, mountain, marine)", "kba_terr;kba_fw;kba_mtn;kba_mar"),
 "Biodiversity Indicators Dashboard": ("Interactive dashboard (Americas)", "Not converted; reference only", ""),
 "Climate Risk Index (CRI)": ("Report tables (PDF)", "IN LIBRARY: CRI 2025 long-term score 1993-2022 for 173 countries (transcribed)", "cri"),
 "Global Human Footprint (Geographic), Version 2 (1995–2004)": ("SEDAC v2 superseded; temporally consistent 2000-2013 rasters on GitHub (Williams et al. 2020)", "IN LIBRARY: national mean Human Footprint and % intact land 2000-2013, computed from the rasters", "human_fp;intact_land"),
 "Global Biodiversity Data and Analytics Service (GBDAS) / Global Species Database": ("World Bank data catalogue", "Threatened species counts from WDI/IUCN are in the library", "thr_mam;thr_bird;thr_fish;thr_plant"),
 "WWF species directory / threatened species catalogue": ("Reference catalogue (species pages)", "Reference only; threatened/endemic species counts from IUCN are in the library", "endemic;endemic_thr"),
 "Biodiversity Baseline Toolkit (Guidance Note 12.1)": ("Site-level field protocol (not a dataset)", "Not applicable to national indicators", ""),
 "GBIF occurrence data": ("Open API (api.gbif.org)", "LIVE API: occurrence counts retrieved when the server has internet access (Data Hub > Live data)", "gbif_records"),
 "Disturbance and Resources Across Global Grasslands (DRAGNet)": ("Research network (site experiments)", "Not applicable to national indicators", ""),
 "Global Climate Risk Index (GCRI) – duplicate listing of Climate Risk Index": ("Duplicate of the Climate Risk Index entry", "IN LIBRARY (see Climate Risk Index)", "cri"),
}
r = [[("" if v is None else str(v).strip()) for v in row] for row in wb["Biodiversity Data Sources"].iter_rows(values_only=True)]
title = r[0][0]; sub = r[1][0]; hdr = r[3]; body = [x for x in r[4:] if any(x)]
out = []
for b in body:
    a = ACCESS.get(b[1], ("", "", ""))
    status = ("In data library" if a[1].startswith("IN LIBRARY") else "Live API" if a[1].startswith("LIVE") else
              "Reference only (no open national data)" if a[1].startswith(("Not ", "Reference only")) else "Substituted by equivalent open data")
    out.append(b + [status, a[0], a[1], a[2]])
write("data_sources.csv", hdr + ["Platform access status", "Access route", "What the platform uses", "Platform indicator ids"], out)
with (OUT / "data_sources_title.txt").open("w", encoding="utf-8") as f: f.write(title + "\n" + sub + "\n")
unmapped = [b[1] for b in body if b[1] not in ACCESS]
print(f"register {len(body)} rows; mapped {sum(1 for k,v in MAP.items() if v)}; data sources {len(out)}; unmapped sources: {unmapped}")
