# =============================================================================
# 03_catalogue.R — indicator catalogue (single source of truth)
#
# v18 had three disagreeing indicator lists (thematic_lookup, the 80-item
# framework and thematic_lookup_complete) whose names did not match the data
# ("Forest Cover" vs "Forest Cover Percentage", "Species Richness" vs
# "Species Richness Index"...), so 11 of the 19 data-backed indicators were
# unreachable from the UI. Every indicator now has one stable `id`, and all
# classification schemes (theme, macro-category, DPSIR, GBF, SDG) are columns
# of this table.
#
# Field guide
#   dir      +1 higher is better, -1 lower is better, 0 neutral/contextual
#   lo, hi   plausible national range used ONLY to generate modelled series
#   trend    modelled annual change: relative (growth = "mult") or absolute ("add")
#   min_b/max_b  hard physical bounds (used for validation, CIs and forecasts)
#   wdi      World Bank WDI code (live fetch) — `wdi_alt` is tried if retired
#   sdg_series   UN SDG Global Database series code (live fetch)
#   scale    "national" or "global" (global aggregates are shown for World only)
#   restrict modelled only for: tropical | coastal | boreal | arctic
# =============================================================================

THEMES <- c(
  "Species & Populations", "Genetic Diversity", "Terrestrial Ecosystems",
  "Freshwater Ecosystems", "Marine & Coastal", "Climate & Atmosphere",
  "Land-Use & Pollution Pressures", "Socio-economic Drivers",
  "Agriculture & Food Systems", "Conservation Responses",
  "Governance & Finance", "Ecosystem Services & Natural Capital",
  "Knowledge & Monitoring"
)

THEME_TO_MACRO <- c(
  "Species & Populations" = "Species Diversity",
  "Genetic Diversity" = "Species Diversity",
  "Terrestrial Ecosystems" = "Habitats & Ecosystems",
  "Freshwater Ecosystems" = "Habitats & Ecosystems",
  "Marine & Coastal" = "Habitats & Ecosystems",
  "Climate & Atmosphere" = "Environmental Pressures",
  "Land-Use & Pollution Pressures" = "Environmental Pressures",
  "Socio-economic Drivers" = "Drivers & Socio-economics",
  "Agriculture & Food Systems" = "Drivers & Socio-economics",
  "Conservation Responses" = "Conservation Responses",
  "Governance & Finance" = "Conservation Responses",
  "Ecosystem Services & Natural Capital" = "Ecosystem Services & Natural Capital",
  "Knowledge & Monitoring" = "Conservation Responses"
)

THEME_ICONS <- c(
  "Species & Populations" = "paw", "Genetic Diversity" = "dna",
  "Terrestrial Ecosystems" = "tree", "Freshwater Ecosystems" = "water",
  "Marine & Coastal" = "fish", "Climate & Atmosphere" = "temperature-high",
  "Land-Use & Pollution Pressures" = "industry", "Socio-economic Drivers" = "users",
  "Agriculture & Food Systems" = "wheat-awn", "Conservation Responses" = "shield-halved",
  "Governance & Finance" = "landmark", "Ecosystem Services & Natural Capital" = "seedling",
  "Knowledge & Monitoring" = "microscope"
)

DPSIR_LEVELS <- c("Driver", "Pressure", "State", "Impact", "Response")

GBF_LABELS <- c(
  A = "Goal A — Ecosystems, species & genetic diversity",
  B = "Goal B — Sustainable use & nature's contributions",
  C = "Goal C — Fair & equitable benefit-sharing",
  D = "Goal D — Means of implementation",
  T1 = "T1 Biodiversity-inclusive spatial planning", T2 = "T2 Restore 30% of degraded ecosystems",
  T3 = "T3 Conserve 30% of land & sea (30x30)", T4 = "T4 Halt extinction, maintain genetic diversity",
  T5 = "T5 Sustainable, safe & legal use and trade", T6 = "T6 Reduce invasive alien species",
  T7 = "T7 Reduce pollution (nutrients, pesticides, plastic)", T8 = "T8 Minimise climate change impacts",
  T9 = "T9 Sustainable management of wild species", T10 = "T10 Sustainable agriculture, fisheries & forestry",
  T11 = "T11 Restore nature's contributions to people", T12 = "T12 Urban green & blue spaces",
  T13 = "T13 Access & benefit-sharing", T14 = "T14 Mainstream biodiversity in decisions",
  T15 = "T15 Business assessment & disclosure", T16 = "T16 Sustainable consumption, less waste",
  T17 = "T17 Biosafety", T18 = "T18 Reform harmful incentives", T19 = "T19 Mobilise finance",
  T20 = "T20 Capacity-building & technology", T21 = "T21 Knowledge & data for decisions",
  T22 = "T22 Rights & participation of IPLCs", T23 = "T23 Gender equality"
)

# Compact constructor --------------------------------------------------------
ind <- function(id, name, theme, dpsir, unit, dir, lo, hi, trend = 0,
                min_b = -Inf, max_b = Inf, source = "", url = "",
                wdi = NA, wdi_alt = NA, sdg_series = NA, gbf = NA, sdg = NA,
                scale = "national", growth = "mult", restrict = NA,
                year_from = NA, step = 1L, desc = "", model = TRUE) {
  tibble::tibble(id = id, name = name, theme = theme, dpsir = dpsir, unit = unit,
                 dir = dir, lo = lo, hi = hi, trend = trend, min_b = min_b, max_b = max_b,
                 source = source, url = url, wdi = wdi, wdi_alt = wdi_alt,
                 sdg_series = sdg_series, gbf = gbf, sdg = sdg, scale = scale,
                 growth = growth, restrict = restrict, year_from = year_from,
                 step = as.integer(step), desc = desc, model = model)
}

T_SP <- THEMES[1]; T_GE <- THEMES[2]; T_TE <- THEMES[3]; T_FW <- THEMES[4]
T_MA <- THEMES[5]; T_CL <- THEMES[6]; T_PR <- THEMES[7]; T_SE <- THEMES[8]
T_AG <- THEMES[9]; T_CR <- THEMES[10]; T_GF <- THEMES[11]; T_ES <- THEMES[12]
T_KM <- THEMES[13]

WB  <- function(code) paste0("https://data.worldbank.org/indicator/", code)
SDGDB <- "https://unstats.un.org/sdgs/dataportal"

build_catalogue <- function() {
  dplyr::bind_rows(
    # ---------------- Species & Populations ---------------------------------
    ind("rli", "Red List Index", T_SP, "State", "Index (0-1)", 1, 0.65, 0.95, -0.002, 0, 1,
        "IUCN Red List / UN SDG Global Database", SDGDB, sdg_series = "ER_RSK_LST",
        gbf = "A;T4", sdg = "15.5.1", growth = "add",
        desc = "Aggregate extinction risk across comprehensively assessed species groups; 1 = all Least Concern, 0 = all extinct."),
    ind("lpi", "Living Planet Index (national)", T_SP, "State", "Index (1970 = 1)", 1, 0.6, 1.0, -0.011, 0, 3,
        "WWF/ZSL Living Planet Database", "https://www.livingplanetindex.org/", gbf = "A",
        desc = "Average relative change in monitored vertebrate population abundance. National LPIs are not officially published for most countries — import national population data to populate this indicator."),
    ind("shi", "Species Habitat Index", T_SP, "State", "% of 2001 suitable habitat", 1, 88, 100, -0.003, 0, 120,
        "Map of Life / GEO BON", "https://mol.org/indicators/habitat", gbf = "A", sdg = "15.5",
        desc = "Change in suitable habitat area and connectivity for terrestrial vertebrates."),
    ind("spi", "Species Protection Index", T_SP, "Response", "Score (0-100)", 1, 20, 70, 0.015, 0, 100,
        "Map of Life", "https://mol.org/indicators/protection", gbf = "T3",
        desc = "Average proportion of species' suitable habitat inside protected areas relative to targets."),
    ind("thr_mam", "Threatened mammal species", T_SP, "State", "Number of species", -1, 5, 200, 0.01, 0, 5000,
        "IUCN Red List via World Bank WDI", WB("EN.MAM.THRD.NO"), wdi = "EN.MAM.THRD.NO", gbf = "T4",
        desc = "Mammal species classified as Critically Endangered, Endangered or Vulnerable."),
    ind("thr_bird", "Threatened bird species", T_SP, "State", "Number of species", -1, 5, 180, 0.01, 0, 5000,
        "IUCN Red List via World Bank WDI", WB("EN.BIR.THRD.NO"), wdi = "EN.BIR.THRD.NO", gbf = "T4"),
    ind("thr_fish", "Threatened fish species", T_SP, "State", "Number of species", -1, 5, 250, 0.012, 0, 5000,
        "IUCN Red List via World Bank WDI", WB("EN.FSH.THRD.NO"), wdi = "EN.FSH.THRD.NO", gbf = "T4"),
    ind("thr_plant", "Threatened higher-plant species", T_SP, "State", "Number of species", -1, 5, 600, 0.012, 0, 20000,
        "IUCN Red List via World Bank WDI", WB("EN.HPT.THRD.NO"), wdi = "EN.HPT.THRD.NO", gbf = "T4"),
    ind("vert_rich", "Known vertebrate species richness", T_SP, "State", "Number of species", 1, 400, 9000, -0.0005, 0, 30000,
        "IUCN / Map of Life", "https://mol.org", gbf = "A"),
    ind("endemic", "Endemic species count", T_SP, "State", "Number of species", 1, 20, 6000, -0.001, 0, 50000,
        "IUCN / national checklists", "https://www.iucnredlist.org/", gbf = "A;T4"),
    ind("pd_index", "Phylogenetic Diversity Index", T_SP, "State", "Index (0-1)", 1, 0.6, 0.9, -0.002, 0, 1,
        "Faith et al. 2018, Science Advances", "https://www.science.org/doi/10.1126/sciadv.aas9192",
        gbf = "A", growth = "add"),
    ind("shannon", "Shannon Diversity Index", T_SP, "State", "Index value (H')", 1, 2.5, 4.2, -0.004, 0, 6,
        "Ecological Indicators literature", "https://www.sciencedirect.com/journal/ecological-indicators"),
    ind("bird_idx", "Bird Diversity Index", T_SP, "State", "Index (0-1)", 1, 0.6, 0.95, -0.006, 0, 1,
        "BirdLife International — State of the World's Birds", "https://www.birdlife.org/", gbf = "A"),
    ind("amph_idx", "Amphibian Diversity Index", T_SP, "State", "Index (0-1)", 1, 0.45, 0.85, -0.012, 0, 1,
        "IUCN Amphibian Red List Authority", "https://www.iucnredlist.org/", gbf = "A;T4"),
    ind("poll_idx", "Pollinator Abundance Index", T_SP, "Impact", "Index (0-1)", 1, 0.55, 0.9, -0.012, 0, 1,
        "IPBES Pollinators Assessment", "https://www.ipbes.net/assessment-reports/pollinators", gbf = "B;T11"),
    ind("turnover", "Mammal species turnover rate", T_SP, "Impact", "% per decade", -1, 1, 4, 0.02, 0, 100,
        "Dornelas et al. 2014, Science (BioTIME)", "https://biotime.st-andrews.ac.uk/"),
    ind("plant_end", "Plant endemism rate", T_SP, "State", "% endemic", 1, 5, 80, -0.001, 0, 100,
        "Plants of the World Online — Kew", "https://powo.science.kew.org/"),
    ind("func_div", "Functional Diversity Index", T_SP, "State", "Index (0-1)", 1, 0.55, 0.85, -0.004, 0, 1,
        "Functional Ecology literature", "https://besjournals.onlinelibrary.wiley.com/journal/13652435"),
    ind("insect_trend", "Insect abundance trend", T_SP, "Impact", "% change per year", 1, -4, -0.5, -0.03, -20, 10,
        "van Klink et al. 2020, Science", "https://www.science.org/doi/10.1126/science.aax9931", growth = "add"),
    ind("bee_div", "Wild bee diversity index", T_SP, "Impact", "Index (0-1)", 1, 0.5, 0.85, -0.012, 0, 1,
        "IPBES / Discover Life bee database", "https://www.discoverlife.org/", gbf = "T11"),
    ind("butterfly", "Butterfly abundance trend", T_SP, "Impact", "% change per year", 1, -3, 0.5, -0.03, -20, 10,
        "European Butterfly Monitoring Scheme", "https://butterfly-monitoring.net/", growth = "add"),
    ind("farm_bird", "Farmland bird index", T_SP, "State", "Index (2000 = 100)", 1, 97, 103, -0.01, 0, 200,
        "PECBMS / EBCC", "https://pecbms.info/", gbf = "T10"),

    # ---------------- Genetic Diversity ---------------------------------------
    ind("gen_he", "Genetic diversity (expected heterozygosity)", T_GE, "State", "He (0-1)", 1, 0.55, 0.85, -0.003, 0, 1,
        "Conservation Genetics literature", "https://link.springer.com/journal/10592", gbf = "A;T4"),
    ind("ne500", "Populations with effective size Ne > 500", T_GE, "State", "% of populations", 1, 30, 80, -0.008, 0, 100,
        "GBF headline indicator A.4 (Hoban et al.)", "https://www.cbd.int/gbf/targets/", gbf = "A;T4"),
    ind("breeds_risk", "Local livestock breeds at risk of extinction", T_GE, "State", "% of local breeds", -1, 5, 80, 0.01, 0, 100,
        "FAO DAD-IS / SDG 2.5.2", "https://www.fao.org/dad-is/", gbf = "T4", sdg = "2.5.2"),
    ind("pgr_access", "Plant genetic resources secured ex situ", T_GE, "Response", "Accessions (thousand)", 1, 5, 500, 0.03, 0, Inf,
        "FAO WIEWS / SDG 2.5.1a", "https://www.fao.org/wiews/", gbf = "T4", sdg = "2.5.1"),
    ind("cwr_exsitu", "Crop wild relatives conserved ex situ", T_GE, "Response", "% of taxa", 1, 5, 60, 0.02, 0, 100,
        "Crop Trust CWR checklist", "https://www.croptrust.org/", gbf = "T4"),
    ind("abs_permits", "Access & benefit-sharing certificates (IRCCs)", T_GE, "Response", "Cumulative count", 1, 1, 300, 0.08, 0, Inf,
        "CBD ABS Clearing-House", "https://absch.cbd.int/", gbf = "C;T13", sdg = "15.6.1", year_from = 2014),

    # ---------------- Terrestrial Ecosystems ----------------------------------
    ind("forest_pct", "Forest area (% of land)", T_TE, "State", "% of land area", 1, 1, 70, -0.002, 0, 100,
        "FAO FRA via World Bank WDI", WB("AG.LND.FRST.ZS"), wdi = "AG.LND.FRST.ZS", gbf = "A;T1", sdg = "15.1.1"),
    ind("forest_km2", "Forest area (km²)", T_TE, "State", "km²", 1, 1e3, 5e6, -0.002, 0, 1e7,
        "FAO FRA via World Bank WDI", WB("AG.LND.FRST.K2"), wdi = "AG.LND.FRST.K2", gbf = "A", sdg = "15.1.1"),
    ind("oldgrowth", "Primary forest share", T_TE, "State", "% of forest area", 1, 2, 60, -0.006, 0, 100,
        "FAO Global Forest Resources Assessment", "https://fra-data.fao.org/", gbf = "A;T1"),
    ind("grass_health", "Grassland ecosystem health", T_TE, "State", "Index (0-1)", 1, 0.5, 0.85, -0.006, 0, 1,
        "WRI / UNCCD", "https://www.unccd.int/", gbf = "A"),
    ind("desert_integ", "Dryland ecosystem integrity", T_TE, "State", "Index (0-1)", 1, 0.55, 0.9, -0.004, 0, 1,
        "UNCCD Land Degradation Neutrality", "https://www.unccd.int/", gbf = "A"),
    ind("trop_forest", "Tropical moist forest cover", T_TE, "State", "% of land area", 1, 5, 75, -0.008, 0, 100,
        "JRC Tropical Moist Forest dataset", "https://forobs.jrc.ec.europa.eu/TMF", gbf = "A;T1", restrict = "tropical"),
    ind("temp_forest", "Temperate forest condition index", T_TE, "State", "Index (0-1)", 1, 0.6, 0.9, -0.003, 0, 1,
        "Forest Europe — State of Europe's Forests", "https://foresteurope.org/", gbf = "A", restrict = "temperate"),
    ind("boreal", "Boreal forest extent", T_TE, "State", "km²", 1, 1e4, 7e6, -0.001, 0, 1e7,
        "Taiga / boreal forest databases", "https://www.worldwildlife.org/", gbf = "A", restrict = "boreal"),
    ind("mountain_div", "Mountain ecosystem diversity", T_TE, "State", "Index (0-1)", 1, 0.55, 0.85, -0.004, 0, 1,
        "FAO Mountain Partnership", "https://www.fao.org/mountain-partnership/", gbf = "A"),
    ind("mgci", "Mountain Green Cover Index", T_TE, "State", "%", 1, 40, 98, 0.0005, 0, 100,
        "FAO / UN SDG Global Database", SDGDB, sdg_series = "ER_MTN_GRNCVI", gbf = "A", sdg = "15.4.2"),
    ind("savanna", "Savanna & shrubland extent", T_TE, "State", "% of land area", 1, 2, 60, -0.004, 0, 100,
        "FAO Land Cover", "https://www.fao.org/land-water/land/land-cover/en/", gbf = "A"),
    ind("tundra", "Tundra ecosystem health", T_TE, "State", "Index (0-1)", 1, 0.7, 0.9, -0.004, 0, 1,
        "Arctic Monitoring & Assessment Programme", "https://www.amap.no/", restrict = "arctic"),
    ind("urban_green", "Urban green space share", T_TE, "State", "% of urban area", 1, 10, 45, -0.003, 0, 100,
        "Global urban green-space studies", "https://unstats.un.org/sdgs/metadata/", gbf = "T12", sdg = "11.7.1"),
    ind("eii", "Ecosystem Integrity Index", T_TE, "State", "Index (0-1)", 1, 0.35, 0.85, -0.003, 0, 1,
        "UN Biodiversity Lab", "https://www.unbiodiversitylab.org/", gbf = "A"),
    ind("bii", "Biodiversity Intactness Index", T_TE, "State", "% of original abundance", 1, 55, 92, -0.002, 0, 100,
        "Natural History Museum — PREDICTS", "https://www.nhm.ac.uk/our-science/data/biodiversity-indicators.html", gbf = "A"),
    ind("flii", "Forest Landscape Integrity Index", T_TE, "State", "Score (0-10)", 1, 4, 9, -0.003, 0, 10,
        "Grantham et al. 2020", "https://www.forestintegrity.com/", gbf = "A;T1"),
    ind("peat", "Peatland integrity index", T_TE, "State", "Index (0-1)", 1, 0.45, 0.85, -0.006, 0, 1,
        "UNEP Global Peatlands Assessment", "https://www.unep.org/resources/global-peatlands-assessment-2022", gbf = "A;T8"),

    # ---------------- Freshwater Ecosystems -----------------------------------
    ind("wetland", "Wetland Extent Index", T_FW, "State", "Index (1970 = 1)", 1, 0.5, 0.9, -0.008, 0, 2,
        "Ramsar Global Wetland Outlook", "https://www.global-wetland-outlook.ramsar.org/", gbf = "A", sdg = "6.6.1"),
    ind("river_conn", "River connectivity index", T_FW, "State", "Index (0-1)", 1, 0.4, 0.9, -0.006, 0, 1,
        "Grill et al. 2019, Nature (free-flowing rivers)", "https://www.nature.com/articles/s41586-019-1111-9", gbf = "A;T2"),
    ind("fw_lpi", "Freshwater Living Planet Index", T_FW, "State", "Index (1970 = 1)", 1, 0.3, 0.9, -0.02, 0, 3,
        "WWF/ZSL Living Planet Database", "https://www.livingplanetindex.org/", gbf = "A"),
    ind("water_quality", "Water bodies with good ambient quality", T_FW, "State", "% of water bodies", 1, 40, 95, 0.002, 0, 100,
        "UNEP GEMS/Water — SDG 6.3.2", "https://www.sdg6data.org/", gbf = "T7", sdg = "6.3.2"),
    ind("water_stress", "Level of water stress", T_FW, "Pressure", "% of available freshwater", -1, 2, 120, 0.005, 0, 5000,
        "FAO AQUASTAT via World Bank WDI", WB("ER.H2O.FWST.ZS"), wdi = "ER.H2O.FWST.ZS", gbf = "T11", sdg = "6.4.2"),
    ind("fw_withdraw", "Freshwater withdrawals (% of internal resources)", T_FW, "Pressure", "% of internal resources", -1, 2, 200, 0.004, 0, 10000,
        "FAO AQUASTAT via World Bank WDI", WB("ER.H2O.FWTL.ZS"), wdi = "ER.H2O.FWTL.ZS", sdg = "6.4.2"),
    ind("fw_internal", "Renewable internal freshwater per capita", T_FW, "State", "m³ per person", 1, 50, 80000, -0.01, 0, Inf,
        "FAO AQUASTAT via World Bank WDI", WB("ER.H2O.INTR.PC"), wdi = "ER.H2O.INTR.PC"),
    ind("water_prod", "Water productivity", T_FW, "Response", "Constant 2015 US$ GDP per m³", 1, 2, 200, 0.03, 0, Inf,
        "FAO AQUASTAT via World Bank WDI", WB("ER.GDP.FWTL.M3.KD"), wdi = "ER.GDP.FWTL.M3.KD", sdg = "6.4.1"),
    ind("fw_species", "Freshwater fish species richness", T_FW, "State", "Number of species", 1, 50, 3000, -0.001, 0, 20000,
        "FishBase", "https://www.fishbase.se/", gbf = "A"),
    ind("kba_fw", "Freshwater KBAs covered by protected areas", T_FW, "Response", "% of KBA area", 1, 10, 80, 0.01, 0, 100,
        "BirdLife / IUCN / UNEP-WCMC — UN SDG Global Database", SDGDB, sdg_series = "ER_PTD_FRWRT", gbf = "T3", sdg = "15.1.2"),
    ind("gw_depletion", "Groundwater depletion", T_FW, "Pressure", "mm per year", -1, 0.5, 40, 0.02, 0, 1000,
        "GRACE-based estimates", "https://grace.jpl.nasa.gov/", gbf = "T11"),

    # ---------------- Marine & Coastal ----------------------------------------
    ind("mpa", "Marine protected areas", T_MA, "Response", "% of territorial waters", 1, 0.5, 45, 0.05, 0, 100,
        "UNEP-WCMC WDPA via World Bank WDI", WB("ER.MRN.PTMR.ZS"), wdi = "ER.MRN.PTMR.ZS", gbf = "T3", sdg = "14.5.1", restrict = "coastal"),
    ind("coral", "Coral reef health index", T_MA, "State", "Index (0-1)", 1, 0.35, 0.8, -0.015, 0, 1,
        "Global Coral Reef Monitoring Network", "https://gcrmn.net/", gbf = "A;T8", restrict = "tropical_coastal"),
    ind("seagrass", "Seagrass meadow extent", T_MA, "State", "km²", 1, 50, 50000, -0.008, 0, Inf,
        "UNEP-WCMC seagrass data", "https://data.unep-wcmc.org/", gbf = "A", restrict = "coastal"),
    ind("mangrove", "Mangrove forest area", T_MA, "State", "km²", 1, 10, 30000, -0.003, 0, Inf,
        "Global Mangrove Watch", "https://www.globalmangrovewatch.org/", gbf = "A;T2", restrict = "tropical_coastal"),
    ind("coastal_qual", "Coastal habitat quality index", T_MA, "State", "Index (0-1)", 1, 0.45, 0.85, -0.008, 0, 1,
        "UNEP coastal assessments", "https://www.unep.org/", restrict = "coastal"),
    ind("ohi", "Ocean Health Index", T_MA, "State", "Score (0-100)", 1, 55, 80, 0.001, 0, 100,
        "Ocean Health Index", "https://oceanhealthindex.org/", gbf = "B", restrict = "coastal"),
    ind("fish_stocks", "Fish stocks within biologically sustainable levels", T_MA, "State", "% of stocks", 1, 50, 95, -0.002, 0, 100,
        "FAO SOFIA — SDG 14.4.1", "https://www.fao.org/state-of-fisheries-aquaculture", gbf = "T5;T10", sdg = "14.4.1", restrict = "coastal"),
    ind("overfishing", "Overfished stocks", T_MA, "Pressure", "% of stocks", -1, 5, 50, 0.004, 0, 100,
        "FAO SOFIA", "https://www.fao.org/state-of-fisheries-aquaculture", gbf = "T5", restrict = "coastal"),
    ind("fish_capture", "Capture fisheries production", T_MA, "Pressure", "Metric tonnes", 0, 1e4, 1.5e7, -0.002, 0, Inf,
        "FAO via World Bank WDI", WB("ER.FSH.CAPT.MT"), wdi = "ER.FSH.CAPT.MT", gbf = "T5;T10"),
    ind("aquaculture", "Aquaculture production", T_MA, "Pressure", "Metric tonnes", 0, 1e3, 5e7, 0.05, 0, Inf,
        "FAO via World Bank WDI", WB("ER.FSH.AQUA.MT"), wdi = "ER.FSH.AQUA.MT", gbf = "T10"),
    ind("eutroph", "Coastal eutrophication potential", T_MA, "Pressure", "Index", -1, 0.5, 5, 0.005, 0, 100,
        "UNEP — SDG 14.1.1a", "https://unstats.un.org/sdgs/metadata/", gbf = "T7", sdg = "14.1.1", restrict = "coastal"),
    ind("marine_bio", "Marine biodiversity index", T_MA, "State", "Index (0-1)", 1, 0.6, 0.9, -0.006, 0, 1,
        "Ocean Health Index — biodiversity goal", "https://oceanhealthindex.org/", gbf = "A", restrict = "coastal"),
    ind("plastic_density", "Floating plastic debris density", T_MA, "Pressure", "Items per km²", -1, 1e3, 5e5, 0.03, 0, Inf,
        "UNEP — SDG 14.1.1b", "https://unstats.un.org/sdgs/metadata/", gbf = "T7", sdg = "14.1.1", restrict = "coastal"),

    # ---------------- Climate & Atmosphere -------------------------------------
    ind("co2_pc", "CO₂ emissions per capita", T_CL, "Pressure", "t CO₂e per capita", -1, 0.1, 20, 0, 0, 100,
        "EDGAR / World Bank WDI", WB("EN.GHG.CO2.PC.CE.AR5"), wdi = "EN.GHG.CO2.PC.CE.AR5", wdi_alt = "EN.ATM.CO2E.PC",
        gbf = "T8", sdg = "13.2.2"),
    ind("ghg_total", "Total GHG emissions (excl. LULUCF)", T_CL, "Pressure", "Mt CO₂e", -1, 10, 13000, 0.01, 0, Inf,
        "EDGAR / World Bank WDI", WB("EN.GHG.ALL.MT.CE.AR5"), wdi = "EN.GHG.ALL.MT.CE.AR5", gbf = "T8", sdg = "13.2.2"),
    ind("ch4", "Methane emissions", T_CL, "Pressure", "Mt CO₂e", -1, 5, 1500, 0.005, 0, Inf,
        "EDGAR / World Bank WDI", WB("EN.GHG.CH4.MT.CE.AR5"), wdi = "EN.GHG.CH4.MT.CE.AR5", gbf = "T8"),
    ind("nd_vuln", "Climate vulnerability (ND-GAIN)", T_CL, "Pressure", "Score (0-1)", -1, 0.25, 0.62, 0.002, 0, 1,
        "Notre Dame Global Adaptation Initiative", "https://gain.nd.edu/our-work/country-index/",
        gbf = "T8", growth = "add",
        desc = "Exposure, sensitivity and adaptive capacity to climate change; higher = more vulnerable.."),
    ind("nd_ready", "Climate readiness (ND-GAIN)", T_CL, "Response", "Score (0-1)", 1, 0.3, 0.75, 0.003, 0, 1,
        "Notre Dame Global Adaptation Initiative", "https://gain.nd.edu/our-work/country-index/", gbf = "T8", growth = "add"),
    ind("temp_anom", "National temperature anomaly", T_CL, "Pressure", "°C vs 1951-1980", -1, 0.3, 1.2, 0.025, -3, 6,
        "NASA GISTEMP / Berkeley Earth", "https://data.giss.nasa.gov/gistemp/", gbf = "T8", growth = "add"),
    ind("clim_velocity", "Climate change velocity", T_CL, "Pressure", "km per year", -1, 0.2, 3, 0.015, 0, 50,
        "Loarie et al. 2009, Nature", "https://www.nature.com/articles/nature08649", gbf = "T8"),
    ind("renew_cons", "Renewable energy consumption", T_CL, "Response", "% of final energy", 1, 1, 80, 0.01, 0, 100,
        "IEA / IRENA via World Bank WDI", WB("EG.FEC.RNEW.ZS"), wdi = "EG.FEC.RNEW.ZS", gbf = "T8", sdg = "7.2.1"),
    ind("renew_elec", "Renewable electricity output", T_CL, "Response", "% of total electricity", 1, 1, 99, 0.015, 0, 100,
        "IEA via World Bank WDI", WB("EG.ELC.RNEW.ZS"), wdi = "EG.ELC.RNEW.ZS", gbf = "T8"),

    # ---------------- Land-Use & Pollution Pressures ---------------------------
    ind("agri_land", "Agricultural land", T_PR, "Pressure", "% of land area", -1, 3, 80, 0, 0, 100,
        "FAO via World Bank WDI", WB("AG.LND.AGRI.ZS"), wdi = "AG.LND.AGRI.ZS", gbf = "T1;T10"),
    ind("arable", "Arable land", T_PR, "Pressure", "% of land area", -1, 1, 60, 0, 0, 100,
        "FAO via World Bank WDI", WB("AG.LND.ARBL.ZS"), wdi = "AG.LND.ARBL.ZS", gbf = "T1"),
    ind("perm_crop", "Permanent cropland", T_PR, "Pressure", "% of land area", -1, 0.1, 20, 0, 0, 100,
        "FAO via World Bank WDI", WB("AG.LND.CROP.ZS"), wdi = "AG.LND.CROP.ZS", gbf = "T1"),
    ind("fert", "Fertilizer consumption", T_PR, "Pressure", "kg per ha of arable land", -1, 5, 600, 0.01, 0, 5000,
        "FAO via World Bank WDI", WB("AG.CON.FERT.ZS"), wdi = "AG.CON.FERT.ZS", gbf = "T7"),
    ind("pm25", "PM2.5 mean annual exposure", T_PR, "Pressure", "µg/m³", -1, 5, 90, -0.01, 0, 500,
        "Global Burden of Disease via World Bank WDI", WB("EN.ATM.PM25.MC.M3"), wdi = "EN.ATM.PM25.MC.M3", gbf = "T7", sdg = "11.6.2"),
    ind("pm25_exceed", "Population exposed above WHO PM2.5 guideline", T_PR, "Impact", "% of population", -1, 50, 100, 0, 0, 100,
        "Global Burden of Disease via World Bank WDI", WB("EN.ATM.PM25.MC.ZS"), wdi = "EN.ATM.PM25.MC.ZS", sdg = "11.6.2"),
    ind("n_dep", "Nitrogen deposition rate", T_PR, "Pressure", "kg N/ha/yr", -1, 2, 40, 0.005, 0, 200,
        "Atmospheric deposition models", "https://www.emep.int/", gbf = "T7"),
    ind("pesticide", "Pesticide use intensity", T_PR, "Pressure", "kg per ha of cropland", -1, 0.2, 15, 0.01, 0, 100,
        "FAOSTAT Pesticides Use", "https://www.fao.org/faostat/en/#data/RP", gbf = "T7"),
    ind("light_poll", "Light pollution index", T_PR, "Pressure", "Index (0-1)", -1, 0.1, 0.9, 0.02, 0, 1,
        "Falchi et al. 2016, Science Advances", "https://www.science.org/doi/10.1126/sciadv.1600377", gbf = "T7"),
    ind("noise", "Noise-affected land area", T_PR, "Pressure", "% of land area", -1, 5, 60, 0.01, 0, 100,
        "Noise exposure models", "https://www.eea.europa.eu/", gbf = "T7"),
    ind("soil_degr", "Soil degradation extent", T_PR, "Pressure", "% of land area", -1, 5, 60, 0.008, 0, 100,
        "UNCCD Global Land Outlook", "https://www.unccd.int/resources/global-land-outlook", gbf = "T2"),
    ind("land_degraded", "Proportion of land that is degraded", T_PR, "Pressure", "% of land area", -1, 3, 40, 0.005, 0, 100,
        "UNCCD PRAIS — SDG 15.3.1", "https://www.unccd.int/", gbf = "T2", sdg = "15.3.1"),
    ind("ias", "Established invasive alien species", T_PR, "Pressure", "Number of species", -1, 50, 2000, 0.02, 0, Inf,
        "GRIIS / IUCN GISD", "https://griis.org/", gbf = "T6", sdg = "15.8.1"),
    ind("wildlife_trade", "Legal wildlife trade value", T_PR, "Pressure", "Million USD", -1, 5, 3000, 0.03, 0, Inf,
        "CITES Trade Database", "https://trade.cites.org/", gbf = "T5"),
    ind("defor", "Deforestation rate", T_PR, "Pressure", "Thousand ha per year", -1, 1, 2500, -0.01, 0, Inf,
        "FAO FRA / Global Forest Watch", "https://www.globalforestwatch.org/", gbf = "T1;T2"),
    ind("fragmentation", "Habitat fragmentation index", T_PR, "Pressure", "Index (0-1)", -1, 0.3, 0.85, 0.006, 0, 1,
        "Haddad et al. 2015, Science Advances", "https://www.science.org/doi/10.1126/sciadv.1500052", gbf = "T1"),
    ind("agri_exp", "Agricultural expansion", T_PR, "Pressure", "Thousand ha per year", -1, 1, 1500, -0.01, 0, Inf,
        "Potapov et al. 2022, Nature Food", "https://www.nature.com/articles/s43016-021-00429-z", gbf = "T1;T10"),
    ind("mining", "Mining footprint", T_PR, "Pressure", "km²", -1, 50, 15000, 0.03, 0, Inf,
        "Maus et al. 2020, Scientific Data", "https://www.nature.com/articles/s41597-020-00624-w", gbf = "T1;T15"),
    ind("dams", "New large dams commissioned", T_PR, "Pressure", "Dams per year", -1, 1, 60, -0.01, 0, Inf,
        "Global Dam Watch", "https://www.globaldamwatch.org/", gbf = "T1"),
    ind("road_wild", "Road density in wild areas", T_PR, "Pressure", "km per km²", -1, 0.02, 0.6, 0.008, 0, 10,
        "Ibisch et al. 2016, Science", "https://www.science.org/doi/10.1126/science.aaf7166", gbf = "T1"),
    ind("artificial", "Artificial surfaces growth rate", T_PR, "Pressure", "% per year", -1, 0.5, 5, 0, -10, 50,
        "EC JRC Global Human Settlement Layer", "https://ghsl.jrc.ec.europa.eu/", gbf = "T1;T12", growth = "add"),
    ind("human_fp", "Human Footprint Index", T_PR, "Pressure", "Score (0-50)", -1, 3, 25, 0.006, 0, 50,
        "Williams et al. 2020, One Earth (Human Footprint 2000-2013)", "https://github.com/scabecks/humanfootprint_2000-2013", gbf = "T1"),

    # ---------------- Socio-economic Drivers -----------------------------------
    ind("pop_growth", "Population growth", T_SE, "Driver", "Annual %", 0, -0.5, 3.5, 0, -10, 15,
        "UN Population Division via World Bank WDI", WB("SP.POP.GROW"), wdi = "SP.POP.GROW", growth = "add"),
    ind("pop", "Population", T_SE, "Driver", "People", 0, 4e6, 1.4e9, 0.01, 0, Inf,
        "UN Population Division via World Bank WDI", WB("SP.POP.TOTL"), wdi = "SP.POP.TOTL"),
    ind("pop_density", "Population density", T_SE, "Driver", "People per km²", 0, 3, 500, 0.01, 0, Inf,
        "World Bank WDI", WB("EN.POP.DNST"), wdi = "EN.POP.DNST"),
    ind("urban", "Urban population", T_SE, "Driver", "% of population", 0, 20, 95, 0.004, 0, 100,
        "UN WUP via World Bank WDI", WB("SP.URB.TOTL.IN.ZS"), wdi = "SP.URB.TOTL.IN.ZS", gbf = "T12"),
    ind("gdp_pc", "GDP per capita", T_SE, "Driver", "Current US$", 0, 400, 90000, 0.03, 0, Inf,
        "World Bank WDI", WB("NY.GDP.PCAP.CD"), wdi = "NY.GDP.PCAP.CD"),
    ind("gdp_growth", "GDP growth", T_SE, "Driver", "Annual %", 0, -2, 8, 0, -60, 100,
        "World Bank WDI", WB("NY.GDP.MKTP.KD.ZG"), wdi = "NY.GDP.MKTP.KD.ZG", growth = "add"),
    ind("energy_pc", "Energy use per capita", T_SE, "Driver", "kg of oil equivalent", 0, 100, 8000, 0.002, 0, Inf,
        "IEA via World Bank WDI", WB("EG.USE.PCAP.KG.OE"), wdi = "EG.USE.PCAP.KG.OE"),
    ind("fossil", "Fossil-fuel energy consumption", T_SE, "Driver", "% of total energy", -1, 10, 100, -0.003, 0, 100,
        "IEA via World Bank WDI", WB("EG.USE.COMM.FO.ZS"), wdi = "EG.USE.COMM.FO.ZS", gbf = "T8"),
    ind("agri_va", "Agriculture, forestry & fishing value added", T_SE, "Driver", "% of GDP", 0, 0.5, 35, -0.02, 0, 100,
        "World Bank WDI", WB("NV.AGR.TOTL.ZS"), wdi = "NV.AGR.TOTL.ZS"),
    ind("nr_rents", "Total natural resources rents", T_SE, "Driver", "% of GDP", 0, 0.1, 30, 0, 0, 100,
        "World Bank WDI", WB("NY.GDP.TOTL.RT.ZS"), wdi = "NY.GDP.TOTL.RT.ZS", gbf = "T14"),
    ind("material_fp", "Material footprint per capita", T_SE, "Driver", "Tonnes per capita", -1, 3, 40, 0.01, 0, 200,
        "UNEP IRP Global Material Flows", "https://www.resourcepanel.org/global-material-flows-database", gbf = "T16", sdg = "12.2.1"),
    ind("eco_fp", "Ecological footprint per capita", T_SE, "Driver", "Global hectares per person", -1, 0.8, 9, 0, 0, 30,
        "National Footprint & Biocapacity Accounts 2025 (FoDaFo / GFN)", "https://data.footprintnetwork.org/", gbf = "T16"),
    ind("biocap", "Biocapacity per capita", T_SE, "State", "Global hectares per person", 1, 0.3, 15, -0.01, 0, 200,
        "National Footprint & Biocapacity Accounts 2025 (FoDaFo / GFN)", "https://data.footprintnetwork.org/"),

    # ---------------- Agriculture & Food Systems -------------------------------
    ind("cereal_yield", "Cereal yield", T_AG, "Driver", "kg per hectare", 0, 800, 9000, 0.012, 0, Inf,
        "FAO via World Bank WDI", WB("AG.YLD.CREL.KG"), wdi = "AG.YLD.CREL.KG", gbf = "T10"),
    ind("food_prod", "Food production index", T_AG, "Driver", "Index (2014-2016 = 100)", 0, 60, 110, 0.015, 0, Inf,
        "FAO via World Bank WDI", WB("AG.PRD.FOOD.XD"), wdi = "AG.PRD.FOOD.XD"),
    ind("livestock", "Livestock production index", T_AG, "Pressure", "Index (2014-2016 = 100)", 0, 60, 110, 0.012, 0, Inf,
        "FAO via World Bank WDI", WB("AG.PRD.LVSK.XD"), wdi = "AG.PRD.LVSK.XD", gbf = "T10"),
    ind("irrigated", "Irrigated agricultural land", T_AG, "Pressure", "% of agricultural land", 0, 0.5, 60, 0.005, 0, 100,
        "FAO via World Bank WDI", WB("AG.LND.IRIG.AG.ZS"), wdi = "AG.LND.IRIG.AG.ZS"),
    ind("undernourish", "Prevalence of undernourishment", T_AG, "Impact", "% of population", -1, 2.5, 40, -0.02, 0, 100,
        "FAO via World Bank WDI", WB("SN.ITK.DEFC.ZS"), wdi = "SN.ITK.DEFC.ZS", sdg = "2.1.1"),
    ind("organic", "Organic agricultural area", T_AG, "Response", "% of agricultural land", 1, 0.1, 25, 0.06, 0, 100,
        "FiBL / IFOAM", "https://statistics.fibl.org/", gbf = "T10"),
    ind("sust_ag", "Agricultural area under sustainable practices", T_AG, "Response", "% of agricultural area", 1, 10, 60, 0.01, 0, 100,
        "FAO — SDG 2.4.1", "https://www.fao.org/sustainable-development-goals/indicators/241/", gbf = "T10", sdg = "2.4.1"),
    ind("food_loss", "Food loss along supply chains", T_AG, "Pressure", "% of production", -1, 5, 25, -0.005, 0, 100,
        "FAO Food Loss Index", "https://www.fao.org/platform-food-loss-waste/", gbf = "T16", sdg = "12.3.1"),
    ind("n_surplus", "Nitrogen surplus on agricultural land", T_AG, "Pressure", "kg N per ha", -1, 10, 200, 0, -50, 1000,
        "OECD nutrient balances", "https://www.oecd.org/agriculture/", gbf = "T7"),

    # ---------------- Conservation Responses ------------------------------------
    ind("pa_total", "Protected areas (terrestrial & marine)", T_CR, "Response", "% of territorial area", 1, 2, 45, 0.02, 0, 100,
        "UNEP-WCMC WDPA via World Bank WDI", WB("ER.PTD.TOTL.ZS"), wdi = "ER.PTD.TOTL.ZS", gbf = "T3", sdg = "15.1.2"),
    ind("pa_land", "Terrestrial protected areas", T_CR, "Response", "% of land area", 1, 2, 50, 0.015, 0, 100,
        "UNEP-WCMC WDPA via World Bank WDI", WB("ER.LND.PTLD.ZS"), wdi = "ER.LND.PTLD.ZS", gbf = "T3", sdg = "15.1.2"),
    ind("kba_terr", "Terrestrial KBAs covered by protected areas", T_CR, "Response", "% of KBA area", 1, 15, 85, 0.01, 0, 100,
        "BirdLife / IUCN / UNEP-WCMC — UN SDG Global Database", SDGDB, sdg_series = "ER_PTD_TERR", gbf = "T3", sdg = "15.1.2"),
    ind("kba_mtn", "Mountain KBAs covered by protected areas", T_CR, "Response", "% of KBA area", 1, 15, 85, 0.01, 0, 100,
        "BirdLife / IUCN / UNEP-WCMC — UN SDG Global Database", SDGDB, sdg_series = "ER_PTD_MTN", gbf = "T3", sdg = "15.4.1"),
    ind("pame", "Protected-area management effectiveness", T_CR, "Response", "Index (0-1)", 1, 0.4, 0.75, 0.01, 0, 1,
        "Protected Planet PAME", "https://www.protectedplanet.net/en/thematic-areas/protected-areas-management-effectiveness-pame", gbf = "T3"),
    ind("green_list", "IUCN Green List sites", T_CR, "Response", "Number of sites", 1, 1, 25, 0.08, 0, Inf,
        "IUCN Green List", "https://iucngreenlist.org/", gbf = "T3", year_from = 2014),
    ind("icca", "Indigenous & community conserved areas", T_CR, "Response", "km²", 1, 500, 5e5, 0.02, 0, Inf,
        "ICCA Registry / UNEP-WCMC", "https://www.iccaconsortium.org/", gbf = "T3;T22"),
    ind("oecm", "OECM coverage", T_CR, "Response", "% of land area", 1, 0.05, 5, 0.08, 0, 100,
        "Protected Planet WD-OECM", "https://www.protectedplanet.net/en/thematic-areas/oecms", gbf = "T3", year_from = 2018),
    ind("protconn", "Protected-area connectivity (ProtConn)", T_CR, "Response", "% of land", 1, 1, 35, 0.02, 0, 100,
        "EC JRC DOPA", "https://dopa.jrc.ec.europa.eu/", gbf = "T3"),
    ind("rewilding", "Large-scale rewilding projects", T_CR, "Response", "Number of projects", 1, 1, 40, 0.07, 0, Inf,
        "Global Rewilding Alliance", "https://www.globalrewilding.earth/", gbf = "T2"),
    ind("reintro", "Species reintroduction success rate", T_CR, "Response", "% successful", 1, 20, 60, 0.008, 0, 100,
        "IUCN SSC Conservation Translocation SG", "https://www.iucn-ctsg.org/", gbf = "T4"),
    ind("recovery", "Active species recovery programmes", T_CR, "Response", "Number of programmes", 1, 5, 400, 0.04, 0, Inf,
        "IUCN Species Survival Commission", "https://www.iucn.org/our-union/commissions/species-survival-commission", gbf = "T4"),
    ind("cert", "Biodiversity-friendly certified area", T_CR, "Response", "Thousand ha", 1, 10, 40000, 0.06, 0, Inf,
        "FSC / PEFC / organic registries", "https://fsc.org/en/facts-and-figures", gbf = "T10;T15"),
    ind("restoration", "Restoration efforts (cumulative area)", T_CR, "Response", "Million ha", 1, 1, 15, 0.1, 0, Inf,
        "Bonn Challenge Barometer", "https://www.bonnchallenge.org/", gbf = "T2", growth = "add", year_from = 2010),
    ind("habitat_conn", "Habitat connectivity index", T_CR, "Response", "Index (0-1)", 1, 0.35, 0.8, 0.004, 0, 1,
        "The Nature Conservancy resilience data", "https://www.nature.org/", gbf = "T1;T3"),

    # ---------------- Governance & Finance ---------------------------------------
    ind("cons_spend", "Public conservation expenditure", T_GF, "Response", "Million USD", 1, 100, 3000, 0.04, 0, Inf,
        "OECD environmental expenditure", "https://www.oecd.org/environment/", gbf = "T19"),
    ind("epi", "Environmental Performance Index", T_GF, "Response", "Score (0-100)", 1, 45, 88, 0.004, 0, 100,
        "Yale Environmental Performance Index", "https://epi.yale.edu/", gbf = "D", growth = "mult",
        year_from = 2010, step = 2L, desc = "Biennial composite of environmental health and ecosystem vitality.."),
    ind("bio_oda", "Biodiversity-related development finance", T_GF, "Response", "Million USD", 1, 5, 3000, 0.04, 0, Inf,
        "OECD DAC Rio markers", "https://www.oecd.org/dac/financing-sustainable-development/development-finance-topics/climate-change.htm",
        gbf = "T19", sdg = "15.a.1"),
    ind("env_tax", "Environmentally related tax revenue", T_GF, "Response", "% of GDP", 1, 0.5, 4, 0, 0, 20,
        "OECD PINE database", "https://www.oecd.org/environment/", gbf = "T18"),
    ind("harmful_sub", "Potentially harmful subsidies", T_GF, "Pressure", "% of GDP", -1, 0.1, 6, -0.01, 0, 50,
        "IMF / OECD subsidy estimates", "https://www.imf.org/en/Topics/climate-change/energy-subsidies", gbf = "T18"),
    ind("green_bonds", "Green bond issuance", T_GF, "Response", "Million USD", 1, 1, 2000, 0.25, 0, Inf,
        "Climate Bonds Initiative", "https://www.climatebonds.net/", gbf = "T19", year_from = 2008),
    ind("pes", "Payments for ecosystem services", T_GF, "Response", "Million USD", 1, 1, 5000, 0.06, 0, Inf,
        "Forest Trends Ecosystem Marketplace", "https://www.forest-trends.org/ecosystem_marketplace/", gbf = "T19;T11"),
    ind("ecotourism", "Nature-based tourism revenue", T_GF, "Response", "Million USD", 1, 50, 30000, 0.05, 0, Inf,
        "UN Tourism", "https://www.unwto.org/sustainable-development", gbf = "T9"),
    ind("ipl_rights", "Land legally recognised for IPs & local communities", T_GF, "Response", "% of land area", 1, 1, 60, 0.01, 0, 100,
        "Rights and Resources Initiative", "https://rightsandresources.org/", gbf = "T22"),
    ind("nbsap_align", "NBSAP alignment with the GBF", T_GF, "Response", "Score (0-100)", 1, 20, 80, 0.03, 0, 100,
        "CBD Online Reporting Tool", "https://ort.cbd.int/", gbf = "D;T14"),
    ind("cons_tech", "Conservation technology investment", T_GF, "Response", "Million USD", 1, 1, 1500, 0.08, 0, Inf,
        "Conservation finance surveys", "https://www.conservationfinancenetwork.org/", gbf = "T20"),
    ind("ncs_invest", "Natural climate solutions investment", T_GF, "Response", "Million USD", 1, 5, 5000, 0.12, 0, Inf,
        "UNEP State of Finance for Nature", "https://www.unep.org/resources/state-finance-nature", gbf = "T8;T19"),
    ind("offsets", "Biodiversity offset programmes", T_GF, "Response", "Number of programmes", 0, 1, 40, 0.05, 0, Inf,
        "Forest Trends BBOP", "https://www.forest-trends.org/bbop/", gbf = "T15"),

    # ---------------- Ecosystem Services & Natural Capital -----------------------
    ind("forest_depl", "Net forest depletion", T_ES, "Pressure", "% of GNI", -1, 0.01, 3, 0, 0, 100,
        "World Bank WDI (adjusted savings)", WB("NY.ADJ.DFOR.GN.ZS"), wdi = "NY.ADJ.DFOR.GN.ZS", gbf = "T14"),
    ind("forest_rents", "Forest rents", T_ES, "Driver", "% of GDP", 0, 0.01, 10, 0, 0, 100,
        "World Bank WDI", WB("NY.GDP.FRST.RT.ZS"), wdi = "NY.GDP.FRST.RT.ZS", gbf = "T14"),
    ind("mineral_depl", "Mineral depletion", T_ES, "Pressure", "% of GNI", -1, 0.01, 8, 0, 0, 100,
        "World Bank WDI (adjusted savings)", WB("NY.ADJ.DMIN.GN.ZS"), wdi = "NY.ADJ.DMIN.GN.ZS", gbf = "T14"),
    ind("energy_depl", "Energy depletion", T_ES, "Pressure", "% of GNI", -1, 0.01, 20, 0, 0, 100,
        "World Bank WDI (adjusted savings)", WB("NY.ADJ.DNGY.GN.ZS"), wdi = "NY.ADJ.DNGY.GN.ZS", gbf = "T14"),
    ind("adj_savings", "Adjusted net savings", T_ES, "State", "% of GNI", 1, -10, 30, 0, -100, 100,
        "World Bank WDI (adjusted savings)", WB("NY.ADJ.SVNG.GN.ZS"), wdi = "NY.ADJ.SVNG.GN.ZS", gbf = "T14", growth = "add"),
    ind("forest_carbon", "Carbon stock in living forest biomass", T_ES, "State", "Mt C", 1, 20, 60000, -0.001, 0, Inf,
        "FAO Global Forest Resources Assessment", "https://fra-data.fao.org/", gbf = "T8;T11"),
    ind("soc", "Soil organic carbon stock (0-30 cm)", T_ES, "State", "t C per ha", 1, 20, 120, -0.002, 0, 1000,
        "FAO Global Soil Partnership", "https://www.fao.org/global-soil-partnership/", gbf = "T11"),
    ind("poll_dep", "Pollination-dependent crop production", T_ES, "Impact", "% of crop production value", 0, 5, 40, 0.005, 0, 100,
        "IPBES Pollinators Assessment", "https://www.ipbes.net/assessment-reports/pollinators", gbf = "T11"),
    ind("water_access", "Safely managed drinking water", T_ES, "Impact", "% of population", 1, 20, 100, 0.005, 0, 100,
        "WHO/UNICEF JMP via World Bank WDI", WB("SH.H2O.SMDW.ZS"), wdi = "SH.H2O.SMDW.ZS", gbf = "T11", sdg = "6.1.1"),

    # ---------------- Knowledge & Monitoring -------------------------------------
    ind("gbif_records", "GBIF occurrence records (by event year)", T_KM, "Response", "Records", 1, 1e3, 5e6, 0.12, 0, Inf,
        "Global Biodiversity Information Facility (GBIF)", "https://www.gbif.org/", gbf = "T21",
        desc = "Number of species occurrence records with an event date in the given year, published to GBIF for the country."),
    ind("rl_assessed", "Species assessed on the IUCN Red List", T_KM, "Response", "Number of species", 1, 500, 20000, 0.05, 0, Inf,
        "IUCN Red List", "https://www.iucnredlist.org/", gbf = "T21"),
    ind("research_pubs", "Biodiversity research publications", T_KM, "Response", "Papers per year", 1, 50, 15000, 0.06, 0, Inf,
        "OpenAlex / bibliometric databases", "https://openalex.org/", gbf = "T21"),
    ind("citizen_sci", "Citizen-science participants", T_KM, "Response", "Thousand people", 1, 1, 2000, 0.12, 0, Inf,
        "iNaturalist / eBird", "https://www.inaturalist.org/", gbf = "T21"),
    ind("ngo_members", "Conservation NGO membership", T_KM, "Response", "Thousand members", 1, 5, 6000, 0.02, 0, Inf,
        "NGO annual reports", "https://www.iucn.org/"),
    ind("env_edu", "Environmental education reach", T_KM, "Response", "Thousand students per year", 1, 50, 30000, 0.03, 0, Inf,
        "UNESCO ESD", "https://www.unesco.org/en/sustainable-development/education", gbf = "T21"),

    # ---------------- Added in v3.1: real-data indicators from the internal data library ----
    # model = FALSE: these exist only where a real observation exists (no synthetic fallback).
    ind("kba_mar", "Marine KBAs covered by protected areas", T_MA, "Response", "% of KBA area", 1, 10, 80, 0.01, 0, 100,
        "BirdLife / IUCN / UNEP-WCMC — UN SDG 14.5.1", SDGDB, sdg_series = "ER_MRN_MPA", gbf = "T3", sdg = "14.5.1", model = FALSE),
    ind("forest_cert", "Forest area under independently verified certification", T_TE, "Response", "Thousand ha", 1, 0, 1e5, 0, 0, Inf,
        "FSC / PEFC — UN SDG 15.2.1", SDGDB, gbf = "T10", sdg = "15.2.1", model = FALSE),
    ind("forest_mgmt", "Forest area with a long-term management plan", T_TE, "Response", "% of forest area", 1, 0, 100, 0, 0, 100,
        "FAO FRA — UN SDG 15.2.1", SDGDB, gbf = "T10", sdg = "15.2.1", model = FALSE),
    ind("forest_biomass", "Above-ground biomass stock in forest", T_ES, "State", "Tonnes per ha", 1, 0, 400, 0, 0, 1000,
        "FAO FRA — UN SDG 15.2.1", SDGDB, gbf = "T11", sdg = "15.2.1", model = FALSE),
    ind("forest_protected", "Forest area within legally protected areas", T_CR, "Response", "% of forest area", 1, 0, 100, 0, 0, 100,
        "FAO FRA — UN SDG 15.2.1", SDGDB, gbf = "T3", sdg = "15.2.1", model = FALSE),
    ind("forest_netchange", "Annual net change in forest area", T_TE, "State", "Thousand ha per year", 1, -3000, 3000, 0, -1e5, 1e5,
        "FAO Global Forest Resources Assessment 2020", "https://fra-data.fao.org/", gbf = "T1;T2", sdg = "15.1.1", model = FALSE,
        desc = "Forest expansion minus deforestation; negative values mean net forest loss."),
    ind("endemic_thr", "Threatened endemic vertebrate species", T_SP, "State", "Number of species", -1, 0, 500, 0, 0, 1e5,
        "IUCN Red List (2020)", "https://www.iucnredlist.org/", gbf = "T4", model = FALSE),
    ind("plastic_ocean", "Plastic emitted to the ocean (river & coastal)", T_PR, "Pressure", "Tonnes per year", -1, 0, 4e5, 0, 0, Inf,
        "Meijer et al. 2021, Science Advances", "https://doi.org/10.1126/sciadv.aaz5803", gbf = "T7", sdg = "14.1.1", model = FALSE),
    ind("ohi_spp", "OHI species sub-goal (marine species status)", T_MA, "State", "Score (0-100)", 1, 0, 100, 0, 0, 100,
        "Ocean Health Index", "https://oceanhealthindex.org/", gbf = "A;T4", model = FALSE),
    ind("ohi_cw", "OHI clean waters goal", T_MA, "State", "Score (0-100)", 1, 0, 100, 0, 0, 100,
        "Ocean Health Index", "https://oceanhealthindex.org/", gbf = "T7", sdg = "14.1.1", model = FALSE),
    ind("ohi_cs", "OHI carbon storage goal (coastal habitats)", T_ES, "State", "Score (0-100)", 1, 0, 100, 0, 0, 100,
        "Ocean Health Index", "https://oceanhealthindex.org/", gbf = "T8;T11", model = FALSE),
    ind("ohi_cp", "OHI coastal protection goal", T_ES, "State", "Score (0-100)", 1, 0, 100, 0, 0, 100,
        "Ocean Health Index", "https://oceanhealthindex.org/", gbf = "T11", model = FALSE),
    ind("ohi_fis", "OHI wild-caught fisheries sub-goal", T_MA, "State", "Score (0-100)", 1, 0, 100, 0, 0, 100,
        "Ocean Health Index", "https://oceanhealthindex.org/", gbf = "T5", sdg = "14.4.1", model = FALSE),
    ind("co2_lulucf", "CO₂ emissions from land use, land-use change & forestry", T_CL, "Pressure", "Mt CO₂e", -1, -500, 500, 0, -1e4, 1e4,
        "World Bank WDI (EDGAR/FAO)", WB("EN.GHG.CO2.LU.MT.CE.AR5"), wdi = "EN.GHG.CO2.LU.MT.CE.AR5", gbf = "T1;T8", model = FALSE),
    ind("co2_defor", "CO₂ emissions from deforestation", T_PR, "Pressure", "Mt CO₂e", -1, 0, 500, 0, 0, 1e4,
        "World Bank WDI (EDGAR/FAO)", WB("EN.GHG.CO2.LU.DF.MT.CE.AR5"), wdi = "EN.GHG.CO2.LU.DF.MT.CE.AR5", gbf = "T1;T8", model = FALSE),
    ind("n2o", "Nitrous oxide emissions", T_CL, "Pressure", "Mt CO₂e", -1, 0, 500, 0, 0, 1e4,
        "World Bank WDI (EDGAR)", WB("EN.GHG.N2O.MT.CE.AR5"), wdi = "EN.GHG.N2O.MT.CE.AR5", gbf = "T7;T8", model = FALSE),
    ind("ch4_ag", "Agricultural methane emissions", T_AG, "Pressure", "Mt CO₂e", -1, 0, 500, 0, 0, 1e4,
        "World Bank WDI (EDGAR)", WB("EN.GHG.CH4.AG.MT.CE.AR5"), wdi = "EN.GHG.CH4.AG.MT.CE.AR5", gbf = "T8;T10", model = FALSE),
    ind("fw_agri", "Agricultural share of freshwater withdrawal", T_FW, "Pressure", "% of total withdrawal", -1, 0, 100, 0, 0, 100,
        "World Bank WDI (FAO AQUASTAT)", WB("ER.H2O.FWAG.ZS"), wdi = "ER.H2O.FWAG.ZS", gbf = "T10", sdg = "6.4.2", model = FALSE),
    ind("fish_total", "Total fisheries production (capture + aquaculture)", T_MA, "Pressure", "Metric tonnes", 0, 0, 1e7, 0, 0, Inf,
        "World Bank WDI (FAO)", WB("ER.FSH.PROD.MT"), wdi = "ER.FSH.PROD.MT", gbf = "T5", model = FALSE),
    ind("pop_low_elev", "Population living below 5 m elevation", T_SE, "Driver", "% of population", -1, 0, 100, 0, 0, 100,
        "World Bank WDI (CIESIN)", WB("EN.POP.EL5M.ZS"), wdi = "EN.POP.EL5M.ZS", gbf = "T8;T11", model = FALSE),
    ind("precip", "Average annual precipitation", T_CL, "Driver", "mm per year", 0, 0, 4000, 0, 0, 15000,
        "World Bank WDI (FAO AQUASTAT)", WB("AG.LND.PRCP.MM"), wdi = "AG.LND.PRCP.MM", model = FALSE),
    ind("nat_depl", "Natural resource depletion", T_ES, "Pressure", "% of GNI", -1, 0, 30, 0, 0, 100,
        "World Bank WDI (Changing Wealth of Nations)", WB("NY.ADJ.DRES.GN.ZS"), wdi = "NY.ADJ.DRES.GN.ZS", gbf = "T14;T15", model = FALSE),
    ind("co2_damage", "Carbon dioxide damage", T_ES, "Impact", "% of GNI", -1, 0, 10, 0, 0, 100,
        "World Bank WDI (adjusted savings)", WB("NY.ADJ.DCO2.GN.ZS"), wdi = "NY.ADJ.DCO2.GN.ZS", gbf = "T14", model = FALSE),
    ind("pm_damage", "Particulate emission damage", T_ES, "Impact", "% of GNI", -1, 0, 10, 0, 0, 100,
        "World Bank WDI (adjusted savings)", WB("NY.ADJ.DPEM.GN.ZS"), wdi = "NY.ADJ.DPEM.GN.ZS", gbf = "T7;T14", model = FALSE),
    ind("crop_prod", "Crop production index", T_AG, "Driver", "Index (2014-2016 = 100)", 0, 0, 300, 0, 0, Inf,
        "World Bank WDI (FAO)", WB("AG.PRD.CROP.XD"), wdi = "AG.PRD.CROP.XD", gbf = "T10", model = FALSE),
    ind("land_area", "Land area", T_SE, "Driver", "km²", 0, 0, 1e7, 0, 0, Inf,
        "World Bank WDI (FAO)", WB("AG.LND.TOTL.K2"), wdi = "AG.LND.TOTL.K2", model = FALSE,
        desc = "Reference denominator for area-based indicators."),
    ind("g_forest", "Global forest area", T_TE, "State", "% of land area", 1, 31, 31, 0, 0, 100,
        "World Bank WDI (FAO), world aggregate", WB("AG.LND.FRST.ZS"), scale = "global", gbf = "T1;T2", sdg = "15.1.1", model = FALSE),
    ind("g_co2", "Atmospheric CO₂ concentration (Mauna Loa)", T_CL, "Pressure", "ppm", -1, 370, 430, 0, 250, 1000,
        "NOAA Global Monitoring Laboratory", "https://gml.noaa.gov/ccgg/trends/", scale = "global", gbf = "T8", model = FALSE),

    # ---------------- Added in v4.0: reference-database indicators -------------------------------
    # (a) real data harvested from the "Biodiversity Data Sources" and SDG/WDI mirrors
    ind("intact_land", "Land with low human pressure (Human Footprint < 4)", T_TE, "State", "% of land area", 1, 0, 100, 0, 0, 100,
        "Williams et al. 2020, One Earth (Human Footprint 2000-2013)", "https://github.com/scabecks/humanfootprint_2000-2013", gbf = "A;T1;T2", sdg = "15.1", model = FALSE,
        desc = "Share of national land area whose Human Footprint score is below 4, the threshold for 'intact' land used by Williams et al. (2020)."),
    ind("cri", "Climate Risk Index score (1993-2022)", T_CL, "Impact", "CRI score (higher = more affected)", -1, 0, 60, 0, 0, 100,
        "Germanwatch Climate Risk Index 2025", "https://www.germanwatch.org/en/cri", gbf = "T8;T11", sdg = "13.1", model = FALSE,
        desc = "Long-term index of human and economic losses from extreme weather events, 1993-2022 (CRI 2025 edition)."),
    ind("surface_water", "Permanent surface water area", T_FW, "State", "km²", 1, 0, 3e5, 0, 0, 1e7,
        "JRC Global Surface Water — UN SDG 6.6.1", SDGDB, gbf = "A;T2", sdg = "6.6.1", model = FALSE),
    ind("water_body_pct", "Permanent water bodies (% of land area)", T_FW, "State", "% of land area", 1, 0, 20, 0, 0, 100,
        "JRC Global Surface Water — UN SDG 6.6.1", SDGDB, gbf = "A", sdg = "6.6.1", model = FALSE),
    ind("wetland_km2", "Nationally reported wetland extent", T_FW, "State", "km²", 1, 0, 1e5, 0, 0, 1e7,
        "National reporting — UN SDG 6.6.1", SDGDB, gbf = "A;T2", sdg = "6.6.1", model = FALSE),
    ind("ffs_gdp", "Fossil-fuel subsidies", T_GF, "Pressure", "% of GDP", -1, 0, 10, 0, 0, 100,
        "IMF / OECD / IEA — UN SDG 12.c.1", SDGDB, gbf = "T18", sdg = "12.c.1", model = FALSE,
        desc = "Pre-tax fossil-fuel subsidies (consumption and production); one measurable component of potentially harmful incentives."),
    ind("ias_legis", "National legislation on invasive alien species", T_GF, "Response", "Yes = 1 / No = 0", 1, 0, 1, 0, 0, 1,
        "CBD national reports — UN SDG 15.8.1", SDGDB, gbf = "T6", sdg = "15.8.1", model = FALSE),
    ind("nagoya", "Party to the Nagoya Protocol (ABS)", T_GF, "Response", "Yes = 1 / No = 0", 1, 0, 1, 0, 0, 1,
        "CBD ABS Clearing-House — UN SDG 15.6.1", SDGDB, gbf = "T13", sdg = "15.6.1", model = FALSE),
    ind("seea_impl", "Biodiversity values integrated in national accounts (SEEA)", T_GF, "Response", "Yes = 1 / No = 0", 1, 0, 1, 0, 0, 1,
        "UNSD SEEA global assessment — UN SDG 15.9.1", SDGDB, gbf = "T14", sdg = "15.9.1", model = FALSE),
    ind("ssf_access", "Protection of access rights for small-scale fisheries", T_MA, "Response", "Level (1-5)", 1, 1, 5, 0, 1, 5,
        "FAO — UN SDG 14.b.1", SDGDB, gbf = "T5;T22", sdg = "14.b.1", model = FALSE),
    ind("iuu_impl", "Implementation of instruments against IUU fishing", T_MA, "Response", "Level (1-5)", 1, 1, 5, 0, 1, 5,
        "FAO — UN SDG 14.6.1", SDGDB, gbf = "T5", sdg = "14.6.1", model = FALSE),
    ind("dmc_pc", "Domestic material consumption per capita", T_SE, "Driver", "Tonnes per capita", -1, 0, 60, 0, 0, 500,
        "UNEP IRP — UN SDG 12.2.2", SDGDB, gbf = "T16", sdg = "12.2.2", model = FALSE),
    ind("endemic_inv", "Endemic invertebrate species", T_SP, "State", "Number of species", 1, 0, 2000, 0, 0, 1e5,
        "IUCN Red List (2020)", "https://www.iucnredlist.org/", gbf = "A;T4", model = FALSE),
    ind("endemic_inv_thr", "Threatened endemic invertebrate species", T_SP, "State", "Number of species", -1, 0, 500, 0, 0, 1e5,
        "IUCN Red List (2020)", "https://www.iucnredlist.org/", gbf = "T4", model = FALSE),
    ind("plastic_mismanaged", "Mismanaged plastic waste per capita", T_PR, "Pressure", "kg per person per day", -1, 0, 0.3, 0, 0, 2,
        "Jambeck et al. 2015, Science", "https://doi.org/10.1126/science.1260352", gbf = "T7", sdg = "14.1.1", model = FALSE),
    ind("urban_land", "Urban land area", T_PR, "Pressure", "km²", -1, 0, 1e5, 0, 0, 1e7,
        "World Bank WDI (CIESIN)", WB("AG.LND.TOTL.UR.K2"), wdi = "AG.LND.TOTL.UR.K2", gbf = "T1;T12", sdg = "11.3.1", model = FALSE),
    ind("land_low_elev", "Land area below 5 m elevation", T_CL, "Driver", "% of land area", -1, 0, 30, 0, 0, 100,
        "World Bank WDI (CIESIN)", WB("AG.LND.EL5M.ZS"), wdi = "AG.LND.EL5M.ZS", gbf = "T8;T11", model = FALSE),

    # (b) indicators from the Master Register that have no open national time series yet
    ind("rle", "Red List of Ecosystems: threatened ecosystem types", T_TE, "State", "% of ecosystem types threatened", -1, 0, 100, 0, 0, 100,
        "IUCN Red List of Ecosystems", "https://www.iucnrle.org/rle-categ-and-criteria", gbf = "A;T1", sdg = "15.1;15.5", model = FALSE),
    ind("eai", "Ecosystem Area Index", T_TE, "State", "Index (baseline = 1)", 1, 0, 1, 0, 0, 2,
        "IUCN / ecosystem indicator partnership", "https://iucnrle.org/", gbf = "A;T1", sdg = "15.1.1", model = FALSE),
    ind("ehi", "Ecosystem Health Index", T_TE, "State", "Index (0-1)", 1, 0, 1, 0, 0, 1,
        "Hill et al. / IUCN ecosystem indicator partnership", "https://iucnrle.org/", gbf = "A;T2", model = FALSE),
    ind("bhi", "Biodiversity Habitat Index", T_TE, "State", "Index (0-1)", 1, 0, 1, 0, 0, 1,
        "CSIRO", "https://www.bipindicators.net/", gbf = "A;T1", sdg = "15.5", model = FALSE),
    ind("ssii", "Species Status Information Index", T_KM, "Response", "Index (0-100)", 1, 0, 100, 0, 0, 100,
        "Map of Life / Yale", "https://mol.org/indicators", gbf = "T21", model = FALSE),
    ind("mti", "Marine Trophic Index", T_MA, "State", "Mean trophic level", 1, 2, 4.5, 0, 1, 5,
        "Sea Around Us / UBC", "https://www.seaaroundus.org/", gbf = "A;T5", sdg = "14.4", model = FALSE),
    ind("water_fp", "Water footprint of consumption per capita", T_SE, "Driver", "m³ per capita per year", -1, 500, 3000, 0, 0, 10000,
        "Water Footprint Network", "https://www.waterfootprint.org/", gbf = "T16", sdg = "6.4;12.2", model = FALSE),
    ind("bio_awareness", "Public awareness of biodiversity", T_KM, "Response", "% of respondents", 1, 0, 100, 0, 0, 100,
        "UEBT Biodiversity Barometer / Eurobarometer", "https://www.ethicalbiotrade.org/biodiversity-barometer", gbf = "T16;T21", model = FALSE),
    ind("spatial_plan", "Land/sea covered by biodiversity-inclusive spatial plans", T_GF, "Response", "% of area", 1, 0, 100, 0, 0, 100,
        "CBD GBF headline indicator 1.1 (UN-Habitat / UNEP-WCMC)", "https://www.gbf-indicators.org/", gbf = "T1", sdg = "15.9", model = FALSE),
    ind("biz_disclosure", "Businesses disclosing biodiversity risks and impacts", T_GF, "Response", "% of large companies", 1, 0, 100, 0, 0, 100,
        "CBD GBF indicator 15.1 (TNFD / CDP)", "https://www.gbf-indicators.org/", gbf = "T15", sdg = "12.6.1", model = FALSE),
    ind("gender_bio", "Gender equality in biodiversity action", T_GF, "Response", "Score (0-100)", 1, 0, 100, 0, 0, 100,
        "CBD GBF indicator 23 (binary/national reporting)", "https://www.gbf-indicators.org/", gbf = "T23", sdg = "5.a", model = FALSE),
    ind("msa", "Mean Species Abundance", T_TE, "State", "MSA (0-1)", 1, 0, 1, 0, 0, 1,
        "PBL GLOBIO model", "https://www.globio.info/", gbf = "A;T1", model = FALSE),
    ind("bio_fp", "Biodiversity footprint of consumption", T_SE, "Pressure", "MSA·km² per capita", -1, 0, 1, 0, 0, Inf,
        "PBL GLOBIO / Wilting et al.", "https://www.globio.info/", gbf = "T15;T16", sdg = "12.2", model = FALSE),
    ind("soil_bio", "Soil biodiversity status", T_ES, "State", "Index (0-1)", 1, 0, 1, 0, 0, 1,
        "FAO Global Soil Biodiversity Observatory / EU JRC", "https://www.fao.org/global-soil-partnership/", gbf = "A;T11", sdg = "15.3", model = FALSE),
    ind("g_fish_stocks", "Global fish stocks within biologically sustainable levels", T_MA, "State", "% of stocks", 1, 64, 64, 0, 0, 100,
        "FAO SOFIA 2020 (via OWID)", "https://www.fao.org/state-of-fisheries-aquaculture", scale = "global", gbf = "T5", sdg = "14.4.1", model = FALSE),
    ind("g_sea_level", "Global mean sea level", T_CL, "Pressure", "mm above 1880", -1, 200, 300, 0, 0, 2000,
        "US EPA / NOAA satellite altimetry", "https://www.epa.gov/climate-indicators/climate-change-indicators-sea-level", scale = "global", gbf = "T8", sdg = "13.1", model = FALSE),

    # ---------------- Global aggregates (World only) ----------------------------
    ind("g_lpi", "Global Living Planet Index", T_SP, "State", "Index (1970 = 1)", 1, 0.50, 0.50, -0.03, 0, 2,
        "WWF/ZSL Living Planet Report", "https://www.livingplanetindex.org/", scale = "global", gbf = "A"),
    ind("g_rli", "Global Red List Index", T_SP, "State", "Index (0-1)", 1, 0.78, 0.78, -0.0025, 0, 1,
        "IUCN Red List", SDGDB, scale = "global", growth = "add", gbf = "A;T4", sdg = "15.5.1"),
    ind("g_temp", "Global mean temperature anomaly", T_CL, "Pressure", "°C above pre-industrial", -1, 0.75, 0.75, 0.025, -1, 5,
        "NOAA / Copernicus", "https://www.ncei.noaa.gov/access/monitoring/global-temperature-anomalies",
        scale = "global", growth = "add", gbf = "T8"),
    ind("g_ph", "Ocean surface pH", T_MA, "Pressure", "pH units", 1, 8.09, 8.09, -0.0017, 7.6, 8.3,
        "NOAA Ocean Acidification Program", "https://www.pmel.noaa.gov/co2/", scale = "global", growth = "add", gbf = "T8",
        desc = "Higher pH = less acidified ocean (better)."),
    ind("g_plastic", "Plastic entering the ocean", T_PR, "Pressure", "Million tonnes per year", -1, 6, 6, 0.035, 0, Inf,
        "Jambeck et al. 2015, Science", "https://www.science.org/doi/10.1126/science.1260352", scale = "global", gbf = "T7"),
    ind("g_microplastic", "Floating microplastic particles (ocean)", T_PR, "Pressure", "Trillion particles", -1, 20, 20, 0.12, 0, Inf,
        "Eriksen et al. 2023, PLOS ONE", "https://journals.plos.org/plosone/article?id=10.1371/journal.pone.0281596", scale = "global", gbf = "T7"),
    ind("g_defor", "Global deforestation", T_PR, "Pressure", "Million ha per year", -1, 13, 13, -0.13, 0, 50,
        "FAO FRA 2020", "https://www.fao.org/forest-resources-assessment/", scale = "global", growth = "add", gbf = "T1"),
    ind("g_pa", "Global terrestrial protected-area coverage", T_CR, "Response", "% of land", 1, 10.8, 10.8, 0.28, 0, 100,
        "UNEP-WCMC Protected Planet Report", "https://www.protectedplanet.net/", scale = "global", growth = "add", gbf = "T3"),
    ind("g_cons_fund", "Global biodiversity finance", T_GF, "Response", "Billion USD per year", 1, 70, 70, 0.03, 0, Inf,
        "Deutz et al. 2020 / UNEP State of Finance for Nature", "https://www.unep.org/resources/state-finance-nature",
        scale = "global", gbf = "T19"),
    ind("g_ias_records", "Documented alien species introductions (cumulative)", T_PR, "Pressure", "First records", -1, 35000, 35000, 450, 0, Inf,
        "Seebens et al. 2017, Nature Communications", "https://www.nature.com/articles/ncomms14435",
        scale = "global", growth = "add", gbf = "T6")
  ) |>
    dplyr::mutate(
      macro = unname(THEME_TO_MACRO[theme]),
      year_from = dplyr::coalesce(as.integer(year_from), CONFIG$year_min),
      has_api = !is.na(wdi) | !is.na(sdg_series) | id == "gbif_records",
      custom = FALSE
    )
}

CATALOGUE_CORE <- build_catalogue()
stopifnot(!anyDuplicated(CATALOGUE_CORE$id), !anyDuplicated(CATALOGUE_CORE$name),
          all(CATALOGUE_CORE$theme %in% THEMES), all(CATALOGUE_CORE$dpsir %in% DPSIR_LEVELS))

# v18 names -> new ids (so old CSVs and bookmarks keep working)
LEGACY_NAME_MAP <- c(
  "Red List Index" = "rli", "Living Planet Index" = "lpi", "Species Richness" = "thr_mam",
  "Species Richness Index" = "vert_rich", "Forest Cover" = "forest_pct",
  "Forest Cover Percentage" = "forest_pct", "Protected Area Coverage" = "pa_total",
  "Wetland Extent" = "mpa", "Wetland Extent Index" = "wetland", "Climate Change Impact" = "nd_vuln",
  "Pollution Levels" = "pm25", "Land Use Change" = "agri_land", "Conservation Spending" = "cons_spend",
  "Sustainable Practices" = "epi", "Restoration Efforts" = "restoration",
  "Population Growth" = "pop_growth", "Economic Development" = "gdp_pc",
  "CO2 Emissions Per Capita" = "co2_pc", "Renewable Energy Consumption" = "renew_cons",
  "Marine Protected Areas" = "mpa", "Threatened Mammal Species" = "thr_mam",
  "Freshwater Stress" = "fw_withdraw", "Mangrove Forest Area" = "mangrove",
  "Insect Biomass Decline Rate" = "insect_trend", "Habitat Fragmentation Index" = "fragmentation",
  "Global Mean Temperature Anomaly" = "g_temp", "Ocean Acidification Index" = "g_ph"
)

# Classification schemes offered in the UI -------------------------------------
SCHEMES <- c("Thematic (13 themes)" = "theme", "Macro-categories (v18)" = "macro",
             "DPSIR framework" = "dpsir", "Kunming-Montreal GBF" = "gbf", "SDG targets" = "sdg")

scheme_groups <- function(cat, scheme = "theme") {
  if (scheme %in% c("theme", "macro", "dpsir")) {
    lv <- switch(scheme, theme = THEMES, macro = unique(THEME_TO_MACRO), dpsir = DPSIR_LEVELS)
    lv <- c(lv, setdiff(unique(cat[[scheme]]), lv))
    out <- lapply(lv, function(g) cat$id[cat[[scheme]] %in% g])
    names(out) <- lv
  } else if (scheme == "gbf") {
    codes <- strsplit(ifelse(is.na(cat$gbf), "", cat$gbf), ";")
    keys <- names(GBF_LABELS)
    out <- lapply(keys, function(k) cat$id[vapply(codes, function(cc) k %in% cc, logical(1))])
    names(out) <- GBF_LABELS[keys]
  } else {
    sdg_goal <- ifelse(is.na(cat$sdg), NA, paste0("SDG ", sub("\\..*$", "", cat$sdg)))
    lv <- sort(unique(stats::na.omit(sdg_goal)), method = "radix")
    lv <- lv[order(as.numeric(sub("SDG ", "", lv)))]
    out <- lapply(lv, function(g) cat$id[sdg_goal %in% g])
    names(out) <- lv
  }
  out[lengths(out) > 0]
}

# Named list for grouped selectize: list(Group = c(Name = id, ...))
indicator_choices <- function(cat, scheme = "theme", ids = NULL) {
  groups <- scheme_groups(cat, scheme)
  out <- lapply(groups, function(g) {
    g <- if (is.null(ids)) g else intersect(g, ids)
    stats::setNames(g, cat$name[match(g, cat$id)])
  })
  out[lengths(out) > 0]
}

ind_meta <- function(cat, id) {
  r <- cat[cat$id == id, ]
  if (!nrow(r)) return(NULL)
  as.list(r[1, ])
}
