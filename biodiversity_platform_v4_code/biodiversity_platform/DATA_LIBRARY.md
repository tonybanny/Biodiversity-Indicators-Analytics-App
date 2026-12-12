# Internal data library (v4.0 — real data only)

From version 4.0 the platform shows **only real data**. Synthetic (modelled) series are switched off. An indicator with no open, machine-readable national series is labelled **awaiting data** and shows the sources from which it can be obtained.

## At a glance

| | |
|---|---|
| Observations | 391,260 |
| Indicators with real data | 126 of 236 (125 in the library; GBIF occurrence counts come only from the live API) |
| Countries and areas | 250, plus World aggregates |
| Years | 1990–2025 |
| Build | `Rscript data-raw/build_data_library.R` (about 1 minute, no API keys) |
| Files | `inst/extdata/library/library_observations.csv.xz`, `library_manifest.csv`, `BUILD_INFO.txt`, `mined_*.txt`, `derived_hfp_williams2020.csv`, `literature_values.csv` |

## How each source was accessed

The official APIs work only when the server has open internet access. The library therefore uses **openly licensed mirrors, published rasters and published tables**, so it can be rebuilt reproducibly:

1. **API-equivalent mirrors.**
   - World Bank WDI, via the Gapminder *open-numbers* GitHub mirror (refreshed October 2026).
   - UN SDG Global Database, via the open-numbers mirror (2020 vintage).
   - Ocean Health Index 2012–2025 (`OHI-Science/ohi-global`).
   - The OWID dataset archive: FAO FRA 2020, IUCN 2020 vertebrates and invertebrates, FAOSTAT organic share, and Meijer et al. 2021.
   - The datahub core datasets: NASA GISTEMP v4, NOAA Mauna Loa CO₂ and EPA/NOAA sea level.
   - TidyTuesday mirrors of OWID extracts: FAO SOFIA fish stocks and Jambeck et al. per-capita mismanaged plastic.
2. **Derived from published rasters (new in v4.0).**
   - Human Footprint 2000/2005/2010/2013 (Williams et al. 2020, *One Earth*; 1-km Mollweide GeoTIFFs from GitHub LFS).
   - For each year and country the platform computes the national mean, and the share of land with a footprint below 4 (the "intact" threshold), over Natural Earth 1:50m polygons. Script: `data-raw/derive_human_footprint.R`.
   - This answers the "Global Human Footprint" entry of the reference database's data-source sheet with a newer, temporally consistent version of the same index.
3. **Mined from portals and report tables.** Raw transcriptions are kept in `mined_*.txt` so they can be audited.
   - ND-GAIN 2023 vulnerability (186 countries).
   - Yale EPI 2024, Table ES-1 (179 countries).
   - **Germanwatch Climate Risk Index 2025**, long-term score for 1993–2022 (173 countries; new).
   - **Ecological Footprint and Biocapacity per person**: National Footprint and Biocapacity Accounts 2025 edition, data year 2022, for the 126 countries tabulated (new). The table was transcribed from the Wikipedia list that reproduces the 2025 edition, because the official spreadsheet needs registration; check it against footprint.info.yorku.ca before formal use.
4. **Literature values with full citations** (`literature_values.csv`):
   - Living Planet Report 2024
   - Copernicus/EEA ocean pH
   - Jambeck et al. 2015
   - Eriksen et al. 2023
   - Deutz et al. 2020

## Access status of the 24 sources in the reference database

The **Biodiversity Data Sources** sheet of `Biodiversity_Indicators_Global_Reference_Database.xlsx` was reviewed source by source (Reference → Biodiversity data sources):

| Status | Count | Sources |
|---|---|---|
| In data library | 6 | Ecological footprint (GFN/EEA), global sea-level rise, KBA database, Climate Risk Index (and its duplicate listing), Global Human Footprint |
| Live API | 1 | GBIF occurrence data |
| Substituted by equivalent open data | 9 | BirdLife ranges → KBA coverage (SDG); CIFOR wetlands → JRC surface water (SDG 6.6.1); C3S bioclimatic → GISTEMP and precipitation; C3S ECVs → sea level and CO₂; EEA fish → WDI/OHI/FAO; World Bank GBDAS → IUCN threatened-species counts (WDI); World Settlement Footprint → WDI urban land; Forest Research (GB) → FAO forest biomass; IMAS fishing effort → WDI capture and OHI fisheries |
| Reference only (no open national data) | 8 | EBBA2 (European atlas), EEA land productivity (EU), IBAT (licensed), NatureServe dashboard, EU flood maps (EU-only hazard rasters; climate-hazard context via CRI and ND-GAIN), WWF species directory, BBP site toolkit, DRAGNet experiments |

## Precedence and integration

- Library rows load as `observed` with `dataset = "library:<provider>"`.
- `build_view()` ranks **user upload > live API > library** per country and indicator. Series are never spliced.
- Countries added in the Data Hub get their library data immediately.
- The Global module uses the full library (all countries), overlaid with the session's uploads.

## Indicators awaiting data

These 110 indicators have no open national series that could be harvested. Each one lists where to obtain data, in Explorer → About and in Data → Source library → Indicators awaiting data. Upload values to populate them.

| Indicator | id | Theme | Register entry |
|---|---|---|---|
| Living Planet Index (national) | `lpi` | Species & Populations | G092 |
| Species Habitat Index | `shi` | Species & Populations | G008 |
| Species Protection Index | `spi` | Species & Populations | G105 |
| Known vertebrate species richness | `vert_rich` | Species & Populations | — |
| Phylogenetic Diversity Index | `pd_index` | Species & Populations | — |
| Shannon Diversity Index | `shannon` | Species & Populations | — |
| Bird Diversity Index | `bird_idx` | Species & Populations | G071 |
| Amphibian Diversity Index | `amph_idx` | Species & Populations | — |
| Pollinator Abundance Index | `poll_idx` | Species & Populations | G107 |
| Mammal species turnover rate | `turnover` | Species & Populations | — |
| Plant endemism rate | `plant_end` | Species & Populations | — |
| Functional Diversity Index | `func_div` | Species & Populations | — |
| Insect abundance trend | `insect_trend` | Species & Populations | — |
| Wild bee diversity index | `bee_div` | Species & Populations | G107 |
| Butterfly abundance trend | `butterfly` | Species & Populations | G087 |
| Farmland bird index | `farm_bird` | Species & Populations | G009 |
| Genetic diversity (expected heterozygosity) | `gen_he` | Genetic Diversity | G090 |
| Populations with effective size Ne > 500 | `ne500` | Genetic Diversity | G044 |
| Crop wild relatives conserved ex situ | `cwr_exsitu` | Genetic Diversity | G012 |
| Access & benefit-sharing certificates (IRCCs) | `abs_permits` | Genetic Diversity | G061 |
| Primary forest share | `oldgrowth` | Terrestrial Ecosystems | — |
| Grassland ecosystem health | `grass_health` | Terrestrial Ecosystems | — |
| Dryland ecosystem integrity | `desert_integ` | Terrestrial Ecosystems | — |
| Tropical moist forest cover | `trop_forest` | Terrestrial Ecosystems | — |
| Temperate forest condition index | `temp_forest` | Terrestrial Ecosystems | G082 |
| Boreal forest extent | `boreal` | Terrestrial Ecosystems | — |
| Mountain ecosystem diversity | `mountain_div` | Terrestrial Ecosystems | — |
| Savanna & shrubland extent | `savanna` | Terrestrial Ecosystems | — |
| Tundra ecosystem health | `tundra` | Terrestrial Ecosystems | — |
| Urban green space share | `urban_green` | Terrestrial Ecosystems | G038 |
| Ecosystem Integrity Index | `eii` | Terrestrial Ecosystems | G093 |
| Biodiversity Intactness Index | `bii` | Terrestrial Ecosystems | G006 |
| Forest Landscape Integrity Index | `flii` | Terrestrial Ecosystems | G017 |
| Peatland integrity index | `peat` | Terrestrial Ecosystems | — |
| Wetland Extent Index | `wetland` | Freshwater Ecosystems | G015 |
| River connectivity index | `river_conn` | Freshwater Ecosystems | G080 |
| Freshwater Living Planet Index | `fw_lpi` | Freshwater Ecosystems | G001 |
| Freshwater fish species richness | `fw_species` | Freshwater Ecosystems | — |
| Groundwater depletion | `gw_depletion` | Freshwater Ecosystems | — |
| Coral reef health index | `coral` | Marine & Coastal | G029 |
| Seagrass meadow extent | `seagrass` | Marine & Coastal | G094 |
| Mangrove forest area | `mangrove` | Marine & Coastal | G028 |
| Fish stocks within biologically sustainable levels | `fish_stocks` | Marine & Coastal | G014 |
| Overfished stocks | `overfishing` | Marine & Coastal | — |
| Floating plastic debris density | `plastic_density` | Marine & Coastal | G109 |
| Climate readiness (ND-GAIN) | `nd_ready` | Climate & Atmosphere | — |
| National temperature anomaly | `temp_anom` | Climate & Atmosphere | G056 |
| Climate change velocity | `clim_velocity` | Climate & Atmosphere | G056 |
| Nitrogen deposition rate | `n_dep` | Land-Use & Pollution Pressures | G023 |
| Pesticide use intensity | `pesticide` | Land-Use & Pollution Pressures | G024 |
| Light pollution index | `light_poll` | Land-Use & Pollution Pressures | — |
| Noise-affected land area | `noise` | Land-Use & Pollution Pressures | — |
| Soil degradation extent | `soil_degr` | Land-Use & Pollution Pressures | — |
| Established invasive alien species | `ias` | Land-Use & Pollution Pressures | G022 |
| Legal wildlife trade value | `wildlife_trade` | Land-Use & Pollution Pressures | G057 |
| Habitat fragmentation index | `fragmentation` | Land-Use & Pollution Pressures | G079 |
| Agricultural expansion | `agri_exp` | Land-Use & Pollution Pressures | — |
| Mining footprint | `mining` | Land-Use & Pollution Pressures | — |
| New large dams commissioned | `dams` | Land-Use & Pollution Pressures | G080 |
| Road density in wild areas | `road_wild` | Land-Use & Pollution Pressures | — |
| Artificial surfaces growth rate | `artificial` | Land-Use & Pollution Pressures | — |
| Material footprint per capita | `material_fp` | Socio-economic Drivers | G064 |
| Agricultural area under sustainable practices | `sust_ag` | Agriculture & Food Systems | G058 |
| Food loss along supply chains | `food_loss` | Agriculture & Food Systems | G064 |
| Nitrogen surplus on agricultural land | `n_surplus` | Agriculture & Food Systems | G054 |
| Protected-area management effectiveness | `pame` | Conservation Responses | G019 |
| IUCN Green List sites | `green_list` | Conservation Responses | — |
| Indigenous & community conserved areas | `icca` | Conservation Responses | G036 |
| OECM coverage | `oecm` | Conservation Responses | G051 |
| Protected-area connectivity (ProtConn) | `protconn` | Conservation Responses | G020 |
| Large-scale rewilding projects | `rewilding` | Conservation Responses | — |
| Species reintroduction success rate | `reintro` | Conservation Responses | — |
| Active species recovery programmes | `recovery` | Conservation Responses | — |
| Biodiversity-friendly certified area | `cert` | Conservation Responses | G106 |
| Restoration efforts (cumulative area) | `restoration` | Conservation Responses | G021 |
| Habitat connectivity index | `habitat_conn` | Conservation Responses | G020 |
| Public conservation expenditure | `cons_spend` | Governance & Finance | G032 |
| Environmentally related tax revenue | `env_tax` | Governance & Finance | G065 |
| Potentially harmful subsidies | `harmful_sub` | Governance & Finance | G033 |
| Green bond issuance | `green_bonds` | Governance & Finance | G048 |
| Payments for ecosystem services | `pes` | Governance & Finance | G048 |
| Nature-based tourism revenue | `ecotourism` | Governance & Finance | G057 |
| Land legally recognised for IPs & local communities | `ipl_rights` | Governance & Finance | G036 |
| NBSAP alignment with the GBF | `nbsap_align` | Governance & Finance | G046 |
| Conservation technology investment | `cons_tech` | Governance & Finance | G067 |
| Natural climate solutions investment | `ncs_invest` | Governance & Finance | G037 |
| Biodiversity offset programmes | `offsets` | Governance & Finance | G048 |
| Carbon stock in living forest biomass | `forest_carbon` | Ecosystem Services & Natural Capital | G035 |
| Soil organic carbon stock (0-30 cm) | `soc` | Ecosystem Services & Natural Capital | G035 |
| Pollination-dependent crop production | `poll_dep` | Ecosystem Services & Natural Capital | G035 |
| Species assessed on the IUCN Red List | `rl_assessed` | Knowledge & Monitoring | G068 |
| Biodiversity research publications | `research_pubs` | Knowledge & Monitoring | G068 |
| Citizen-science participants | `citizen_sci` | Knowledge & Monitoring | G068 |
| Conservation NGO membership | `ngo_members` | Knowledge & Monitoring | — |
| Environmental education reach | `env_edu` | Knowledge & Monitoring | G031 |
| Red List of Ecosystems: threatened ecosystem types | `rle` | Terrestrial Ecosystems | G003 |
| Ecosystem Area Index | `eai` | Terrestrial Ecosystems | G004 |
| Ecosystem Health Index | `ehi` | Terrestrial Ecosystems | G005 |
| Biodiversity Habitat Index | `bhi` | Terrestrial Ecosystems | G007 |
| Species Status Information Index | `ssii` | Knowledge & Monitoring | G010 |
| Marine Trophic Index | `mti` | Marine & Coastal | G013 |
| Water footprint of consumption per capita | `water_fp` | Socio-economic Drivers | G026 |
| Public awareness of biodiversity | `bio_awareness` | Knowledge & Monitoring | G031 |
| Land/sea covered by biodiversity-inclusive spatial plans | `spatial_plan` | Governance & Finance | G034 |
| Businesses disclosing biodiversity risks and impacts | `biz_disclosure` | Governance & Finance | G063 |
| Gender equality in biodiversity action | `gender_bio` | Governance & Finance | G070 |
| Mean Species Abundance | `msa` | Terrestrial Ecosystems | G100 |
| Biodiversity footprint of consumption | `bio_fp` | Socio-economic Drivers | G101 |
| Soil biodiversity status | `soil_bio` | Ecosystem Services & Natural Capital | G108 |
| Documented alien species introductions (cumulative) | `g_ias_records` | Land-Use & Pollution Pressures | G053 |

## Licences

| Source | Licence |
|---|---|
| WDI, OHI, OWID/FAO, Human Footprint | CC BY 4.0 |
| UN SDG database | UN terms of use |
| IUCN | IUCN terms of use (non-commercial) |
| EPI | CC BY-NC-SA 4.0 |
| NASA, NOAA, EPA | Public domain |
| ND-GAIN, Germanwatch, FoDaFo/GFN | Their own terms; cite as indicated |

Check each licence before redistributing derived products.

## Indicators in the library

| Indicator | id | Provider | Code | Countries | Years |
|---|---|---|---|---|---|
| Adjusted net savings | `adj_savings` | World Bank WDI | NY.ADJ.SVNG.GN.ZS | 160 | 1990–2021 |
| Agricultural land | `agri_land` | World Bank WDI | AG.LND.AGRI.ZS | 206 | 1990–2024 |
| Agricultural methane emissions | `ch4_ag` | World Bank WDI | EN.GHG.CH4.AG.MT.CE.AR5 | 199 | 1990–2024 |
| Agricultural share of freshwater withdrawal | `fw_agri` | World Bank WDI | ER.H2O.FWAG.ZS | 179 | 1990–2022 |
| Agriculture, forestry & fishing value added | `agri_va` | World Bank WDI | NV.AGR.TOTL.ZS | 201 | 1990–2025 |
| Aquaculture production | `aquaculture` | World Bank WDI | ER.FSH.AQUA.MT | 211 | 1990–2024 |
| Arable land | `arable` | World Bank WDI | AG.LND.ARBL.ZS | 203 | 1990–2024 |
| Average annual precipitation | `precip` | World Bank WDI | AG.LND.PRCP.MM | 181 | 1990–2022 |
| Capture fisheries production | `fish_capture` | World Bank WDI | ER.FSH.CAPT.MT | 211 | 1990–2024 |
| Carbon dioxide damage | `co2_damage` | World Bank WDI | NY.ADJ.DCO2.GN.ZS | 201 | 1990–2021 |
| Cereal yield | `cereal_yield` | World Bank WDI | AG.YLD.CREL.KG | 179 | 1990–2024 |
| CO₂ emissions from deforestation | `co2_defor` | World Bank WDI | EN.GHG.CO2.LU.DF.MT.CE.AR5 | 183 | 2000–2023 |
| CO₂ emissions from land use, land-use change & forestry | `co2_lulucf` | World Bank WDI | EN.GHG.CO2.LU.MT.CE.AR5 | 183 | 2000–2023 |
| CO₂ emissions per capita | `co2_pc` | World Bank WDI | EN.GHG.CO2.PC.CE.AR5 | 201 | 1990–2024 |
| Crop production index | `crop_prod` | World Bank WDI | AG.PRD.CROP.XD | 194 | 1990–2024 |
| Energy depletion | `energy_depl` | World Bank WDI | NY.ADJ.DNGY.GN.ZS | 197 | 1990–2021 |
| Energy use per capita | `energy_pc` | World Bank WDI | EG.USE.PCAP.KG.OE | 177 | 1990–2024 |
| Fertilizer consumption | `fert` | World Bank WDI | AG.CON.FERT.ZS | 198 | 1990–2024 |
| Food production index | `food_prod` | World Bank WDI | AG.PRD.FOOD.XD | 194 | 1990–2024 |
| Forest area (% of land) | `forest_pct` | World Bank WDI | AG.LND.FRST.ZS | 209 | 1990–2024 |
| Forest area (km²) | `forest_km2` | World Bank WDI | AG.LND.FRST.K2 | 209 | 1990–2025 |
| Forest rents | `forest_rents` | World Bank WDI | NY.GDP.FRST.RT.ZS | 208 | 1990–2021 |
| Fossil-fuel energy consumption | `fossil` | World Bank WDI | EG.USE.COMM.FO.ZS | 177 | 1990–2024 |
| Freshwater withdrawals (% of internal resources) | `fw_withdraw` | World Bank WDI | ER.H2O.FWTL.ZS | 176 | 1990–2022 |
| GDP growth | `gdp_growth` | World Bank WDI | NY.GDP.MKTP.KD.ZG | 208 | 1990–2025 |
| GDP per capita | `gdp_pc` | World Bank WDI | NY.GDP.PCAP.CD | 208 | 1990–2025 |
| Global forest area | `g_forest` | World Bank WDI | AG.LND.FRST.ZS | 1 | 1992–2023 |
| Global terrestrial protected-area coverage | `g_pa` | World Bank WDI | ER.LND.PTLD.ZS | 1 | 2013–2025 |
| Irrigated agricultural land | `irrigated` | World Bank WDI | AG.LND.IRIG.AG.ZS | 121 | 1990–2024 |
| Land area | `land_area` | World Bank WDI | AG.LND.TOTL.K2 | 211 | 1990–2024 |
| Land area below 5 m elevation | `land_low_elev` | World Bank WDI | AG.LND.EL5M.ZS | 211 | 1990–2015 |
| Level of water stress | `water_stress` | World Bank WDI | ER.H2O.FWST.ZS | 177 | 1990–2022 |
| Livestock production index | `livestock` | World Bank WDI | AG.PRD.LVSK.XD | 193 | 1990–2024 |
| Marine protected areas | `mpa` | World Bank WDI | ER.MRN.PTMR.ZS | 170 | 2013–2025 |
| Methane emissions | `ch4` | World Bank WDI | EN.GHG.CH4.MT.CE.AR5 | 201 | 1990–2024 |
| Mineral depletion | `mineral_depl` | World Bank WDI | NY.ADJ.DMIN.GN.ZS | 203 | 1990–2021 |
| Natural resource depletion | `nat_depl` | World Bank WDI | NY.ADJ.DRES.GN.ZS | 184 | 1990–2021 |
| Net forest depletion | `forest_depl` | World Bank WDI | NY.ADJ.DFOR.GN.ZS | 185 | 1990–2021 |
| Nitrous oxide emissions | `n2o` | World Bank WDI | EN.GHG.N2O.MT.CE.AR5 | 201 | 1990–2024 |
| Particulate emission damage | `pm_damage` | World Bank WDI | NY.ADJ.DPEM.GN.ZS | 176 | 1990–2021 |
| Permanent cropland | `perm_crop` | World Bank WDI | AG.LND.CROP.ZS | 199 | 1990–2024 |
| PM2.5 mean annual exposure | `pm25` | World Bank WDI | EN.ATM.PM25.MC.M3 | 198 | 1990–2023 |
| Population | `pop` | World Bank WDI | SP.POP.TOTL | 211 | 1990–2025 |
| Population density | `pop_density` | World Bank WDI | EN.POP.DNST | 211 | 1990–2024 |
| Population exposed above WHO PM2.5 guideline | `pm25_exceed` | World Bank WDI | EN.ATM.PM25.MC.ZS | 192 | 1990–2017 |
| Population growth | `pop_growth` | World Bank WDI | SP.POP.GROW | 211 | 1990–2025 |
| Population living below 5 m elevation | `pop_low_elev` | World Bank WDI | EN.POP.EL5M.ZS | 211 | 1990–2015 |
| Prevalence of undernourishment | `undernourish` | World Bank WDI | SN.ITK.DEFC.ZS | 168 | 2001–2024 |
| Protected areas (terrestrial & marine) | `pa_total` | World Bank WDI | ER.PTD.TOTL.ZS | 209 | 2013–2025 |
| Renewable electricity output | `renew_elec` | World Bank WDI | EG.ELC.RNEW.ZS | 205 | 1990–2021 |
| Renewable energy consumption | `renew_cons` | World Bank WDI | EG.FEC.RNEW.ZS | 208 | 1990–2022 |
| Renewable internal freshwater per capita | `fw_internal` | World Bank WDI | ER.H2O.INTR.PC | 182 | 1990–2022 |
| Safely managed drinking water | `water_access` | World Bank WDI | SH.H2O.SMDW.ZS | 148 | 2000–2024 |
| Terrestrial protected areas | `pa_land` | World Bank WDI | ER.LND.PTLD.ZS | 209 | 2013–2025 |
| Threatened bird species | `thr_bird` | World Bank WDI | EN.BIR.THRD.NO | 211 | 2018–2022 |
| Threatened fish species | `thr_fish` | World Bank WDI | EN.FSH.THRD.NO | 211 | 2018–2022 |
| Threatened higher-plant species | `thr_plant` | World Bank WDI | EN.HPT.THRD.NO | 211 | 2018–2022 |
| Threatened mammal species | `thr_mam` | World Bank WDI | EN.MAM.THRD.NO | 211 | 2018–2022 |
| Total fisheries production (capture + aquaculture) | `fish_total` | World Bank WDI | ER.FSH.PROD.MT | 211 | 1990–2024 |
| Total GHG emissions (excl. LULUCF) | `ghg_total` | World Bank WDI | EN.GHG.ALL.MT.CE.AR5 | 201 | 1990–2024 |
| Total natural resources rents | `nr_rents` | World Bank WDI | NY.GDP.TOTL.RT.ZS | 208 | 1990–2021 |
| Urban land area | `urban_land` | World Bank WDI | AG.LND.TOTL.UR.K2 | 211 | 1990–2015 |
| Urban population | `urban` | World Bank WDI | SP.URB.TOTL.IN.ZS | 211 | 1990–2025 |
| Water productivity | `water_prod` | World Bank WDI | ER.GDP.FWTL.M3.KD | 179 | 1990–2022 |
| Above-ground biomass stock in forest | `forest_biomass` | UN SDG Global Database | AG_LND_FRSTBIOPHA | 175 | 2000–2020 |
| Biodiversity values integrated in national accounts (SEEA) | `seea_impl` | UN SDG Global Database | ER_BDY_SEEA | 68 | 2017–2017 |
| Biodiversity-related development finance | `bio_oda` | UN SDG Global Database | DC_ODA_BDVL | 153 | 2002–2018 |
| Coastal eutrophication (chlorophyll-a deviation) | `eutroph` | UN SDG Global Database | EN_MAR_CHLDEV | 181 | 2005–2019 |
| Domestic material consumption per capita | `dmc_pc` | UN SDG Global Database | EN_MAT_DOMCMPC | 186 | 2000–2017 |
| Forest area under independently verified certification | `forest_cert` | UN SDG Global Database | AG_LND_FRSTCERT | 246 | 2000–2019 |
| Forest area with a long-term management plan | `forest_mgmt` | UN SDG Global Database | AG_LND_FRSTMGT | 129 | 2000–2020 |
| Forest area within legally protected areas | `forest_protected` | UN SDG Global Database | AG_LND_FRSTPRCT | 156 | 2000–2020 |
| Fossil-fuel subsidies | `ffs_gdp` | UN SDG Global Database | ER_FFS_PRTSPR | 125 | 2013–2017 |
| Freshwater KBAs covered by protected areas | `kba_fw` | UN SDG Global Database | ER_PTD_FRWRT | 155 | 2000–2019 |
| Global Red List Index | `g_rli` | UN SDG Global Database | ER_RSK_LSTI | 1 | 1993–2020 |
| Implementation of instruments against IUU fishing | `iuu_impl` | UN SDG Global Database | ER_REG_UNFCIM | 102 | 2018–2018 |
| Local livestock breeds at risk of extinction | `breeds_risk` | UN SDG Global Database | ER_RSK_LBREDS | 77 | 2000–2019 |
| Marine KBAs covered by protected areas | `kba_mar` | UN SDG Global Database | ER_MRN_MPA | 170 | 2000–2019 |
| Mountain Green Cover Index | `mgci` | UN SDG Global Database | ER_MTN_GRNCVI | 159 | 2017–2017 |
| Mountain KBAs covered by protected areas | `kba_mtn` | UN SDG Global Database | ER_PTD_MOTN | 175 | 2000–2019 |
| National legislation on invasive alien species | `ias_legis` | UN SDG Global Database | ER_IAS_LEGIS | 195 | 2010–2016 |
| Nationally reported wetland extent | `wetland_km2` | UN SDG Global Database | EN_WBE_NDWTL | 18 | 2017–2017 |
| Party to the Nagoya Protocol (ABS) | `nagoya` | UN SDG Global Database | ER_CBD_NAGOYA | 197 | 2012–2017 |
| Permanent surface water area | `surface_water` | UN SDG Global Database | EN_WBE_PMNR | 217 | 2005–2018 |
| Permanent water bodies (% of land area) | `water_body_pct` | UN SDG Global Database | EN_WBE_PMPR | 213 | 2005–2018 |
| Plant genetic resources secured ex situ | `pgr_access` | UN SDG Global Database | ER_GRF_PLNTSTOR | 103 | 1995–2019 |
| Proportion of land that is degraded | `land_degraded` | UN SDG Global Database | AG_LND_DGRD | 123 | 2015–2015 |
| Protection of access rights for small-scale fisheries | `ssf_access` | UN SDG Global Database | ER_REG_SSFRAR | 112 | 2018–2018 |
| Red List Index | `rli` | UN SDG Global Database | ER_RSK_LSTI | 226 | 1993–2020 |
| Terrestrial KBAs covered by protected areas | `kba_terr` | UN SDG Global Database | ER_PTD_TERRS | 219 | 2000–2019 |
| Water bodies with good ambient quality | `water_quality` | UN SDG Global Database | EN_H2O_WBAMBQ | 48 | 2017–2017 |
| Coastal habitat quality index | `coastal_qual` | Ocean Health Index | goal HAB | 150 | 2012–2025 |
| Marine biodiversity index | `marine_bio` | Ocean Health Index | goal BD | 151 | 2012–2025 |
| Ocean Health Index | `ohi` | Ocean Health Index | goal Index | 151 | 2012–2025 |
| OHI carbon storage goal (coastal habitats) | `ohi_cs` | Ocean Health Index | goal CS | 148 | 2012–2025 |
| OHI clean waters goal | `ohi_cw` | Ocean Health Index | goal CW | 151 | 2012–2025 |
| OHI coastal protection goal | `ohi_cp` | Ocean Health Index | goal CP | 149 | 2012–2025 |
| OHI species sub-goal (marine species status) | `ohi_spp` | Ocean Health Index | goal SPP | 151 | 2012–2025 |
| OHI wild-caught fisheries sub-goal | `ohi_fis` | Ocean Health Index | goal FIS | 151 | 2012–2025 |
| Annual net change in forest area | `forest_netchange` | OWID archive (FAO/IUCN/Meijer) | Net change in forest area (thousand ha/yr) | 131 | 1995–2017 |
| Deforestation rate | `defor` | OWID archive (FAO/IUCN/Meijer) | Deforestation (thousand ha/yr) | 131 | 1995–2017 |
| Endemic invertebrate species | `endemic_inv` | OWID archive (FAO/IUCN/Meijer) | Endemic invertebrates | 243 | 2020–2020 |
| Endemic species count | `endemic` | OWID archive (FAO/IUCN/Meijer) | Endemic vertebrates | 246 | 2020–2020 |
| Global deforestation | `g_defor` | OWID archive (FAO/IUCN/Meijer) | Deforestation | 1 | 1995–2017 |
| Organic agricultural area | `organic` | OWID archive (FAO/IUCN/Meijer) | Organic share of arable land | 44 | 2004–2014 |
| Plastic emitted to the ocean (river & coastal) | `plastic_ocean` | OWID archive (FAO/IUCN/Meijer) | Plastic emitted to ocean | 160 | 2015–2015 |
| Threatened endemic invertebrate species | `endemic_inv_thr` | OWID archive (FAO/IUCN/Meijer) | Threatened endemic invertebrates | 243 | 2020–2020 |
| Threatened endemic vertebrate species | `endemic_thr` | OWID archive (FAO/IUCN/Meijer) | Threatened endemic vertebrates | 246 | 2020–2020 |
| Human Footprint Index | `human_fp` | Derived (Human Footprint rasters) | hfp{2000,2005,2010,2013}_merisINT.tif | 218 | 2000–2013 |
| Land with low human pressure (Human Footprint < 4) | `intact_land` | Derived (Human Footprint rasters) | share of land with HFP < 4 | 218 | 2000–2013 |
| Atmospheric CO₂ concentration (Mauna Loa) | `g_co2` | datahub (NASA/NOAA/EPA) | co2-annmean-mlo | 1 | 1990–2025 |
| Global mean sea level | `g_sea_level` | datahub (NASA/NOAA/EPA) | epa-sea-level.csv | 1 | 1993–2023 |
| Global mean temperature anomaly | `g_temp` | datahub (NASA/NOAA/EPA) | GISTEMP annual | 1 | 1990–2025 |
| Global fish stocks within biologically sustainable levels | `g_fish_stocks` | TidyTuesday (FAO/Jambeck) | SDG 14.4.1 (world) | 1 | 1990–2017 |
| Mismanaged plastic waste per capita | `plastic_mismanaged` | TidyTuesday (FAO/Jambeck) | Per capita mismanaged plastic waste | 184 | 2010–2010 |
| Biocapacity per capita | `biocap` | Mined from portals/reports | https://en.wikipedia.org/wiki/List_of_countries_by_ecological_footprint | 126 | 2022–2022 |
| Climate Risk Index score (1993-2022) | `cri` | Mined from portals/reports | https://www.germanwatch.org/en/cri | 173 | 2022–2022 |
| Climate vulnerability (ND-GAIN) | `nd_vuln` | Mined from portals/reports | https://gain-new.crc.nd.edu/ranking/vulnerability | 186 | 2023–2023 |
| Ecological footprint per capita | `eco_fp` | Mined from portals/reports | https://en.wikipedia.org/wiki/List_of_countries_by_ecological_footprint | 126 | 2022–2022 |
| Environmental Performance Index | `epi` | Mined from portals/reports | https://epi.yale.edu (2024 EPI Report, Table ES-1) | 179 | 2024–2024 |
| Floating microplastic particles (ocean) | `g_microplastic` | Literature | literature | 1 | 2019–2019 |
| Global biodiversity finance | `g_cons_fund` | Literature | literature | 1 | 2019–2019 |
| Global Living Planet Index | `g_lpi` | Literature | literature | 1 | 1970–2020 |
| Ocean surface pH | `g_ph` | Literature | literature | 1 | 1985–2024 |
| Plastic entering the ocean | `g_plastic` | Literature | literature | 1 | 2010–2010 |
