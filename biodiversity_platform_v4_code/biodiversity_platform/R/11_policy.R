# =============================================================================
# 11_policy.R — curated policy & intervention database
#
# v18 generated eight *generic, invented* events per country from the
# country's position in a vector (e.g. the UK received "EU Biodiversity
# Strategy" and "Blue Belt" events assigned by index), and defined the
# generator three times. This file holds a curated reference list of real,
# widely documented instruments. Users can add/upload more (stored in SQLite).
# Dates are years of adoption or entry into force — verify against primary
# legal sources before formal citation.
# =============================================================================

POLICY_TYPES <- c("International agreement", "Legislation", "Strategy & plan", "Protected areas",
                  "Restoration", "Marine", "Climate", "Finance & markets")

POLICY_CURATED <- tibble::tribble(
  ~applies, ~year, ~title, ~type, ~description,
  # ---- Global ----------------------------------------------------------------
  "WLD", 2002, "CBD 2010 Biodiversity Target adopted", "International agreement", "CBD COP6 (The Hague) commits parties to significantly reduce the rate of biodiversity loss by 2010.",
  "WLD", 2010, "Strategic Plan 2011-2020 & Aichi Targets", "International agreement", "CBD COP10 (Nagoya) adopts 20 Aichi Biodiversity Targets.",
  "WLD", 2010, "Nagoya Protocol adopted", "International agreement", "Protocol on access to genetic resources and fair and equitable benefit-sharing.",
  "WLD", 2011, "Bonn Challenge launched", "Restoration", "Global goal to restore degraded and deforested landscapes.",
  "WLD", 2012, "IPBES established", "International agreement", "Intergovernmental Science-Policy Platform on Biodiversity and Ecosystem Services.",
  "WLD", 2014, "Nagoya Protocol enters into force", "International agreement", "Access and benefit-sharing obligations become binding for parties.",
  "WLD", 2015, "2030 Agenda & SDGs adopted", "International agreement", "SDG 14 (life below water) and SDG 15 (life on land) set biodiversity targets.",
  "WLD", 2015, "Paris Agreement adopted", "Climate", "Global climate agreement; nationally determined contributions.",
  "WLD", 2019, "IPBES Global Assessment published", "International agreement", "Global assessment of biodiversity and ecosystem services.",
  "WLD", 2021, "UN Decade on Ecosystem Restoration begins", "Restoration", "2021-2030 decade led by UNEP and FAO.",
  "WLD", 2022, "Kunming-Montreal Global Biodiversity Framework", "International agreement", "CBD COP15 adopts 4 goals and 23 targets for 2030, including 30x30.",
  "WLD", 2023, "BBNJ (High Seas) Agreement adopted", "Marine", "Agreement on marine biodiversity of areas beyond national jurisdiction.",
  # ---- European Union (members at the time) ------------------------------------
  "FRA,DEU,ITA,ESP,SWE,GBR", 2011, "EU Biodiversity Strategy to 2020", "Strategy & plan", "EU strategy with six targets to halt biodiversity loss by 2020.",
  "FRA,DEU,ITA,ESP,SWE,GBR", 2014, "EU Invasive Alien Species Regulation", "Legislation", "Regulation (EU) No 1143/2014 on invasive alien species.",
  "FRA,DEU,ITA,ESP,SWE", 2020, "EU Biodiversity Strategy for 2030", "Strategy & plan", "Commitments to protect 30% of EU land and sea and restore degraded ecosystems.",
  # ---- National ------------------------------------------------------------------
  "USA", 2020, "Great American Outdoors Act", "Finance & markets", "Permanent funding for the Land and Water Conservation Fund.",
  "USA", 2021, "America the Beautiful initiative", "Protected areas", "Executive Order 14008 goal to conserve 30% of lands and waters by 2030.",
  "USA", 2022, "Inflation Reduction Act", "Climate", "Major climate and conservation investment package.",
  "CAN", 2002, "Species at Risk Act", "Legislation", "Federal law to prevent wildlife species from becoming extinct.",
  "CAN", 2018, "Nature Legacy initiative", "Finance & markets", "Federal investment in protected areas and species at risk.",
  "CAN", 2019, "Fisheries Act modernised", "Marine", "Restored fish and fish-habitat protections.",
  "MEX", 2000, "General Wildlife Law", "Legislation", "Ley General de Vida Silvestre.",
  "MEX", 2016, "National Biodiversity Strategy 2016-2030 (ENBioMex)", "Strategy & plan", "National biodiversity strategy and action plan.",
  "BRA", 2004, "PPCDAm deforestation action plan", "Strategy & plan", "Action Plan for Prevention and Control of Deforestation in the Legal Amazon.",
  "BRA", 2008, "Amazon Fund created", "Finance & markets", "Results-based fund for reducing deforestation.",
  "BRA", 2012, "Native Vegetation Protection Law (Forest Code)", "Legislation", "Law 12.651/2012 revising the Forest Code.",
  "BRA", 2023, "PPCDAm relaunched (5th phase)", "Strategy & plan", "Renewed deforestation control plan for the Legal Amazon.",
  "ARG", 2007, "Native Forests Law", "Legislation", "Law 26.331 on minimum budgets for native forest protection.",
  "ARG", 2010, "Glaciers Law", "Legislation", "Law 26.639 protecting glaciers and periglacial environments.",
  "ARG", 2014, "National System of Marine Protected Areas", "Marine", "Law 27.037 creating the national MPA system.",
  "GBR", 2009, "Marine and Coastal Access Act", "Marine", "Framework for marine planning and Marine Conservation Zones.",
  "GBR", 2018, "25 Year Environment Plan", "Strategy & plan", "Long-term plan to improve the environment within a generation.",
  "GBR", 2021, "Environment Act 2021", "Legislation", "Legally binding environmental targets, biodiversity net gain.",
  "FRA", 2006, "National Parks and Marine Natural Parks Law", "Protected areas", "Law 2006-436 reforming national parks and creating marine natural parks.",
  "FRA", 2016, "Law for the Reconquest of Biodiversity", "Legislation", "Biodiversity law creating the French Biodiversity Agency.",
  "DEU", 2007, "National Strategy on Biological Diversity", "Strategy & plan", "Germany's national biodiversity strategy.",
  "DEU", 2009, "Federal Nature Conservation Act revised", "Legislation", "Bundesnaturschutzgesetz consolidated revision.",
  "DEU", 2019, "Action Programme for Insect Protection", "Strategy & plan", "Federal programme to reverse insect decline.",
  "ITA", 2010, "National Biodiversity Strategy", "Strategy & plan", "Italy's first national biodiversity strategy.",
  "ITA", 2022, "Constitutional protection of biodiversity", "Legislation", "Articles 9 and 41 amended to protect environment, biodiversity and ecosystems.",
  "ESP", 2007, "Law 42/2007 on Natural Heritage and Biodiversity", "Legislation", "Framework law for natural heritage and biodiversity.",
  "ESP", 2010, "Law 41/2010 on Marine Environment Protection", "Marine", "Transposes the EU Marine Strategy Framework Directive.",
  "RUS", 2018, "National Project 'Ecology' approved", "Strategy & plan", "Federal environmental programme including biodiversity and forests.",
  "CHN", 2000, "Natural Forest Protection Programme", "Restoration", "Logging bans and forest restoration programme scaled nationally.",
  "CHN", 2017, "Ecological Conservation Redlines", "Protected areas", "Guidelines for designating ecological protection red lines.",
  "CHN", 2021, "Yangtze River Protection Law in force", "Legislation", "Basin-wide law including a 10-year fishing ban.",
  "CHN", 2021, "First five national parks designated", "Protected areas", "Including Giant Panda and Northeast China Tiger and Leopard national parks.",
  "IND", 2002, "Biological Diversity Act", "Legislation", "Framework for conservation, sustainable use and benefit-sharing.",
  "IND", 2006, "Forest Rights Act", "Legislation", "Recognises forest rights of forest-dwelling communities.",
  "IND", 2016, "Compensatory Afforestation Fund Act", "Finance & markets", "Statutory fund for afforestation to offset forest diversion.",
  "IND", 2017, "Wetlands (Conservation and Management) Rules", "Legislation", "Regulatory framework for wetlands.",
  "IND", 2022, "Wildlife (Protection) Amendment Act", "Legislation", "Updates schedules and CITES implementation.",
  "JPN", 2008, "Basic Act on Biodiversity", "Legislation", "Framework law for biodiversity policy.",
  "JPN", 2010, "Satoyama Initiative launched", "Strategy & plan", "Socio-ecological production landscapes initiative.",
  "JPN", 2023, "National Biodiversity Strategy 2023-2030", "Strategy & plan", "Strategy aligned with the Kunming-Montreal GBF.",
  "AUS", 2000, "EPBC Act commences", "Legislation", "Environment Protection and Biodiversity Conservation Act 1999 in force.",
  "AUS", 2004, "Great Barrier Reef zoning plan", "Marine", "Representative Areas Program increases no-take zones to about one third.",
  "AUS", 2015, "Reef 2050 Long-Term Sustainability Plan", "Marine", "Joint federal-state plan for the Great Barrier Reef.",
  "AUS", 2015, "Threatened Species Strategy", "Strategy & plan", "National strategy for threatened species recovery.",
  "ZAF", 2003, "NEM: Protected Areas Act", "Protected areas", "National Environmental Management: Protected Areas Act.",
  "ZAF", 2004, "NEM: Biodiversity Act", "Legislation", "National Environmental Management: Biodiversity Act.",
  "ZAF", 2019, "20 new Marine Protected Areas", "Marine", "Representative MPA network gazetted (Operation Phakisa).",
  "EGY", 2018, "Hosts CBD COP14 (Sharm El-Sheikh)", "International agreement", "Host of the UN Biodiversity Conference.",
  "NGA", 2015, "National Agency for the Great Green Wall", "Restoration", "Agency to combat desertification in northern states.",
  "NGA", 2016, "NBSAP 2016-2020", "Strategy & plan", "National Biodiversity Strategy and Action Plan.",
  "KEN", 2013, "Wildlife Conservation and Management Act", "Legislation", "Overhaul of wildlife law, stronger penalties for poaching.",
  "KEN", 2016, "Forest Conservation and Management Act", "Legislation", "Framework for forest conservation and community participation.",
  "KEN", 2017, "Plastic carrier bag ban", "Legislation", "Nationwide ban on manufacture, sale and use of plastic bags.",
  "MAR", 2010, "Law 22-07 on Protected Areas", "Protected areas", "Legal framework for protected areas.",
  "MAR", 2016, "Plastic bag ban (Law 77-15)", "Legislation", "Ban on plastic bags.",
  "MAR", 2020, "Forests of Morocco 2020-2030 strategy", "Restoration", "National forest strategy including large-scale reforestation.",
  "COL", 2012, "National Policy for Integral Management of Biodiversity", "Strategy & plan", "PNGIBSE biodiversity policy.",
  "COL", 2018, "Chiribiquete National Park expanded", "Protected areas", "Expanded to about 4.3 million ha; UNESCO World Heritage listing.",
  "PER", 2008, "Ministry of Environment created", "Strategy & plan", "National environmental authority established.",
  "PER", 2011, "Forestry and Wildlife Law 29763", "Legislation", "Modernised forestry and wildlife legislation.",
  "ECU", 2008, "Constitution recognises Rights of Nature", "Legislation", "First constitution to grant rights to nature.",
  "BOL", 2010, "Law of the Rights of Mother Earth", "Legislation", "Law 071 recognising rights of Mother Earth.",
  "CRI", 2019, "National Decarbonization Plan", "Climate", "Plan for a net-zero economy by 2050.",
  "CHL", 2018, "Patagonia national parks network", "Protected areas", "New and expanded national parks following a major land donation.",
  "CHL", 2023, "Biodiversity and Protected Areas Service Law", "Legislation", "Law 21.600 creating the SBAP.",
  "IDN", 2011, "Primary forest & peatland licensing moratorium", "Legislation", "Presidential Instruction 10/2011 suspending new licences.",
  "IDN", 2016, "Peatland Restoration Agency established", "Restoration", "Agency to restore degraded peatlands.",
  "IDN", 2019, "Forest moratorium made permanent", "Legislation", "Permanent moratorium on new permits in primary forests and peatlands.",
  "MYS", 2016, "National Policy on Biological Diversity 2016-2025", "Strategy & plan", "National biodiversity policy.",
  "PHL", 2001, "Wildlife Resources Conservation and Protection Act", "Legislation", "Republic Act 9147.",
  "PHL", 2018, "Expanded NIPAS Act", "Protected areas", "Republic Act 11038 legislating 94 additional protected areas.",
  "VNM", 2008, "Law on Biodiversity", "Legislation", "Framework law for biodiversity conservation.",
  "THA", 2019, "National Parks Act B.E. 2562", "Protected areas", "Updated legal framework for national parks.",
  "COD", 2014, "Law on Nature Conservation", "Legislation", "Law 14/003 on nature conservation.",
  "MDG", 2003, "Durban Vision", "Protected areas", "Commitment to triple protected-area coverage.",
  "TZA", 2009, "Wildlife Conservation Act", "Legislation", "Framework for wildlife management and protection.",
  "ETH", 2011, "Climate Resilient Green Economy strategy", "Climate", "National green growth strategy.",
  "ETH", 2019, "Green Legacy Initiative", "Restoration", "National tree-planting campaign.",
  "NOR", 2009, "Nature Diversity Act", "Legislation", "Framework law for biological, landscape and geological diversity.",
  "SWE", 2017, "Climate Policy Framework adopted", "Climate", "Climate Act and net-zero 2045 target.",
  "NZL", 2016, "Predator Free 2050 announced", "Strategy & plan", "Goal to eradicate introduced predators.",
  "NZL", 2020, "Te Mana o te Taiao — Biodiversity Strategy", "Strategy & plan", "Aotearoa New Zealand Biodiversity Strategy 2020."
) |>
  dplyr::mutate(year = as.integer(year), source = "Curated reference list", id = paste0("c", dplyr::row_number()))

cbd_profile_url <- function(iso3) {
  iso2 <- tolower(COUNTRY_REGISTRY$iso2[match(iso3, COUNTRY_REGISTRY$iso3)])
  ifelse(is.na(iso2) | iso3 == "WLD", "https://www.cbd.int/", paste0("https://www.cbd.int/countries/profile/?country=", iso2))
}

policy_db <- function(con) {
  cust <- tryCatch(DBI::dbGetQuery(con, "SELECT * FROM policies_custom"), error = function(e) NULL)
  cur <- POLICY_CURATED
  if (!is.null(cust) && nrow(cust)) {
    cust <- tibble::tibble(applies = cust$iso3, year = as.integer(cust$year), title = cust$title, type = cust$type,
                           description = cust$description, source = paste0("User-added", ifelse(nzchar(cust$url %||% ""), paste0(" — ", cust$url), "")),
                           id = paste0("u", cust$id))
    cur <- dplyr::bind_rows(cur, cust)
  }
  cur
}

policies_for <- function(db, iso3 = NULL, years = NULL, types = NULL, query = NULL, include_global = TRUE) {
  d <- db
  if (!is.null(iso3)) {
    hit <- vapply(strsplit(d$applies, ","), function(a) any(trimws(a) %in% iso3) || (include_global && "WLD" %in% trimws(a)), logical(1))
    d <- d[hit, ]
  }
  if (!is.null(years)) d <- d[d$year >= min(years) & d$year <= max(years), ]
  if (length(types)) d <- d[d$type %in% types, ]
  if (!is.null(query) && nzchar(trimws(query))) {
    q <- tolower(trimws(query))
    d <- d[grepl(q, tolower(paste(d$title, d$description, d$type)), fixed = TRUE), ]
  }
  d$scope <- ifelse(d$applies == "WLD", "Global", ifelse(grepl(",", d$applies), "Regional", "National"))
  d[order(d$year), ]
}
