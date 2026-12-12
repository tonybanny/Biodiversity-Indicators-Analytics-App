# Changelog

## 4.0.0 — 2026-11-28
- **Renamed** to *Biodiversity Indicator Analytics Platform*.
- **Real data only.** Synthetic series are off by default (`BIODIV_MODELLED=false`). Indicators without open data are labelled *awaiting data*, with sources.
- **Reference database.** All six sheets of the Biodiversity Indicators Global Reference Database are integrated. A new Reference module provides an overview, the Master Register, data sources, organisations, the crosswalk and definitions. Catalogue rows carry register metadata.
- **New data.**
  - Human Footprint 2000–2013 (derived from rasters) and % intact land.
  - Germanwatch Climate Risk Index 2025.
  - Ecological Footprint and Biocapacity (NFBA 2025 edition).
  - Sea level (EPA/NOAA) and global fish stocks (FAO).
  - 10 new UN SDG series, IUCN invertebrates, mismanaged plastic, urban and low-elevation land.
  - The library starts in 1990 (was 2000).
- **32 new indicators** (catalogue 204 → 236): 18 with real data, 14 from the register awaiting data.
- **Global trends & spatial analytics module**: world dashboard, aggregates and balanced panels, regional trends, trend shares, Moran's I, LISA, Gi*, latitudinal gradient.
- **Reports**: global context and spatial patterns, indicator reference metadata, world maps, real-data methods text.
- Docs, tour, case studies, glossary, About/methods and the Liberia case study updated. The test suite now has 143 passing expectations (115 in v3.1).

## 3.1.0 — 2026-11-19
- Internal data library (WDI, UN SDG, OHI, OWID, datahub, mined, literature).
- Portal registry (Data Hub → Source library).
- Liberia case-study template.
- Derivation text for modelled series.

## 3.0.0 — 2026-11-18
- Full rebuild of v18 (see AUDIT.md).
