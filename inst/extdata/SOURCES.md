# Sources of the files in this folder

| File | Content | Source | License |
|---|---|---|---|
| `ipcc_ar6_wg1_table_5_8.csv` | Remaining carbon budget from 1 January 2020 (GtCO2, net anthropogenic CO2, rounded to 50 GtCO2) by warming level since 1850–1900 and TCRE percentile | IPCC AR6 WGI Chapter 5, Table 5.8, https://doi.org/10.1017/9781009157896.007 (transcribed 2026-12-02; the 1.5, 1.7 and 2.0 °C rows equal SPM Table SPM.2) | IPCC |
| `ipcc_ar6_wg3_table_spm2.csv` | Cumulative net CO2 from 2020 (GtCO2, medians) by scenario category | IPCC AR6 WGIII SPM, Table SPM.2, https://www.ipcc.ch/report/ar6/wg3/chapter/summary-for-policymakers/ (transcribed 2026-12-02) | IPCC |
| `population.csv.gz` | Population, thousands, 1850–2100 (`source` column) | UN World Population Prospects 2024, medium variant, from 1950; Gapminder population v8 (https://gapm.io/dpop) for 1850–1949, scaled to WPP in 1950; 40 small territories without a Gapminder series keep their 1950 share of world population | CC BY 3.0 IGO; CC BY 4.0 |
| `co2_fossil.csv.gz` | Fossil and industry CO2, MtCO2, 1750–2025, countries plus `WLD`, `XIA`, `XIS` | Global Carbon Project fossil CO2 dataset 2026v11, https://doi.org/10.5281/zenodo.23667912 | CC BY 4.0 |
| `co2_landuse.csv.gz` | Land-use change CO2, MtCO2, 1850–2025, mean of the bookkeeping models BLUE, OSCAR and LUCE | Global Carbon Budget 2026, https://doi.org/10.18160/GCP-2026 | CC BY 4.0 |
| `co2_landuse_inventory.csv.gz` | Land-use CO2 on the national-inventory basis, MtCO2, 1990–2025, gap-filled; `WLD` = the source's world; 9 countries without an inventory series take the Global Carbon Budget estimate translated to the inventory definition (`source` column) | LULUCF Data Hub v4.1.0, https://doi.org/10.5281/zenodo.23559424 | CC BY 4.0 |
| `gdp.csv.gz` | GDP per person, 1990–2024: `gdppc_mer` (constant 2015 US$, market exchange rates) and `gdppc_ppp` (constant 2021 international $); `source_*` columns mark values filled from Maddison by a log-log fit | World Bank WDI `NY.GDP.PCAP.KD` and `NY.GDP.PCAP.PP.KD`; Maddison Project Database 2023, https://doi.org/10.34894/INZBF2 | CC BY 4.0 |
| `other_gases.csv.gz` | CH4, N2O and F-gases without land use, MtCO2e (AR6 GWP100), 1850–2025 | PRIMAP-hist v2.8, scenario HISTCR, https://doi.org/10.5281/zenodo.22876287 | **CC BY-NC-SA 4.0**: this derived file carries the same license |

Processing steps are in `data-raw/*.qmd`; downloaded files are listed with URL and sha256 in `data-raw/manifest.csv`.
