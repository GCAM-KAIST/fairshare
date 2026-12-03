# fairshare

National allocations of the remaining carbon budget, for every country, from public data.

One rule, equal cumulative per capita shares of the remaining carbon budget at 50 % likelihood, with windows
starting in any year from 1850 (default 1990); modifiers (so far capability) adjust it. "Fair share" is the name of
the allocation under this stated rule; the results are arithmetic consequences of the rule and the options, and the
yearly allocations are illustrations, not proposed national pathways.

## Setup

The repository is private (GCAM-KAIST organisation). Rendering the report takes about ten minutes.

R 4.4 with the packages `pkgload`, `dplyr`, `readr`, `readxl`, `tidyr`, `digest`, `ggplot2`, `knitr` and
`testthat`, and the Quarto CLI (https://quarto.org) for the notebooks and the report:

```r
install.packages(c("pkgload", "dplyr", "readr", "readxl", "tidyr", "digest", "ggplot2", "knitr", "testthat"))
```

## Use

```r
pkgload::load_all()          # from the repository folder
d <- fs_data()

fs_share(fs_options(), d)                                   # net CO2 (inventory land use), 1.5 °C, IGCC 2025, from 1990
fs_share(fs_options(budget_source = "ar6"), d)              # IPCC AR6 budget instead
fs_share(fs_options(budget = "overshoot", budget_source = "ar6"), d)  # AR6 WGIII C2 overshoot, 1.5 °C
fs_share(fs_options(gas = "net_ghg", end = 2025), d)         # past window 1990-2025 only
fs_share(fs_options(single_year = 2035), d)                  # population shares of one year
fs_share(fs_options(modifiers = "capability"), d)           # capability modifier (Pelz et al. 2025)
fs_translate(d$igcc)                                         # likelihood translation table
fs_targets(fs_share(fs_options(), d))                       # yearly allocations (2026 and every fifth year)
res <- fs_run(data = d)                                      # every country, default option grid
testthat::test_local()                                       # tests
```

The default option grid of `fs_run()`: net CO2 for every warming level from 1990 (IGCC 2025 and IPCC AR6, each on
both land-use bases) and from 1850 (bookkeeping), the C2 overshoot on both land-use bases, and past windows 1990–2025
and 1850–2025 for the four gas bases.

The report: `quarto render reports/fair_shares.qmd` (set `QUARTO_R` to `Rscript.exe` of R 4.4 if needed). It also
writes `reports/fair_shares.csv.gz` (every country for the default option grid) and
`reports/fair_share_targets.csv.gz` (the yearly allocations for every warming level with the default options).

## Options (`fs_options()`)

| Option | Values | Default |
|---|---|---|
| `rule` | `equal_per_capita`: equal cumulative per capita, the only rule | `equal_per_capita` |
| `modifiers` | adjustments of the rule: `capability` (windows from 1990) | none |
| `gas` | `net_co2`, `gross_co2`, `net_ghg`, `gross_ghg` | `net_co2` |
| `warming` | 1.5, 1.6, …, 2.0 (°C of human-induced warming above 1850–1900; likelihood fixed at 50 %) | 1.5 |
| `budget_source` | `igcc2025` (Indicators of Global Climate Change 2025, Table 8, from 2026) or `ar6` (IPCC AR6 WGI Table 5.8, from 2020, less 2020–2025 emissions) | `igcc2025` |
| `start` | first year of the window, 1850 or later | 1990 |
| `end` | `"budget"` (the past plus the remaining budget) or a past year | `"budget"` |
| `pop_end` | last year of the population weights for a budget window | 2050 |
| `single_year` | one year: that year's population shares | — |
| `budget` | `within` (never exceeded) or `overshoot` (IPCC AR6 WGIII category C2: peak to net zero, then down to the 2100 amount; `ar6` at 1.5 °C only) | `within` |
| `overshoot_category` | `C2` | `C2` |
| `landuse` | `inventory` (national inventories, windows from 1990; the budget is lowered by the land-use gap) or `bookkeeping` (the models behind the budget estimates; needed for net-basis windows before 1990) | `inventory` |
| `landuse_gap_end` | year in which the gap between bookkeeping and inventory land-use CO2 reaches zero: `"auto"` (2060 at 1.5 °C to 2080 at 2.0 °C) or a year | `"auto"` |
| `capability_fn` | capability weight F of GDP per person y (US$ per person): `inv_sqrt` (1/√y), `inv` (1/y), `inv_asinh` (1/asinh(y)) | `inv_sqrt` |
| `gdp_basis` | capability GDP: `mer` (market exchange rates) or `ppp` | `mer` |
| `gdp_years` | capability GDP per person: total GDP / total population over these years | 1990–2019 |

Only `net_co2` has a remaining carbon budget; the other gas bases take past windows and single past years.

## Method

- Share = the country's person-years in the window / the world's. With the capability modifier (Pelz et al. 2025,
  https://doi.org/10.1088/1748-9326/ada45f, supplement eq. 2) each country's person-years are weighted by F(its GDP
  per person).
- Allocation (`fair`) = share × (the countries' emissions from `start` to 2025 + the remaining budget for countries).
- Remaining (`remaining`) = allocation − the country's emissions from `start` to 2025. Negative: the country's
  emissions from `start` to 2025 exceed its allocation.
- Emissions minus allocation from `start` to 2025 (`debt`) = the country's emissions over those years − share × the
  countries' emissions over those years, so that remaining = share × the remaining budget for countries − `debt`.
  Positive: emissions above the country's share of past emissions. The share uses person-years to `pop_end`.
- Budget: IGCC 2025 (Forster et al. 2026, https://doi.org/10.5194/essd-18-3889-2026, Table 8) at 50 %, from
  1 January 2026, an annual update that applies the AR6 methods; or IPCC AR6 WGI Table 5.8 from 2020 less the global
  net CO2 of 2020–2025 (bookkeeping land use). International aviation and shipping keep their 2025 share of global
  fossil CO2 of the budget on the bookkeeping basis. The likelihoods cover the TCRE uncertainty only.
- Inventory land use: the countries' budget is lowered by the gap between bookkeeping and inventory land-use CO2,
  kept at its 2025 level (8.9 GtCO2) for 2026 and falling linearly to zero in `landuse_gap_end`; the shape and the
  years approximate Gidden et al. 2023 (https://doi.org/10.1038/s41586-023-06724-y). At 1.5 °C this gives −26 GtCO2
  in all and −30 GtCO2 for countries from 2026 on the inventory basis (130 GtCO2 on the bookkeeping basis on which
  IGCC 2025 is defined); +19 to −70 GtCO2 in all if the gap closes in 2050 to 2070, and zero if it closes in 2054.
  A negative value does not mean that the IGCC 2025 budget is used up: net CO2 as reported in national inventories
  would have to add up to less than zero, because inventories count about 8.9 GtCO2 a year more land sink.
- Yearly allocations (`fs_targets()`), which add up exactly to the remaining allocation R over 2026–2100:
  - `negative` (R ≤ 0): R / 75 every year;
  - `decreasing` (0 < R < 75 years of 2025 emissions): a straight line from the 2025 level down to zero in the year
    R runs out, or, if R lasts longer than a line to zero in 2100, down to the 2100 level that spends R;
  - `increasing` (R ≥ 75 years of 2025 emissions, including countries with net CO2 at or below zero in 2025 and
    R > 0): a straight line from the 2025 level up to the 2100 level that spends R; what is not emitted can be sold.
  Negative amounts add up to the budget only as net removals within the country or as allowances acquired from
  countries with an increasing allocation.
- Overshoot (IPCC AR6, 1.5 °C): the AR6 WGIII category C2 medians from 2020, 720 GtCO2 to net zero (peak) and
  400 GtCO2 to 2100 (end); each country gets its share of the 320 GtCO2 between them before the peak and removes it
  by 2100.
- Coverage: 214 countries and areas in the default window. Western Sahara, Monaco and the Holy See are counted with
  Morocco, France and Italy, and the French overseas departments and Saint-Martin with France, in every year (France's
  series follows its inventory with the Kyoto Protocol boundary from 1990; fossil CO2 methodology note, sections 2.1
  and 2.2.18); from 1990 the US territories with the USA (the US inventory includes their fuel consumption) and
  Jersey, Guernsey and the Isle of Man with the United Kingdom (the `GBK` reporting, section 2.1); Kosovo before 2000
  with Serbia. Areas with no emission series of their own and not in these lists are left out.
- Data notes: before 1992 the fossil CO2 source splits former states (USSR, Yugoslavia, Czechoslovakia and others)
  into today's countries and calls USSR values before 1985 tentative. National-inventory land use is gap-filled by
  the LULUCF Data Hub; `landuse_flag` marks the eight countries whose reported forest sink its read-me flags (above
  10 tCO2 per hectare per year over more than 1 Mha), and Botswana. Covered areas without an inventory series (among
  them Taiwan, Hong Kong, Macao and Kosovo) count zero land use. Country names follow UN World Population Prospects
  2024; Taiwan is named Taiwan.

## Output columns (`fs_share()`)

`iso3`, `country`, `share`, `fair`, `emitted`, `remaining`, `remaining_t_per_capita` (2025 population),
`years_left` (remaining / 2025 emissions; budget windows with remaining > 0 and positive 2025 emissions),
`emitted_last` (2025 emissions), `population` (2025, thousand persons), `debt`, `landuse_flag`; with overshoot also
`removal` and `fair_peak`; with the capability modifier also `gdp_per_capita` and `capability_weight`. Emissions in
MtCO2 (MtCO2e for the GHG bases).

`fs_targets()`: `iso3`, `country`, `year`, `target` (yearly allocation, MtCO2), `change_pct` (against 2025),
`floor` (`negative`: R / 75, MtCO2 per year) and `floor_t_per_capita`, `status` (`negative`, `decreasing`,
`increasing`), `deficit` (MtCO2: minus the sum of the negative yearly amounts to 2100).

## Data

| Data | Source | License |
|---|---|---|
| Fossil and industry CO2, 1750–2025 | Global Carbon Project fossil CO2 dataset 2026v11, https://doi.org/10.5281/zenodo.23667912 | CC BY 4.0 |
| Land-use CO2, 1850–2025 | Global Carbon Budget 2026, https://doi.org/10.18160/GCP-2026 | CC BY 4.0 |
| Land-use CO2, national inventories, 1990–2025 | LULUCF Data Hub v4.1.0, https://doi.org/10.5281/zenodo.23559424 | CC BY 4.0 |
| CH4, N2O, F-gases, 1850–2025 | PRIMAP-hist v2.8 (unrounded file), https://doi.org/10.5281/zenodo.22876287 | CC BY-NC-SA 4.0 |
| Population, 1950–2100 | UN World Population Prospects 2024, medium variant, https://population.un.org/wpp/ | CC BY 3.0 IGO |
| Population, 1850–1949 | Gapminder population v8 (today's borders), https://gapm.io/dpop, scaled to WPP in 1950 | CC BY 4.0 |
| GDP per person, 1990–2024 | World Bank WDI (`NY.GDP.PCAP.KD`, `NY.GDP.PCAP.PP.KD`), https://data.worldbank.org/; gaps from the Maddison Project Database 2023 (https://doi.org/10.34894/INZBF2) by a log-log fit | CC BY 4.0 |
| Remaining carbon budgets (default) | Indicators of Global Climate Change 2025, Forster et al. 2026, Table 8, https://doi.org/10.5194/essd-18-3889-2026 | CC BY 4.0 |
| Remaining carbon budgets (comparison) | IPCC AR6 WGI Table 5.8, https://doi.org/10.1017/9781009157896.007 | IPCC |
| Overshoot amounts | IPCC AR6 WGIII SPM Table SPM.2, https://doi.org/10.1017/9781009157926.001 | IPCC |

Processed tables are in `inst/extdata` (see `inst/extdata/SOURCES.md`); each keeps its source's license, and the
results on the GHG bases carry PRIMAP-hist's CC BY-NC-SA 4.0. They are rebuilt by rendering the Quarto notebooks in
`data-raw/` (downloads, about 300 MB, are cached in `data-raw/cache` and listed with sha256 in
`data-raw/manifest.csv`).

## License

Code: ECL-2.0, KAIST IAM Group (see `LICENSE`). Data files and results: the licenses of their sources, as listed
above.
