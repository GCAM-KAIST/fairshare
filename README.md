# fairshare

National fair shares of the IPCC remaining carbon budget, for every country, from public data.

One rule, equal cumulative per capita shares of the IPCC AR6 remaining carbon budget at 50 % likelihood, with
windows from 1850; modifiers (so far capability) adjust it.

Before 1992 the fossil CO2 source splits former states (USSR, Yugoslavia, Czechoslovakia and others) into today's
countries by their shares in the first year after the split, and calls USSR values before 1985 tentative.

## Use

```r
pkgload::load_all()          # from the repository folder
d <- fs_data()

fs_share(fs_options(), d)                                   # net CO2 (inventory land use), 1.5 °C, from 1990
fs_share(fs_options(warming = 2.0, budget = "overshoot"), d) # overshoot and return by 2100
fs_share(fs_options(gas = "net_ghg", end = 2025), d)         # past window 1990-2025 only
fs_share(fs_options(single_year = 2035), d)                  # population shares of one year
fs_share(fs_options(modifiers = "capability"), d)           # capability modifier (Pelz et al. 2025)
fs_translate(d$rcb)                                          # likelihood translation table
fs_targets(fs_share(fs_options(), d))                       # five-yearly targets
res <- fs_run(data = d)                                      # every country, default option grid
```

## Options (`fs_options()`)

| Option | Values | Default |
|---|---|---|
| `rule` | `equal_per_capita`: equal cumulative per capita, the only rule | `equal_per_capita` |
| `modifiers` | adjustments of the rule: `capability` | none |
| `gas` | `net_co2`, `gross_co2`, `net_ghg`, `gross_ghg` | `net_co2` |
| `warming` | 1.5, 1.6, …, 2.0 (°C above 1850–1900; likelihood fixed at 50 %) | 1.5 |
| `start` | first year of the window, 1850 or later | 1990 |
| `end` | `"budget"` (the past plus the remaining IPCC budget) or a past year | `"budget"` |
| `pop_end` | last year of the population weights for a budget window | 2050 |
| `single_year` | one year: that year's population shares | — |
| `budget` | `within` (never exceeded) or `overshoot` (exceeded, back by 2100) | `within` |
| `overshoot_category` | `C2` or `C1` (IPCC AR6 WGIII category setting the overshoot amount) | `C2` |
| `landuse` | `inventory` (national inventories, windows from 1990; budget 170 GtCO2 lower) or `bookkeeping` (the models behind the IPCC budgets; needed for net-basis windows before 1990) | `inventory` |
| `capability_fn` | capability weight F of GDP per person y: `inv_sqrt` (1/√y), `inv` (1/y), `inv_asinh` (1/asinh(y)) | `inv_sqrt` (to be decided) |
| `gdp_basis` | capability GDP: `mer` (market exchange rates) or `ppp` | `mer` (to be decided) |
| `gdp_years` | capability GDP per person: total GDP / total population over these years | 1990–2019 |

Only `net_co2` has an IPCC budget; the other gas bases take past windows and single past years.

## Method

- Share = the country's person-years in the window / the world's. With the capability modifier (Pelz et al. 2025,
  https://doi.org/10.1088/1748-9326/ada45f, supplement eq. 2) each country's person-years are weighted by F(its GDP
  per person); countries without GDP data get the world average.
- Fair = share × (the countries' emissions from `start` to 2025 + the remaining budget for countries).
- Remaining = fair − the country's emissions from `start` to 2025. Negative: more than its share already emitted.
- Debt = Σ over past years of (country emissions − global emissions × population share that year).
- Budget: IPCC AR6 WGI Table 5.8 from 1 January 2020, less the global net CO2 of 2020–2025; international aviation
  and shipping keep their 2025 share.
- Inventory land use: the IPCC gives the budget comparable with national inventories as 170 GtCO2 lower (AR6
  WGIII Chapter 7, Cross-Chapter Box 6); land use from 2020 is then counted on the inventory basis.
- Five-yearly targets (`fs_targets()`):
  - remaining fair share R > 0: emissions decline exponentially from their 2025 level,
    E(t) = E2025 × exp(−k (t − 2025)), with k = E2025 / R, so that emissions from 2026 on add up to R;
  - R ≤ 0 (debt): emissions move exponentially from the 2025 level to a constant floor L, 99 % of the way by 2030,
    E(t) = L + (E2025 − L) × exp(−k (t − 2025)); L is set so that emissions from 2026 to 2100 add up to R, so the debt
    (including what is still emitted on the way down) is paid in equal yearly amounts over 2030–2100. L is negative:
    net removals or bought allowances;
  - R > 0 with 2025 emissions at or below zero: no target.
- Overshoot: the peak is higher by the IPCC AR6 WGIII net-negative CO2 after net zero (C2: 360 GtCO2, C1: 220 GtCO2),
  less the bunkers' share; each country gets its share of it before the peak and removes it again by 2100.
- Coverage: 219 countries. Western Sahara, Monaco and the Holy See are counted with Morocco, France and Italy, as in
  the fossil CO2 source. Fifteen territories with no emission series of their own (Puerto Rico, Guam, the US Virgin
  Islands, Jersey, Guernsey, the Isle of Man and others, 4 million people in 2025) are left out; the source does not say which
  country's series holds their emissions.

## Output columns (`fs_share()`)

`iso3`, `country`, `share`, `fair`, `emitted`, `remaining`, `remaining_t_per_capita` (2025 population),
`years_left` (remaining / 2025 emissions; budget windows only), `emitted_last` (2025 emissions), `population`
(2025, thousand persons), `debt`; with overshoot also `removal` and `fair_peak`; with the capability modifier also
`gdp_per_capita` and `capability_weight`. Emissions in MtCO2 (MtCO2e for the GHG bases).

`fs_targets()`: `iso3`, `country`, `year`, `target` (MtCO2 per year), `change_pct` (against 2025),
`rate_pct_per_year`, `floor` (MtCO2 per year) and `floor_t_per_capita` (debt countries), `status` (`decline`, `debt`,
`no positive emissions`), `to_buy` (MtCO2), `after_last_pct`.

## Data

| Data | Source | License |
|---|---|---|
| Fossil and industry CO2, 1750–2025 | Global Carbon Project fossil CO2 dataset 2026v11, https://doi.org/10.5281/zenodo.23667912 | CC BY 4.0 |
| Land-use CO2, 1850–2025 | Global Carbon Budget 2026, https://doi.org/10.18160/GCP-2026 | CC BY 4.0 |
| Land-use CO2, national inventories, 1990–2025 | LULUCF Data Hub v4.1.0, https://doi.org/10.5281/zenodo.23559424 | CC BY 4.0 |
| CH4, N2O, F-gases, 1850–2025 | PRIMAP-hist v2.8, https://doi.org/10.5281/zenodo.22876287 | CC BY-NC-SA 4.0 |
| Population, 1950–2100 | UN World Population Prospects 2024, medium variant | CC BY 3.0 IGO |
| Population, 1850–1949 | Gapminder population v8 (today's borders), scaled to WPP in 1950 | CC BY 4.0 |
| GDP per person, 1990–2024 | World Bank WDI (`NY.GDP.PCAP.KD`, `NY.GDP.PCAP.PP.KD`); gaps from the Maddison Project Database 2023 (https://doi.org/10.34894/INZBF2) by a log-log fit | CC BY 4.0 |
| Remaining carbon budgets | IPCC AR6 WGI Table 5.8, https://doi.org/10.1017/9781009157896.007 | IPCC |
| Overshoot amounts | IPCC AR6 WGIII SPM Table SPM.2 | IPCC |

Processed tables are in `inst/extdata` (see `inst/extdata/SOURCES.md`); each keeps its source's license. They are
rebuilt by rendering the Quarto notebooks in `data-raw/` (downloads are cached in `data-raw/cache` and listed with
sha256 in `data-raw/manifest.csv`). The results report is `reports/fair_shares.qmd`, with every country in
`reports/fair_shares.csv.gz` and the five-yearly targets in `reports/fair_share_targets.csv.gz`.

## License

Code: ECL-2.0, KAIST IAM Group (see `LICENSE`). Data files: the licenses of their sources, as listed above.
