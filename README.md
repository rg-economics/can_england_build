# Can England build 300,000 homes a year? What the planning data say

This repository holds the data, code and charts behind the RG Economics blog post "Can England build 300,000 homes a year? What the planning data say". It is Part 2 of our Housing Series. Part 1 is ["Too much credit and too few homes?"](https://www.rg-economics.com/too-much-credit-and-too-few-homes) (code in [rg-economics/too_few_houses](https://github.com/rg-economics/too_few_houses)).

The government wants 1.5 million new homes in England by July 2029. The blog asks whether planning figures can tell us how many homes will actually be built. It compares a new count of proposed homes from the University of Warwick and the official planning permission figures with net additional dwellings. It works through eight charts:

1. How far off the target England is and the pace now needed (Chart 1).
2. How the Warwick count of outline proposals differs from the published figures (Chart 2).
3. How proposals and homes built have moved over time and how long the lag between them is (Charts 3 to 5).
4. Whether planning figures predict homes built better than assuming delivery stays at last year's level (Chart 6).
5. Where delivery could get to by July 2029, with the range of past changes and a line based on planning data (Charts 7 and 8).

## How to run it

You need R with the packages dplyr, tidyr, ggplot2, readr, scales, ragg and jsonlite. The charts use the Poppins font. Then, from the top folder:

```bash
Rscript code/analysis.R data output
```

## How it works

`code/analysis.R` reads three small data files in `data/` and writes every chart and number to `output/`.

- **Homes built.** `data/net_additions_england.csv` holds net additional dwellings in England each financial year from MHCLG Live Table 118 (November 2026). Homes added since 9 July 2024 (492,600 to 13 December 2026) come from MHCLG's indicators of new supply (17 December 2026).
- **Proposed homes.** `data/housing_pipeline_outline_units.csv` holds the homes proposed through outline planning applications each calendar year from the Warwick Housing Pipeline dataset (Badii, Datta and Kulka, 2026), alongside the government's published figures for 2022 to 2025.
- **Planning permissions.** `data/permissions_england.csv` holds homes granted detailed planning permission each calendar year (Glenigan for MHCLG). 2009 to 2021 come from the October to December 2021 release (Table 5, rounded to the nearest 1,000). 2022 to 2025 come from the September 2026 Glenigan tables data file (Table 3), which is saved in `data/raw/`.
- **Lag tests (Charts 3 to 5).** Correlations between proposals and net additions at lags of 0 to 8 years and for averages over windows of past years, with simulations of unrelated series to check how often a fit this good turns up by chance.
- **Forecast test (Chart 6).** For each year from 2021-22 to 2025-26 it predicts net additions one to four years ahead using only data known at the time. It compares the average miss with a simple rule that assumes delivery stays at its last known level.
- **Projections (Charts 7 and 8).** The central estimate holds delivery at its 2025-26 level. The fan applies every change in net additions over one to four years since 2000-01 to that level. The planning data line is a straight line fitted to outline homes four years earlier (outline years 2010 onwards).

## Outputs

| File | What it is |
| --- | --- |
| `chart1_how_far_off.png` to `chart8_target_gap.png` | The eight charts as they appear on the website. The title, subtitle and source for each are in the matching `.caption.json` file. |
| `standalone/` | The same charts with their titles and sources, for downloading or sharing |
| `key_numbers.txt` | Every number quoted in the blog |
| `forecast_test.csv`, `real_time_test.csv` | Results of the forecast tests |
| `lag_correlations.csv`, `window_correlations.csv` | Correlations by lag and by window |
| `fan_to_2029.csv`, `scenarios_to_2029.csv`, `cumulative_to_2029.csv`, `projection.csv`, `projection_by_lag.csv` | The projections to July 2029 |

## Main limitations

- **Short series.** The lag tests use 16 years of data and the forecast test covers only five years.
- **The lag is chosen from the data,** which flatters how close the link looks.
- **Outline homes are not the same as permissions.** Some homes (conversions for instance) never pass through an outline application.
- **The permissions series has breaks.** Figures before 2022 are rounded and Glenigan has changed how it counts permissions. The September 2026 file revised 2022 to 2025 down by about 6% to 8%.
- **Homes added since April 2026 are an early estimate** and are likely to be revised.
- **The projections are illustrations, not forecasts.** Many things that shape delivery (site size, sales rates, costs and environmental rules) are not modelled.
