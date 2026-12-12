# Economic and Business Data

One place for the public U.S. economic and market data that executives and economists check: ~160 FRED series
(growth, labor, inflation, consumer, business, rates, credit, housing), daily prices for indexes, sector ETFs and ~36
stocks (Yahoo Finance), and Zillow home values for the 35 largest metros.

Three pages:
- **🏠 Home**: headline KPI tiles (latest value, change, sparkline, 10-year percentile) and what was released this week
- **🔎 Deep Dive**: one section at a time (Growth, Labor, Inflation, Consumer, Business, Rates & Credit, Markets,
  Housing); each row is a chart (with recession shading) next to a headline table
- **🧪 Explorer**: the original sandbox: any series, any transformation, Plot / Summary / Correlations / Table + CSV

v2 is a Python/Streamlit port of the original R Shiny app (2020-21), which is kept unchanged in
[`_archive/legacy_r/`](_archive/legacy_r/) and stays live on shinyapps.io.

## Run it

```bash
conda activate econ               # python 3.11, streamlit 1.68, see requirements.txt (+ jupyter, matplotlib for notebooks)
streamlit run app.py
```

## Refresh the data

Run [`notebooks/01_data_pull.ipynb`](notebooks/01_data_pull.ipynb) top to bottom (~5 min). It pulls every series in
`series_catalog.csv` (FRED + Yahoo Finance) and the Zillow metro file, checks freshness and Yahoo vs FRED's S&P 500,
and writes `data/econ_data.parquet` plus `data/releases.parquet` (FRED's last-updated date per series, for Home).
The FRED API key is read from `~/.config/econ/fred_key` (one line, no quotes).

Headless: `cd notebooks && jupyter nbconvert --to notebook --execute --inplace 01_data_pull.ipynb`

## Files

| File | What it is |
|---|---|
| `app.py` | Router: top navigation for the three pages in `app_pages/` |
| `app_pages/home.py`, `deep_dive.py`, `explorer.py` | The pages. Tiles and panels are plain lists at the top of each file: edit a line to change one |
| `page_helpers.py` | Shared page pieces: cached data, KPI tiles, chart + table panels, recession shading, colour palette |
| `econ_helpers.py` | Data pulls, the 10 transforms, summary / headline / correlation tables (shared by pages and notebooks) |
| `series_catalog.csv` | Every FRED / Yahoo series: id, label, category, frequency, units. **Add a series = add a row**, then rerun notebook 01 |
| `notebooks/01_data_pull.ipynb` | Pull + light EDA + Zillow check vs the 2021 file |
| `notebooks/02_transforms.ipynb` | Transforms validated against FRED's own calculations; old-bug demos; scratch analysis |
| `data/econ_data.parquet` | All series in long format (`series_id, label, category, frequency, units, source, date, value`) |

## Changes from the R app

Series replaced (discontinued at the source):
- St. Louis Fed Financial Stress Index `STLFSI2` → `STLFSI4` (successor; STLFSI2 ended Jan 2022)
- Department stores `RSDSELD` → `SM4522USS` (Census's new code for department stores; RSDSELD ended Mar 2025)
- Men's clothing stores `MRTSSM44811USS` → Clothing stores `MRTSSM4481USS` (men's discontinued Apr 2021, no successor)
- "Real PCE (Durables)" pulled nominal `PCEDG` → now real `PCEDGC96`
- Zillow: downloaded automatically from Zillow's public file instead of a hand-saved CSV

Data added in v2 (beyond the R app): payrolls, wages/ECI, quits, Sahm rule, NBER recessions, CPI shelter/rent/supercore,
PPI, breakevens, GDPNow, profits, Fed funds/SOFR, the full Treasury curve, real yields, term premium, corporate yields and
spreads, financial conditions, Fed balance sheet, M2, mortgage rates, listings, VIX, dollar, oil, bitcoin, plus Yahoo
indexes, sector ETFs, gold and ~36 stocks (sector leaders + the ecom/consumer names from the R stock tab). The 2021-24
R additions (daily Treasuries, ICE yields, mortgage rates, Michigan expectations) are all carried over.

Source limits worth knowing: FRED shares only ~3 years of ICE BofA spreads, 10 years of the S&P 500 / Dow (the app uses
Yahoo for full S&P history) and 12 months of NAR existing-home sales.

Transforms added: 3-month annualized and year-to-date. Daily data follows FRED's weekday convention (260 a year,
holidays blank). Validated in notebook 02: every transform matches FRED on every date, except NASDAQ YoY on 66 days in
late 2026 where FRED dropped two holiday rows (ours is the calendar-correct value).

Bugs fixed:
- Default series "Real PCE" didn't exist in the Feb 2021 version (renamed column), so the app opened on an empty chart (later fixed in the R app too)
- YoY / % change / rolling YoY were computed *after* cutting to the date range, so the first year of every window was blank
- YoY used "12 readings back" rather than "12 months back", so any missing month (e.g. BLS skipped Oct 2025) shifted a year of values
- Frequency was guessed from the number of 2018 readings; it now comes from the catalog
- Date Index returned all blanks when the start date had no reading; now indexes to the first reading in range (=100)
- Correlations across weekly / monthly / quarterly series used only dates all series shared; now averaged to the coarsest frequency first
- Summary table headed every column with the last series' dates; each reading now shows its own date
- Two bank-balance-sheet (H.8) labels were swapped (Loans to Commercial Banks ↔ Fed Funds Sold and Reverse RPs)
- "Change" axis read "New Cases" (left over from the COVID app); typos (Merchanise, Allother, OVerall); S&P500/Case-Shiller label
- Levels charts now show units (H.8 series mix millions and billions)
- Hardcoded Windows `setwd` and FRED key in code removed

Validation: [`notebooks/02_transforms.ipynb`](notebooks/02_transforms.ipynb) compares change, % change, YoY and annualized
growth with FRED's own numbers for 7 weekly / monthly / quarterly series: all match on every date.

Not carried over yet: the Google Analytics tag (Streamlit needs it added at deploy time).
