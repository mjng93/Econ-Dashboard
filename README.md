# Economic and Business Data

One place to chart and transform ~95 public U.S. economic series (FRED) plus Zillow home values for the 35
largest metros: pick series, apply a transformation (YoY, annualized, z-score, index...), and compare.

v2 is a Python/Streamlit port of the original R Shiny app (2020-21), which is kept unchanged in
[`_archive/legacy_r/`](_archive/legacy_r/) and stays live on shinyapps.io.

## Run it

```bash
conda activate econ               # python 3.11, see requirements.txt (+ jupyter, matplotlib for notebooks)
streamlit run app.py
```

## Refresh the data

Run [`notebooks/01_data_pull.ipynb`](notebooks/01_data_pull.ipynb) top to bottom (~2 min). It pulls every series in
`series_catalog.csv` from FRED and the Zillow metro file, checks freshness, and writes `data/econ_data.parquet`.
The FRED API key is read from `~/.config/econ/fred_key` (one line, no quotes).

Headless: `cd notebooks && jupyter nbconvert --to notebook --execute --inplace 01_data_pull.ipynb`

## Files

| File | What it is |
|---|---|
| `app.py` | The Streamlit app (Plot / Summary / Correlations / Table, CSV download) |
| `econ_helpers.py` | Data pulls, the 8 transforms, summary + correlation tables (shared by app and notebooks) |
| `series_catalog.csv` | Every FRED series: id, label, category, frequency, units. **Add a series = add a row**, then rerun notebook 01 |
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

Bugs fixed:
- Default series "Real PCE" didn't exist (renamed column), so the app opened on an empty chart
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
