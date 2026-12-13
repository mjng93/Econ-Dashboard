# Economic and Business Data

One place for the public U.S. economic and market data that executives and economists check: ~160 FRED series
(growth, labor, inflation, consumer, business, rates, credit, housing), daily prices for indexes, sector ETFs and ~36
stocks (Yahoo Finance), and Zillow home values for the 35 largest metros.

Four pages:
- **🏠 Home**: an AI summary of where things stand (2-3 paragraphs), headline KPI tiles (latest value, change,
  sparkline, 10-year percentile), what was released this week and what's coming up (releases, next FOMC)
- **🔎 Deep Dive**: one section at a time (Growth, Labor, Inflation, Consumer, Business, Rates & Credit, Markets,
  Housing), each opening with a one-paragraph AI summary and related research; each row is a chart (with recession
  shading) next to a headline table. Also: Fed watch (FOMC projections vs the prior meeting, what changed in the
  statement), revisions (first print vs now for payrolls, GDP, retail sales, industrial production), the NY Fed's
  recession probability and the Cleveland Fed's inflation nowcast (both as published)
- **🧪 Explorer**: the original sandbox: any series, any transformation, Plot / Summary / Correlations / Table + CSV
- **📚 Research**: new papers and analysis from the Fed Board, NY and SF Feds, NBER, Brookings, PIIE and the AEA
  journals, screened and summarized by Claude, with five picks a week

v2 is a Python/Streamlit port of the original R Shiny app (2020-21), which is kept unchanged in
[`_archive/legacy_r/`](_archive/legacy_r/) and stays live on shinyapps.io.

## Run it

```bash
conda activate econ               # python 3.11, streamlit 1.68, see requirements.txt (+ jupyter, matplotlib for notebooks)
streamlit run app.py
```

## Refresh the data

**Scheduled:** `refresh.py` runs each weekday morning (launchd job below): it pulls every series in
`series_catalog.csv` (FRED + Yahoo Finance) and the Zillow metro file, release dates, revisions and the published
nowcasts, updates the research feed and Fed watch, has Claude write the summaries, then sends the morning email
(if set up) and uploads to S3 (with `--publish`).
A running app picks up the new files on its next page view; no restart needed.

```bash
python refresh.py                 # everything, now
python refresh.py --skip-summary  # data only
python refresh.py --skip-pull     # summaries only, from the saved data
python refresh.py --dry-run       # pull and print the fact sheet; no Claude call, nothing saved
```

Guards: the data file is replaced only if the pull is complete (no series lost vs the saved file, no big drop in rows),
so a source outage leaves the last good data in place. Each run's outcome goes to `data/refresh_status.json`.

**Scheduled refresh (launchd)**, set up like the NBA jobs: every 30 minutes (and on wake) it runs `refresh.py --if-due`,
which does nothing unless today's run is due: weekdays from 7:00, until one run succeeds, at most 3 tries a day.

```bash
# install / turn on
mkdir -p ~/Library/Logs/econ-dashboard
cp scheduler/com.econ.dashboard-refresh.plist ~/Library/LaunchAgents/
launchctl bootstrap gui/$(id -u) ~/Library/LaunchAgents/com.econ.dashboard-refresh.plist
# run now / turn off / logs
launchctl kickstart gui/$(id -u)/com.econ.dashboard-refresh
launchctl bootout gui/$(id -u)/com.econ.dashboard-refresh
tail ~/Library/Logs/econ-dashboard/refresh.log
```

**Keys** (kept outside the repo): FRED in `~/.config/econ/fred_key`; Anthropic in `~/.config/econ/anthropic_key`
(or `ANTHROPIC_API_KEY`, or an `ant auth login` profile). One line each, no quotes. Without an Anthropic key the data
still refreshes and the pages simply leave the summaries out.

**By hand / EDA:** [`notebooks/01_data_pull.ipynb`](notebooks/01_data_pull.ipynb) does the same pull with freshness checks,
Yahoo vs FRED's S&P 500, the Zillow check and charts.

## AI summaries, research, Fed watch

[`ai_summary.py`](ai_summary.py) builds a plain-text **fact sheet** from the series on the Deep Dive pages (latest, prior,
3 months and a year earlier, 10-year percentile; plus the yield curve, sector and stock returns, revisions, FOMC
projections, the published nowcasts and this week's releases) and asks Claude Opus 5.5 for a headline, 2-3 Home
paragraphs and one paragraph per Deep Dive section (JSON output), using only numbers from the sheet. After each run,
numbers in the text that aren't in the sheet at the precision quoted are logged for a look.
[`notebooks/03_ai_summaries.ipynb`](notebooks/03_ai_summaries.ipynb) shows the sheet and is the place to tune the prompt.

[`research.py`](research.py) pulls new items from each source (RSS where there is one; Crossref for NBER and the AEA
journals; page metadata for SF Fed and PIIE). Claude Sonnet 5.5 screens each new item once (relevant?, importance 1-3,
two-sentence takeaway, dashboard topics); Opus 5.5 picks five a week. NBER blocks scripts, so its papers come via
Crossref: a few weeks late and without abstracts.

[`fed_watch.py`](fed_watch.py): FOMC dates (Fed calendar page), SEP medians from FRED (latest vs prior meeting),
Claude's read of what changed in the latest statement (once per statement), and FRED's release calendar.
[`revisions.py`](revisions.py): ALFRED vintages. [`nowcasts.py`](nowcasts.py): the NY Fed's published recession
probability and the Cleveland Fed's inflation nowcast. Our own recession model is exploratory and **not in the app**
([`notebooks/05_recession_model_exploratory.ipynb`](notebooks/05_recession_model_exploratory.ipynb)).

Claude cost: roughly $0.10-0.20 a day (summaries + ~20-40 new research items + a statement read when there is one).

## Morning email

[`brief_email.py`](brief_email.py): the Home summary, 14 key numbers, last week's releases, what's coming and the research
picks. Sent once a day after a successful morning run, if `~/.config/econ/email.toml` exists (format in the file's
docstring; Gmail needs an app password). `python brief_email.py --preview` writes `data/raw/brief_preview.html`.
A failed scheduled run shows a macOS notification (it retries on the next start, up to 3 times a day).

## Hosting

Same pattern as the NBA site, but fully separate (own bucket, own keys, own app; only the AWS account is shared).
[`cloud.py`](cloud.py): the scheduled run (`refresh.py --if-due --publish`) uploads the app's data files (~6 MB) to the
private bucket `s3://econ-dashboard-data/`. The hosted app (Streamlit Community Cloud, from this GitHub repo) downloads
newer files every 10 minutes with the read-only IAM user `econ-dashboard-reader` (read access to that bucket only).

Its secrets are in `~/.config/econ/streamlit_secrets.toml` (not in the repo): paste that file into the Streamlit Cloud
app's Settings > Secrets (`ECON_S3_BUCKET`, `AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY`, `AWS_DEFAULT_REGION`, optional
`GA_ID` for Google Analytics). Run locally without those and nothing changes.

## Files

| File | What it is |
|---|---|
| `app.py` | Router: top navigation for the five pages in `app_pages/`; cloud sync and analytics on the hosted app |
| `app_pages/home.py`, `deep_dive.py`, `explorer.py`, `companies_page.py`, `research_page.py` | The pages |
| `sections.py` | What Home and Deep Dive show: tiles and panels as plain lists. Edit a line to change one (the AI summaries follow) |
| `refresh.py` | The daily refresh: pull, checks, release dates, AI summaries |
| `ai_summary.py` | Fact sheet + Claude call for the summaries |
| `research.py`, `fed_watch.py`, `revisions.py`, `nowcasts.py` | Research feed; FOMC + release calendar; ALFRED revisions; published nowcasts |
| `brief_email.py`, `cloud.py` | Morning email (and failure alerts); S3 upload / download for the hosted app |
| `sources.py`, `events.csv` | Chart source lines and citations; event markers |
| `companies.csv`, `companies.py` | Companies tracked from SEC filings (**add a company = add a row**: ticker, name, CIK, website, groups) and the standardized quarterly financials built from them (`data/company_financials.parquet`) |
| `scheduler/` | The launchd job that runs `refresh.py` each weekday morning |
| `page_helpers.py` | Shared page pieces: cached data, KPI tiles, chart + table panels, recession shading, colour palette |
| `econ_helpers.py` | Data pulls, the 10 transforms, summary / headline / correlation tables (shared by pages and notebooks) |
| `series_catalog.csv` | Every FRED / Yahoo series: id, label, category, frequency, units. **Add a series = add a row**, then rerun `refresh.py` |
| `notebooks/01_data_pull.ipynb` | Pull + light EDA + Zillow check vs the 2021 file |
| `notebooks/02_transforms.ipynb` | Transforms validated against FRED's own calculations; old-bug demos; scratch analysis |
| `notebooks/03_ai_summaries.ipynb` | The fact sheet, prompt and output of the AI summaries, with a number check |
| `notebooks/05_recession_model_exploratory.ipynb` | Scratch: NY Fed check and an exploratory recession model (not in the app) |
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

Labor and structure data (Dec 2026): JOLTS rates (openings, hires, quits, layoffs), V/U ratio (computed: openings /
unemployed), Indeed job postings (FRED) and posted wages (Hiring Lab's public GitHub file), Atlanta Fed wage tracker
(overall, job switchers, stayers), GDP contributions by component, BEA GDP shares by industry and BLS payrolls by
sector (Deep Dive > Economy Mix). Chart rule: changes over a quarter or less are bars, YoY and levels are lines.

Regional and global (Dec 2026): state unemployment, payrolls and FHFA home prices for all 50 states + DC (map), Zillow
metros; GDP, inflation and policy rates (BIS data portal), 10-year yields, unemployment, stock markets and currencies for
the euro area, UK, Japan, Canada, China and Mexico. Every chart has a source line with links: the publishing agency
comes from FRED's release records (`sources.py`, saved in `data/sources.json`), plus the research behind the analytical
charts. Chart markers: major events from [`events.csv`](events.csv) (add a row to add one) and every Fed rate change
(from the fed funds target, so always current).

Tech, e-commerce, companies and the long run (Dec 2026): Deep Dive > Tech & AI (hyperscaler capex, Big Tech scorecard,
tech investment's contribution to GDP, chips, cloud and power prices, Indeed postings in AI-exposed jobs, tech jobs),
E-commerce (online share, marketplace scorecard, nonstore sales, delivery and warehouse costs and jobs) and Long Run
(r*: NY Fed Holston-Laubach-Williams vs the FOMC's longer-run rate; u*: CBO vs FOMC; output gap; trend growth;
productivity by era with SF Fed utilization-adjusted TFP; labor share; pay vs productivity; unit labor costs).
Company data come from SEC EDGAR's XBRL API, standardized in `companies.py`: one definition per metric (revenue,
gross profit, operating income, net income, diluted EPS, R&D, stock comp, operating cash flow, capex, free cash
flow), single quarters (Q4 and cash-flow items derived from year-to-date figures), calendar quarters, restatements
applied, and the source tag and filing kept on every value. Valuations (Yahoo prices x SEC figures, split-adjusted): share price, market cap, EPS (TTM), P/E, P/S and FCF yield per quarter, the current quarter at the latest close. Query from Python with
`co.table(['AMZN', 'MSFT'], ['revenue', 'capex'], start='2022')`, or on the Companies page (chart, table, CSV).
The research feed adds arXiv preprints on AI, platforms and e-commerce. Maryland and DC are highlighted in the
Regional views.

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
