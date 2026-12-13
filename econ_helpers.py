"""Shared helpers for the econ dashboard: data pulls, transforms and summary tables.

Used by the notebooks in notebooks/ and by the app pages. Data is kept in "long" format,
one row per series per date:
    series_id | label | category | frequency | units | source | date | value
Each series stays at its own frequency (D / W / M / Q), so transforms always know
what "a year ago" means for it.
"""
import time
from pathlib import Path

import numpy as np
import pandas as pd
import requests

ROOT = Path(__file__).resolve().parent
DATA_DIR = ROOT / 'data'
CATALOG_FILE = ROOT / 'series_catalog.csv'
DATA_FILE = DATA_DIR / 'econ_data.parquet'
RELEASES_FILE = DATA_DIR / 'releases.parquet'

# observations per year, by frequency. Daily = weekdays (holidays count as blank days), which is
# FRED's convention: its daily YoY compares with 260 weekdays back (checked in notebook 02)
PERIODS_PER_YEAR = {'D': 260, 'W': 52, 'M': 12, 'Q': 4}
FREQ_ORDER = ['D', 'W', 'M', 'Q']

ZILLOW_URL = ('https://files.zillowstatic.com/research/public_csvs/zhvi/'
              'Metro_zhvi_uc_sfrcondo_tier_0.33_0.67_sm_sa_month.csv')
ZILLOW_TOP_N = 35  # SizeRank 0..35, as in the R app (rank 0 is the U.S. total)


# ---- Pulls -------------------------------------------------------------------

def fred_key():
    """FRED API key, kept outside the repo in ~/.config/econ/fred_key."""
    return (Path.home() / '.config' / 'econ' / 'fred_key').read_text().strip()


def pull_fred(series_id, key, units='lin', tries=3):
    """One FRED series as a date/value frame. units='lin' is levels; FRED also offers
    chg, ch1, pch, pc1, pca, cch, cca (used in the notebooks to validate our transforms)."""
    params = {'series_id': series_id, 'api_key': key, 'file_type': 'json', 'units': units}
    for attempt in range(tries):
        r = requests.get('https://api.stlouisfed.org/fred/series/observations', params=params, timeout=60)
        if r.status_code == 200:
            break
        time.sleep(2 * (attempt + 1))  # FRED rate limit is 120 requests/minute
    r.raise_for_status()
    df = pd.DataFrame(r.json()['observations'])[['date', 'value']]
    df['date'] = pd.to_datetime(df['date'])
    df['value'] = pd.to_numeric(df['value'], errors='coerce')  # FRED marks missing values with '.'
    return df.dropna(subset=['value'])


def fred_last_updated(series_id, key):
    """When FRED last updated a series (matches the source's release day, e.g. CPI day for CPI)."""
    r = requests.get('https://api.stlouisfed.org/fred/series',
                     params={'series_id': series_id, 'api_key': key, 'file_type': 'json'}, timeout=60)
    r.raise_for_status()
    return pd.Timestamp(r.json()['seriess'][0]['last_updated'][:10])


def pull_yahoo(tickers, start='1990-01-01'):
    """Daily closing prices (adjusted for splits and dividends) from Yahoo Finance, long format.
    yfinance is free but unofficial, so the notebook checks it against FRED's S&P 500."""
    import yfinance as yf
    px = yf.download(list(tickers), start=start, auto_adjust=True, progress=False, threads=True)['Close']
    df = px.reset_index().melt(id_vars='Date', var_name='series_id', value_name='value').dropna()
    return df.rename(columns={'Date': 'date'})


def pull_zillow(top_n=ZILLOW_TOP_N, url=ZILLOW_URL):
    """Zillow Home Value Index (mid-tier, smoothed, seasonally adjusted) for the largest metros,
    in long format. Dates move to the first of the month to line up with FRED monthly data.
    Also returns the raw wide file so the notebook can archive it."""
    raw = pd.read_csv(url)
    wide = raw[raw['SizeRank'] <= top_n].drop(columns=['RegionID', 'SizeRank', 'RegionType', 'StateName'])
    df = wide.melt(id_vars='RegionName', var_name='date', value_name='value').dropna()
    df['date'] = pd.to_datetime(df['date']).dt.to_period('M').dt.to_timestamp()
    df['series_id'] = 'ZHVI_' + df['RegionName'].str.replace(r'[^A-Za-z]+', '_', regex=True).str.strip('_')
    df['label'] = 'Home Values - ' + df['RegionName']
    df['category'] = 'Zillow Home Value Index'
    df['frequency'] = 'M'
    df['units'] = '$'
    df['source'] = 'Zillow'
    return df.drop(columns='RegionName'), raw


INDEED_WAGES_URL = ('https://raw.githubusercontent.com/hiring-lab/indeed-wage-tracker/main/'
                    'posted-wage-growth-by-country.csv')


def pull_indeed_wages(url=INDEED_WAGES_URL):
    """Indeed Wage Tracker (Hiring Lab, public GitHub file): YoY growth of wages in U.S. job postings,
    3-month average, in %. Leads the official wage measures by a few months."""
    raw = pd.read_csv(url)
    us = raw[raw['jobcountry'] == 'US'].dropna(subset=['posted_wage_growth_yoy_3moavg'])
    return pd.DataFrame({'series_id': 'INDEED_WAGES_US', 'date': pd.to_datetime(us['month'], format='%b-%y'),
                         'value': us['posted_wage_growth_yoy_3moavg'].values * 100})


BIS_URL = 'https://stats.bis.org/api/v1/data/{flow}/{key}/all?startPeriod=1990-01&format=csv'
BIS_AREAS = ['US', 'XM', 'GB', 'JP', 'CA', 'CN', 'MX']  # XM = euro area


def pull_bis(areas=BIS_AREAS):
    """Central bank policy rates (WS_CBPOL, end of month) and CPI inflation, % YoY (WS_LONG_CPI) from the
    BIS data portal, one request each. FRED's OECD copies of these stopped updating for most countries."""
    import io
    frames = []
    for flow, key, prefix in [('WS_CBPOL', 'M.' + '+'.join(areas), 'BIS_POLICY_'),
                              ('WS_LONG_CPI', 'M.' + '+'.join(areas) + '.771', 'BIS_CPI_')]:  # 771 = YoY % change
        r = requests.get(BIS_URL.format(flow=flow, key=key), timeout=120)
        r.raise_for_status()
        raw = pd.read_csv(io.StringIO(r.text), usecols=['REF_AREA', 'TIME_PERIOD', 'OBS_VALUE'])
        frames.append(pd.DataFrame({'series_id': prefix + raw['REF_AREA'], 'date': pd.to_datetime(raw['TIME_PERIOD']),
                                    'value': pd.to_numeric(raw['OBS_VALUE'], errors='coerce')}).dropna())
    return pd.concat(frames, ignore_index=True)


HLW_URL = ('https://www.newyorkfed.org/medialibrary/media/research/economists/williams/data/'
           'Holston_Laubach_Williams_current_estimates.xlsx')
TFP_URL = 'https://www.frbsf.org/wp-content/uploads/quarterly_tfp.xlsx'
BROWSER_UA = {'User-Agent': 'Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) '
                            'Chrome/120 Safari/537.36'}


def pull_hlw(url=HLW_URL):
    """NY Fed's Holston-Laubach-Williams estimates (one-sided, quarterly): r* for the U.S., Canada and the euro
    area, plus U.S. trend growth and output gap. Columns are found by their headers (block name, then country)."""
    import io
    raw = pd.read_excel(io.BytesIO(requests.get(url, headers=BROWSER_UA, timeout=60).content),
                        sheet_name='HLW Estimates', header=None)
    blocks, countries = raw.iloc[4].ffill(), raw.iloc[5]
    hdr = raw.index[raw[0].astype(str).str.strip() == 'Date'][0]
    body = raw.iloc[hdr + 1:]
    dates = pd.to_datetime(body[0], errors='coerce')
    want = {('Natural Rate', 'US'): 'HLW_RSTAR_US', ('Natural Rate', 'Canada'): 'HLW_RSTAR_CA',
            ('Natural Rate', 'Euro Area'): 'HLW_RSTAR_EA', ('Trend Growth', 'US'): 'HLW_G_US', ('Output Gap', 'US'): 'HLW_GAP_US'}
    frames = []
    for col in raw.columns:
        for (block, country), sid in want.items():
            if str(blocks[col]).startswith(block) and str(countries[col]).strip() == country:
                frames.append(pd.DataFrame({'series_id': sid, 'date': dates, 'value': pd.to_numeric(body[col], errors='coerce')}))
    if len(frames) != len(want):
        raise ValueError(f'HLW layout changed: found {len(frames)} of {len(want)} columns')
    return pd.concat(frames, ignore_index=True).dropna()


def pull_tfp(url=TFP_URL):
    """SF Fed (Fernald) utilization-adjusted TFP growth, quarterly, % at an annual rate; plus its 4-quarter average."""
    import io
    raw = pd.read_excel(io.BytesIO(requests.get(url, headers=BROWSER_UA, timeout=60).content), sheet_name='quarterly', header=1)
    raw = raw[raw['date'].astype(str).str.match(r'^\d{4}:Q\d$')]
    s = pd.Series(pd.to_numeric(raw['dtfp_util'], errors='coerce').values,
                  index=pd.PeriodIndex(raw['date'].str.replace(':', ''), freq='Q').start_time).dropna()
    avg = s.rolling(4).mean().dropna()
    return pd.concat([pd.DataFrame({'series_id': 'TFP_UTIL', 'date': s.index, 'value': s.values}),
                      pd.DataFrame({'series_id': 'TFP_UTIL_4Q', 'date': avg.index, 'value': avg.values})], ignore_index=True)


def add_derived(df):
    """Series computed from others (rows with source 'Derived' in the catalog):
    VU_RATIO = job openings / unemployed persons (both thousands), the labor-tightness measure used in
    Ball, Leigh & Mishra (2022) and Bernanke & Blanchard (2023)."""
    wide = df[df['series_id'].isin(['JTSJOL', 'UNEMPLOY'])].pivot_table(index='date', columns='series_id', values='value')
    vu = (wide['JTSJOL'] / wide['UNEMPLOY']).dropna()
    out = [pd.DataFrame({'series_id': 'VU_RATIO', 'date': vu.index, 'value': vu.values})]
    #euro and pound are quoted as dollars per unit; flip them so every currency reads "per dollar" (up = stronger dollar)
    for sid, new in [('DEXUSEU', 'EUR_PER_USD'), ('DEXUSUK', 'GBP_PER_USD')]:
        g = df[df['series_id'] == sid]
        out.append(pd.DataFrame({'series_id': new, 'date': g['date'].values, 'value': 1 / g['value'].values}))
    #the FOMC's own real neutral rate: longer-run funds rate minus longer-run inflation (both SEP medians)
    sep = df[df['series_id'].isin(['FEDTARMDLR', 'PCECTPIMDLR'])].pivot_table(index='date', columns='series_id', values='value')
    if {'FEDTARMDLR', 'PCECTPIMDLR'} <= set(sep.columns):
        real = (sep['FEDTARMDLR'] - sep['PCECTPIMDLR'].fillna(2.0)).dropna()  # inflation median is 2.0 throughout
        out.append(pd.DataFrame({'series_id': 'FED_LR_REAL', 'date': real.index, 'value': real.values}))
    #output gap vs CBO potential, % of potential
    gp = df[df['series_id'].isin(['GDPC1', 'GDPPOT'])].pivot_table(index='date', columns='series_id', values='value')
    if {'GDPC1', 'GDPPOT'} <= set(gp.columns):
        gap = ((gp['GDPC1'] / gp['GDPPOT'] - 1) * 100).dropna()
        out.append(pd.DataFrame({'series_id': 'OUTPUT_GAP_CBO', 'date': gap.index, 'value': gap.values}))
    return pd.concat(out, ignore_index=True)


# ---- Transforms --------------------------------------------------------------
# Every transform is computed per series on its own full history and THEN cut to the
# chosen date range (so YoY etc. are not lost at the start of the window).
# z-score and index depend on the window itself, so they are computed after the cut.

TRANSFORMS = {
    'levels': ('Levels', 'Level'),
    'diff': ('Change', 'Change from prior period'),
    'pct': ('Percent Change', 'Percent change from prior period (%)'),
    'yoy': ('Percent Change YoY', 'Percent change from a year earlier (%)'),
    'ann3m': ('3-Month Annualized', '3-month change, annualized (%)'),
    'ytd': ('Year to Date', 'Percent change since the end of last year (%)'),
    'z': ('Z-score', 'Standard deviations from the mean (over selected dates)'),
    'index': ('Date Index', 'Index (first date in range = 100)'),
    'annual': ('Annualized Growth', 'Period growth, annualized (%)'),
    'ra_yoy': ('Rolling Average YoY (1 year)', 'Trailing 1-year average of YoY % change'),
}


def value_back(values, freq, months):
    """Each reading's value `months` earlier. Every series is on a regular grid (see on_date_grid),
    so that's a fixed number of rows back (e.g. 12 for monthly, 260 weekdays for daily)."""
    return values.shift(round(PERIODS_PER_YEAR[freq] * months / 12))


def transform_series(values, how, freq):
    """Apply one transform to a single series (a pandas Series indexed by date, sorted)."""
    ppy = PERIODS_PER_YEAR[freq]
    if how == 'levels':
        return values
    if how == 'diff':
        return values.diff()
    if how == 'pct':
        return values.pct_change(fill_method=None) * 100
    if how == 'yoy':
        return (values / value_back(values, freq, 12) - 1) * 100
    if how == 'ann3m':
        #quarterly: one quarter back is the same thing as annualized growth
        return ((values / value_back(values, freq, 3)) ** 4 - 1) * 100
    if how == 'ytd':
        #vs the last reading of the previous calendar year
        year_end = values.dropna().groupby(values.dropna().index.year).last()
        base = pd.Series(values.index.year - 1, index=values.index).map(year_end)
        return (values / base - 1) * 100
    if how == 'annual':
        return ((values / values.shift(1)) ** ppy - 1) * 100
    if how == 'ra_yoy':
        #average of the YoY readings over the trailing year; tolerates one missing reading
        yoy = (values / value_back(values, freq, 12) - 1) * 100
        return yoy.rolling(ppy, min_periods=int(ppy * 0.9)).mean()  # daily data has holiday blanks
    if how == 'z':
        return (values - values.mean()) / values.std()
    if how == 'index':
        return values / values.dropna().iloc[0] * 100
    raise ValueError(f'unknown transform: {how}')


def on_date_grid(g, freq):
    """Put one series on its regular calendar (every week / month / quarter), with blanks for missing
    readings, e.g. Oct 2025 when BLS skipped CPI and jobs data during the shutdown. Without this,
    "12 readings back" isn't "a year ago" once a month is missing. Daily series go on a weekday grid
    (holidays blank); the few with weekend readings (bitcoin) keep weekdays only, like other markets."""
    if freq == 'D':
        g = g[g['date'].dt.dayofweek < 5]
    step = {'D': 'B', 'W': '7D', 'M': 'MS', 'Q': 'QS'}[freq]
    grid = pd.date_range(g['date'].min(), g['date'].max(), freq=step)
    if not g['date'].isin(grid).all():  # irregular dates (shouldn't happen): leave the series as is
        return g
    return g.set_index('date').reindex(grid).rename_axis('date').reset_index().ffill()


def transform(df, how, start=None, end=None):
    """Transform a long frame (one or more series), then keep only start..end."""
    out = []
    for sid, g in df.sort_values('date').groupby('series_id', sort=False):
        freq = g['frequency'].iloc[0]
        values = g.set_index('date')['value']  # original readings only (gaps stay gaps)
        g = on_date_grid(g, freq)              # ffill there only fills the label columns...
        g['value'] = values.reindex(g['date']).values  # ...the values come back unfilled
        if how in ('z', 'index'):  # window-based: cut first, then transform
            g = g[g['date'].between(start, end)] if start is not None else g
            if g['value'].notna().sum() == 0:
                continue
            g['value'] = transform_series(g.set_index('date')['value'], how, freq).values
        else:  # history-based: transform first, then cut
            g['value'] = transform_series(g.set_index('date')['value'], how, freq).values
            g = g[g['date'].between(start, end)] if start is not None else g
        out.append(g.dropna(subset=['value']))
    return pd.concat(out) if out else df.iloc[0:0]


# ---- Tables ------------------------------------------------------------------

HORIZONS = [('1D', None), ('1W', pd.DateOffset(weeks=1)), ('1M', pd.DateOffset(months=1)),
            ('3M', pd.DateOffset(months=3)), ('YTD', 'ytd'), ('1Y', pd.DateOffset(years=1))]


def price_returns(s):
    """% change in a price series (indexed by date) over the usual market horizons, from the last close:
    1 day, 1 week, 1 month, 3 months, year to date (vs last year's final close) and 1 year. Plus the level and date."""
    s = s.dropna()
    if len(s) < 2:
        return None
    last, d = s.iloc[-1], s.index[-1]
    out = {'Level': last, 'As of': d}
    for name, back in HORIZONS:
        base = (s.iloc[-2] if back is None else s.asof(pd.Timestamp(d.year - 1, 12, 31)) if back == 'ytd'
                else s.asof(d - back))
        out[name] = (last / base - 1) * 100 if pd.notna(base) else np.nan
    return out


def mix_shares(df, groups, which):
    """Sector shares (% of the total of the groups) by date, one column per group. groups maps a name to
    (GDP series ids, payroll series ids); which = 0 for GDP (BEA value-added shares), 1 for jobs (payrolls).
    Shares are re-scaled to add to 100 (BEA's add to ~100 already; payroll groups add to total nonfarm)."""
    ids = {sid: name for name, pair in groups.items() for sid in pair[which]}
    wide = df[df['series_id'].isin(ids)].pivot_table(index='date', columns='series_id', values='value')
    wide = wide.T.groupby(ids).sum(min_count=1).T.dropna()[list(groups)]
    return wide.div(wide.sum(axis=1), axis=0) * 100


def mix_table(shares):
    """Latest share, and 10 and 20 years earlier, with the changes in percentage points."""
    d = shares.index[-1]
    now, y10, y20 = shares.iloc[-1], shares.asof(d - pd.DateOffset(years=10)), shares.asof(d - pd.DateOffset(years=20))
    t = pd.DataFrame({'Share now %': now, '10 yrs ago %': y10, '20 yrs ago %': y20,
                      'Chg. 10 yrs (pp)': now - y10, 'Chg. 20 yrs (pp)': now - y20})
    return t, d

def summary_table(df):
    """Latest three readings (each with its own date) plus min / max / st. dev. per series."""
    rows = []
    for label, g in df.sort_values('date').groupby('label', sort=False):
        last = g.tail(3).iloc[::-1]
        row = {'Series': label}
        for i, name in enumerate(['Latest', 'Prior', '2 Prior']):
            if i < len(last):
                row[name] = last['value'].iloc[i]
                row[f'{name} Date'] = last['date'].iloc[i].strftime('%Y-%m-%d')
        row.update({'Min': g['value'].min(), 'Max': g['value'].max(), 'Std. Dev.': g['value'].std()})
        rows.append(row)
    cols = ['Series', 'Latest Date', 'Latest', 'Prior Date', 'Prior', '2 Prior Date', '2 Prior', 'Min', 'Max', 'Std. Dev.']
    return pd.DataFrame(rows).reindex(columns=cols)


def headline_table(df):
    """One row per series: latest reading, the one before, a year earlier, and where the latest
    ranks vs the last 10 years (percentile). df is already transformed."""
    rows = []
    for label, g in df.sort_values('date').groupby('label', sort=False):
        s = g.set_index('date')['value'].dropna()
        if s.empty:
            continue
        latest_date = s.index[-1]
        year_ago = s.asof(latest_date - pd.DateOffset(years=1))
        last10 = s[s.index > latest_date - pd.DateOffset(years=10)]
        rows.append({'Series': label, 'As of': latest_date, 'Latest': s.iloc[-1],
                     'Prior': s.iloc[-2] if len(s) > 1 else np.nan, 'Year Ago': year_ago,
                     '10y Pctile': (last10 <= s.iloc[-1]).mean() * 100})
    return pd.DataFrame(rows)


def common_frequency(df):
    """Put a mix of daily / weekly / monthly / quarterly series on the coarsest frequency among them
    (period averages), so they can be compared date by date. Returns the wide frame and the
    frequency used."""
    coarsest = max(df['frequency'].unique(), key=FREQ_ORDER.index)
    d = df.copy()
    d['date'] = d['date'].dt.to_period(coarsest).dt.start_time
    wide = d.pivot_table(index='date', columns='label', values='value', aggfunc='mean')
    return wide, coarsest


def wide_table(df):
    """Series side by side by date (blank where a series has no reading that date)."""
    return df.pivot_table(index='date', columns='label', values='value', aggfunc='mean').sort_index()


# ---- Regional and global tables ------------------------------------------------------------------

def latest(df, series_id, how='levels'):
    """(date, value) of the latest reading of one series after a transform, or (None, nan)."""
    s = transform(df[df['series_id'] == series_id], how).dropna(subset=['value'])
    return (s['date'].iloc[-1], s['value'].iloc[-1]) if len(s) else (None, np.nan)


def state_table(df):
    """One row per state: unemployment rate, its change over a year (pp), payroll growth and home-price growth
    (FHFA), each % YoY. Built from the {ST}UR, {ST}NA and {ST}STHPI series."""
    info = df[df['category'] == 'Regional - State Unemployment'].drop_duplicates('series_id')
    rows = []
    for sid, label in zip(info['series_id'], info['label']):
        st = sid[:-2]
        u = transform(df[df['series_id'] == sid], 'levels').set_index('date')['value'].dropna()
        if u.empty:
            continue
        rows.append({'code': st, 'State': label.split(': ')[1], 'Unemployment %': u.iloc[-1],
                     'Unemp. chg. 1y (pp)': u.iloc[-1] - u.asof(u.index[-1] - pd.DateOffset(years=1)),
                     'Job growth % YoY': latest(df, f'{st}NA', 'yoy')[1],
                     'Home prices % YoY': latest(df, f'{st}STHPI', 'yoy')[1], 'As of': u.index[-1]})
    return pd.DataFrame(rows)


def metro_table(df):
    """Zillow home values by metro: YoY and 3-month annualized growth, and the typical home value."""
    z = df[df['category'] == 'Zillow Home Value Index']
    rows = []
    for sid, g in z.groupby('series_id'):
        name = g['label'].iloc[0].replace('Home Values - ', '')
        d, yoy = latest(g, sid, 'yoy')
        rows.append({'Metro': name, 'YoY %': yoy, '3-mo ann. %': latest(g, sid, 'ann3m')[1],
                     'Typical home $K': g.sort_values('date')['value'].iloc[-1] / 1e3, 'As of': d})
    return pd.DataFrame(rows).sort_values('YoY %', ascending=False)


def country_table(df, countries):
    """Global snapshot: one row per economy, latest GDP growth, inflation, policy rate (and real policy rate),
    10-year yield, unemployment, and year-to-date moves in its currency vs the dollar and its stock market.
    countries: {name: {'gdp', 'cpi', 'policy', 'y10', 'unemp', 'fx', 'stocks'}} (series ids or None)."""
    def ytd(sid, flip=False):
        if not sid:
            return np.nan
        s = df[df['series_id'] == sid].set_index('date')['value'].sort_index().dropna()
        if s.empty:
            return np.nan
        base = s.asof(pd.Timestamp(s.index[-1].year - 1, 12, 31))
        return ((base / s.iloc[-1] if flip else s.iloc[-1] / base) - 1) * 100  # flip: per-dollar quotes -> currency's own move
    rows = []
    for name, c in countries.items():
        get = lambda key, how='levels': latest(df, c[key], how)[1] if c.get(key) else np.nan
        cpi, pol = get('cpi'), get('policy')
        rows.append({'Economy': name, 'GDP % YoY': get('gdp', 'yoy'), 'Inflation %': cpi, 'Policy rate %': pol,
                     'Real policy rate %': pol - cpi, '10y yield %': get('y10'), 'Unemployment %': get('unemp'),
                     'Currency vs $ YTD %': 0.0 if c.get('fx') == 'USD' else ytd(c.get('fx'), flip=True),
                     'Stocks YTD %': ytd(c.get('stocks'))})
    return pd.DataFrame(rows).set_index('Economy')


PRODUCTIVITY_ERAS = [('1948-73: postwar boom', 1948, 1973), ('1974-95: slowdown', 1974, 1995),
                     ('1996-2004: IT boom', 1996, 2004), ('2005-19: slowdown', 2005, 2019), ('2020-now', 2020, 2100)]


def productivity_eras(df):
    """Average annual growth by era: labor productivity (OPHNFB, compound rate from the last quarter before the
    era to its last quarter) and utilization-adjusted TFP (mean of Fernald's quarterly annualized rates)."""
    lp = df[df['series_id'] == 'OPHNFB'].set_index('date')['value'].sort_index()
    tfp = df[df['series_id'] == 'TFP_UTIL'].set_index('date')['value'].sort_index()
    rows = []
    for name, a, b in PRODUCTIVITY_ERAS:
        base, seg = lp[lp.index.year == a - 1], lp[(lp.index.year >= a) & (lp.index.year <= b)]
        if base.empty or seg.empty:
            continue
        years = (seg.index[-1] - base.index[-1]).days / 365.25
        rows.append({'Era': name, 'Labor productivity %': ((seg.iloc[-1] / base.iloc[-1]) ** (1 / years) - 1) * 100,
                     'TFP (util.-adj.) %': tfp[(tfp.index.year >= a) & (tfp.index.year <= b)].mean()})
    return pd.DataFrame(rows)
