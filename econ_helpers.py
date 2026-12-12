"""Shared helpers for the econ dashboard: data pulls, transforms and summary tables.

Used by the notebooks in notebooks/ and by app.py. Data is kept in "long" format,
one row per series per date:
    series_id | label | category | frequency | source | date | value
Each series stays at its own frequency (W / M / Q), so transforms always know
how many observations make up a year.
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

# observations per year, by frequency
PERIODS_PER_YEAR = {'W': 52, 'M': 12, 'Q': 4}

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
    return df.dropna()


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


# ---- Transforms --------------------------------------------------------------
# Every transform is computed per series on its own full history and THEN cut to the
# chosen date range (so YoY etc. are not lost at the start of the window).
# z-score and index depend on the window itself, so they are computed after the cut.

TRANSFORMS = {
    'levels': ('Levels', 'Level'),
    'diff': ('Change', 'Change from prior period'),
    'pct': ('Percent Change', 'Percent change from prior period (%)'),
    'yoy': ('Percent Change YoY', 'Percent change from a year earlier (%)'),
    'z': ('Z-score', 'Standard deviations from the mean (over selected dates)'),
    'index': ('Date Index', 'Index (first date in range = 100)'),
    'annual': ('Annualized Growth', 'Annualized growth rate (%)'),
    'ra_yoy': ('Rolling Average YoY (1 year)', 'Trailing 1-year average of YoY % change'),
}


def transform_series(values, how, freq):
    """Apply one transform to a single series (a pandas Series sorted by date)."""
    ppy = PERIODS_PER_YEAR[freq]
    if how == 'levels':
        return values
    if how == 'diff':
        return values.diff()
    if how == 'pct':
        return values.pct_change(fill_method=None) * 100
    if how == 'yoy':
        return values.pct_change(ppy, fill_method=None) * 100
    if how == 'annual':
        return ((values / values.shift(1)) ** ppy - 1) * 100
    if how == 'ra_yoy':
        #average of the YoY readings over the trailing year; tolerates one missing reading
        return (values.pct_change(ppy, fill_method=None) * 100).rolling(ppy, min_periods=ppy - 1).mean()
    if how == 'z':
        return (values - values.mean()) / values.std()
    if how == 'index':
        return values / values.dropna().iloc[0] * 100
    raise ValueError(f'unknown transform: {how}')


def on_date_grid(g, freq):
    """Put one series on its regular calendar (every week / month / quarter), with blanks for missing
    readings, e.g. Oct 2025 when BLS skipped CPI and jobs data during the shutdown. Without this,
    "12 readings back" isn't "a year ago" once a month is missing."""
    step = {'W': '7D', 'M': 'MS', 'Q': 'QS'}[freq]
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
        g = on_date_grid(g, freq)              # ffill above only fills the label columns...
        g['value'] = values.reindex(g['date']).values  # ...the values come back unfilled
        if how in ('z', 'index'):  # window-based: cut first, then transform
            g = g[g['date'].between(start, end)] if start is not None else g
            if g['value'].notna().sum() == 0:
                continue
            g['value'] = transform_series(g['value'], how, freq).values
        else:  # history-based: transform first, then cut
            g['value'] = transform_series(g['value'], how, freq).values
            g = g[g['date'].between(start, end)] if start is not None else g
        out.append(g.dropna(subset=['value']))
    return pd.concat(out) if out else df.iloc[0:0]


# ---- Tables ------------------------------------------------------------------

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


def common_frequency(df):
    """Put a mix of weekly / monthly / quarterly series on the coarsest frequency among them
    (period averages), so they can be compared date by date. Returns the wide frame and the
    frequency used."""
    order = ['W', 'M', 'Q']
    coarsest = max(df['frequency'].unique(), key=order.index)
    d = df.copy()
    d['date'] = d['date'].dt.to_period(coarsest).dt.start_time
    wide = d.pivot_table(index='date', columns='label', values='value', aggfunc='mean')
    return wide, coarsest


def wide_table(df):
    """Series side by side by date (blank where a series has no reading that date)."""
    return df.pivot_table(index='date', columns='label', values='value', aggfunc='mean').sort_index()
