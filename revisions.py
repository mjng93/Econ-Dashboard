"""Data revisions from ALFRED (FRED's archive of every past release): how each month's or quarter's number was
first reported, after the next two releases, and now.

Each series' full set of vintages comes back in one request (output_type=2: one column per release date).
The transform (e.g. the monthly change in payrolls) is computed inside each vintage, so "first print" is the
change as it was reported that day, not the difference between two different vintages.

Saved to data/revisions.parquet by refresh.py; drawn on the Deep Dive pages (revisions panels).
"""
import pandas as pd
import requests

import econ_helpers as eh

REVISIONS_FILE = eh.DATA_DIR / 'revisions.parquet'
#series_id: (transform, name, unit for the table)
SERIES = {
    'PAYEMS': ('diff', 'Payrolls (monthly change, thousands)', 'K'),
    'A191RL1Q225SBEA': ('levels', 'Real GDP growth (QoQ annualized, %)', '%'),
    'RSXFS': ('pct', 'Retail sales ex. food services (MoM %)', '%'),
    'INDPRO': ('pct', 'Industrial production (MoM %)', '%'),
}


def vintages(series_id, years=3):
    """Matrix of values: rows = observation dates, columns = release (vintage) dates, over the last `years` years."""
    start = (pd.Timestamp.today() - pd.DateOffset(years=years + 1)).strftime('%Y-%m-%d')
    r = requests.get('https://api.stlouisfed.org/fred/series/observations', timeout=120, params={
        'series_id': series_id, 'api_key': eh.fred_key(), 'file_type': 'json', 'output_type': 2,
        'realtime_start': start, 'realtime_end': '9999-12-31', 'observation_start': start})
    r.raise_for_status()
    df = pd.DataFrame(r.json()['observations']).set_index('date')
    df.index = pd.to_datetime(df.index)
    df.columns = pd.to_datetime([c.split('_')[-1] for c in df.columns])
    return df.apply(pd.to_numeric, errors='coerce').sort_index()


def revision_table(series_id, years=3):
    """One row per observation date: first, second and third print, latest value, and the total revision."""
    how, name, unit = SERIES[series_id]
    v = vintages(series_id, years)
    if how == 'diff':
        v = v.diff()
    elif how == 'pct':
        v = v.pct_change(fill_method=None) * 100
    rows = []
    for date, values in v.iterrows():
        values = values.dropna()
        #vintages repeat the value until it's revised; "prints" are the releases that carried this date
        if values.empty:
            continue
        rows.append({'series_id': series_id, 'name': name, 'unit': unit, 'date': date,
                     'first_release': values.index[0], 'first': values.iloc[0],
                     'second': values.iloc[1] if len(values) > 1 else None,
                     'third': values.iloc[2] if len(values) > 2 else None,
                     'latest': values.iloc[-1]})
    t = pd.DataFrame(rows)
    t['revision'] = t['latest'] - t['first']
    #keep periods first released within the window (older ones were first printed before the vintages we pulled)
    return t[t['first_release'] > t['first_release'].min()]


def update(log=print):
    t = pd.concat([revision_table(sid) for sid in SERIES], ignore_index=True)
    tmp = REVISIONS_FILE.with_suffix('.tmp')
    t.to_parquet(tmp, index=False)
    tmp.replace(REVISIONS_FILE)
    log(f'revisions: {len(t)} periods across {t.series_id.nunique()} series')


def load():
    return pd.read_parquet(REVISIONS_FILE) if REVISIONS_FILE.exists() else pd.DataFrame()
