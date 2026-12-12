"""Nowcasts: recession probability and inflation.

Recession, 12 months ahead: the NY Fed's yield-curve model (a probit on the 10-year minus 3-month Treasury spread),
as published in their file allmonth.xls. Recomputing it from their formula matches to within 0.0001.
(Our own models are exploratory and stay in notebooks until approved for the app.)

Inflation: the Cleveland Fed's nowcasts for CPI, core CPI, PCE and core PCE (month-over-month and year-over-year)
for the months not yet released, updated each business day.

Saved to data/nowcasts.json and data/recession_probs.parquet by refresh.py.
"""
import io
import json
from datetime import datetime

import pandas as pd
import requests

import econ_helpers as eh
import research as rs

NOWCAST_FILE = eh.DATA_DIR / 'nowcasts.json'
RECESSION_FILE = eh.DATA_DIR / 'recession_probs.parquet'
NYFED_URL = 'https://www.newyorkfed.org/medialibrary/media/research/capital_markets/allmonth.xls'
CLEVELAND_URL = 'https://www.clevelandfed.org/-/media/files/webcharts/inflationnowcasting/nowcast_{}.json?sc_lang=en'


# ---- recession probability -------------------------------------------------------------------------

def nyfed_probabilities():
    """NY Fed's published probability of recession, by the month it refers to (12 months after the spread)."""
    x = pd.read_excel(io.BytesIO(requests.get(NYFED_URL, headers=rs.UA, timeout=60).content))
    x['Date'] = pd.to_datetime(x['Date']).dt.to_period('M').dt.to_timestamp()
    return x.set_index('Date')['Rec_prob'].dropna() * 100


def recession_table(df):
    """NY Fed probability by the month it refers to, with NBER recession months for shading."""
    rec = df[df['series_id'] == 'USREC'].set_index('date')['value'].resample('MS').mean()
    t = pd.DataFrame({'nyfed': nyfed_probabilities(), 'recession': rec})
    return t[t.index >= '1960-01-01']


# ---- inflation nowcasts ----------------------------------------------------------------------------

def cleveland_nowcasts():
    """Latest Cleveland Fed nowcasts for the target months not yet released (MoM and YoY %)."""
    rows = []
    for kind, label in [('month', 'MoM'), ('year', 'YoY')]:
        entries = requests.get(CLEVELAND_URL.format(kind), headers=rs.UA, timeout=60).json()
        for e in entries[-3:]:
            target, updated = e['chart']['subcaption'], e['chart']['_comment'][:10]
            for d in e['dataset']:
                name = d['seriesname'].replace(' Inflation', '')
                if name.startswith('Actual'):
                    continue
                actual = next((x for x in e['dataset'] if x['seriesname'] == f"Actual {d['seriesname']}"), None)
                released = actual is not None and any(x.get('value') for x in actual['data'])
                vals = [float(x['value']) for x in d['data'] if x.get('value')]
                if vals and not released:
                    rows.append({'measure': name, 'target_month': target, 'kind': label, 'nowcast': vals[-1], 'updated': updated})
    return rows


# ---- run (from refresh.py) -----------------------------------------------------------------------

def update(log=print):
    df = pd.read_parquet(eh.DATA_FILE, columns=['series_id', 'date', 'value'])
    table = recession_table(df)
    tmp = RECESSION_FILE.with_suffix('.tmp')
    table.reset_index(names='date').to_parquet(tmp, index=False)
    tmp.replace(RECESSION_FILE)
    out = {'updated': datetime.now().isoformat(timespec='seconds')}
    try:
        out['inflation'] = cleveland_nowcasts()
    except Exception as e:
        out['inflation'] = []
        log(f'nowcasts: Cleveland Fed failed: {str(e)[:80]}')
    NOWCAST_FILE.write_text(json.dumps(out, indent=2))
    latest = table.dropna(subset=['nyfed']).iloc[-1]
    log(f"nowcasts: recession prob NY Fed {latest.nyfed:.0f}% ({latest.name:%b %Y}), {len(out['inflation'])} inflation nowcasts")


def load():
    rec = pd.read_parquet(RECESSION_FILE).set_index('date') if RECESSION_FILE.exists() else pd.DataFrame()
    now = json.loads(NOWCAST_FILE.read_text()) if NOWCAST_FILE.exists() else None
    return rec, now
