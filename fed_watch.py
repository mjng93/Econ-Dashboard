"""Fed watch and the release calendar.

  fomc_meetings()      FOMC meeting dates (scheduled), from the Fed's calendar page; * = with projections (SEP)
  sep_projections()    the Summary of Economic Projections medians (the "dots" for the funds rate, plus growth,
                       unemployment and inflation) from FRED: latest SEP and the one before, by year
  statement_read()     the latest FOMC statement vs the previous one; Claude (Opus 5.5) writes one paragraph
                       on what changed, from the two texts only
  upcoming_releases()  release dates for the next two weeks (FRED's calendar), for the series on the dashboard

All saved to data/fed_watch.json and data/calendar.parquet by refresh.py.
"""
import json
import re
import time
from datetime import datetime

import pandas as pd
import requests

import econ_helpers as eh
import research as rs

FED_FILE = eh.DATA_DIR / 'fed_watch.json'
CALENDAR_FILE = eh.DATA_DIR / 'calendar.parquet'
RELEASE_IDS_FILE = eh.DATA_DIR / 'release_ids.json'
FRED = 'https://api.stlouisfed.org/fred/'
MONTHS = {m: i for i, m in enumerate(['January', 'February', 'March', 'April', 'May', 'June', 'July', 'August',
                                      'September', 'October', 'November', 'December'], 1)}
SEP_SERIES = {'FEDTARMD': 'Fed funds rate (end of year)', 'GDPC1MD': 'Real GDP growth (Q4/Q4)',
              'UNRATEMD': 'Unemployment rate (Q4)', 'PCECTPIMD': 'PCE inflation (Q4/Q4)', 'JCXFEMD': 'Core PCE inflation (Q4/Q4)'}
SEP_LONGER_RUN = {'FEDTARMD': 'FEDTARMDLR', 'GDPC1MD': 'GDPC1MDLR', 'UNRATEMD': 'UNRATEMDLR', 'PCECTPIMD': 'PCECTPIMDLR'}


def fred_json(endpoint, **params):
    r = requests.get(FRED + endpoint, params={'api_key': eh.fred_key(), 'file_type': 'json', **params}, timeout=60)
    r.raise_for_status()
    return r.json()


def fetch_text(url):
    r = requests.get(url, headers=rs.UA, timeout=60)
    r.encoding = 'utf-8'
    return r.text


# ---- FOMC meetings -------------------------------------------------------------------------------

def fomc_meetings():
    """Every scheduled meeting on the Fed's calendar page: decision day (the last day) and whether it has an SEP."""
    page = fetch_text('https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm')
    rows = []
    for year, panel in re.findall(r'(\d{4}) FOMC Meetings</a></h4>(.*?)(?=\d{4} FOMC Meetings</a></h4>|$)', page, re.S):
        pairs = re.findall(r'fomc-meeting__month[^>]*><strong>([^<]+)</strong>.*?fomc-meeting__date[^>]*>([^<]+)<', panel, re.S)
        for month, days in pairs:
            last_month = month.split('/')[-1].strip()
            last_day = re.findall(r'\d+', days)
            if last_month not in MONTHS or not last_day or 'unscheduled' in days.lower() or 'notation' in days.lower():
                continue
            rows.append({'decision_date': pd.Timestamp(int(year), MONTHS[last_month], int(last_day[-1])).date().isoformat(),
                         'label': f'{month.strip()} {days.strip().rstrip("*")}, {year}', 'sep': '*' in days})
    return sorted({r['decision_date']: r for r in rows}.values(), key=lambda r: r['decision_date'])


# ---- Summary of Economic Projections ----------------------------------------------------------------

def sep_projections():
    """Median projections by year from the latest SEP and the one before (FRED keeps each SEP as a vintage)."""
    vintages = fred_json('series/vintagedates', series_id='FEDTARMD')['vintage_dates']
    latest, prior = vintages[-1], vintages[-2]
    rows = []
    for sid, name in SEP_SERIES.items():
        for which, vintage in [('latest', latest), ('prior', prior)]:
            obs = fred_json('series/observations', series_id=sid, realtime_start=vintage, realtime_end=vintage)['observations']
            for o in obs:
                if o['value'] != '.':
                    rows.append({'series': name, 'which': which, 'year': o['date'][:4], 'value': float(o['value'])})
            lr = SEP_LONGER_RUN.get(sid)
            if lr:
                obs = fred_json('series/observations', series_id=lr, realtime_start=vintage, realtime_end=vintage)['observations']
                if obs and obs[-1]['value'] != '.':
                    rows.append({'series': name, 'which': which, 'year': 'Longer run', 'value': float(obs[-1]['value'])})
            time.sleep(0.3)
    return {'latest_sep': latest, 'prior_sep': prior, 'rows': rows}


# ---- FOMC statements -----------------------------------------------------------------------------

def latest_statements(n=2):
    """The n most recent FOMC statements (date, url, text), newest first, from the Fed's monetary policy feed."""
    import feedparser
    feed = feedparser.parse(requests.get('https://www.federalreserve.gov/feeds/press_monetary.xml', headers=rs.UA, timeout=60).content)
    items = [e for e in feed.entries if e.title.strip() == 'Federal Reserve issues FOMC statement'][:n]
    out = []
    for e in items:
        page = fetch_text(e.link)
        m = re.search(r'<div class="col-xs-12 col-sm-8 col-md-8">(.*?)<div class="col-xs-12', page, re.S)
        text = rs.clean(m.group(1), 6000) if m else ''
        text = text.split('For media inquiries')[0].strip()
        out.append({'date': pd.Timestamp(*e.published_parsed[:3]).date().isoformat(), 'url': e.link, 'text': text})
    return out


STATEMENT_SYSTEM = """You are an economist summarizing an FOMC statement for business executives and economists.
Given the latest statement and the previous one, write one paragraph (3-5 sentences, under 110 words): the
decision (rate change and vote, including any dissents), and what changed in the language about the economy,
inflation, risks and policy guidance, quoting short phrases where the wording shifted. Use only the two texts.
Plain prose, no markdown."""


def statement_read(statements, client):
    latest, prior = statements[0], statements[1]
    response = client.beta.messages.create(
        model='claude-opus-5-5', max_tokens=16000, system=STATEMENT_SYSTEM,
        messages=[{'role': 'user', 'content': f"Latest statement ({latest['date']}):\n{latest['text']}\n\n"
                                              f"Previous statement ({prior['date']}):\n{prior['text']}"}],
        output_config={'effort': 'high'},
        betas=['server-side-fallback-2026-07-01'], fallbacks='default',
    )
    if response.stop_reason in ('refusal', 'max_tokens'):
        raise RuntimeError(f'Claude stopped early: {response.stop_reason}')
    return next(b.text for b in response.content if b.type == 'text').strip()


# ---- release calendar ----------------------------------------------------------------------------

def release_ids(series_ids):
    """FRED release id for each series (cached in data/release_ids.json; only new series are looked up)."""
    cache = json.loads(RELEASE_IDS_FILE.read_text()) if RELEASE_IDS_FILE.exists() else {}
    for sid in [s for s in series_ids if s not in cache]:
        try:
            r = fred_json('series/release', series_id=sid)['releases'][0]
            cache[sid] = {'id': r['id'], 'name': r['name']}
        except Exception:
            cache[sid] = None
        time.sleep(0.3)
    RELEASE_IDS_FILE.write_text(json.dumps(cache, indent=1))
    return {k: v for k, v in cache.items() if v}


def upcoming_releases(days=14):
    """Scheduled release dates over the next `days` days for every release that carries a dashboard series."""
    from sections import DEEP_DIVE, HOME_TILES
    catalog = pd.read_csv(eh.CATALOG_FILE).set_index('series_id')
    on_pages = {t[0] for tiles in HOME_TILES.values() for t in tiles}
    on_pages |= {sid for panels in DEEP_DIVE.values() for p in panels if not isinstance(p, str) for sid, *_ in p[2]}
    fred_monthly = [s for s in on_pages if s in catalog.index and catalog.at[s, 'source'] == 'FRED'
                    and catalog.at[s, 'frequency'] in ('W', 'M', 'Q')]
    ids = release_ids(fred_monthly)
    today = pd.Timestamp.today().normalize()
    dates = fred_json('releases/dates', realtime_start=f'{today:%Y-%m-%d}', realtime_end=f'{today + pd.Timedelta(days=days):%Y-%m-%d}',
                      include_release_dates_with_no_data='true', limit=1000)['release_dates']
    by_release = {}
    for sid, r in ids.items():
        by_release.setdefault(r['id'], []).append(catalog.at[sid, 'label'])
    rows = [{'date': pd.Timestamp(d['date']), 'release': d['release_name'], 'series': '; '.join(sorted(by_release[d['release_id']]))}
            for d in dates if d['release_id'] in by_release]
    return pd.DataFrame(rows, columns=['date', 'release', 'series']).drop_duplicates().sort_values('date')


# ---- run (from refresh.py) -----------------------------------------------------------------------

def load():
    return json.loads(FED_FILE.read_text()) if FED_FILE.exists() else None


def load_calendar():
    return pd.read_parquet(CALENDAR_FILE) if CALENDAR_FILE.exists() else pd.DataFrame(columns=['date', 'release', 'series'])


def update(client=None, log=print):
    """Refresh the calendar, meetings, projections and statement read. Claude is called only when there's a new
    statement (or none read yet)."""
    cal = upcoming_releases()
    tmp = CALENDAR_FILE.with_suffix('.tmp')
    cal.to_parquet(tmp, index=False)
    tmp.replace(CALENDAR_FILE)

    old = load() or {}
    fed = {'meetings': fomc_meetings(), 'sep': sep_projections(), 'updated': datetime.now().isoformat(timespec='seconds')}
    statements = latest_statements()
    fed['statement'] = {k: statements[0][k] for k in ('date', 'url')}
    prev = old.get('statement', {})
    if prev.get('date') == statements[0]['date'] and prev.get('read'):
        fed['statement'].update(read=prev['read'], read_by=prev.get('read_by'))
    elif client is not None:
        fed['statement'].update(read=statement_read(statements, client), read_by='claude-opus-5-5')
        log(f"fed watch: Claude read the {statements[0]['date']} FOMC statement")
    FED_FILE.write_text(json.dumps(fed, indent=2))
    log(f"fed watch: {len(cal)} upcoming releases, {len(fed['meetings'])} FOMC meetings, SEP of {fed['sep']['latest_sep']}")
