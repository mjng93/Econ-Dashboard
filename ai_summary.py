"""AI-written summaries of current conditions, for the Home page (2-3 paragraphs) and the top of each
Deep Dive section (1 paragraph each).

How it works:
  1. fact_sheet() turns the data into a plain-text sheet: for every series on the Deep Dive pages, the
     latest reading and its date, the prior reading, 3 months and a year earlier, and its 10-year
     percentile; plus the yield curve, sector and stock returns, and what was released this week.
  2. summarize() sends the sheet to Claude (Opus 5.5) with instructions to use only those numbers,
     and gets back JSON: a one-line headline, the Home paragraphs and one paragraph per section.
  3. The result is saved to data/summaries.json (a dated copy goes to data/raw/) and the pages show it.

Run by refresh.py after each data pull. The API key is read from ~/.config/econ/anthropic_key
(like the FRED key), else from ANTHROPIC_API_KEY or an `ant auth login` profile.
"""
import json
from pathlib import Path

import pandas as pd

import econ_helpers as eh
from sections import COUNTRIES, DEEP_DIVE, MARKET_MOVES, MIX_GROUPS

SUMMARY_FILE = eh.DATA_DIR / 'summaries.json'
MODEL = 'claude-opus-5-5'

TRANSFORM_NOTE = {'levels': 'level', 'diff': 'change from prior period', 'pct': '% change from prior period',
                  'yoy': '% change YoY', 'ann3m': '3-month annualized % change', 'ytd': '% change YTD'}
FREQ_NAME = {'D': 'daily', 'W': 'weekly', 'M': 'monthly', 'Q': 'quarterly'}
TENORS = {'DGS1MO': '1m', 'DGS3MO': '3m', 'DGS6MO': '6m', 'DGS1': '1y', 'DGS2': '2y', 'DGS5': '5y',
          'DGS10': '10y', 'DGS30': '30y'}


# ---- 1. The fact sheet ---------------------------------------------------------------------------

def when(date, freq):
    """How a reading's date is usually quoted: Q3 2026, Nov 2026, or Dec 11, 2026."""
    if freq == 'Q':
        return f'Q{date.quarter} {date.year}'
    if freq == 'M':
        return f'{date:%b %Y}'
    return f'{date:%b %d, %Y}'


def num(v):
    return 'n/a' if pd.isna(v) else f'{v:,.2f}'


def series_line(df, sid, how, name):
    """One line per series, e.g.
    Core CPI [% change YoY, monthly] Nov 2026: 2.95 | prior 3.01 | 3m ago 3.10 | 1y ago 3.30 | 10y pctile 70"""
    g = df[df['series_id'] == sid]
    if g.empty:
        return None
    #index/z-score panels depend on the chosen window; for the text, YTD and YoY say the same thing
    if how in ('index', 'z'):
        return '\n'.join(filter(None, [series_line(df, sid, 'ytd', name), series_line(df, sid, 'yoy', name)]))
    freq, units = g['frequency'].iloc[0], g['units'].iloc[0]
    s = eh.transform(g, how).set_index('date')['value'].dropna()
    if len(s) < 2:
        return None
    last = s.index[-1]
    back = lambda months: num(s.asof(last - pd.DateOffset(months=months)))
    note = TRANSFORM_NOTE[how] + (f' ({units})' if how in ('levels', 'diff') else '')
    parts = [f'- {name} [{note}, {FREQ_NAME[freq]}] {when(last, freq)}: {num(s.iloc[-1])}', f'prior {num(s.iloc[-2])}']
    if how == 'ytd':  # a YTD figure from 3 or 12 months ago isn't comparable; the YoY line covers that
        return ' | '.join(parts)
    if freq != 'Q':   # for quarterly data, 3 months ago is just the prior reading
        parts.append(f'3m ago {back(3)}')
    parts.append(f'1y ago {back(12)}')
    #percentile within the last 10 years; say so when the source shares less history than that (e.g. ICE spreads)
    last10 = s[s.index > last - pd.DateOffset(years=10)]
    years = (last - last10.index[0]).days / 365.25
    pctile = (last10 <= s.iloc[-1]).mean() * 100
    parts.append(f'10y pctile {pctile:.0f}' if years > 9.5 else
                 f'pctile {pctile:.0f} (only {years:.0f} years of history)' if years >= 2 else 'too little history for a percentile')
    return ' | '.join(parts)


def yield_curve_lines(df):
    curve = df[df['series_id'].isin(TENORS)].pivot_table(index='date', columns='series_id', values='value')[list(TENORS)].dropna()
    today = curve.iloc[-1]
    year_ago = curve.loc[:curve.index[-1] - pd.DateOffset(years=1)].iloc[-1]
    return [f'- Treasury yield curve, {curve.index[-1]:%b %d, %Y} (1 year earlier in brackets): ' +
            ', '.join(f'{TENORS[t]} {today[t]:.2f}% [{year_ago[t]:.2f}%]' for t in TENORS)]


def returns_lines(df, category, strip=''):
    """YTD and 1-year % returns for every series in a category (sector ETFs, stocks)."""
    g = df[df['category'] == category]
    ytd = eh.transform(g, 'ytd').sort_values('date').groupby('label')['value'].last()
    yoy = eh.transform(g, 'yoy').sort_values('date').groupby('label')['value'].last()
    t = pd.DataFrame({'ytd': ytd, 'yoy': yoy}).sort_values('ytd', ascending=False)
    return [f'- {label.replace(strip, "")}: YTD {r.ytd:+.1f}%, 1-yr {r.yoy:+.1f}%' for label, r in t.iterrows()]


def market_moves_lines(df):
    """% moves over 1 day to 1 year for the main indexes and assets."""
    out = []
    for sid, name in MARKET_MOVES:
        r = eh.price_returns(df[df['series_id'] == sid].set_index('date')['value'].sort_index())
        if r:
            out.append(f"- {name} (to {r['As of']:%b %d}): " + ', '.join(f'{h} {r[h]:+.1f}%' for h, _ in eh.HORIZONS if pd.notna(r[h])))
    return out


def scatter_lines(df, x, y, x_name, y_name):
    """Where a pair of labor series stands now vs a year ago and the 2019 average (Beveridge / Phillips views)."""
    get = lambda sid, how: eh.transform(df[df['series_id'] == sid], how).set_index('date')['value']
    d = pd.DataFrame({'x': get(*x), 'y': get(*y)}).dropna()
    if d.empty:
        return []
    now, ago, pre = d.iloc[-1], d.asof(d.index[-1] - pd.DateOffset(years=1)), d[d.index.year == 2019].mean()
    return [f'- {x_name} vs {y_name}, {d.index[-1]:%b %Y}: {now.x:.2f} and {now.y:.2f} '
            f'(a year earlier {ago.x:.2f} and {ago.y:.2f}; 2019 average {pre.x:.2f} and {pre.y:.2f})']


def mix_lines(df, which):
    """Sector shares of GDP (which=0) or payroll jobs (1): now and the change over 10 and 20 years."""
    shares = eh.mix_shares(df, MIX_GROUPS, which)
    if shares.empty:
        return []
    t, d = eh.mix_table(shares)
    what = 'GDP (value added)' if which == 0 else 'nonfarm payroll jobs'
    return [f'- Share of {what}, {d:%b %Y} (change over 10 and 20 years in pp):'] + [
        f'  {name}: {r["Share now %"]:.1f}% ({r["Chg. 10 yrs (pp)"]:+.1f} / {r["Chg. 20 yrs (pp)"]:+.1f})' for name, r in t.iterrows()]


def state_lines(df):
    """Highest and lowest states on unemployment, job growth and home prices."""
    t = eh.state_table(df)
    if t.empty:
        return []
    out = [f"- States, {t['As of'].max():%b %Y} (FHFA home prices are quarterly):"]
    for col in ['Unemployment %', 'Unemp. chg. 1y (pp)', 'Job growth % YoY', 'Home prices % YoY']:
        r = t.dropna(subset=[col]).sort_values(col)
        fmt = lambda x: ', '.join(f'{a} {v:+.1f}' if 'chg' in col or 'YoY' in col else f'{a} {v:.1f}' for a, v in zip(x['State'], x[col]))
        out.append(f'  {col}: highest {fmt(r.tail(5).iloc[::-1])}; lowest {fmt(r.head(5))}; median {r[col].median():.1f}')
    return out


def metro_lines(df):
    """Zillow metro home values: the fastest and slowest growing metros, and the U.S."""
    t = eh.metro_table(df)
    if t.empty:
        return []
    m = t[t['Metro'] != 'United States']
    fmt = lambda x: ', '.join(f'{a} {v:+.1f}%' for a, v in zip(x['Metro'], x['YoY %']))
    us = t.loc[t['Metro'] == 'United States', 'YoY %']
    return [f"- Zillow home values, % YoY, {t['As of'].max():%b %Y}: U.S. {us.iloc[0]:+.1f}%" if len(us) else '- Zillow home values, % YoY:',
            f'  Fastest: {fmt(m.head(5))}', f'  Slowest: {fmt(m.tail(5).iloc[::-1])}']


def global_lines(df):
    """One line per economy from the global snapshot."""
    t = eh.country_table(df, COUNTRIES)
    out = ['- Latest readings (blank = not available): GDP % YoY | inflation % | policy rate % | real policy rate | '
           '10y yield % | unemployment % | currency vs $ YTD % | stocks YTD %']
    f = lambda v, sign=False: '-' if pd.isna(v) else (f'{v:+.1f}' if sign else f'{v:.1f}')
    for name, r in t.iterrows():
        out.append(f"  {name.split(' ', 1)[-1]}: {f(r['GDP % YoY'], True)} | {f(r['Inflation %'])} | {f(r['Policy rate %'])} | {f(r['Real policy rate %'], True)} | "
                   f"{f(r['10y yield %'])} | {f(r['Unemployment %'])} | {f(r['Currency vs $ YTD %'], True)} | {f(r['Stocks YTD %'], True)}")
    return out


def anthropic_lines(df):
    """Anthropic's stock since its Nov 19, 2026 IPO at $83 (its results come through company_lines once it files)."""
    import companies as co
    s = df[df['series_id'] == 'ANT'].set_index('date')['value'].dropna()
    if s.empty:
        return []
    line = (f'- Anthropic (ANT), IPO Nov 19, 2026 at $83: last close ${s.iloc[-1]:,.2f} on {s.index[-1]:%b %d} '
            f'({(s.iloc[-1] / 83 - 1) * 100:+.0f}% vs IPO price; since-IPO high ${s.max():,.2f}, low ${s.min():,.2f}).')
    if 'ANT' not in set(co.load()['ticker']):
        line += ' No quarterly results filed yet (first 10-Q due early 2027).'
    return [line]


def company_lines(group):
    """Latest quarter per company in a companies.csv group, from the standardized SEC table."""
    import companies as co
    fin, comp = co.load(), co.load_companies()
    tickers = [t for t, g in zip(comp['ticker'], comp['groups']) if group in g]
    sc = co.scorecard(fin, tickers) if len(fin) else pd.DataFrame()
    if sc.empty:
        return ['- (no company data)']
    names = comp.set_index('ticker')['name']
    f = lambda v, p='{:.1f}': '-' if pd.isna(v) else p.format(v)
    out = ['- Company (calendar quarter): revenue $B | revenue % YoY | operating margin % (chg. vs yr ago, pp) | '
           'net income $B | capex $B (% YoY) | free cash flow last 4 quarters $B (yr earlier) | market cap $B | '
           'P/E (TTM, at latest close) | EPS last 4 quarters $']
    for r in sc.itertuples(index=False):
        out.append(f"  {names[r.ticker]} ({r.Quarter}): {f(r[2])} | {f(r[3], '{:+.1f}')} | {f(r[4])} ({f(r[5], '{:+.1f}')}) | "
                   f"{f(r[6])} | {f(r[7])} ({f(r[8], '{:+.0f}')}) | {f(r[10])} ({f(r[11])}) | {f(r[12], '{:,.0f}')} | "
                   f"{f(r[13])} | {f(r[14], '{:.2f}')}")
    return out


def hyperscaler_lines(df):
    s = df[df['series_id'] == 'CO_HYPERSCALERS_CAPEX'].set_index('date')['value'].sort_index()
    if s.empty:
        return ['- (no company data)']
    d, last = s.index[-1], s.iloc[-1]
    yago = s.asof(d - pd.DateOffset(years=1))
    gdp = df[df['series_id'] == 'GDP'].set_index('date')['value'].sort_index()
    share = last * 4 / gdp.asof(d) * 100 if len(gdp) else float('nan')
    return ([f'- Combined hyperscaler capex (Microsoft, Alphabet (Google), Amazon, Meta, Oracle), {pd.Period(d, "Q")}: ${last:,.1f}B '
             f'(a year earlier ${yago:,.1f}B, {(last / yago - 1) * 100:+.0f}%); at an annual rate {share:.1f}% of nominal GDP']
            + company_lines('Hyperscaler'))


def productivity_era_lines(df):
    t = eh.productivity_eras(df)
    return ['- Average annual growth by era: labor productivity % | utilization-adjusted TFP %'] + [
        f"  {r['Era']}: {r['Labor productivity %']:.2f} | {r['TFP (util.-adj.) %']:.2f}" for _, r in t.iterrows()]


def revision_lines(series_id, n=6):
    """The last n periods as first printed and now, from the ALFRED revisions table."""
    import revisions as rv
    t = rv.load()
    t = t[t['series_id'] == series_id].sort_values('date').tail(n) if len(t) else t
    if t.empty:
        return []
    q = series_id == 'A191RL1Q225SBEA'
    per = lambda d: f'Q{d.quarter} {d.year}' if q else f'{d:%b %Y}'
    return [f"- {t['name'].iloc[0]}, first print -> latest: " +
            ', '.join(f'{per(r.date)} {r.first:,.1f} -> {r.latest:,.1f}' for r in t.itertuples())]


def nowcast_lines():
    """(recession lines, inflation lines) from the nowcasts."""
    import nowcasts as nc
    rec, now = nc.load()
    rec_lines, infl_lines = [], []
    if len(rec):
        today = pd.Timestamp.today().normalize()
        rec = rec.dropna(subset=['nyfed'])
        for when in [today, today + pd.DateOffset(months=11)]:
            r = rec[rec.index <= when].iloc[-1]
            rec_lines.append(f"- NY Fed yield-curve model (published), probability of recession in {r.name:%b %Y}: {r['nyfed']:.0f}%")
    for x in (now or {}).get('inflation', []):
        infl_lines.append(f"- Cleveland Fed nowcast, {x['measure']} {x['kind']} for {x['target_month']}: {x['nowcast']:.2f}%")
    return rec_lines, infl_lines


def fed_lines():
    """Next FOMC meeting, the latest SEP medians vs the prior SEP, and the read of the latest statement."""
    import fed_watch as fw
    fed = fw.load()
    if not fed:
        return []
    today = pd.Timestamp.today().normalize()
    nxt = next((m for m in fed['meetings'] if pd.Timestamp(m['decision_date']) >= today), None)
    out = [f"- Next FOMC decision: {nxt['label']}" + (' (with new projections)' if nxt['sep'] else '')] if nxt else []
    t = pd.DataFrame(fed['sep']['rows'])
    out.append(f"- FOMC median projections, SEP of {fed['sep']['latest_sep']} (previous SEP {fed['sep']['prior_sep']} in brackets):")
    for name, g in t.groupby('series', sort=False):
        latest = g[g.which == 'latest'].set_index('year')['value']
        prior = g[g.which == 'prior'].set_index('year')['value']
        out.append(f'  - {name}: ' + ', '.join(f'{y} {v:.1f} [{prior.get(y, float("nan")):.1f}]' for y, v in latest.items()))
    if fed.get('statement', {}).get('read'):
        out.append(f"- Latest FOMC statement ({fed['statement']['date']}), what changed: {fed['statement']['read']}")
    return out


def fact_sheet(df, releases=None, today=None):
    """Everything the summaries may draw on, as text. Every number Claude quotes should be in here."""
    today = pd.Timestamp(today or pd.Timestamp.today()).normalize()
    out = [f'# Fact sheet: U.S. economy and markets, as of {today:%A %B %d, %Y}',
           'Each line: series [measure, frequency] date of latest reading: latest | prior reading | about 3 months '
           'earlier | about 1 year earlier | percentile of the latest reading within the last 10 years (100 = highest).']
    if releases is not None and len(releases):
        on_pages = {sid for panels in DEEP_DIVE.values() for p in panels if not isinstance(p, str) for sid, *_ in p[2]}
        week = releases[(releases['released'] >= today - pd.Timedelta(days=7)) & releases['series_id'].isin(on_pages)]
        week = week.sort_values('released', ascending=False)
        if len(week):
            out += ['', '## Released in the last 7 days'] + [
                f'- {r.label} ({when(r.latest_date, r.frequency)} data, released {r.released:%a %b %d})' for r in week.itertuples()]
    custom = {'fed_watch': lambda: fed_lines(),
              'recession_risk': lambda: nowcast_lines()[0],
              'inflation_nowcast': lambda: nowcast_lines()[1],
              'yield_curve': lambda: yield_curve_lines(df),
              'sectors': lambda: ['- S&P 500 sector ETFs (and homebuilders):'] + returns_lines(df, 'Markets - Sectors (ETFs)', 'Sector: '),
              'stocks': lambda: ['- Large stocks:'] + returns_lines(df, 'Markets - Stocks'),
              'market_moves': lambda: market_moves_lines(df),
              'beveridge': lambda: scatter_lines(df, ('UNRATE', 'levels'), ('JTSJOR', 'levels'), 'Unemployment rate %', 'job openings rate %'),
              'vu_phillips': lambda: scatter_lines(df, ('VU_RATIO', 'levels'), ('FRBATLWGT3MMAUMHWGO', 'levels'),
                                                   'Openings per unemployed (V/U)', 'Atlanta Fed wage growth %'),
              'quits_wages': lambda: scatter_lines(df, ('JTSQUR', 'levels'), ('FRBATLWGT3MMAUMHWGO', 'levels'),
                                                   'Quits rate %', 'Atlanta Fed wage growth %'),
              'gdp_mix': lambda: mix_lines(df, 0),
              'jobs_mix': lambda: mix_lines(df, 1),
              'state_map': lambda: state_lines(df),
              'metro_homes': lambda: metro_lines(df),
              'global_snapshot': lambda: global_lines(df),
              'hyperscaler_capex': lambda: hyperscaler_lines(df),
              'big_tech': lambda: company_lines('Big Tech'),
              'anthropic': lambda: anthropic_lines(df),
              'ecommerce_companies': lambda: company_lines('E-commerce'),
              'productivity_eras': lambda: productivity_era_lines(df)}
    for section, panels in DEEP_DIVE.items():
        out += ['', f'## {section}']
        for panel in panels:
            if isinstance(panel, str) and panel.startswith('revisions:'):
                out += ['', '### Revisions (as first reported vs latest)'] + revision_lines(panel.split(':')[1])
                continue
            if isinstance(panel, str):
                out += ['', f'### {panel.replace("_", " ").title()}'] + custom[panel]()
                continue
            title, caption, series, *_ = panel
            out += ['', f'### {title}', f'({caption})']
            out += [line for sid, how, name in series if (line := series_line(df, sid, how, name))]
    return '\n'.join(out)


# ---- 2. The Claude call --------------------------------------------------------------------------

SYSTEM = """You write the daily "where things stand" summaries for an economic dashboard read by business
executives and economists (think a Fed or Brookings briefing, or a good markets newsletter).

Rules:
- Use only the numbers in the fact sheet. Never bring in figures, events or forecasts from memory. If the
  sheet doesn't support a claim, leave it out.
- Quote numbers the way the dashboard shows them, with the period (e.g. "core PCE rose 2.8% in the year to
  October", "payrolls added 64K jobs in November"). Round sensibly; one decimal for most rates.
- Lead with what matters and what changed: the latest releases, turning points, readings at 10-year highs or
  lows (percentile near 0 or 100), and gaps between related measures (e.g. 3-month vs YoY inflation, GDPNow
  vs last quarter). Say when data are stale (e.g. a quarterly series last read two quarters ago).
- Interpret like an economist: what the numbers mean together for growth, the labor market, inflation, the
  Fed and financial conditions. Be balanced and plain-spoken; no hype, no investment advice, no predictions
  beyond what indicators themselves imply (e.g. the GDPNow estimate, or an inverted curve's historical record).
- Plain prose, no bullet points, headers or markdown. Spell out abbreviations once if not common.

Output:
- headline: one sentence (at most 25 words) capturing the overall picture.
- home: 2 to 3 paragraphs (250-350 words in total) on the overall picture: growth and labor, then inflation
  and the Fed, then markets, credit and housing.
- sections: one paragraph (3-5 sentences, under 110 words) per Deep Dive section, focused on that section's
  panels and complementing (not repeating) the home summary."""


def output_schema():
    props = {name: {'type': 'string'} for name in DEEP_DIVE}
    return {'type': 'object',
            'properties': {'headline': {'type': 'string'},
                           'home': {'type': 'array', 'items': {'type': 'string'}},
                           'sections': {'type': 'object', 'properties': props, 'required': list(DEEP_DIVE),
                                        'additionalProperties': False}},
            'required': ['headline', 'home', 'sections'], 'additionalProperties': False}


def have_key():
    """Is there an Anthropic credential to use? (key file, env var, or an `ant auth login` profile)"""
    import os
    return ((Path.home() / '.config' / 'econ' / 'anthropic_key').exists() or bool(os.environ.get('ANTHROPIC_API_KEY'))
            or (Path.home() / '.config' / 'anthropic').exists())


def anthropic_client():
    import anthropic
    key_file = Path.home() / '.config' / 'econ' / 'anthropic_key'
    if key_file.exists():
        return anthropic.Anthropic(api_key=key_file.read_text().strip())
    return anthropic.Anthropic()  # ANTHROPIC_API_KEY or an `ant auth login` profile


def summarize(sheet, client=None, model=MODEL):
    """Send the fact sheet to Claude; returns the summaries as a dict, plus model and token usage."""
    client = client or anthropic_client()
    response = client.beta.messages.create(
        model=model,
        max_tokens=16000,
        system=SYSTEM,
        messages=[{'role': 'user', 'content': sheet + '\n\nWrite the summaries from this fact sheet.'}],
        output_config={'effort': 'high', 'format': {'type': 'json_schema', 'schema': output_schema()}},
        #if Opus declines (rare; safety classifiers), the API re-runs the request on its recommended fallback
        betas=['server-side-fallback-2026-07-01'],
        fallbacks='default',
    )
    if response.stop_reason == 'refusal':
        raise RuntimeError(f'Claude declined the request: {response.stop_details}')
    if response.stop_reason == 'max_tokens':
        raise RuntimeError('Claude ran out of output tokens before finishing')
    text = next(b.text for b in response.content if b.type == 'text')
    result = json.loads(text)
    result['model'] = response.model
    result['usage'] = {'input_tokens': response.usage.input_tokens, 'output_tokens': response.usage.output_tokens}
    return result


def unmatched_numbers(result, sheet):
    """Numbers in the summaries that aren't in the fact sheet at the precision quoted: a quick check for
    figures Claude didn't take from the data. Rounding and thousands/millions rewrites are accepted;
    differences it works out itself (e.g. "up 0.4 points") still show up, so read the list as "check these"."""
    import re
    pattern = r'-?\d[\d,]*\.?\d*'
    sheet_nums = {float(x.replace(',', '')) for x in re.findall(pattern, sheet)}
    texts = [result['headline'], *result['home'], *result['sections'].values()]
    flagged = []
    for x in re.findall(pattern, ' '.join(texts)):
        x = x.rstrip('.,')
        v = float(x.replace(',', ''))
        if 1900 <= v <= 2100 or (v.is_integer() and abs(v) <= 12):  # years, and small counts like "3 months"
            continue
        decimals = len(x.split('.')[1]) if '.' in x else 0
        tol = 0.5 * 10 ** -decimals + 1e-9  # rounding to the precision quoted (11.45 -> 11.5)
        #same number in other units is fine too: thousands or units rewritten as millions (7,739K -> 7.74 million)
        if not any(abs(abs(y) * scale - abs(v)) <= tol for y in sheet_nums for scale in (1, 1e-3, 1e-6)):
            flagged.append(x)
    return sorted(set(flagged))


# ---- 3. Save / load ------------------------------------------------------------------------------

def save(result, data_as_of):
    result = {**result, 'generated_at': pd.Timestamp.now().floor('s').isoformat(),
              'data_as_of': pd.Timestamp(data_as_of).strftime('%Y-%m-%d')}
    text = json.dumps(result, indent=2)
    (eh.DATA_DIR / 'raw').mkdir(exist_ok=True)
    (eh.DATA_DIR / 'raw' / f'summaries_{pd.Timestamp.today():%Y-%m-%d}.json').write_text(text)
    tmp = SUMMARY_FILE.with_suffix('.tmp')
    tmp.write_text(text)
    tmp.replace(SUMMARY_FILE)  # swap in whole, so the app never reads a half-written file
    return result


def load():
    return json.loads(SUMMARY_FILE.read_text()) if SUMMARY_FILE.exists() else None
