"""Shared pieces for the app pages: cached data, KPI tiles, chart + headline-table panels,
recession shading and number formatting. (Data logic lives in econ_helpers.py.)"""
import re

import numpy as np
import pandas as pd
import plotly.express as px
import plotly.graph_objects as go
import streamlit as st

import ai_summary as ai
import fed_watch as fw
import research as rs
import revisions as rv
import sources as src
import companies as co
import nowcasts as nc
import econ_helpers as eh
from sections import DEEP_DIVE, GOOD_DIRECTION, HOME_TILES, MARKET_MOVES

HOME_GOOD = {(t[0], t[1]): t[4] for tiles in HOME_TILES.values() for t in tiles}  # (series, transform) -> good direction

FREQ_NAME = {'D': 'daily', 'W': 'weekly', 'M': 'monthly', 'Q': 'quarterly'}

#categorical colours, always assigned in this order (dataviz skill reference palette, dark-mode steps: validated
#for colour-blind separation between neighbours; readable on light backgrounds too). Never cycled past 8.
PALETTE = ['#338ced', '#e76624', '#00a888', '#d28e05', '#e24d8b', '#0aac23', '#9887ef', '#eb6263']
#diverging (e.g. returns): orange = negative, grey = zero, blue = positive (no red/green, for colour-blind readers)
DIVERGING = [[0, '#e76624'], [0.5, '#9c9c9c'], [1, '#338ced']]


# ---- Data (cached once per session) ------------------------------------------

@st.cache_data
def load_data():
    return pd.read_parquet(eh.DATA_FILE)


@st.cache_data
def load_releases():
    return pd.read_parquet(eh.RELEASES_FILE) if eh.RELEASES_FILE.exists() else pd.DataFrame()


@st.cache_data
def series_info():
    """One row per series (label, category, frequency, units, source), indexed by series_id."""
    return load_data().drop_duplicates('series_id').set_index('series_id')[['label', 'category', 'frequency', 'units', 'source']]


@st.cache_data
def get(series_id, how='levels'):
    """One series, transformed over its full history (cached, so pages can ask freely)."""
    df = load_data()
    return eh.transform(df[df['series_id'] == series_id], how)


@st.cache_data
def get_window(series_id, how, start, end):
    """One series transformed for a date window. Index and z-score depend on the window itself
    (index = 100 at the window's first reading), so they can't come from the full-history version."""
    if how in ('index', 'z'):
        df = load_data()
        return eh.transform(df[df['series_id'] == series_id], how, start, end)
    g = get(series_id, how)
    return g[g['date'].between(start, end)]


@st.cache_data
def recession_spans():
    """NBER recessions as (start, end) dates, from USREC (1 = recession month)."""
    rec = get('USREC').set_index('date')['value']
    flag = rec.eq(1)
    starts = rec.index[flag & ~flag.shift(1, fill_value=False)]
    ends = rec.index[flag & ~flag.shift(-1, fill_value=False)] + pd.offsets.MonthEnd(1)
    return list(zip(starts, ends))


EVENTS_FILE = eh.ROOT / 'events.csv'
MARKERS = ['Major events', 'Fed rate changes']


@st.cache_data
def load_events():
    """Major events (events.csv, edit to add more) and Fed rate changes (every move in the fed funds target's
    upper bound, from the data, so it stays current)."""
    ev = pd.read_csv(EVENTS_FILE, parse_dates=['date']).assign(kind='Major events')
    fed = get('DFEDTARU').set_index('date')['value'].dropna()
    chg = fed.diff()
    moves = chg[chg.abs() > 0.001]
    fedev = pd.DataFrame({'date': moves.index, 'short': ['▲' if c > 0 else '▼' for c in moves],
                          'label': [f'Fed {"hike" if c > 0 else "cut"} {c:+.2f} pp to {fed[d] - 0.25:.2f}-{fed[d]:.2f}%'
                                    for d, c in moves.items()], 'kind': 'Fed rate changes'})
    return pd.concat([ev, fedev], ignore_index=True)


def add_events(fig, start, end, which):
    """Vertical markers for events inside the chart's dates: a dotted line and a short label for major events
    (hover for detail), a small triangle at the top for each Fed rate change."""
    if not which:
        return
    ev = load_events()
    ev = ev[ev['kind'].isin(which) & ev['date'].between(start, end)]
    for r in ev.itertuples():
        major = r.kind == 'Major events'
        if major:
            fig.add_vline(x=r.date, line_width=1, line_dash='dot', line_color='#9c9c9c', opacity=0.8)
        fig.add_annotation(x=r.date, y=1, yref='paper', yanchor='bottom', showarrow=False, text=r.short,
                           hovertext=f'{r.date:%b %d, %Y}: {r.label}', textangle=-90 if major else 0,
                           font=dict(size=10 if major else 11, color='#9c9c9c' if major else '#9887ef'))


@st.cache_data
def load_sources():
    return src.load()


def source_caption(series_ids, panel=None):
    """The source line under a chart: publishers (linked) and research for analytical charts, with the
    individual series folded into a small 'N series' toggle so the line stays short."""
    parts = src.links(series_ids, series_info(), load_sources(), panel, as_parts=True)
    if not parts:
        return
    a = lambda name, url: f'<a href="{url}" target="_blank">{name}</a>' if url else name
    text = '📎 Source: ' + ', '.join(a(*x) for x in parts['agencies']) if parts['agencies'] else '📎'
    if parts['papers']:
        text += ' · Research: ' + '; '.join(a(*x) for x in parts['papers'])
    if parts['series']:
        # the whole source line is the toggle; clicking the arrow unfolds the per-series links underneath
        n = len(parts['series']) + parts['more']
        more = f" and {parts['more']} more" if parts['more'] else ''
        text = (f"<details><summary style='cursor:pointer'>{text} · {n} series</summary>"
                f"{', '.join(a(*x) for x in parts['series'])}{more}. {' '.join(parts['notes'])}</details>")
    st.caption(text.replace('$', '&#36;'), unsafe_allow_html=True)


def secrets():
    """Streamlit secrets as a dict ({} when running locally without a secrets file)."""
    try:
        return dict(st.secrets)
    except Exception:
        return {}


@st.cache_resource
def _last_sync():
    return {'at': 0.0}


def sync_from_cloud(every=600):
    """Hosted app only (when a bucket is set in secrets): every 10 minutes, download files that are newer in S3."""
    import time
    import cloud
    s = secrets()
    if not cloud.bucket(s):
        return
    last = _last_sync()
    if time.time() - last['at'] > every or not eh.DATA_FILE.exists():
        last['at'] = time.time()
        cloud.sync_down(s)


def home_section(series_id):
    """The Deep Dive section that charts a series (first match), for links from Home."""
    for section, panels in DEEP_DIVE.items():
        for p in panels:
            if not isinstance(p, str) and any(sid == series_id for sid, *_ in p[2]):
                return section
    return 'Markets'


@st.cache_data(ttl=3600)
def week_changes(days=7):
    """What changed in the last `days`: headline data releases, market moves and company filings, each scored by
    how unusual the move is for that series (z = change / typical change over the last 10 years).
    Returns dicts: text, z, good (True / False / None = neutral), section. Biggest first."""
    today = pd.Timestamp.today().normalize()
    since = today - pd.Timedelta(days=days)
    info, rel, out = series_info(), load_releases(), []
    new = set(rel.loc[rel['released'] >= since, 'series_id']) if len(rel) else set()

    #data releases: Home tiles that had a new reading (markets handled below)
    for tiles in HOME_TILES.values():
        for sid, how, title, f, good, *_ in tiles:
            if how == 'ytd' or sid not in info.index:
                continue
            s = get(sid, how).set_index('date')['value'].dropna()
            if len(s) < 30:
                continue
            freq, last, d = info.loc[sid, 'frequency'], s.iloc[-1], s.index[-1]
            if freq in ('D', 'W'):  # fast series: the change over the week, vs typical weekly changes
                if d < since:
                    continue
                prior = s.asof(d - pd.Timedelta(days=days))
                hist = s.resample('W').last().diff()
                when, vs = f'{d:%b %d}', 'a week earlier'
            else:                   # monthly / quarterly: the new reading vs the one before
                if sid not in new:
                    continue
                prior, hist = s.iloc[-2], s.diff()
                when, vs = period(d, freq), 'the prior reading'
            hist = hist[hist.index >= d - pd.DateOffset(years=10)].dropna()
            chg = last - prior
            if pd.isna(chg) or not len(hist) or not hist.std():
                continue
            out.append({'text': f'**{title}** {fmt(last, f)} ({when}), {"up" if chg > 0 else "down" if chg < 0 else "unchanged"} '
                                f'from {fmt(prior, f)} {vs}',
                        'z': chg / hist.std(), 'good': None if chg == 0 else (chg > 0) == (good == 'up'),
                        'section': home_section(sid)})

    #markets: the week's % move in the big indices and the tracked company stocks, vs typical weekly moves
    _, comp = load_financials()
    stocks = list(MARKET_MOVES) + [(t, n) for t, n in zip(comp['ticker'], comp['name']) if t in info.index]
    neutral = {'DTWEXBGS', 'DCOILWTICO', 'GC=F', 'CBBTCUSD'}  # up is neither good nor bad
    for sid, name in stocks:
        if sid not in info.index:
            continue
        s = get(sid).set_index('date')['value'].dropna()
        if len(s) < 60 or s.index[-1] < since:
            continue
        ret = (s.iloc[-1] / s.asof(s.index[-1] - pd.Timedelta(days=days)) - 1) * 100
        weekly = s.resample('W').last().pct_change(fill_method=None).mul(100)
        weekly = weekly[weekly.index >= s.index[-1] - pd.DateOffset(years=10)].dropna()
        if pd.isna(ret) or len(weekly) < 20:
            continue
        out.append({'text': f'**{name}** {ret:+.1f}% this week', 'z': ret / weekly.std(), 'ticker': sid, 'kind': 'stock', 'ret': ret,
                    'good': None if sid in neutral else ret > 0,
                    'section': 'Tech & AI' if sid in set(comp['ticker']) and 'E-commerce' not in comp.set_index('ticker').at[sid, 'groups']
                    else 'E-commerce' if sid in set(comp['ticker']) else 'Markets'})

    #earnings: companies that filed a 10-Q / 10-K this week; scored 2.5-3 so they sit near the top without swamping the rest
    fin, comp = load_financials()
    if len(fin):
        filed = fin.groupby('ticker')['filed'].max()
        for t in filed[filed >= since].index:
            sc = co.scorecard(fin, [t])
            if sc.empty:
                continue
            r, groups = sc.iloc[0], comp.set_index('ticker').at[t, 'groups']
            name = comp.set_index('ticker').at[t, 'name']
            yoy = r['Rev. YoY %']
            out.append({'ticker': t, 'kind': 'earnings',
                        'text': f'**{name}** reported {r["Quarter"]}: revenue ${r["Revenue $B"]:,.1f}B'
                                + (f' ({yoy:+.0f}% YoY)' if pd.notna(yoy) else '')
                                + (f', operating margin {r["Op. margin %"]:.0f}%' if pd.notna(r['Op. margin %']) else ''),
                        'z': 2.5 if pd.isna(yoy) else min(3.0, max(2.5, abs(yoy) / 10)), 'good': None if pd.isna(yoy) else yoy > 0,
                        'section': 'E-commerce' if 'E-commerce' in groups and 'Big Tech' not in groups else 'Tech & AI'})
    #a company that reported: fold its stock move into the earnings line rather than listing it twice
    for e in [x for x in out if x.get('ticker') and x.get('kind') == 'earnings']:
        move = next((x for x in out if x.get('ticker') == e['ticker'] and x.get('kind') == 'stock'), None)
        if move:
            e['text'] += f'; stock {move["ret"]:+.1f}% this week'
            out.remove(move)
    return sorted(out, key=lambda x: -abs(x['z']))


def changes_box(n=6):
    """Home: the week's biggest moves, each with a link to its Deep Dive section."""
    items = [x for x in week_changes() if abs(x['z']) >= 1][:n]
    if not items:
        return
    with st.container(border=True):
        st.markdown('#### 🔄 What changed this week')
        st.caption('The biggest moves of the last 7 days (new data, markets, earnings), ranked by how unusual each is for '
                   'that series. Green = good news, red = bad, grey = neither.')
        for i, x in enumerate(items):
            color = 'gray' if x['good'] is None else 'green' if x['good'] else 'red'
            arrow = '▲' if x['z'] > 0 else '▼'
            flag = ' :gray-badge[unusually large]' if abs(x['z']) >= 2 and 'reported' not in x['text'] else ''
            left, right = st.columns([5, 1], vertical_alignment='center')
            left.markdown(f':{color}[{arrow}] {x["text"]}{flag}')
            try:
                right.page_link('app_pages/deep_dive.py', label=f'{x["section"]} →', query_params={'section': x['section']})
            except st.errors.StreamlitAPIException:  # page opened outside the app's navigation (tests)
                right.markdown(f'[{x["section"]} →](/deep_dive?section={x["section"].replace("&", "%26")})')


def style():
    """App-wide CSS. On phones: hide the Plotly toolbar (it sits on top of the bars), tighten the page margins
    and shrink the page titles so the first chart is on the first screen."""
    st.markdown("""<style>
@media (max-width: 640px) {
  .modebar-container { display: none !important; }
  [data-testid="stMainBlockContainer"] { padding-left: 0.8rem; padding-right: 0.8rem; padding-top: 2.5rem; }
  h1 { font-size: 2rem !important; }
  h4 { font-size: 1.15rem !important; }
}
</style>""", unsafe_allow_html=True)


def analytics():
    """Google Analytics page view, if GA_ID is set in the hosted app's secrets (the old R app used G-QP3EQ5YGGH)."""
    ga = secrets().get('GA_ID')
    if ga:
        import streamlit.components.v1 as components
        components.html(f"""<script async src="https://www.googletagmanager.com/gtag/js?id={ga}"></script>
            <script>window.dataLayer = window.dataLayer || []; function gtag(){{dataLayer.push(arguments);}}
            gtag('js', new Date()); gtag('config', '{ga}');</script>""", height=0)


@st.cache_resource
def _seen_files():
    return {'stamp': None}  # shared by every session of the running app


@st.cache_data
def load_financials():
    """Standardized company financials from SEC filings (companies.py) and the company list."""
    return co.load(), co.load_companies()


def logo(domain):
    """Small company logo (the site's icon, via Google's favicon service) for st.column_config.ImageColumn."""
    return co.LOGO_URL.format(domain=domain)


GOOD, BAD = '51,140,237', '231,102,36'  # blue / orange, as rgb for translucent cell tints


def tint(v, scale, good='up'):
    """Light background for a table cell: blue when the number is good news, orange when bad, stronger the
    bigger it is relative to `scale`. good='up' (higher is better), 'down', or None (no colour)."""
    if good is None or pd.isna(v) or not scale or v == 0:
        return ''
    rgb = GOOD if (v > 0) == (good == 'up') else BAD
    return f'background-color: rgba({rgb},{0.08 + 0.32 * min(abs(v) / scale, 1):.2f})'


def shade(styler, rules):
    """Tint columns of a Styler: rules = {column: 'up' | 'down'}. Scale = the column's 90th percentile of |value|."""
    data = styler.data
    for col, good in rules.items():
        if col in data:
            scale = data[col].abs().quantile(0.9)
            styler = styler.map(lambda v, s=scale, g=good: tint(v, s, g), subset=[col])
    return styler


def reload_if_refreshed():
    """The scheduled refresh replaces the data files while the app runs. When their timestamps change,
    drop every cached copy so all pages read the new data (called once per page view, from app.py)."""
    stamp = tuple(f.stat().st_mtime if f.exists() else 0 for f in [eh.DATA_FILE, eh.RELEASES_FILE, ai.SUMMARY_FILE,
                                                                rs.RESEARCH_FILE, rs.PICKS_FILE,
                                                                fw.FED_FILE, fw.CALENDAR_FILE, rv.REVISIONS_FILE,
                                                                nc.NOWCAST_FILE, nc.RECESSION_FILE, src.SOURCES_FILE,
                                                                co.FIN_FILE])
    seen = _seen_files()
    if seen['stamp'] not in (None, stamp):
        st.cache_data.clear()
    seen['stamp'] = stamp


@st.cache_data
def load_summary():
    return ai.load()


@st.cache_data
def load_nowcasts():
    return nc.load()


@st.cache_data
def load_revisions():
    return rv.load()


@st.cache_data
def load_fed():
    return fw.load(), fw.load_calendar()


def next_fomc(fed):
    """The next FOMC meeting (decision day today or later), or None."""
    today = pd.Timestamp.today().normalize()
    upcoming = [m for m in (fed or {}).get('meetings', []) if pd.Timestamp(m['decision_date']) >= today]
    return upcoming[0] if upcoming else None


@st.cache_data
def load_research():
    return rs.load(), rs.load_picks()


def research_item(r, why=None):
    """One research item: linked title, source line, Claude's takeaway (or the abstract if not tagged yet)."""
    text_or_blank = lambda x: x if isinstance(x, str) else ''
    meta = ' · '.join(x for x in [r.source, text_or_blank(r.kind), f'{r.date:%b %d, %Y}', text_or_blank(r.authors)[:90]] if x)
    text = why or (r.takeaway if isinstance(r.get('takeaway'), str) and r.takeaway else
                   (text_or_blank(r.abstract)[:300] + ('…' if len(text_or_blank(r.abstract)) > 300 else '')))
    clean = lambda t: t.replace('$', r'\$').replace('~', r'\~')
    tags = ' '.join(f':gray-badge[{t.strip()}]' for t in (r.get('sections') or '').split(',') if t.strip())
    st.markdown(f'**[{clean(r.title)}]({r.url})**  \n:gray[{clean(meta)}]  \n{clean(text)}' + (f'  \n{tags}' if tags else ''))


def summary_box(paragraphs, s, headline=None):
    """AI summary in a bordered box, with who wrote it and when. ($ and ~ escaped: Streamlit would read
    them as math and strikethrough.)"""
    clean = lambda t: t.replace('$', r'\$').replace('~', r'\~')
    with st.container(border=True):
        if headline:
            st.markdown(f'#### 🧭 {clean(headline)}')
        for p in paragraphs:
            st.markdown(clean(p))
        written = pd.Timestamp(s['generated_at'])
        model = s['model'].removeprefix('claude-').replace('-', ' ', 1).replace('-', '.').title()  # claude-opus-5-5 -> Opus 5.5
        st.caption(f"✨ Written by Claude {model} on {written:%b %d} at {written:%-I:%M %p} from the numbers on this "
                   f"dashboard. AI-generated: check key figures against the charts and tables.")


def data_pulled():
    return f'Data pulled {load_data()["pulled_at"].max():%b %d, %Y}'


# ---- Formatting --------------------------------------------------------------

def fmt(value, f):
    """Format a number with a spec like '{:.1f}%' or '{:+,.0f}K'; blank for missing."""
    if value is None or pd.isna(value):
        return '–'
    text = f.format(value)
    return f.format(0.0) if '-' in text and not re.search(r'[1-9]', text) else text  # -0.0% -> 0.0%


def delta_fmt(f):
    """Format for a change: percentages change in percentage points, everything else in its own units."""
    if f.endswith('%'):
        decimals = f.split('.')[1][0] if '.' in f else '1'
        return '{:+.' + decimals + 'f} pp'
    return f.lstrip('$').replace('{:', '{:+').replace('{:++', '{:+')  # '$' dropped so a fall reads -2.51, not $-2.51


def period(date, freq):
    """How a reading's date is usually quoted: Q3 2026, Nov 2026, or Dec 11."""
    if freq == 'Q':
        return f'Q{date.quarter} {date.year}'
    if freq == 'M':
        return f'{date:%b %Y}'
    return f'{date:%b %d}'


# ---- KPI tiles (Home) --------------------------------------------------------

def kpi_tile(series_id, how, title, f, good=None, scale=1, spark_years=2):
    """One st.metric tile: latest value (in the usual headline convention), change vs the prior reading
    (vs 5 trading days for daily data), a sparkline, and date + 10-year percentile on hover.
    good='up' / 'down' colours the change green when it moves the good way; None leaves it grey.
    scale multiplies values for display (e.g. 1e-6 with '{:.2f}M'). For 'diff' tiles (e.g. payroll
    gains) the second number is the 3-month average instead, the way monthly changes are quoted."""
    s = get(series_id, how).set_index('date')['value'].dropna() * scale
    if s.empty:
        st.metric(title, '–', border=True)
        return
    freq = series_info().loc[series_id, 'frequency']
    back = 5 if freq == 'D' else 1
    latest, prior = s.iloc[-1], s.iloc[-1 - back] if len(s) > back else np.nan
    since = 'vs 1 week ago' if freq == 'D' else (f'vs {period(s.index[-1 - back], freq)}' if len(s) > back else None)
    delta = None if pd.isna(prior) else fmt(latest - prior, delta_fmt(f))
    if how == 'diff':
        delta, since = fmt(s.tail(3).mean(), f), '3-month average'
    spark = s[s.index > s.index[-1] - pd.DateOffset(years=spark_years)]
    if freq == 'D':
        spark = spark.resample('W').last()  # weekly points keep the sparkline light
    last10 = s[s.index > s.index[-1] - pd.DateOffset(years=10)]
    pctile = (last10 <= latest).mean() * 100
    st.metric(
        f'{title} · {period(s.index[-1], freq)}',
        fmt(latest, f),
        delta=delta,
        delta_color={'up': 'normal', 'down': 'inverse'}.get(good, 'off'),
        delta_description=since,
        help=f'{series_info().loc[series_id, "label"]} ({eh.TRANSFORMS[how][0].lower()}). '
             f'Higher than {pctile:.0f}% of readings in the last 10 years. Source: '
             f'{series_info().loc[series_id, "source"]} `{series_id}`.',
        chart_data=spark.round(3).tolist(), chart_type='line', border=True,
    )


def tile_row(tiles, per_row=4):
    """Lay tiles out in rows of `per_row` columns."""
    for i in range(0, len(tiles), per_row):
        cols = st.columns(per_row)
        for col, t in zip(cols, tiles[i:i + per_row]):
            with col:
                kpi_tile(*t)


# ---- Charts ------------------------------------------------------------------

def add_recessions(fig, start, end):
    """Grey bands for NBER recessions inside the chart's date range."""
    for s, e in recession_spans():
        if e >= start and s <= end:
            fig.add_vrect(x0=max(s, start), x1=min(e, end), fillcolor='grey', opacity=0.15, line_width=0, layer='below')


def end_labels(fig, df, colors, f=None):
    """Name and latest value at the right end of each line (instead of a legend), nudged apart so they don't
    overlap. Text stays in the text colour; a dot in the series colour carries identity."""
    last = df.dropna(subset=['value']).sort_values('date').groupby('label').tail(1).set_index('label')
    if last.empty:
        return
    lo, hi = df['value'].min(), df['value'].max()
    gap = (hi - lo) * 0.075 or 1
    placed = {}
    for lab, y in last['value'].sort_values().items():  # bottom to top, each at least `gap` above the one below
        placed[lab] = max(y, max(placed.values()) + gap) if placed else y
    for lab, y in placed.items():
        v = last.at[lab, 'value']
        val = fmt(v, f) if f else f'{v:,.2f}'
        fig.add_annotation(x=last.at[lab, 'date'], y=y, text=f"<span style='color:{colors[lab]}'>●</span> {lab} {val}",
                           showarrow=False, xanchor='left', xshift=6, font=dict(size=11), align='left')
    fig.update_layout(showlegend=False, margin=dict(r=170))


def line_chart(df, start, end, y_title='', kind='line', ref=None, height=360, events=None, f=None):
    """Plotly chart of a long frame (date / value / label) with recession shading, a zero line when the
    data crosses zero, and optional reference lines, e.g. ref={'2% target': 2}.
    kind: 'line', 'bar', 'bar_first' (first series as bars, the rest as lines, e.g. GDP + nowcast), or
    'stack' (first series is the total, drawn as a line over the others stacked as bars, e.g. contributions)."""
    labels = list(dict.fromkeys(df['label']))  # series order = colour order
    colors = dict(zip(labels, PALETTE))
    if kind == 'bar':
        fig = px.bar(df, x='date', y='value', color='label', barmode='group', color_discrete_map=colors)
    elif kind == 'stack' and labels:
        parts = labels[1:]
        colors = dict(zip(parts, PALETTE))
        fig = px.bar(df[df['label'].isin(parts)], x='date', y='value', color='label', color_discrete_map=colors,
                     category_orders={'label': parts})
        fig.update_layout(barmode='relative')  # negatives stack below zero
        g = df[df['label'] == labels[0]].sort_values('date')
        fig.add_trace(go.Scatter(x=g['date'], y=g['value'], name=labels[0], mode='lines+markers',
                                 line=dict(color='#9c9c9c', width=2), marker=dict(size=7)))
    elif kind == 'bar_first' and labels:
        fig = px.bar(df[df['label'] == labels[0]], x='date', y='value', color='label', color_discrete_map=colors)
        for lab in labels[1:]:
            g = df[df['label'] == lab].sort_values('date')
            fig.add_trace(go.Scatter(x=g['date'], y=g['value'], name=lab, mode='lines+markers',
                                     line=dict(color=colors[lab], width=2), marker=dict(size=8)))
    else:
        fig = px.line(df, x='date', y='value', color='label', color_discrete_map=colors)
        fig.update_traces(line=dict(width=2))
    fig.update_traces(hovertemplate='%{x|%b %d, %Y}<br>%{y:,.2f}')
    add_recessions(fig, start, end)
    if len(df) and df['value'].min() <= 0 <= df['value'].max():
        fig.add_hline(y=0, line_width=1, line_color='grey', opacity=0.7)
    for name, y in (ref or {}).items():
        fig.add_hline(y=y, line_width=1, line_dash='dot', line_color='grey',
                      annotation_text=name, annotation_position='top left')
    fig.update_layout(xaxis_title=None, yaxis_title=y_title, legend_title=None, height=height,
                      legend=dict(orientation='h', yanchor='top', y=-0.1, xanchor='left', x=0),
                      hovermode='x unified', margin=dict(t=10, b=10, l=10, r=10))
    fig.update_xaxes(range=[start, end])
    if kind == 'stack':
        # stacked bars: show only the segment under the cursor (a unified box over 5+ parts hides the chart)
        fig.update_traces(hovertemplate='<b>%{fullData.name}</b><br>%{x|%b %Y}: %{y:,.2f}<extra></extra>')
        fig.update_layout(hovermode='closest')
    if kind == 'line' and 1 < len(labels) <= 4:
        end_labels(fig, df, colors, f)
    if events:
        add_events(fig, start, end, events)
        fig.update_layout(margin=dict(t=60))  # room for the labels above the plot
    return fig


# ---- Chart + table panels (Deep Dive) ----------------------------------------

def headline_frame(series, f, start=None, end=None, good=None):
    """Headline table for a panel: one row per (series_id, how, short name). Window transforms
    (index, z-score) use the panel's dates; everything else uses full history."""
    rows = []
    for sid, how, name in series:
        data = get_window(sid, how, start, end) if how in ('index', 'z') else get(sid, how)
        t = eh.headline_table(data.assign(label=name))
        if how in ('index', 'z'):
            t['10y Pctile'] = np.nan  # would only rank within the window, so leave it out
        if len(t):
            t['_good'] = good or HOME_GOOD.get((sid, how))  # panel's direction, else the Home tile's, else none
            freq = series_info().loc[sid, 'frequency']
            t['As of'] = t['As of'].map(lambda d: period(d, freq))
            rows.append(t)
    if not rows:
        return pd.DataFrame()
    t = pd.concat(rows)
    for c in ['Latest', 'Prior', 'Year Ago']:
        t[c] = t[c].map(lambda v: fmt(v, f))
    return t.reset_index(drop=True)[['Series', 'Latest', 'Prior', 'Year Ago', '10y Pctile', 'As of', '_good']]


HORIZONS = eh.HORIZONS


def pctile_tint(v, good):
    """Background for a 10-year percentile: blue when the reading is unusually good, orange when unusually bad,
    stronger toward the extremes; neutral purple (extremeness only) when the panel has no clear good direction."""
    if pd.isna(v):
        return ''
    x = (v - 50) / 50
    if good is None:
        return f'background-color: rgba(152,135,239,{0.30 * abs(x) ** 1.5:.2f})'
    x = x if good == 'up' else -x
    if abs(x) < 0.2:
        return ''
    return f'background-color: rgba({GOOD if x > 0 else BAD},{0.08 + 0.32 * abs(x):.2f})'


def table_height(rows):
    """Height that shows every row of a st.dataframe without scrolling or a blank row (35 px a row + header)."""
    return 35 * (rows + 1) + 3


def sign_colors(values):
    """Blue for gains, orange for losses (a diverging pair that reads for colour-blind viewers)."""
    return ['#338ced' if v >= 0 else '#e76624' for v in values]


def returns(series_id):
    """Market returns over 1 day to 1 year for one series (see econ_helpers.price_returns)."""
    return eh.price_returns(get(series_id).set_index('date')['value'])


def returns_frame(series):
    """Returns table for a list of (series_id, transform, name): one row per series."""
    rows = []
    for sid, _, name in series:
        r = returns(sid)
        if r:
            rows.append({'Series': name, **r})
    return pd.DataFrame(rows)


def returns_table(series, height=None):
    """The returns table as shown next to market charts: % moves coloured orange (down) / blue (up)."""
    t = returns_frame(series)
    if t.empty:
        return
    cols = [h for h, _ in HORIZONS]
    show = t.set_index('Series')[cols]
    show = show.round(1).replace(-0.0, 0.0)  # so a tiny fall reads 0.0%, not -0.0%
    color = lambda v: '' if pd.isna(v) else f"color: {'#338ced' if v > 0 else '#e76624' if v < 0 else ''}"
    st.dataframe(show.style.format('{:+.1f}%', na_rep='–').map(color), width='stretch',
                 height=height or table_height(len(show)))
    st.caption(f"Price change to the close of {t['As of'].max():%b %d}: 1 day, 1 week, 1 month, 3 months, year to date, 1 year.")


def panel(title, caption, series, f, start, end, y_title='', kind='line', ref=None, table='headline', events=None):
    """One deep-dive row: chart on the left (2/3), headline numbers on the right (1/3).
    series: list of (series_id, transform, short name). table='returns' shows market returns over
    1 day to 1 year instead of latest / prior / year ago (for prices, where the level says little)."""
    if title:
        st.markdown(f'#### {title}')
    if caption:
        st.caption(caption)
    left, right = st.columns([3, 2], vertical_alignment='center')
    df = pd.concat([get_window(sid, how, start, end).assign(label=name) for sid, how, name in series])
    with left:
        st.plotly_chart(line_chart(df, start, end, y_title, kind, ref, events=events, f=f), width='stretch', theme='streamlit')
    with right:
        if table == 'returns':
            returns_table(series)
        else:
            t = headline_frame(series, f, start, end, GOOD_DIRECTION.get(title))
            if t.empty:
                st.caption('No data in this window.')
            else:
                styled = t.style.format({'10y Pctile': '{:.0f}'}, na_rep='–').apply(
                    lambda col: [pctile_tint(v, g) for v, g in zip(col, t['_good'])], subset=['10y Pctile'])
                st.dataframe(styled, hide_index=True, width='stretch',
                             column_order=['Series', 'Latest', 'Prior', 'Year Ago', '10y Pctile', 'As of'],
                             column_config={'Series': st.column_config.TextColumn(width=200),
                                            **{c: st.column_config.TextColumn(width=66) for c in ['Latest', 'Prior', 'As of']},
                                            'Year Ago': st.column_config.TextColumn('Yr ago', width=66),
                                            '10y Pctile': st.column_config.Column(
                                                '10y %ile', width=66,
                                                help='Where the latest reading ranks vs the last 10 years (100 = highest). '
                                                     'Blue = unusually good, orange = unusually bad (darker = more extreme); '
                                                     'purple where higher is neither clearly good nor bad.')})
    source_caption([sid for sid, *_ in series], panel=title)
