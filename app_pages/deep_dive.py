#deep dive: one section at a time, each a stack of panels. A panel = chart (2/3 of the row) + headline
#table (1/3): latest, prior, a year ago and 10-year percentile. Panels follow what newsletters and
#Fed / Brookings research watch for each topic. Panel spec:
#   (title, caption, [(series_id, transform, short name), ...], number format, y-axis title, extras)
import pandas as pd
import plotly.express as px
import plotly.graph_objects as go
import streamlit as st

import econ_helpers as eh
import fed_watch as fw
import page_helpers as ph
import companies as co
from sections import (COMPANY_PANELS, COUNTRIES, DEEP_DIVE, EVENT_SECTIONS, HOME_METROS, HOME_STATES, MARKET_MOVES, MIX_GROUPS,
                      SECTION_ICONS, SECTOR_NOTES)

st.title('🔎 Deep Dive')

# --- controls -----------------------------------------------------------------------------------
#sections get the full width (11 of them); period and chart markers share the row below
_asked = st.query_params.get('section')  # links from Home's 'What changed' open a section
section = st.segmented_control('Section', list(DEEP_DIVE), default=_asked if _asked in DEEP_DIVE else 'Growth',
                               label_visibility='collapsed',
                               format_func=lambda s: f'{SECTION_ICONS.get(s, "")} {s}') or 'Growth'
c1, c2 = st.columns([1, 1])
with c1:
    span = st.segmented_control('Period', ['1Y', '2Y', '5Y', '10Y', 'Since 2000', 'Max'], default='5Y',
                                label_visibility='collapsed') or '5Y'
end = ph.load_data()['date'].max()
start = {'1Y': end - pd.DateOffset(years=1), '2Y': end - pd.DateOffset(years=2), '5Y': end - pd.DateOffset(years=5),
         '10Y': end - pd.DateOffset(years=10), 'Since 2000': pd.Timestamp('2000-01-01'), 'Max': pd.Timestamp('1947-01-01')}[span]
with c2:
    #event lines help read macro series; on company, regional and global charts they're mostly clutter, so off there
    EV = st.pills('Markers', ph.MARKERS, selection_mode='multi', default=['Major events'] if section in EVENT_SECTIONS else [],
                  label_visibility='collapsed',
                  help='Dotted lines mark major events (hover the label for detail; the list is in events.csv). '
                       'Triangles mark every Fed rate hike or cut.')
st.caption('Grey bands are NBER recessions. Tables: the latest reading, the one before, a year earlier, and where the '
           'latest ranks vs the last 10 years. ' + ph.data_pulled() + '.')

summary = ph.load_summary()
if summary and summary['sections'].get(section):
    ph.summary_box([summary['sections'][section]], summary)

#research Claude tagged to this section in the last 60 days, most important first
research, _ = ph.load_research()
if 'sections' in research and research['relevant'].notna().any():
    related = research[(research['relevant'] == True) & research['sections'].fillna('').str.contains(section, regex=False)
                       & (research['date'] >= pd.Timestamp.today() - pd.Timedelta(days=60))]
    if len(related):
        with st.expander(f'📚 Related research ({len(related)} in the last 60 days, top 5 shown)'):
            for _, r in related.sort_values(['importance', 'date'], ascending=False).head(5).iterrows():
                ph.research_item(r)


# --- custom panels --------------------------------------------------------------------------------
def fed_watch():
    st.markdown('#### 🏛️ Fed watch')
    fed, calendar = ph.load_fed()
    if not fed:
        st.caption('No Fed data yet: run `python refresh.py`.')
        return
    meeting, sep = ph.next_fomc(fed), fed['sep']
    days = (pd.Timestamp(meeting['decision_date']) - pd.Timestamp.today().normalize()).days if meeting else None
    st.caption((f"Next FOMC decision: **{meeting['label']}** (in {days} days{', with new projections' if meeting['sep'] else ''}). "
                if meeting else '') + f"Median projections from the Summary of Economic Projections of "
               f"{pd.Timestamp(sep['latest_sep']):%b %d, %Y}, with the change from {pd.Timestamp(sep['prior_sep']):%B}'s in brackets.")
    left, right = st.columns([3, 2])
    with left:
        t = pd.DataFrame(sep['rows'])
        latest = t[t['which'] == 'latest'].pivot_table(index='series', columns='year', values='value')
        prior = t[t['which'] == 'prior'].pivot_table(index='series', columns='year', values='value').reindex_like(latest)
        cell = lambda v, d: '' if pd.isna(v) else f'{v:.1f}' + ('' if pd.isna(d) or abs(d) < 0.05 else f' ({d:+.1f})')
        show = pd.DataFrame({c: [cell(v, d) for v, d in zip(latest[c], latest[c] - prior[c])] for c in latest.columns},
                            index=latest.index).reindex(list(fw.SEP_SERIES.values()))
        show.index.name = 'Median projection (%)'
        st.dataframe(show, width='stretch')
    with right:
        stmt = fed.get('statement', {})
        with st.container(border=True):
            st.markdown(f"**What changed in the {pd.Timestamp(stmt['date']):%B %d} statement**" if stmt.get('date') else '**FOMC statement**')
            if stmt.get('read'):
                st.markdown(stmt['read'].replace('$', r'\$'))
                st.caption(f"✨ Read by Claude Opus 5.5 against the previous statement. [Full statement]({stmt['url']})")
            elif stmt.get('url'):
                st.markdown(f"[Read the statement]({stmt['url']}) (Claude's summary appears once an Anthropic API key is set up.)")
            if stmt.get('date'):
                d = pd.Timestamp(stmt['date']).strftime('%Y%m%d')
                st.markdown(f"▶️ [Watch the Chair's press conference](https://www.federalreserve.gov/monetarypolicy/fomcpresconf{d}.htm) "
                            f"· [transcript](https://www.federalreserve.gov/mediacenter/files/FOMCpresconf{d}.pdf) "
                            f"· [Fed on YouTube](https://www.youtube.com/@federalreserve)")


def revisions(series_id):
    """First print vs now for the last 12 months (8 quarters), from ALFRED."""
    t = ph.load_revisions()
    t = t[t['series_id'] == series_id] if len(t) else t
    if t.empty:
        return
    quarterly = series_id == 'A191RL1Q225SBEA'
    t = t.sort_values('date').tail(8 if quarterly else 12)
    name, unit = t['name'].iloc[0], t['unit'].iloc[0]
    t['Period'] = [f'Q{d.quarter} {d.year}' if quarterly else f'{d:%b %Y}' for d in t['date']]
    short = {'PAYEMS': 'payrolls', 'A191RL1Q225SBEA': 'real GDP growth', 'RSXFS': 'retail sales', 'INDPRO': 'industrial production'}
    st.markdown(f'#### Revisions: {short.get(series_id, name)}')
    net = t['revision'].sum()
    st.caption(f'{name}: as first reported vs the latest estimate (ALFRED, every past release). '
               + (f'Net revision over these 12 months: **{net:+,.0f}K jobs**. ' if series_id == 'PAYEMS' else '')
               + 'Average size of revision: ' + (f"{t['revision'].abs().mean():.0f}K" if unit == 'K' else f"{t['revision'].abs().mean():.2f} pp")
               + '. The latest period has not been revised yet.')
    left, right = st.columns([3, 2], vertical_alignment='center')
    with left:
        long = t.melt(id_vars='Period', value_vars=['first', 'latest'], var_name='Estimate', value_name='Value')
        long['Estimate'] = long['Estimate'].map({'first': 'First print', 'latest': 'Latest'})
        fig = px.bar(long, x='Period', y='Value', color='Estimate', barmode='group', color_discrete_sequence=ph.PALETTE)
        fig.add_hline(y=0, line_width=1, line_color='#9c9c9c')
        fig.update_layout(height=340, legend_title=None, xaxis_title=None, yaxis_title=unit if unit != 'K' else 'Thousands',
                          legend=dict(orientation='h', yanchor='top', y=-0.15, x=0), margin=dict(t=10, b=10, l=10, r=10),
                          bargap=0.25, bargroupgap=0.1)
        st.plotly_chart(fig, width='stretch', theme='streamlit')
    with right:
        f = (lambda v: '' if pd.isna(v) else f'{v:+,.0f}') if unit == 'K' else (lambda v: '' if pd.isna(v) else f'{v:.2f}')
        show = t.set_index('Period')[['first', 'second', 'third', 'latest', 'revision']].iloc[::-1]
        show.columns = ['First', '2nd', '3rd', 'Latest', 'Revision']
        st.dataframe(show.map(f), width='stretch', height=ph.table_height(len(show)))


def recession_risk():
    st.markdown('#### Recession probability (12 months ahead)')
    rec, now = ph.load_nowcasts()
    if rec.empty:
        return
    today = pd.Timestamp.today().normalize()
    st.caption("The NY Fed's yield-curve model, as they publish it: the chance of an NBER recession in each month, from the "
               '10-year minus 3-month Treasury spread 12 months earlier (so the line runs a year past today). It rose ahead of '
               'past recessions (to 26-41% before the last four) and also in 2022-24, when no recession followed.')
    show = rec[(rec.index >= start)]
    left, right = st.columns([3, 2], vertical_alignment='center')
    with left:
        long = show[['nyfed']].rename(columns={'nyfed': 'NY Fed recession probability'})
        long = long.reset_index().melt(id_vars='date', var_name='label', value_name='value').dropna()
        fig = ph.line_chart(long, show.index.min(), show.index.max(), '% chance', height=360, events=EV)
        fig.add_vline(x=today, line_dash='dot', line_color='#9c9c9c', annotation_text='today', annotation_position='top left')
        fig.update_layout(margin=dict(t=60 if EV else 30))
        st.plotly_chart(fig, width='stretch', theme='streamlit')
    with right:
        rows = {}
        for name, when in [('Now', today), ('In 6 months', today + pd.DateOffset(months=6)), ('In 11 months', today + pd.DateOffset(months=11))]:
            r = rec.dropna(subset=['nyfed'])
            r = r[r.index <= when].iloc[-1]
            rows[f'{name} ({r.name:%b %Y})'] = {'Probability': r['nyfed']}
        t = pd.DataFrame(rows).T.round(0)
        t.index.name = 'Recession in'
        st.dataframe(t, width='stretch', column_config={'Probability': st.column_config.NumberColumn(format='%.0f%%')})


def inflation_nowcast():
    rec, now = ph.load_nowcasts()
    if not now or not now.get('inflation'):
        return
    st.markdown('#### Inflation nowcast (Cleveland Fed)')
    t = pd.DataFrame(now['inflation'])
    st.caption(f"The Cleveland Fed's daily estimates for months not yet released, from oil and gasoline prices and recent "
               f"inflation (updated {pd.Timestamp(t['updated'].max()):%b %d}). Their CPI is not seasonally adjusted year over year, "
               'so it can differ from the YoY figures above by a tenth or so.')
    t['Month'] = pd.to_datetime(t['target_month']).dt.strftime('%b %Y')
    show = t.pivot_table(index='measure', columns=['Month', 'kind'], values='nowcast', sort=False)
    show = show.reindex(['CPI', 'Core CPI', 'PCE', 'Core PCE'])
    show.columns = [f'{m} {k} %' for m, k in show.columns]
    show.index.name = 'Measure'
    st.dataframe(show.style.format('{:.2f}', na_rep='–'), width='stretch')  # blank = month already released


def yield_curve():
    st.markdown('#### Treasury yield curve')
    st.caption('Yield by maturity today vs 3 months, 1 year and 2 years ago. An upward slope is normal; '
               'an inverted (downward) curve has historically signalled recessions.')
    tenors = {'DGS1MO': '1m', 'DGS3MO': '3m', 'DGS6MO': '6m', 'DGS1': '1y', 'DGS2': '2y', 'DGS3': '3y', 'DGS5': '5y',
              'DGS7': '7y', 'DGS10': '10y', 'DGS20': '20y', 'DGS30': '30y'}
    df = ph.load_data()
    curve = df[df['series_id'].isin(tenors)].pivot_table(index='date', columns='series_id', values='value')[list(tenors)].dropna()
    rows = {}
    for name, back in [('Today', None), ('3 months ago', pd.DateOffset(months=3)), ('1 year ago', pd.DateOffset(years=1)),
                       ('2 years ago', pd.DateOffset(years=2))]:
        r = curve.iloc[-1] if back is None else curve.loc[:curve.index[-1] - back].iloc[-1]
        rows[f'{name} ({r.name:%b %d, %Y})'] = r.rename(index=tenors)
    t = pd.DataFrame(rows)
    left, right = st.columns([3, 2], vertical_alignment='center')
    with left:
        long = t.reset_index(names='Maturity').melt(id_vars='Maturity', var_name='When', value_name='Yield')
        fig = px.line(long, x='Maturity', y='Yield', color='When', markers=True, color_discrete_sequence=ph.PALETTE)
        fig.update_layout(height=360, legend_title=None, yaxis_title='%', xaxis_title=None, hovermode='x unified',
                          legend=dict(orientation='h', yanchor='top', y=-0.1, x=0), margin=dict(t=10, b=10, l=10, r=10))
        st.plotly_chart(fig, width='stretch', theme='streamlit')
    with right:
        show = t.copy()
        show.columns = [c.split(' (')[0] for c in show.columns]
        show['Chg. 1y (pp)'] = show['Today'] - show['1 year ago']
        show.index.name = 'Maturity'
        st.dataframe(show[['Today', '3 months ago', '1 year ago', 'Chg. 1y (pp)']].round(2), width='stretch',
                     height=ph.table_height(len(show)))  # tall enough to show every maturity without scrolling


def sectors():
    st.markdown('#### Sector performance')
    st.caption('S&P 500 sector ETFs (plus homebuilders): return over the selected period.')
    df = ph.load_data()
    sec = df[df['category'] == 'Markets - Sectors (ETFs)']
    ret = eh.transform(sec, 'index', start, end).sort_values('date').groupby('label').tail(1)
    ret['Return'] = ret['value'] - 100
    ret['Sector'] = ret['label'].str.replace('Sector: ', '')
    ret = ret.sort_values('Return')
    left, right = st.columns([3, 2], vertical_alignment='center')
    with left:
        fig = px.bar(ret, x='Return', y='Sector', orientation='h', text=ret['Return'].map(lambda v: f'{v:+.1f}%'))
        fig.update_traces(marker_color=ph.sign_colors(ret['Return']), textposition='outside', cliponaxis=False,
                          hovertemplate='%{y}: %{x:+.1f}%<extra></extra>')
        fig.add_vline(x=0, line_width=1, line_color='#9c9c9c')
        fig.update_layout(height=420, xaxis_title=f'Return, {span} (%)', yaxis_title=None,
                          margin=dict(t=10, b=10, l=10, r=50))
        st.plotly_chart(fig, width='stretch', theme='streamlit')
    with right:
        ids = ret.drop_duplicates('series_id').iloc[::-1]  # same order as the chart, best first
        ph.returns_table([(r.series_id, 'levels', r.Sector) for r in ids.itertuples()])


def stocks():
    st.markdown('#### Stocks')
    st.caption('Pick any of the tracked stocks to compare (indexed to 100 at the start of the selected period).')
    info = ph.series_info()
    names = info[info['category'] == 'Markets - Stocks']['label']
    default = [sid for sid in ['NVDA', 'AMZN', 'WMT', 'SHOP', 'EBAY'] if sid in names.index]
    picked = st.multiselect('Stocks', list(names.index), default=default, format_func=lambda s: names[s],
                            label_visibility='collapsed')
    if picked:
        ph.panel('', None, [(s, 'index', names[s].split(' · ')[0]) for s in picked], '{:.1f}', start, end, 'Index (start = 100)',
                 table='returns', events=EV)


def market_moves():
    st.markdown('#### Market moves')
    st.caption('Price change over each horizon, to the latest close. Pick the horizon for the chart; the table has all of them.')
    t = ph.returns_frame([(sid, 'levels', name) for sid, name in MARKET_MOVES]).set_index('Series')
    if t.empty:
        return
    horizon = st.segmented_control('Horizon', [h for h, _ in ph.HORIZONS], default='1M', key='moves_h',
                                   label_visibility='collapsed') or '1M'
    left, right = st.columns([3, 2], vertical_alignment='center')
    with left:
        bars = t[horizon].dropna().sort_values().reset_index()
        fig = px.bar(bars, x=horizon, y='Series', orientation='h', text=bars[horizon].map(lambda v: f'{v + 0:+.1f}%'))
        fig.update_traces(marker_color=ph.sign_colors(bars[horizon]), textposition='outside', cliponaxis=False,
                          hovertemplate='%{y}: %{x:+.1f}%<extra></extra>')
        fig.add_vline(x=0, line_width=1, line_color='#9c9c9c')
        fig.update_layout(height=380, xaxis_title=f'Change, {horizon} (%)', yaxis_title=None,
                          margin=dict(t=10, b=10, l=10, r=40))
        st.plotly_chart(fig, width='stretch', theme='streamlit')
    with right:
        ph.returns_table([(sid, 'levels', name) for sid, name in MARKET_MOVES])


ERAS = [('2001-2007', '2000-12-01', '2007-12-31'), ('2008-2019', '2008-01-01', '2019-12-31'),
        ('2020-2021', '2020-01-01', '2021-12-31'), ('2022-now', '2022-01-01', '2100-01-01')]


def scatter_panel(title, caption, x, y, x_title, y_title, ref_x=None):
    """Monthly scatter of two series (x and y are (series_id, transform)), coloured by era and joined in time
    order, with the latest month marked. Table: latest, a year ago, the 2022 peak of y, and the 2019 average."""
    st.markdown(f'#### {title}')
    st.caption(caption)
    xs, ys = ph.get(*x).set_index('date')['value'], ph.get(*y).set_index('date')['value']
    d = pd.DataFrame({'x': xs, 'y': ys}).dropna()
    d = d[d.index >= '2000-12-01']
    if d.empty:
        return
    left, right = st.columns([3, 2], vertical_alignment='center')
    with left:
        fig = go.Figure()
        for (era, a, b), color in zip(ERAS, ph.PALETTE):
            g = d[(d.index >= a) & (d.index <= b)]
            fig.add_trace(go.Scatter(x=g['x'], y=g['y'], name=era, mode='lines+markers', customdata=g.index.strftime('%b %Y'),
                                     line=dict(color=color, width=1), marker=dict(color=color, size=7, opacity=0.8),
                                     hovertemplate='%{customdata}<br>' + x_title + ': %{x:.2f}<br>' + y_title + ': %{y:.2f}<extra></extra>'))
        last = d.iloc[-1]
        fig.add_trace(go.Scatter(x=[last['x']], y=[last['y']], mode='markers+text', name='Latest', showlegend=False,
                                 marker=dict(size=14, color='rgba(0,0,0,0)', line=dict(width=2, color='#9c9c9c')),
                                 text=[f'{d.index[-1]:%b %Y}'], textposition='top right', hoverinfo='skip'))
        if ref_x is not None:
            fig.add_vline(x=ref_x, line_dash='dot', line_color='#9c9c9c')
        fig.update_layout(height=420, xaxis_title=x_title, yaxis_title=y_title, legend_title=None,
                          legend=dict(orientation='h', yanchor='top', y=-0.15, x=0), margin=dict(t=10, b=10, l=10, r=10))
        st.plotly_chart(fig, width='stretch', theme='streamlit')
    with right:
        peak = d[d.index.year == 2022]['y'].idxmax() if (d.index.year == 2022).any() else None
        rows = {f'Latest ({d.index[-1]:%b %Y})': d.iloc[-1], f'A year ago ({d.index[-1] - pd.DateOffset(years=1):%b %Y})':
                d.asof(d.index[-1] - pd.DateOffset(years=1))}
        if peak is not None:
            rows[f'2022 peak ({peak:%b %Y})'] = d.loc[peak]
        rows['2019 average'] = d[d.index.year == 2019].mean()
        rows['2001-2019 average'] = d[d.index.year <= 2019].mean()
        t = pd.DataFrame(rows).T.rename(columns={'x': x_title, 'y': y_title}).round(2).reset_index(names='When')
        st.dataframe(t, hide_index=True, width='stretch', column_config={'When': st.column_config.TextColumn(width='medium')})


def beveridge():
    scatter_panel(
        'Beveridge curve', 'Job openings vs unemployment, monthly since 2000. Moving down and to the left along the '
        'curve means employers post fewer jobs before they cut workers; a curve that sits further out means worse '
        'matching of workers to jobs. In 2022 Figura & Waller (FEDS Notes) argued the curve was steep enough for '
        'openings to fall a lot with little rise in unemployment (a soft landing); Blanchard, Domash & Summers (PIIE) '
        'expected a costlier path. Compare where the 2022-now path has gone.',
        ('UNRATE', 'levels'), ('JTSJOR', 'levels'), 'Unemployment rate (%)', 'Job openings rate (%)')


def vu_phillips():
    pick = st.segmented_control('Phillips curve measure', ['Wage growth', 'Core PCE inflation'], default='Wage growth',
                                key='phillips_y', label_visibility='collapsed') or 'Wage growth'
    y = ('FRBATLWGT3MMAUMHWGO', 'levels') if pick == 'Wage growth' else ('PCEPILFE', 'yoy')
    scatter_panel(
        f'Phillips curve: {pick.lower()} vs labor tightness (V/U)',
        'The modern Phillips curve uses job openings per unemployed person as the measure of slack (Ball, Leigh & '
        'Mishra 2022; Bernanke & Blanchard 2023). Benigno & Eggertsson (2023) find it is non-linear: once V/U '
        'passes about 1 (dotted line), wages and prices respond much more to tightness. Wage growth is the Atlanta '
        'Fed tracker (3-month average); inflation is core PCE year over year.',
        ('VU_RATIO', 'levels'), y, 'Openings per unemployed (V/U)',
        'Wage growth (%)' if pick == 'Wage growth' else 'Core PCE inflation (%)', ref_x=1)


def quits_wages():
    scatter_panel(
        'Quits and wage growth', 'People who quit mostly move to another job, and switching jobs is where the biggest '
        'raises come from, so the quits rate tracks (and tends to lead) wage growth (Faberman & Justiniano 2015, '
        'Chicago Fed; Moscarini & Postel-Vinay 2023 on the job ladder). Wage growth is the Atlanta Fed tracker.',
        ('JTSQUR', 'levels'), ('FRBATLWGT3MMAUMHWGO', 'levels'), 'Quits rate (%)', 'Wage growth (%)')


def mix_panel(which, title, caption, since):
    """Sector shares as 100% stacked bars (annual averages) + a table of shares now vs 10 and 20 years ago."""
    st.markdown(f'#### {title}')
    st.caption(caption)
    shares = eh.mix_shares(ph.load_data(), MIX_GROUPS, which)
    if shares.empty:
        st.caption('No data yet: run `python refresh.py`.')
        return
    recent = shares[shares.index.year >= since]
    yearly = recent.groupby(recent.index.year).mean()
    colors = dict(zip(MIX_GROUPS, ph.PALETTE[:8] + ['#9c9c9c']))  # government in grey
    left, right = st.columns([3, 2], vertical_alignment='center')
    with left:
        long = yearly.reset_index(names='Year').melt(id_vars='Year', var_name='Sector', value_name='Share')
        fig = px.bar(long, x='Year', y='Share', color='Sector', color_discrete_map=colors,
                     category_orders={'Sector': list(MIX_GROUPS)})
        fig.update_traces(hovertemplate='%{x}: %{y:.1f}%<extra>%{fullData.name}</extra>', marker_line_width=0)
        fig.update_layout(height=440, barmode='stack', bargap=0.15, yaxis_title='% of total', xaxis_title=None,
                          yaxis_range=[0, 100], legend_title=None, legend=dict(orientation='h', yanchor='top', y=-0.08, x=0),
                          margin=dict(t=10, b=10, l=10, r=10))
        st.plotly_chart(fig, width='stretch', theme='streamlit')
    with right:
        t, d = eh.mix_table(shares)
        t = t[['Share now %', 'Chg. 10 yrs (pp)', 'Chg. 20 yrs (pp)']].round(1).replace(-0.0, 0.0)
        t.index.name = 'Sector'
        st.dataframe(t, width='stretch', height=ph.table_height(len(t)),
                     column_config={'Sector': st.column_config.TextColumn(width='medium'),
                                    'Share now %': st.column_config.ProgressColumn(
                                        f'Share, {ph.period(d, "Q" if which == 0 else "M")}', min_value=0, max_value=25,
                                        format='%.1f%%', width='small'),
                                    'Chg. 10 yrs (pp)': st.column_config.NumberColumn('10y chg.', format='%+.1f', width='small',
                                                                                      help='Change in share over 10 years, pp'),
                                    'Chg. 20 yrs (pp)': st.column_config.NumberColumn('20y chg.', format='%+.1f', width='small',
                                                                                      help='Change in share over 20 years, pp')})
        st.caption('Changes are in percentage points of the total.')


def gdp_mix():
    mix_panel(0, 'What the economy makes: GDP by industry',
              'Each sector\'s share of GDP (value added, BEA), as yearly averages; the latest year is the average so '
              'far. BEA\'s quarterly industry data start in 2005. Shares move slowly, so the table has the change over '
              '10 and 20 years.', since=2005)


def jobs_mix():
    mix_panel(1, 'Where people work: jobs by sector',
              'Each sector\'s share of nonfarm payroll jobs (BLS), as yearly averages since 1990; the latest year is the '
              'average so far. Sectors match the GDP chart above (payrolls put utilities in trade & transportation '
              'and leave out farm jobs; farms are in the GDP group).', since=1990)
    with st.container(border=True):
        st.markdown('**What\'s in each sector**')
        colors = dict(zip(MIX_GROUPS, ph.PALETTE[:8] + ['#9c9c9c']))
        cols = st.columns(3)
        for i, (name, note) in enumerate(SECTOR_NOTES.items()):
            with cols[i % 3]:
                st.markdown(f"<span style='color:{colors[name]}'>■</span> **{name}**: {note}", unsafe_allow_html=True)


STATE_MEASURES = {'Unemployment %': ('Unemployment rate (%)', 'seq'), 'Unemp. chg. 1y (pp)': ('Change in unemployment over a year (pp)', 'div_bad'),
                  'Job growth % YoY': ('Payroll job growth, % YoY', 'div'), 'Home prices % YoY': ('Home prices (FHFA), % YoY', 'div')}


def state_map():
    st.markdown('#### States at a glance')
    st.caption('Pick a measure for the map; the table has all four for every state, sorted by the one picked. Unemployment '
               'and jobs are monthly (BLS); home prices are quarterly (FHFA all-transactions index).')
    t = eh.state_table(ph.load_data())
    if t.empty:
        st.caption('No state data yet: run `python refresh.py`.')
        return
    measure = st.segmented_control('Measure', list(STATE_MEASURES), default='Unemployment %', key='state_measure',
                                   label_visibility='collapsed') or 'Unemployment %'
    title, scale = STATE_MEASURES[measure]
    left, right = st.columns([3, 2], vertical_alignment='center')
    with left:
        if scale == 'seq':
            colors, mid = [[0, '#dbe9fb'], [1, '#0b4a8f']], None
        else:  # diverging around zero: blue = good, orange = bad
            good_up = scale == 'div'
            colors, mid = [[0, '#e76624' if good_up else '#338ced'], [0.5, '#9c9c9c'], [1, '#338ced' if good_up else '#e76624']], 0
        fig = px.choropleth(t, locations='code', locationmode='USA-states', scope='usa', color=measure, hover_name='State',
                            color_continuous_scale=colors, color_continuous_midpoint=mid,
                            hover_data={'code': False, measure: ':.1f'})
        fig.update_layout(height=430, margin=dict(t=10, b=10, l=10, r=10), coloraxis_colorbar=dict(title=None, thickness=12),
                          geo=dict(bgcolor='rgba(0,0,0,0)', lakecolor='rgba(0,0,0,0)', showlakes=False))
        fig.update_traces(marker_line_color='#1a1a1a', marker_line_width=0.5)
        #home states: a gold outline, plus a star on DC (too small to see on the map otherwise)
        home = t[t['code'].isin(HOME_STATES)]
        fig.add_trace(go.Choropleth(locations=home['code'], locationmode='USA-states', z=[0] * len(home), showscale=False,
                                    colorscale=[[0, 'rgba(0,0,0,0)'], [1, 'rgba(0,0,0,0)']], hoverinfo='skip',
                                    marker_line_color='#f2c14e', marker_line_width=2.5))
        fig.add_trace(go.Scattergeo(lon=[-77.03], lat=[38.9], mode='markers+text', text=['DC'], textposition='middle right',
                                    marker=dict(symbol='star', size=13, color='#f2c14e', line=dict(width=1, color='#1a1a1a')),
                                    textfont=dict(color='#f2c14e', size=11), hoverinfo='skip', showlegend=False))
        st.plotly_chart(fig, width='stretch', theme='streamlit')
        st.caption(f"{title}, {t['As of'].max():%B %Y}. ⭐ Gold outline: Maryland and DC.")
    with right:
        t = t.assign(State=[('⭐ ' if c in HOME_STATES else '') + n for c, n in zip(t['code'], t['State'])])
        t = t.sort_values(measure, ascending=False)
        t = pd.concat([t[t['code'].isin(HOME_STATES)], t[~t['code'].isin(HOME_STATES)]])  # home states pinned on top
        show = t.set_index('State').drop(columns=['code', 'As of']).round(1)
        short = {'Unemployment %': ('Unemp. %', '{:.1f}'), 'Unemp. chg. 1y (pp)': ('1y chg.', '{:+.1f}'),
                 'Job growth % YoY': ('Jobs YoY', '{:+.1f}'), 'Home prices % YoY': ('Homes YoY', '{:+.1f}')}
        styled = ph.shade(show.style.format({c: f for c, (_, f) in short.items()}, na_rep='–'),
                          {'Unemp. chg. 1y (pp)': 'down', 'Job growth % YoY': 'up', 'Home prices % YoY': 'up'})
        styled = styled.apply(lambda r: ['font-weight: 700' if r.name.startswith('⭐') else ''] * len(r), axis=1)
        st.dataframe(styled, width='stretch', height=430,
                     column_config={c: st.column_config.NumberColumn(n, help=c) for c, (n, _) in short.items()})
        st.caption('Shading: blue = better than a year ago, orange = worse (darker = bigger move).')


def metro_homes():
    st.markdown('#### Home prices by metro (Zillow)')
    st.caption('Typical home value growth over the past year in the 35 largest metros (mid-tier homes, seasonally adjusted).')
    t = eh.metro_table(ph.load_data())
    if t.empty:
        return
    t = t[t['Metro'] != 'United States']
    us = eh.latest(ph.load_data(), 'ZHVI_United_States', 'yoy')[1]
    left, right = st.columns([3, 2], vertical_alignment='center')
    with left:
        bars = t.sort_values('YoY %')
        fig = px.bar(bars, x='YoY %', y='Metro', orientation='h', text=bars['YoY %'].map(lambda v: f'{v:+.1f}%'))
        colors = ['#f2c14e' if m in HOME_METROS else c for m, c in zip(bars['Metro'], ph.sign_colors(bars['YoY %']))]
        fig.update_traces(marker_color=colors, textposition='outside', cliponaxis=False,
                          hovertemplate='%{y}: %{x:+.1f}%<extra></extra>')
        fig.update_yaxes(ticktext=[('⭐ ' if m in HOME_METROS else '') + m for m in bars['Metro']], tickvals=bars['Metro'])
        fig.add_vline(x=us, line_dash='dot', line_color='#9c9c9c', annotation_text=f'U.S. {us:+.1f}%', annotation_position='top')
        fig.update_layout(height=760, xaxis_title=f"Home values, % YoY ({t['As of'].max():%b %Y})", yaxis_title=None,
                          margin=dict(t=30, b=10, l=10, r=50))
        st.plotly_chart(fig, width='stretch', theme='streamlit')
    with right:
        t = t.assign(Metro=[('⭐ ' if m in HOME_METROS else '') + m for m in t['Metro']])
        show = t.set_index('Metro')[['YoY %', '3-mo ann. %', 'Typical home $K']].round(1)
        styled = ph.shade(show.style.format({'YoY %': '{:+.1f}', '3-mo ann. %': '{:+.1f}', 'Typical home $K': '${:,.0f}K'}),
                          {'YoY %': 'up', '3-mo ann. %': 'up'})
        styled = styled.apply(lambda r: ['font-weight: 700' if r.name.startswith('⭐') else ''] * len(r), axis=1)
        st.dataframe(styled, width='stretch', height=760)


def global_snapshot():
    st.markdown('#### Global snapshot')
    st.caption('Latest readings for each economy. Real policy rate = policy rate minus inflation (above zero = restrictive '
               'by this simple measure). Currency: its move against the dollar this year (up = stronger than the dollar). '
               'Blank = no current data on FRED or the BIS.')
    t = eh.country_table(ph.load_data(), COUNTRIES)
    signed = [c for c in t.columns if 'YTD' in c or 'GDP' in c or 'Real' in c]
    styled = t.style.format({c: ('{:+.1f}' if c in signed else '{:.1f}') for c in t.columns}, na_rep='–')
    styled = ph.shade(styled, {c: 'up' for c in t.columns if 'GDP' in c or 'Stocks' in c})
    st.dataframe(styled, width='stretch', height=ph.table_height(len(t)))
    st.caption('Shading: blue = stronger growth or stock gains, orange = contraction or losses.')
    left, right = st.columns([3, 2], vertical_alignment='center')
    with left:
        long = t[['Inflation %', 'Policy rate %']].reset_index().melt(id_vars='Economy', var_name='Measure', value_name='Value')
        fig = px.bar(long, x='Economy', y='Value', color='Measure', barmode='group', color_discrete_sequence=ph.PALETTE,
                     text=long['Value'].map(lambda v: '' if pd.isna(v) else f'{v:.1f}'))
        fig.update_traces(textposition='outside', cliponaxis=False)
        fig.add_hline(y=2, line_dash='dot', line_color='#9c9c9c', annotation_text='2%', annotation_position='top left')
        fig.update_layout(height=380, yaxis_title='%', xaxis_title=None, legend_title=None,
                          legend=dict(orientation='h', yanchor='top', y=-0.12, x=0), margin=dict(t=20, b=10, l=10, r=10))
        st.plotly_chart(fig, width='stretch', theme='streamlit')
    with right:
        real = t['Real policy rate %'].dropna().sort_values()
        st.markdown('**Real policy rates** (policy rate minus inflation)')
        for name, v in real.items():
            st.markdown(f"{name}: **{v:+.1f} pp** {'· restrictive' if v > 0.5 else '· loose' if v < -0.5 else '· about neutral'}")
        st.caption('A rough read of stance; it ignores where each neutral rate sits.')


def company_logos(tickers):
    """{ticker: (name, logo url, SEC filings link)} from companies.csv."""
    _, comp = ph.load_financials()
    comp = comp.set_index('ticker')
    return {t: (comp.at[t, 'name'], ph.logo(comp.at[t, 'domain']), co.FILINGS_URL.format(cik=comp.at[t, 'cik']))
            for t in tickers if t in comp.index}


def hyperscaler_capex():
    st.markdown('#### Hyperscaler capex: the AI build-out')
    fin, comp = ph.load_financials()
    hyper = [t for t, g in zip(comp['ticker'], comp['groups']) if 'Hyperscaler' in g]
    if fin.empty or not hyper:
        st.caption('No company data yet: run `python refresh.py`.')
        return
    names = company_logos(hyper)
    tot = ph.get('CO_HYPERSCALERS_CAPEX').set_index('date')['value']
    gdp = ph.get('GDP').set_index('date')['value']
    last, d = tot.iloc[-1], tot.index[-1]
    yoy = (last / tot.asof(d - pd.DateOffset(years=1)) - 1) * 100
    share = last * 4 / gdp.asof(d) * 100 if len(gdp) else float('nan')
    st.caption(f"Quarterly capital spending (cash paid for property and equipment, mostly data centers, servers and chips) "
               f"by {', '.join(n for n, *_ in names.values())}, from their SEC filings, by calendar quarter. "
               f"Latest ({pd.Period(d, 'Q')}): **${last:,.0f}B**, {yoy:+.0f}% from a year earlier; at an annual rate that is about "
               f"**{share:.1f}% of U.S. GDP** (though some of it is spent abroad). Grey line = the total.")
    left, right = st.columns([3, 2], vertical_alignment='center')
    with left:
        series = [('CO_HYPERSCALERS_CAPEX', 'levels', 'Total')] + [(f'CO_{t}_CAPEX', 'levels', names[t][0]) for t in hyper]
        lo = max(start, pd.Timestamp('2018-01-01'))
        df = pd.concat([ph.get_window(sid, how, lo, end).assign(label=n) for sid, how, n in series])
        fig = ph.line_chart(df, lo, end, '$ billions per quarter', kind='stack', f='${:,.1f}B')
        st.plotly_chart(fig, width='stretch', theme='streamlit')
    with right:
        sc = co.scorecard(fin, hyper).set_index('ticker')
        t = pd.DataFrame({'Logo': [names[x][1] for x in sc.index], 'Company': [names[x][0] for x in sc.index],
                          'Capex $B': sc['Capex $B'], 'YoY %': sc['Capex YoY %'], '% of revenue': sc['Capex / revenue %']})
        t = t.sort_values('Capex $B', ascending=False)
        st.dataframe(ph.shade(t.style.format({'Capex $B': '{:,.1f}', 'YoY %': '{:+.0f}', '% of revenue': '{:.0f}'}, na_rep='–'),
                              {'YoY %': 'up'}),
                     hide_index=True, width='stretch', height=ph.table_height(len(t)),
                     column_config={'Logo': st.column_config.ImageColumn('', width='small')})
        st.caption(f"Latest quarter ({sc['Quarter'].max()}). Capex as % of revenue shows how much of each dollar of sales "
                   "is going back into the build-out.")


ANT_IPO = (pd.Timestamp('2026-11-19'), 83.0)  # Nasdaq listing date and IPO price


def anthropic():
    """Anthropic since its Nov 2026 IPO: price vs the IPO price, plus its SEC results once it files a 10-Q."""
    st.markdown('#### Anthropic (ANT) since its IPO')
    if 'ANT' not in ph.series_info().index or ph.get('ANT').empty:
        st.caption('No ANT prices yet: run `python refresh.py`.')
        return
    ipo_date, ipo_px = ANT_IPO
    px_ = ph.get('ANT')
    last, d = px_['value'].iloc[-1], px_['date'].iloc[-1]
    fin, comp = ph.load_financials()
    has_fin = not fin.empty and (fin['ticker'] == 'ANT').any()
    st.caption(f"Listed on Nasdaq on Nov 19, 2026 at ${ipo_px:.0f} a share, raising about $81B, the largest IPO on record. "
               f"Latest close ${last:,.2f} ({(last / ipo_px - 1) * 100:+.0f}% vs the IPO price). "
               + ('Results below are from its 10-Q/10-K filings, standardized like the other companies.' if has_fin else
                  'No quarterly results filed yet (its first 10-Q is due in early 2027); revenue, margins, EPS, P/E and market cap '
                  'will appear here, in the Big Tech scorecard and on the Companies page automatically once it files.'))
    left, right = st.columns([3, 2], vertical_alignment='center')
    with left:
        df = px_[px_['date'] >= ipo_date].assign(label='Anthropic (ANT)')
        fig = ph.line_chart(df, ipo_date - pd.Timedelta(days=1), d + pd.Timedelta(days=1), '$ per share',
                            ref={f'IPO price ${ipo_px:.0f}': ipo_px})
        st.plotly_chart(fig, width='stretch', theme='streamlit')
    with right:
        r = ph.returns('ANT') or {}
        rows = [('Latest close', f'${last:,.2f}'), ('vs IPO price', f'{(last / ipo_px - 1) * 100:+.1f}%'),
                ('Since-IPO high', f"${px_.loc[px_['date'] >= ipo_date, 'value'].max():,.2f}"),
                ('Since-IPO low', f"${px_.loc[px_['date'] >= ipo_date, 'value'].min():,.2f}")]
        rows += [(k, f'{r[k]:+.1f}%') for k in ['1D', '1W', '1M'] if pd.notna(r.get(k))]
        if has_fin:
            s = co.scorecard(fin, ['ANT']).iloc[0]
            for label, col, f in [('Quarter', 'Quarter', '{}'), ('Revenue $B', 'Revenue $B', '{:,.1f}'),
                                  ('Rev. YoY %', 'Rev. YoY %', '{:+.1f}'), ('Op. margin %', 'Op. margin %', '{:.1f}'),
                                  ('EPS (TTM) $', 'EPS (TTM) $', '{:.2f}'), ('Mkt cap $B', 'Mkt cap $B', '{:,.0f}'),
                                  ('P/E (TTM)', 'P/E (TTM)', '{:.1f}')]:
                if pd.notna(s.get(col)):
                    rows.append((label, f.format(s[col])))
        st.dataframe(pd.DataFrame(rows, columns=['', f'As of {d:%b %d}']), hide_index=True, width='stretch',
                     height=ph.table_height(len(rows)))


def company_panel(key):
    """Scorecard for one group in companies.csv: growth and margin charts, then a table with logos."""
    group = COMPANY_PANELS[key]
    fin, comp = ph.load_financials()
    tickers = [t for t, g in zip(comp['ticker'], comp['groups']) if group in g]
    st.markdown(f'#### {group} scorecard')
    if fin.empty or not tickers:
        st.caption('No company data yet: run `python refresh.py`.')
        return
    names = company_logos(tickers)
    sc = co.scorecard(fin, tickers)
    sc['Company'] = sc['ticker'].map(lambda x: names[x][0])
    st.caption(f'Latest reported quarter for each company, from their 10-Q/10-K filings, standardized the same way '
               f'(see the Companies page to query every quarter). Revenue growth and operating margin vs a year earlier; '
               f'free cash flow (operating cash flow minus capex) and EPS over the last four quarters; market cap and P/E at '
               f'the latest close. Add companies in companies.csv.')
    cols = st.columns(3)
    for col, metric, title, unit in [(cols[0], 'Rev. YoY %', 'Revenue growth, % YoY', '%'),
                                     (cols[1], 'Op. margin %', 'Operating margin, %', '%'),
                                     (cols[2], 'P/E (TTM)', 'P/E, trailing 12 months (x)', 'x')]:
        with col:
            bars = sc.dropna(subset=[metric]).sort_values(metric)
            # cap P/E bars at 100x so one outlier (e.g. Tesla) doesn't squash the rest; the label keeps the true value
            xs = bars[metric].clip(upper=100) if unit == 'x' else bars[metric]
            fig = px.bar(bars, x=xs, y='Company', orientation='h', text=bars[metric].map(lambda v: f'{v + 0:.1f}{unit}'))
            fig.update_traces(marker_color=ph.sign_colors(bars[metric]) if unit == '%' else '#9887ef', textposition='outside',
                              cliponaxis=False, customdata=bars[metric], hovertemplate='%{y}: %{customdata:.1f}' + unit + '<extra></extra>')
            fig.add_vline(x=0, line_width=1, line_color='#9c9c9c')
            fig.update_layout(height=40 + 34 * len(bars), xaxis_title=title, yaxis_title=None, margin=dict(t=10, b=10, l=10, r=50))
            st.plotly_chart(fig, width='stretch', theme='streamlit')
    info = ph.series_info()
    ytd = {x: (ph.returns(x) or {}).get('YTD') if x in info.index else None for x in sc['ticker']}
    t = pd.DataFrame({'Logo': sc['ticker'].map(lambda x: names[x][1]), 'Company': sc['Company'], 'Quarter': sc['Quarter'],
                      'Revenue $B': sc['Revenue $B'], 'Rev. YoY %': sc['Rev. YoY %'], 'Op. margin %': sc['Op. margin %'],
                      'Margin chg. (pp)': sc['Margin chg. (pp)'], 'EPS (TTM) $': sc['EPS (TTM) $'],
                      'FCF 4Q $B': sc['FCF 4Q $B'], 'Mkt cap $B': sc['Mkt cap $B'], 'P/E (TTM)': sc['P/E (TTM)'],
                      'P/S (TTM)': sc['P/S (TTM)'], 'Stock YTD %': pd.to_numeric(sc['ticker'].map(ytd), errors='coerce'),
                      'Filings': sc['ticker'].map(lambda x: names[x][2])}).sort_values('Revenue $B', ascending=False)
    fmts = {'Revenue $B': '{:,.1f}', 'Rev. YoY %': '{:+.1f}', 'Op. margin %': '{:.1f}', 'Margin chg. (pp)': '{:+.1f}',
            'EPS (TTM) $': '{:,.2f}', 'FCF 4Q $B': '{:,.1f}', 'Mkt cap $B': '{:,.0f}', 'P/E (TTM)': '{:.1f}',
            'P/S (TTM)': '{:.1f}', 'Stock YTD %': '{:+.1f}'}
    styled = ph.shade(t.style.format(fmts, na_rep='–'),
                      {'Rev. YoY %': 'up', 'Margin chg. (pp)': 'up', 'Stock YTD %': 'up'})
    #8 columns fit a laptop without scrolling; the rest one click away
    short = ['Logo', 'Company', 'Revenue $B', 'Rev. YoY %', 'Op. margin %', 'EPS (TTM) $', 'Mkt cap $B', 'P/E (TTM)', 'Stock YTD %']
    show_all = st.toggle('All columns (quarter, margin change, FCF, P/S, filings)', key=f'all_cols_{key}')
    st.dataframe(styled, hide_index=True, width='stretch', height=ph.table_height(len(t)),
                 column_order=None if show_all else short,
                 column_config={'Logo': st.column_config.ImageColumn('', width='small'),
                                'Filings': st.column_config.LinkColumn('Filings', display_text='SEC ↗', width='small'),
                                'Margin chg. (pp)': st.column_config.Column('Margin chg.', help='Operating margin vs a year earlier, pp'),
                                'P/E (TTM)': st.column_config.Column('P/E', help='Latest price / EPS over the last 4 reported quarters '
                                                                     '(blank when earnings are negative)'),
                                'P/S (TTM)': st.column_config.Column('P/S', help='Market cap / revenue over the last 4 quarters'),
                                'Mkt cap $B': st.column_config.Column('Mkt cap $B', help='Latest price x diluted shares')})
    st.caption('EPS and P/E are GAAP, as filed: one-off gains (e.g. on investment stakes) or charges can swing them, so a low '
               'P/E may reflect a one-time gain; check the quarters on the Companies page. '
               'Shading: blue = faster growth / wider margins / stock gains, orange = the reverse (darker = bigger). '
               'Calendar quarters: a fiscal quarter counts in the calendar quarter holding most of it.')


def productivity_eras():
    st.markdown('#### Productivity growth by era')
    st.caption('Average annual growth of output per hour (BLS, nonfarm business) and of utilization-adjusted TFP '
               '(SF Fed, Fernald) in each era. The 1996-2004 IT boom is the benchmark for what a general-purpose '
               'technology can do; Brynjolfsson, Rock & Syverson\'s "J-curve" says gains from AI may show up only after '
               'years of investment in it.')
    t = eh.productivity_eras(ph.load_data())
    if t.empty:
        return
    lp = ph.get('OPHNFB').set_index('date')['value']
    left, right = st.columns([3, 2], vertical_alignment='center')
    with left:
        long = t.melt(id_vars='Era', var_name='Measure', value_name='Growth')
        fig = px.bar(long, x='Era', y='Growth', color='Measure', barmode='group', color_discrete_sequence=ph.PALETTE,
                     text=long['Growth'].map(lambda v: f'{v:.1f}'))
        fig.update_traces(textposition='outside', cliponaxis=False)
        fig.update_layout(height=380, yaxis_title='% per year', xaxis_title=None, legend_title=None,
                          legend=dict(orientation='h', yanchor='top', y=-0.15, x=0), margin=dict(t=20, b=10, l=10, r=10))
        st.plotly_chart(fig, width='stretch', theme='streamlit')
    with right:
        st.dataframe(t.style.format({'Labor productivity %': '{:.2f}', 'TFP (util.-adj.) %': '{:.2f}'}, na_rep='–'),
                     hide_index=True, width='stretch', height=ph.table_height(len(t)))
        if len(lp) > 1:
            st.caption(f"Latest data: {pd.Period(lp.index[-1], 'Q')}. The current era is still short, so it moves a lot.")


CUSTOM = {'recession_risk': recession_risk, 'inflation_nowcast': inflation_nowcast, 'fed_watch': fed_watch, 'yield_curve': yield_curve, 'sectors': sectors, 'stocks': stocks,
          'market_moves': market_moves, 'beveridge': beveridge, 'vu_phillips': vu_phillips, 'quits_wages': quits_wages,
          'gdp_mix': gdp_mix, 'jobs_mix': jobs_mix, 'state_map': state_map, 'metro_homes': metro_homes,
          'global_snapshot': global_snapshot, 'hyperscaler_capex': hyperscaler_capex,
          'big_tech': lambda: company_panel('big_tech'), 'anthropic': anthropic, 'ecommerce_companies': lambda: company_panel('ecommerce_companies'),
          'productivity_eras': productivity_eras}

#series behind each custom panel, for its source line (stocks gets its own inside the panel)
_info = ph.series_info()
_cat = lambda c: list(_info.index[_info['category'] == c])
CUSTOM_SERIES = {
    'fed_watch': list(fw.SEP_SERIES), 'yield_curve': ['DGS1MO', 'DGS3MO', 'DGS6MO', 'DGS1', 'DGS2', 'DGS3', 'DGS5', 'DGS7', 'DGS10', 'DGS20', 'DGS30'],
    'sectors': _cat('Markets - Sectors (ETFs)'), 'market_moves': [sid for sid, _ in MARKET_MOVES], 'recession_risk': ['T10Y3M', 'USREC'],
    'inflation_nowcast': [], 'beveridge': ['UNRATE', 'JTSJOR'], 'vu_phillips': ['JTSJOL', 'UNEMPLOY', 'FRBATLWGT3MMAUMHWGO', 'PCEPILFE'],
    'quits_wages': ['JTSQUR', 'FRBATLWGT3MMAUMHWGO'], 'gdp_mix': [i for g in MIX_GROUPS.values() for i in g[0]],
    'jobs_mix': [i for g in MIX_GROUPS.values() for i in g[1]],
    'state_map': _cat('Regional - State Unemployment') + _cat('Regional - State Payrolls') + _cat('Regional - State Home Prices'),
    'metro_homes': ['ZHVI_United_States'], 'global_snapshot': [v for c in COUNTRIES.values() for v in c.values() if v and v != 'USD'],
    'hyperscaler_capex': ['CO_HYPERSCALERS_CAPEX', 'GDP'], 'big_tech': ['CO_AMZN_REVENUE'], 'anthropic': ['ANT'],
    'ecommerce_companies': ['CO_AMZN_REVENUE'], 'productivity_eras': ['OPHNFB', 'TFP_UTIL'],
}

# --- render the section --------------------------------------------------------------------------
#jump links for long sections: a small anchor before each panel, and a line of links to them
CUSTOM_TITLES = {'fed_watch': 'Fed watch', 'yield_curve': 'Yield curve', 'sectors': 'Sectors', 'stocks': 'Stocks',
                 'recession_risk': 'Recession probability', 'inflation_nowcast': 'Inflation nowcast', 'market_moves': 'Market moves',
                 'beveridge': 'Beveridge curve', 'vu_phillips': 'Phillips curve', 'quits_wages': 'Quits and wages',
                 'gdp_mix': 'GDP by industry', 'jobs_mix': 'Jobs by sector', 'state_map': 'State map', 'metro_homes': 'Metro home prices',
                 'global_snapshot': 'Global snapshot', 'hyperscaler_capex': 'Hyperscaler capex', 'big_tech': 'Big Tech scorecard', 'anthropic': 'Anthropic',
                 'ecommerce_companies': 'E-commerce scorecard', 'productivity_eras': 'Productivity by era'}
title_of = lambda item: (f"Revisions ({item.split(':')[1]})" if item.startswith('revisions:') else CUSTOM_TITLES.get(item, item)) \
    if isinstance(item, str) else item[0]
if len(DEEP_DIVE[section]) >= 5:
    st.caption('Jump to: ' + ' · '.join(f'[{title_of(it)}](#panel-{i})' for i, it in enumerate(DEEP_DIVE[section])))

for i, item in enumerate(DEEP_DIVE[section]):
    st.markdown(f"<div id='panel-{i}'></div>", unsafe_allow_html=True)
    if isinstance(item, str) and item.startswith('revisions:'):
        revisions(item.split(':')[1])
        ph.source_caption([item.split(':')[1]], panel='revisions')
    elif isinstance(item, str):
        CUSTOM[item]()
        if item != 'stocks':
            ph.source_caption(CUSTOM_SERIES.get(item, []), panel=item)
    else:
        title, caption, series, f, y_title, extra = item
        ph.panel(title, caption, series, f, start, end, y_title, events=EV, **extra)
    st.divider()
