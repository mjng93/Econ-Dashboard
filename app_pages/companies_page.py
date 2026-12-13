#companies page: the standardized SEC financials table (companies.py), to browse, chart and download.
#Add a company by adding a row to companies.csv; the next refresh pulls it.
import pandas as pd
import plotly.express as px
import streamlit as st

import companies as co
import page_helpers as ph

st.title('🏢 Companies')
st.caption('Quarterly financials from each company\'s 10-Q and 10-K filings (SEC EDGAR, XBRL), standardized so they '
           'compare: one definition per metric, single quarters (Q4 and cash-flow items derived from year-to-date '
           'figures), fiscal quarters mapped to calendar quarters, and restated figures replacing the originals. '
           'To add a company, add a row to companies.csv (ticker, name, SEC CIK, website, groups).')

fin, comp = ph.load_financials()
if fin.empty:
    st.info('No company data yet: run `python refresh.py`.')
    st.stop()

groups = sorted({g for gs in comp['groups'] for g in gs if g})
c1, c2, c3, c4 = st.columns([2, 4, 3, 2])
with c1:
    group = st.selectbox('Group', ['All'] + groups, index=(['All'] + groups).index('Big Tech') if 'Big Tech' in groups else 0)
pool = comp if group == 'All' else comp[comp['groups'].map(lambda gs: group in gs)]
with c2:
    picked = st.multiselect('Companies', list(pool['ticker']), default=list(pool['ticker']),
                            format_func=lambda t: f"{comp.set_index('ticker').at[t, 'name']} ({t})")
with c3:
    metrics = st.multiselect('Metrics', list(co.METRIC_NAMES), default=['revenue', 'operating_income', 'eps_diluted',
                                                                        'free_cash_flow', 'market_cap', 'pe_ttm'],
                             format_func=co.METRIC_NAMES.get)
with c4:
    since = st.selectbox('Since', ['2018', '2020', '2022', '2024', 'All'], index=1)
if not picked or not metrics:
    st.stop()

start = None if since == 'All' else since
wide = co.table(picked, metrics, start=start, fin=fin)
long = co.table(picked, metrics, start=start, wide=False, fin=fin)

tab_chart, tab_table, tab_detail = st.tabs(['Chart', 'Table', 'Detail (with sources)'])
with tab_chart:
    a, b = st.columns([2, 2])
    with a:
        m = st.selectbox('Metric to chart', metrics, format_func=co.METRIC_NAMES.get)
    with b:
        view = st.segmented_control('Show', ['$ per quarter', 'Trailing 4 quarters', '% YoY'], default='$ per quarter') \
            or '$ per quarter'
    d = long[long['metric'] == m].pivot_table(index='date', columns='name', values='value').sort_index()
    div, unit = co.display(m)
    point_in_time = m in co.VALUATION or m == 'diluted_shares'  # already trailing, or a level: no 4-quarter sum
    if view == 'Trailing 4 quarters' and not point_in_time:
        d = d.rolling(4).sum()
    elif view == '% YoY':
        d = (d / d.shift(4) - 1) * 100
    scale = 1 if view == '% YoY' else div
    d = (d / scale).reset_index().melt(id_vars='date', var_name='Company', value_name='Value').dropna()
    y = '% YoY' if view == '% YoY' else {'$B': '$ billions', '$': '$ per share' if 'eps' in m else '$',
                                          'M': 'Millions of shares', 'x': 'Ratio (x)', '%': '%'}[unit]
    fig = px.line(d, x='date', y='Value', color='Company', markers=True, color_discrete_sequence=ph.PALETTE)
    fig.update_layout(height=460, yaxis_title=y, xaxis_title=None, legend_title=None, hovermode='x unified',
                      legend=dict(orientation='h', yanchor='top', y=-0.1, x=0), margin=dict(t=10, b=10, l=10, r=10))
    st.plotly_chart(fig, width='stretch', theme='streamlit')
    if len(picked) > len(ph.PALETTE):
        st.caption(f'{len(picked)} companies: colors repeat past 8, so hover to tell lines apart or pick fewer.')

with tab_table:
    show = wide.copy()
    for c in metrics:
        if c in show:
            show[c] = show[c] / co.display(c)[0]
    show = show.rename(columns={c: f'{co.METRIC_NAMES[c]} {co.display(c)[1]}' for c in metrics})
    show = show.sort_values(['quarter', 'ticker'], ascending=[False, True])
    st.dataframe(show.style.format({c: '{:,.2f}' for c in show.columns if c not in ('ticker', 'name', 'quarter')}, na_rep='–'),
                 hide_index=True, width='stretch', height=520)
    st.download_button('Download CSV', show.to_csv(index=False), 'company_financials.csv', 'text/csv')

with tab_detail:
    st.caption('Every value with where it came from: the XBRL tag, the filing (form, date, accession number) and whether '
               'it was reported for the quarter or derived from year-to-date figures.')
    det = long.sort_values(['date', 'ticker', 'metric'], ascending=[False, True, True])
    det = det[['ticker', 'quarter', 'metric', 'value', 'unit', 'period_start', 'period_end', 'method', 'tag', 'form', 'filed', 'accn']]
    st.dataframe(det, hide_index=True, width='stretch', height=520,
                 column_config={'value': st.column_config.NumberColumn(format='%,.0f'),
                                'period_start': st.column_config.DateColumn(), 'period_end': st.column_config.DateColumn(),
                                'filed': st.column_config.DateColumn()})
    st.download_button('Download detail CSV', det.to_csv(index=False), 'company_financials_detail.csv', 'text/csv')

st.caption('Notes: EPS and share counts are adjusted for later stock splits; quarters with no reported EPS (most Q4s) use net '
           'income / diluted shares. Valuations use Yahoo closing prices (split-adjusted) at each quarter end, or the latest '
           'close for the current quarter, with the latest four reported quarters: market cap = price x diluted shares; '
           'P/E is blank when trailing earnings are negative. '
           'Where a company restated a quarter, the latest figure wins, so older quarters can mix pre- and post-restatement bases (e.g. eBay before and after the PayPal spin-off). '
           'In Python: `import companies as co; co.table(["AMZN", "MSFT"], ["revenue", "capex"], start="2022")`.')
