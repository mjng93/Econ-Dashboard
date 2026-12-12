#deep dive: one section at a time, each a stack of panels. A panel = chart (2/3 of the row) + headline
#table (1/3): latest, prior, a year ago and 10-year percentile. Panels follow what newsletters and
#Fed / Brookings research watch for each topic. Panel spec:
#   (title, caption, [(series_id, transform, short name), ...], number format, y-axis title, extras)
import pandas as pd
import plotly.express as px
import streamlit as st

import econ_helpers as eh
import page_helpers as ph
from sections import DEEP_DIVE

st.title('🔎 Deep Dive')

# --- controls -----------------------------------------------------------------------------------
c1, c2 = st.columns([3, 2])
with c1:
    section = st.segmented_control('Section', list(DEEP_DIVE), default='Growth', label_visibility='collapsed') or 'Growth'
with c2:
    span = st.segmented_control('Period', ['1Y', '2Y', '5Y', '10Y', 'Since 2000', 'Max'], default='5Y',
                                label_visibility='collapsed') or '5Y'
end = ph.load_data()['date'].max()
start = {'1Y': end - pd.DateOffset(years=1), '2Y': end - pd.DateOffset(years=2), '5Y': end - pd.DateOffset(years=5),
         '10Y': end - pd.DateOffset(years=10), 'Since 2000': pd.Timestamp('2000-01-01'), 'Max': pd.Timestamp('1947-01-01')}[span]
st.caption('Grey bands are NBER recessions. Tables: the latest reading, the one before, a year earlier, and where the '
           'latest ranks vs the last 10 years. ' + ph.data_pulled() + '.')

summary = ph.load_summary()
if summary and summary['sections'].get(section):
    ph.summary_box([summary['sections'][section]], summary)


# --- custom panels --------------------------------------------------------------------------------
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
                     height=36 * (len(show) + 1) + 4)  # tall enough to show every maturity without scrolling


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
        fig = px.bar(ret, x='Return', y='Sector', orientation='h', color='Return', color_continuous_scale=ph.DIVERGING,
                     color_continuous_midpoint=0)
        fig.update_layout(height=420, coloraxis_showscale=False, xaxis_title=f'Return, {span} (%)', yaxis_title=None,
                          margin=dict(t=10, b=10, l=10, r=10))
        st.plotly_chart(fig, width='stretch', theme='streamlit')
    with right:
        ytd = eh.transform(sec, 'ytd').sort_values('date').groupby('label').tail(1).set_index('label')['value']
        yoy = eh.transform(sec, 'yoy').sort_values('date').groupby('label').tail(1).set_index('label')['value']
        t = pd.DataFrame({'YTD %': ytd, '1-yr %': yoy}).round(1)
        t.index = t.index.str.replace('Sector: ', '')
        t.index.name = 'Sector'
        st.dataframe(t.sort_values('YTD %', ascending=False), width='stretch', height=36 * (len(t) + 1) + 4)


def stocks():
    st.markdown('#### Stocks')
    st.caption('Pick any of the tracked stocks to compare (indexed to 100 at the start of the selected period).')
    info = ph.series_info()
    names = info[info['category'] == 'Markets - Stocks']['label']
    default = [sid for sid in ['NVDA', 'AMZN', 'WMT', 'SHOP', 'EBAY'] if sid in names.index]
    picked = st.multiselect('Stocks', list(names.index), default=default, format_func=lambda s: names[s],
                            label_visibility='collapsed')
    if picked:
        ph.panel('', None, [(s, 'index', names[s]) for s in picked], '{:.1f}', start, end, 'Index (start = 100)')
        df = ph.load_data()
        tbl = []
        for s in picked:
            g = df[df['series_id'] == s]
            tbl.append({'Stock': names[s], 'Price': g.sort_values('date')['value'].iloc[-1],
                        'YTD %': eh.transform(g, 'ytd')['value'].iloc[-1], '1-yr %': eh.transform(g, 'yoy')['value'].iloc[-1]})
        st.dataframe(pd.DataFrame(tbl).round(1), hide_index=True, width='stretch',
                     column_config={'Price': st.column_config.NumberColumn(format='$%.2f')})


CUSTOM = {'yield_curve': yield_curve, 'sectors': sectors, 'stocks': stocks}

# --- render the section --------------------------------------------------------------------------
for item in DEEP_DIVE[section]:
    if isinstance(item, str):
        CUSTOM[item]()
    else:
        title, caption, series, f, y_title, extra = item
        ph.panel(title, caption, series, f, start, end, y_title, **extra)
    st.divider()
