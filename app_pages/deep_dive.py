#deep dive: one section at a time, each a stack of panels. A panel = chart (2/3 of the row) + headline
#table (1/3): latest, prior, a year ago and 10-year percentile. Panels follow what newsletters and
#Fed / Brookings research watch for each topic. Panel spec:
#   (title, caption, [(series_id, transform, short name), ...], number format, y-axis title, extras)
import pandas as pd
import plotly.express as px
import streamlit as st

import econ_helpers as eh
import page_helpers as ph

st.title('🔎 Deep Dive')

PCT = '{:.1f}%'
SECTIONS = {
    'Growth': [
        ('Real GDP growth', 'Quarterly growth at an annual rate (the headline number), with the Atlanta Fed GDPNow '
         'estimate for the quarter in progress.',
         [('A191RL1Q225SBEA', 'levels', 'Real GDP (QoQ ann.)'), ('GDPNOW', 'levels', 'GDPNow'), ('GDPC1', 'yoy', 'Real GDP (YoY)')],
         PCT, '%', dict(kind='bar_first')),
        ('Where growth comes from', 'Year-over-year growth of the main GDP components.',
         [('PCEC96', 'yoy', 'Real consumer spending'), ('GPDIC1', 'yoy', 'Real private investment'),
          ('PNFIC1', 'yoy', 'Business fixed investment'), ('GCEC1', 'yoy', 'Government')], PCT, 'YoY %', {}),
        ('Productivity and profits', 'Output per hour drives wages without inflation; profits drive hiring and capex.',
         [('OPHNFB', 'yoy', 'Labor productivity'), ('CP', 'yoy', 'Corporate profits')], PCT, 'YoY %', {}),
    ],
    'Labor': [
        ('Payroll gains', 'Monthly change in nonfarm payrolls (thousands of jobs), the headline of the jobs report.',
         [('PAYEMS', 'diff', 'Payrolls (monthly chg.)')], '{:+,.0f}K', 'Thousands', dict(kind='bar')),
        ('Unemployment and the Sahm rule', 'The Sahm rule flags a recession when the 3-month average unemployment rate '
         'rises 0.5 points above its low of the past year.',
         [('UNRATE', 'levels', 'Unemployment (U-3)'), ('U6RATE', 'levels', 'Underemployment (U-6)'),
          ('SAHMREALTIME', 'levels', 'Sahm rule indicator')], PCT, '%', dict(ref={'Sahm trigger 0.5': 0.5})),
        ('Jobless claims', 'Weekly, so the earliest read on layoffs (initial) and how hard it is to find work (continued).',
         [('ICSA', 'levels', 'Initial claims'), ('IC4WSA', 'levels', 'Initial claims (4-wk avg)')], '{:,.0f}', 'Claims', {}),
        ('Labor demand', 'Job openings (thousands) from JOLTS; quits and prime-age employment are below in the table.',
         [('JTSJOL', 'levels', 'Job openings')], '{:,.0f}K', 'Thousands', {}),
        ('Participation', 'Prime-age (25-54) rates avoid the drag from retirements.',
         [('LNS12300060', 'levels', 'Prime-age employment rate'), ('LNS11300060', 'levels', 'Prime-age participation'),
          ('CIVPART', 'levels', 'Participation (all 16+)')], PCT, '%', {}),
        ('Wages', 'Wage growth vs inflation sets real income; ECI is the Fed\'s preferred cost measure.',
         [('CES0500000003', 'yoy', 'Avg. hourly earnings'), ('ECIALLCIV', 'yoy', 'Employment Cost Index'),
          ('JTSQUR', 'levels', 'Quits rate')], PCT, 'YoY %', {}),
    ],
    'Inflation': [
        ('Headline vs core', 'Year-over-year inflation. The Fed targets 2% on PCE prices.',
         [('CPIAUCSL', 'yoy', 'CPI'), ('CPILFESL', 'yoy', 'Core CPI'), ('PCEPI', 'yoy', 'PCE prices'),
          ('PCEPILFE', 'yoy', 'Core PCE')], PCT, 'YoY %', dict(ref={'2% target': 2})),
        ('Momentum', '3-month annualized rates show turns before year-over-year does. "Supercore" is services less '
         'shelter, which the Fed watches for wage-driven inflation.',
         [('CPILFESL', 'ann3m', 'Core CPI'), ('PCEPILFE', 'ann3m', 'Core PCE'),
          ('CUSR0000SASL2RS', 'ann3m', 'Supercore CPI')], PCT, '3-mo ann. %', dict(ref={'2% target': 2})),
        ('Shelter', 'The largest CPI component; market rents lead the official measure by about a year.',
         [('CUSR0000SAH1', 'yoy', 'CPI shelter'), ('CUSR0000SEHA', 'yoy', 'CPI rent'), ('ZHVI_United_States', 'yoy', 'Home values (Zillow)')],
         PCT, 'YoY %', {}),
        ('Expectations', 'Households (Michigan, 1-year) and markets (breakevens, 5y5y forward).',
         [('MICH', 'levels', '1-year (households)'), ('T10YIE', 'levels', '10-year breakeven'),
          ('T5YIFR', 'levels', '5y5y forward')], '{:.2f}%', '%', dict(ref={'2% target': 2})),
        ('Pipeline', 'Producer prices for final demand, an early read on consumer prices.',
         [('PPIFIS', 'yoy', 'PPI final demand')], PCT, 'YoY %', {}),
    ],
    'Consumer': [
        ('Real spending', 'Inflation-adjusted consumer spending, about two-thirds of GDP.',
         [('PCEC96', 'yoy', 'Total'), ('PCEDGC96', 'yoy', 'Durable goods'), ('PCENDC96', 'yoy', 'Nondurable goods'),
          ('PCESC96', 'yoy', 'Services')], PCT, 'YoY %', {}),
        ('Retail sales and e-commerce', 'Nominal retail sales; nonstore is mostly online.',
         [('RSXFS', 'yoy', 'Retail sales (ex. food services)'), ('RSNSR', 'yoy', 'Nonstore retailers'),
          ('RSFSDP', 'yoy', 'Restaurants & bars'), ('RRSFS', 'yoy', 'Real retail & food services')], PCT, 'YoY %', {}),
        ('E-commerce share', 'Share of retail sales made online (quarterly).',
         [('ECOMPCTSA', 'levels', 'E-commerce share')], PCT, '% of retail', {}),
        ('Income and saving', 'Real income growth and the cushion households hold.',
         [('DSPIC96', 'yoy', 'Real disposable income'), ('W875RX1', 'yoy', 'Real income ex. transfers'),
          ('PSAVERT', 'levels', 'Saving rate')], PCT, '%', {}),
        ('Sentiment', 'University of Michigan consumer sentiment.', [('UMCSENT', 'levels', 'Consumer sentiment')], '{:.1f}', 'Index', {}),
        ('Credit stress', 'Delinquency rates at commercial banks (quarterly).',
         [('DRCCLACBS', 'levels', 'Credit cards'), ('DRCLACBS', 'levels', 'Consumer loans'),
          ('DRSFRMACBS', 'levels', 'Mortgages')], '{:.2f}%', '%', {}),
    ],
    'Business': [
        ('Production', 'Industrial production and the capital-goods cycle (core = nondefense ex. aircraft).',
         [('INDPRO', 'yoy', 'Industrial production'), ('NEWORDER', 'yoy', 'Core capex orders'),
          ('ANXAVS', 'yoy', 'Core capex shipments')], PCT, 'YoY %', {}),
        ('Orders momentum', '3-month annualized growth in orders, the usual way capex momentum is quoted.',
         [('NEWORDER', 'ann3m', 'Core capex orders'), ('DGORDER', 'ann3m', 'Durable goods orders')], PCT, '3-mo ann. %', {}),
        ('Weekly activity', 'Dallas Fed Weekly Economic Index: scaled to 4-quarter GDP growth.',
         [('WEI', 'levels', 'Weekly Economic Index')], '{:.2f}', 'Index', {}),
        ('Inventories', 'Inventory-to-sales ratio for wholesalers; rising ratios can signal slowing demand.',
         [('WHLSLRIRSA', 'levels', 'Wholesale inventories / sales')], '{:.2f}', 'Ratio', {}),
    ],
    'Rates & Credit': [
        'yield_curve',
        ('Policy rate and Treasuries', 'The Fed sets the overnight rate; markets set the rest.',
         [('DFEDTARU', 'levels', 'Fed funds (upper)'), ('DGS2', 'levels', '2-year'), ('DGS10', 'levels', '10-year'),
          ('DGS30', 'levels', '30-year')], '{:.2f}%', '%', {}),
        ('Curve spreads', 'Inversions (below zero) have preceded every recession since the 1970s, with long and variable lags.',
         [('T10Y2Y', 'levels', '10y - 2y'), ('T10Y3M', 'levels', '10y - 3m')], '{:.2f}%', '% pts', {}),
        ('Real yields and term premium', 'TIPS yield (rate after expected inflation) and the NY Fed ACM term premium.',
         [('DFII10', 'levels', '10-year real yield'), ('THREEFYTP10', 'levels', '10-year term premium')], '{:.2f}%', '%', {}),
        ('Credit spreads', 'Extra yield over Treasuries (ICE BofA; FRED only shares the last 3 years).',
         [('BAMLH0A0HYM2', 'levels', 'High yield'), ('BAMLC0A4CBBB', 'levels', 'BBB'),
          ('BAMLC0A0CM', 'levels', 'Investment grade')], '{:.2f}%', '% pts', {}),
        ('Corporate yields (long history)', "Moody's seasoned Aaa and Baa yields vs the 10-year Treasury.",
         [('DAAA', 'levels', 'Aaa'), ('DBAA', 'levels', 'Baa'), ('DGS10', 'levels', '10-year Treasury')], '{:.2f}%', '%', {}),
        ('Financial conditions', 'Above zero = tighter than average (both indexes).',
         [('NFCI', 'levels', 'Chicago Fed NFCI'), ('STLFSI4', 'levels', 'St. Louis Fed stress')], '{:.2f}', 'Index', {}),
        ('Fed balance sheet and money', 'Quantitative tightening shows up as a shrinking balance sheet.',
         [('WALCL', 'yoy', 'Fed total assets'), ('M2SL', 'yoy', 'M2')], PCT, 'YoY %', {}),
    ],
    'Markets': [
        ('Equity indexes', 'Indexed to 100 at the start of the selected period.',
         [('^GSPC', 'index', 'S&P 500'), ('NASDAQ100', 'index', 'Nasdaq 100'), ('^RUT', 'index', 'Russell 2000'),
          ('VEU', 'index', 'International ex-US')], '{:.1f}', 'Index (start = 100)', {}),
        'sectors',
        'stocks',
        ('Volatility', 'The VIX: expected S&P 500 volatility over the next 30 days.',
         [('VIXCLS', 'levels', 'VIX')], '{:.1f}', 'Index', dict(ref={'Long-run avg ~20': 20})),
        ('Dollar, oil, gold and bitcoin', 'Indexed to 100 at the start of the selected period.',
         [('DTWEXBGS', 'index', 'Dollar (broad)'), ('DCOILWTICO', 'index', 'Oil (WTI)'), ('GC=F', 'index', 'Gold'),
          ('CBBTCUSD', 'index', 'Bitcoin')], '{:.1f}', 'Index (start = 100)', {}),
    ],
    'Housing': [
        ('Mortgage rates', 'Freddie Mac 30- and 15-year averages vs the 10-year Treasury.',
         [('MORTGAGE30US', 'levels', '30-year fixed'), ('MORTGAGE15US', 'levels', '15-year fixed'),
          ('DGS10', 'levels', '10-year Treasury')], '{:.2f}%', '%', {}),
        ('Construction and new-home sales', 'Thousands of units at an annual rate.',
         [('HOUST', 'levels', 'Housing starts'), ('PERMIT', 'levels', 'Building permits'),
          ('COMPUTSA', 'levels', 'Completions'), ('HSN1F', 'levels', 'New home sales')], '{:,.0f}K', 'Thousands (ann. rate)', {}),
        ('Existing home sales', 'Annual rate. FRED now shares only the last 12 months of this NAR series, so there is no longer history.',
         [('EXHOSLUSM495S', 'levels', 'Existing home sales')], '{:,.0f}', 'Annual rate', {}),
        ('Prices', 'Home price growth: Case-Shiller (lags ~2 months) and Zillow.',
         [('CSUSHPISA', 'yoy', 'Case-Shiller national'), ('ZHVI_United_States', 'yoy', 'Zillow (U.S.)')], PCT, 'YoY %', {}),
        ('Supply', "Active listings (YoY) and months' supply of new homes.",
         [('ACTLISCOUUS', 'yoy', 'Active listings (YoY %)'), ('MSACSR', 'levels', "New homes: months' supply")], '{:.1f}', '', {}),
    ],
}

# --- controls -----------------------------------------------------------------------------------
c1, c2 = st.columns([3, 2])
with c1:
    section = st.segmented_control('Section', list(SECTIONS), default='Growth', label_visibility='collapsed') or 'Growth'
with c2:
    span = st.segmented_control('Period', ['1Y', '2Y', '5Y', '10Y', 'Since 2000', 'Max'], default='5Y',
                                label_visibility='collapsed') or '5Y'
end = ph.load_data()['date'].max()
start = {'1Y': end - pd.DateOffset(years=1), '2Y': end - pd.DateOffset(years=2), '5Y': end - pd.DateOffset(years=5),
         '10Y': end - pd.DateOffset(years=10), 'Since 2000': pd.Timestamp('2000-01-01'), 'Max': pd.Timestamp('1947-01-01')}[span]
st.caption('Grey bands are NBER recessions. Tables: the latest reading, the one before, a year earlier, and where the '
           'latest ranks vs the last 10 years. ' + ph.data_pulled() + '.')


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
for item in SECTIONS[section]:
    if isinstance(item, str):
        CUSTOM[item]()
    else:
        title, caption, series, f, y_title, extra = item
        ph.panel(title, caption, series, f, start, end, y_title, **extra)
    st.divider()
