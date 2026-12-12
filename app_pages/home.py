#landing page: the headline numbers executives and economists check first, grouped the way newsletters
#and Fed / Brookings briefings lead (growth, labor, inflation + consumer, business, markets, housing).
#Each tile: latest value in its usual headline form, change vs the prior reading, 2-year sparkline,
#date + 10-year percentile on hover. Tiles are (series_id, transform, title, format, good direction[, scale]).
import pandas as pd
import streamlit as st

import page_helpers as ph

st.title('📈 Economy at a Glance')
st.caption('The latest reading of the numbers that matter most, each with its trend. Hover a tile for the full '
           'series name and where it ranks vs the last 10 years; green/red shows whether the move is good or bad. '
           'Go to **Deep Dive** for charts, or **Explorer** to build your own. ' + ph.data_pulled() + '.')

# --- what came out this week ---------------------------------------------------------------------
rel = ph.load_releases()
if len(rel):
    week = rel[rel['released'] >= pd.Timestamp.today().normalize() - pd.Timedelta(days=7)]
    headline = ['GDPC1', 'PAYEMS', 'UNRATE', 'CPIAUCSL', 'PCEPILFE', 'RSXFS', 'INDPRO', 'NEWORDER', 'HOUST', 'EXHOSLUSM495S',
                'JTSJOL', 'ICSA', 'UMCSENT', 'CSUSHPISA', 'PPIFIS', 'MORTGAGE30US', 'TTLCONS', 'ECIALLCIV']
    shown = week[week['series_id'].isin(headline)].sort_values('released', ascending=False)
    if len(shown):
        items = [f"**{r.label}** ({ph.period(r.latest_date, r.frequency)}, out {r.released:%a %b %d})" for r in shown.itertuples()]
        others = len(week) - len(shown)
        st.info('🗓️ **New this week:** ' + ' · '.join(items) + (f' · plus {others} other series' if others else ''))

# --- tiles --------------------------------------------------------------------------------------
SECTIONS = {
    '🏭 Growth': [
        ('A191RL1Q225SBEA', 'levels', 'Real GDP (QoQ ann.)', '{:.1f}%', 'up'),
        ('GDPC1', 'yoy', 'Real GDP (YoY)', '{:.1f}%', 'up'),
        ('GDPNOW', 'levels', 'GDPNow (current qtr)', '{:.1f}%', 'up'),
        ('CP', 'yoy', 'Corporate profits (YoY)', '{:.1f}%', 'up'),
    ],
    '👷 Labor': [
        ('PAYEMS', 'diff', 'Payrolls (monthly chg.)', '{:+,.0f}K', 'up'),
        ('UNRATE', 'levels', 'Unemployment rate', '{:.1f}%', 'down'),
        ('IC4WSA', 'levels', 'Initial claims (4-wk avg)', '{:,.0f}K', 'down', 1e-3),
        ('CES0500000003', 'yoy', 'Avg. hourly earnings (YoY)', '{:.1f}%', None),
    ],
    '🛒 Inflation & Consumer': [
        ('CPIAUCSL', 'yoy', 'CPI (YoY)', '{:.1f}%', 'down'),
        ('CPILFESL', 'yoy', 'Core CPI (YoY)', '{:.1f}%', 'down'),
        ('PCEPILFE', 'yoy', 'Core PCE (YoY, Fed target 2%)', '{:.1f}%', 'down'),
        ('CPILFESL', 'ann3m', 'Core CPI (3-mo ann.)', '{:.1f}%', 'down'),
        ('PCEC96', 'yoy', 'Real consumer spending (YoY)', '{:.1f}%', 'up'),
        ('RSXFS', 'pct', 'Retail sales (MoM)', '{:.1f}%', 'up'),
        ('UMCSENT', 'levels', 'Consumer sentiment (UM)', '{:.1f}', 'up'),
        ('PSAVERT', 'levels', 'Personal saving rate', '{:.1f}%', None),
    ],
    '⚙️ Business': [
        ('INDPRO', 'yoy', 'Industrial production (YoY)', '{:.1f}%', 'up'),
        ('NEWORDER', 'ann3m', 'Core capex orders (3-mo ann.)', '{:.1f}%', 'up'),
        ('DGORDER', 'yoy', 'Durable goods orders (YoY)', '{:.1f}%', 'up'),
        ('ECOMPCTSA', 'levels', 'E-commerce share of retail', '{:.1f}%', None),
    ],
    '💹 Rates & Markets': [
        ('DFEDTARU', 'levels', 'Fed funds (upper bound)', '{:.2f}%', None),
        ('DGS2', 'levels', '2-year Treasury', '{:.2f}%', None),
        ('DGS10', 'levels', '10-year Treasury', '{:.2f}%', None),
        ('T10Y2Y', 'levels', 'Yield curve (10y - 2y)', '{:.2f}%', None),
        ('^GSPC', 'ytd', 'S&P 500 (YTD)', '{:.1f}%', 'up'),
        ('NASDAQ100', 'ytd', 'Nasdaq 100 (YTD)', '{:.1f}%', 'up'),
        ('BAMLH0A0HYM2', 'levels', 'High-yield spread', '{:.2f}%', 'down'),
        ('VIXCLS', 'levels', 'VIX', '{:.1f}', 'down'),
        ('DTWEXBGS', 'yoy', 'Dollar (YoY)', '{:.1f}%', None),
        ('DCOILWTICO', 'levels', 'Oil (WTI)', '${:.2f}', None),
        ('GC=F', 'ytd', 'Gold (YTD)', '{:.1f}%', None),
        ('CBBTCUSD', 'ytd', 'Bitcoin (YTD)', '{:.1f}%', None),
    ],
    '🏠 Housing': [
        ('MORTGAGE30US', 'levels', '30-yr mortgage rate', '{:.2f}%', 'down'),
        ('HOUST', 'levels', 'Housing starts (ann. rate)', '{:,.0f}K', 'up'),
        ('EXHOSLUSM495S', 'levels', 'Existing home sales (ann. rate)', '{:.2f}M', 'up', 1e-6),
        ('CSUSHPISA', 'yoy', 'Home prices: Case-Shiller (YoY)', '{:.1f}%', None),
    ],
}

for section, tiles in SECTIONS.items():
    st.subheader(section)
    ph.tile_row(tiles)
