#landing page: the headline numbers executives and economists check first, grouped the way newsletters
#and Fed / Brookings briefings lead (growth, labor, inflation + consumer, business, markets, housing).
#Each tile: latest value in its usual headline form, change vs the prior reading, 2-year sparkline,
#date + 10-year percentile on hover. Tiles are (series_id, transform, title, format, good direction[, scale]).
import pandas as pd
import streamlit as st

import page_helpers as ph
from sections import HOME_TILES

st.title('📈 Economy at a Glance')
st.markdown(f":blue-badge[{ph.data_pulled()}] :gray-badge[Updated each weekday morning]")
st.caption('The latest reading of the numbers that matter most, each with its trend. Hover a tile for the full '
           'series name and where it ranks vs the last 10 years; green/red shows whether the move is good or bad. '
           'Go to **Deep Dive** for charts, or **Explorer** to build your own.')

# --- AI summary of where things stand (written each morning by refresh.py) -------------------------
summary = ph.load_summary()
if summary:
    ph.summary_box(summary['home'], summary, headline=summary['headline'])

# --- what changed this week: the biggest moves in data, markets and earnings, linked to Deep Dive ---
ph.changes_box()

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
        st.caption('🗓️ **Also out this week:** ' + ' · '.join(items) + (f' · plus {others} other series' if others else ''))

# --- coming up: headline releases in the next 7 days, and the next Fed meeting ------------------------
fed, calendar = ph.load_fed()
coming = []
if len(calendar):
    labels = ph.series_info().reindex(headline)['label'].dropna()
    soon = calendar[(calendar['date'] <= pd.Timestamp.today().normalize() + pd.Timedelta(days=7))
                    & calendar['series'].apply(lambda s: any(l in s for l in labels))]
    coming = [f"**{r.release}** ({r.date:%a %b %d})" for r in soon.drop_duplicates('release').itertuples()]
meeting = ph.next_fomc(fed)
if meeting:
    days = (pd.Timestamp(meeting['decision_date']) - pd.Timestamp.today().normalize()).days
    coming.append(f"**FOMC decision** ({meeting['label']}, in {days} days{', with projections' if meeting['sep'] else ''})")
if coming:
    st.info('📅 **Coming up:** ' + ' · '.join(coming), icon=None)

# --- tiles --------------------------------------------------------------------------------------
for section, tiles in HOME_TILES.items():
    with st.container(border=True):
        st.markdown(f'#### {section}')
        ph.tile_row(tiles)
