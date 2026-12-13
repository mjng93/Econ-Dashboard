#research page: new papers and analysis from the Fed, NBER, Brookings, PIIE and the AEA journals, pulled each morning
#(research.py). Claude screens each item for relevance, writes a two-sentence takeaway and tags the dashboard
#sections it speaks to; once a week it picks five worth reading.
import pandas as pd
import streamlit as st

import page_helpers as ph
import research as rs

st.title('📚 Research')
st.caption('New economics research and analysis from the Federal Reserve Board (FEDS Notes, FEDS and IFDP papers), the NY Fed '
           '(Liberty Street Economics), the SF Fed (Economic Letter), NBER working papers, Brookings, PIIE and the AEA '
           'journals, plus arXiv preprints on AI, platforms and e-commerce, pulled each weekday morning. Takeaways are written by Claude from each title and abstract: open the '
           'original before quoting it. NBER papers arrive via Crossref, a few weeks after they post, and without abstracts.')

df, picks = ph.load_research()
if df.empty:
    st.info('No research pulled yet: run `python refresh.py` (or wait for the morning refresh).')
    st.stop()
tagged = df['relevant'].notna().any()

# --- this week's picks ----------------------------------------------------------------------------
if picks and picks['picks']:
    with st.container(border=True):
        st.markdown('#### ⭐ Five worth reading this week')
        for p in picks['picks']:
            match = df[df['url'] == p['url']]
            if len(match):
                ph.research_item(match.iloc[0], why=p['why'])
        st.caption(f"✨ Picked by Claude Opus 5.5 on {pd.Timestamp(picks['generated_at']):%b %d} from the last two weeks of items.")

# --- filters --------------------------------------------------------------------------------------
c1, c2, c3, c4 = st.columns([3, 3, 2, 2])
with c1:
    span = st.segmented_control('Period', ['2 weeks', '1 month', '3 months', '1 year'], default='1 month') or '1 month'
with c2:
    topics = st.multiselect('Topics', rs.TOPICS, placeholder='All topics', disabled=not tagged)
with c3:
    sources = st.multiselect('Sources', sorted(df['source'].unique()), placeholder='All sources')
with c4:
    search = st.text_input('Search titles', placeholder='e.g. tariffs, AI, housing')
key_only = st.toggle('Most important only', value=False, disabled=not tagged,
                     help="Items Claude rated as worth a busy economist's attention this week (3 on its 1-3 scale)")

days = {'2 weeks': 14, '1 month': 31, '3 months': 92, '1 year': 365}[span]
show = df[df['date'] >= pd.Timestamp.today() - pd.Timedelta(days=days)]
if tagged:
    show = show[show['relevant'] != False]  # keep items not yet screened
if topics:
    show = show[show['sections'].fillna('').apply(lambda s: any(t in s for t in topics))]
if sources:
    show = show[show['source'].isin(sources)]
if search:
    show = show[show['title'].str.contains(search, case=False) | show['abstract'].str.contains(search, case=False)]
if key_only:
    show = show[show['importance'] == 3]
show = show.sort_values('date', ascending=False)

st.caption(f'{len(show)} items' + (' (showing the 150 most recent)' if len(show) > 150 else '')
           + ('' if tagged else ' · not screened by Claude yet (add an Anthropic API key, see README)'))
for _, r in show.head(150).iterrows():
    ph.research_item(r)
