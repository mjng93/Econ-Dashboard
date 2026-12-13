"""Economic and Business Data: router for the app's pages.

Run locally:   conda activate econ && streamlit run app.py
Data comes from data/econ_data.parquet and the AI summaries from data/summaries.json, both written by
refresh.py (run each weekday morning by the scheduler; see README).
Pages live in app_pages/ (a folder named pages/ would clash with st.navigation).
"""
import streamlit as st

import page_helpers as ph

st.set_page_config(page_title='Economic and Business Data', page_icon='📈', layout='wide')

ph.sync_from_cloud()      # hosted app: fetch the morning's files from S3 (does nothing locally)
ph.reload_if_refreshed()  # pick up the morning refresh without restarting the app
ph.analytics()            # hosted app: Google Analytics, if GA_ID is set in secrets

pages = [
    st.Page('app_pages/home.py', title='Home', icon='🏠', default=True),
    st.Page('app_pages/deep_dive.py', title='Deep Dive', icon='🔎'),
    st.Page('app_pages/explorer.py', title='Explorer', icon='🧪'),
    st.Page('app_pages/companies_page.py', title='Companies', icon='🏢'),
    st.Page('app_pages/research_page.py', title='Research', icon='📚'),
]
st.navigation(pages, position='top').run()
