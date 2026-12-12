"""Economic and Business Data: router for the app's pages.

Run locally:   conda activate econ && streamlit run app.py
Data comes from data/econ_data.parquet, written by notebooks/01_data_pull.ipynb.
Pages live in app_pages/ (a folder named pages/ would clash with st.navigation).
"""
import streamlit as st

st.set_page_config(page_title='Economic and Business Data', page_icon='📈', layout='wide')

pages = [
    st.Page('app_pages/home.py', title='Home', icon='🏠', default=True),
    st.Page('app_pages/deep_dive.py', title='Deep Dive', icon='🔎'),
    st.Page('app_pages/explorer.py', title='Explorer', icon='🧪'),
]
st.navigation(pages, position='top').run()
