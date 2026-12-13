"""Economic and Business Data: router for the app's pages.

Run locally:   conda activate econ && streamlit run app.py
Data comes from data/econ_data.parquet and the AI summaries from data/summaries.json, both written by
refresh.py (run each weekday morning by the scheduler; see README).
Pages live in app_pages/ (a folder named pages/ would clash with st.navigation).
"""
import importlib
import os
import sys

import streamlit as st

# Streamlit Cloud pulls new commits without restarting Python, so helper modules imported by an
# earlier version stay in memory and the new pages hit ImportErrors. If any helper's file changed
# since it was loaded (or we have no record of it), reload them all, dependencies first.
_LOCAL = ['econ_helpers', 'sections', 'sources', 'research', 'fed_watch', 'companies', 'cloud',
          'nowcasts', 'revisions', 'ai_summary', 'page_helpers']


@st.cache_resource
def _loaded_mtimes():
    return {}


_seen = _loaded_mtimes()
_now = {m: os.path.getmtime(sys.modules[m].__file__) for m in _LOCAL if m in sys.modules}
if any(_seen.get(m) != t for m, t in _now.items()):  # unseen counts too: modules loaded before this check existed
    for m in _LOCAL:
        if m in sys.modules:
            importlib.reload(sys.modules[m])
_seen.update(_now)

import page_helpers as ph  # noqa: E402

st.set_page_config(page_title='Economic and Business Data', page_icon='📈', layout='wide')

ph.sync_from_cloud()      # hosted app: fetch the morning's files from S3 (does nothing locally)
ph.reload_if_refreshed()  # pick up the morning refresh without restarting the app
ph.analytics()            # hosted app: Google Analytics, if GA_ID is set in secrets
ph.style()                # app-wide CSS (phone layout)

pages = [
    st.Page('app_pages/home.py', title='Home', icon='🏠', default=True),
    st.Page('app_pages/deep_dive.py', title='Deep Dive', icon='🔎'),
    st.Page('app_pages/explorer.py', title='Explorer', icon='🧪'),
    st.Page('app_pages/companies_page.py', title='Companies', icon='🏢'),
    st.Page('app_pages/research_page.py', title='Research', icon='📚'),
]
st.navigation(pages, position='top').run()
