#explorer: the R Shiny 'sandbox', for users who want to build their own view. Pick any series, any
#transformation and dates; Plot / Summary / Correlations / Table tabs and a CSV download.
from datetime import date

import pandas as pd
import streamlit as st

import econ_helpers as eh
import page_helpers as ph

df_all = ph.load_data()

#one row per series, in catalog order, for the picker
series = (df_all.drop_duplicates('series_id')[['series_id', 'label', 'category', 'frequency', 'units', 'source']]
          .set_index('label'))
FREQ_NAME = ph.FREQ_NAME
DEFAULT_SERIES = ['Real PCE (Overall)']
DEFAULT_START = date(2010, 1, 1)

#wider sidebar, and let picked-series chips show their full name (wrapping) instead of cutting it off
st.markdown("""<style>
section[data-testid="stSidebar"] { width: 440px !important; }
section[data-testid="stSidebar"] span[data-baseweb="tag"] { max-width: 100%; height: auto; }
section[data-testid="stSidebar"] span[data-baseweb="tag"] span { white-space: normal; overflow: visible; text-overflow: clip; }
</style>""", unsafe_allow_html=True)


# ---- Sidebar: controls -------------------------------------------------------

with st.sidebar:
    st.header('Explorer')

    chart_type = st.radio('Chart type', ['Line', 'Bar'], horizontal=True)

    #category narrows the list; series already picked stay picked when the category changes
    category = st.selectbox('Category', ['All categories'] + list(series['category'].unique()))
    #(Streamlit resets a multiselect when its options change, so the selection is kept in 'chosen')
    chosen = st.session_state.setdefault('chosen', DEFAULT_SERIES)
    options = [lab for lab in series.index
               if category == 'All categories' or series.loc[lab, 'category'] == category or lab in chosen]
    picked = st.multiselect(
        'Series (type to search)', options=options, default=chosen, key=f'picked_{category}',
        format_func=lambda lab: f'{lab} ({FREQ_NAME[series.loc[lab, "frequency"]]})',
    )
    st.session_state['chosen'] = picked

    how = st.radio('Data transformation', list(eh.TRANSFORMS),
                   format_func=lambda k: eh.TRANSFORMS[k][0])

    max_date = df_all['date'].max().date()
    date_range = st.date_input('Date range', value=(DEFAULT_START, max_date),
                               min_value=date(1900, 1, 1), max_value=max_date)


# ---- Data for the chosen series + transform ----------------------------------

st.title('🧪 Explorer')
st.caption('Pick series, a transformation and dates in the sidebar. ' + ph.data_pulled() + '.')

if not picked:
    st.info('Pick one or more series in the sidebar.')
    st.stop()
if len(date_range) != 2:  # mid-selection in the date picker
    st.stop()

start, end = pd.Timestamp(date_range[0]), pd.Timestamp(date_range[1])
df = eh.transform(df_all[df_all['label'].isin(picked)], how, start, end)

if df.empty:
    st.warning('No data for these series in the selected dates.')
    st.stop()

#y-axis label: the transform's units; for levels, the series' own units when they all share one
y_title = eh.TRANSFORMS[how][1]
if how == 'levels':
    units = series.loc[picked, 'units'].unique()
    y_title = units[0] if len(units) == 1 else 'Level (units differ by series; see Summary)'


# ---- Tabs --------------------------------------------------------------------

tab_plot, tab_summary, tab_corr, tab_table = st.tabs(['Plot', 'Summary', 'Correlations', 'Table'])

with tab_plot:
    markers = st.pills('Markers', ph.MARKERS, selection_mode='multi', default=['Major events'], label_visibility='collapsed')
    #same chart style as Deep Dive: recession shading, zero line when the data crosses zero
    fig = ph.line_chart(df.sort_values('date'), start, end, y_title, kind=chart_type.lower(), height=520, events=markers)
    fig.update_layout(title=eh.TRANSFORMS[how][0], margin=dict(t=50, b=10))
    st.plotly_chart(fig, width='stretch', theme='streamlit')
    ph.source_caption(list(series.loc[picked, 'series_id']) if 'series_id' in series.columns else [])

with tab_summary:
    summary = eh.summary_table(df)
    summary.insert(1, 'Units', [series.loc[lab, 'units'] if how == 'levels' else eh.TRANSFORMS[how][1]
                                for lab in summary['Series']])
    st.caption('Summary statistics over the selected dates. Each reading shows its own date.')
    st.dataframe(summary, hide_index=True, width='stretch',
                 column_config={c: st.column_config.NumberColumn(format='%.2f')
                                for c in ['Latest', 'Prior', '2 Prior', 'Min', 'Max', 'Std. Dev.']})

with tab_corr:
    if len(picked) < 2:
        st.info('Pick at least two series to see correlations.')
    else:
        wide, freq = eh.common_frequency(df)
        if df['frequency'].nunique() > 1:
            st.caption(f'Series have different frequencies, so each is averaged to {FREQ_NAME[freq]} '
                       'before correlating.')
        st.caption('Correlation matrix (each pair uses the dates both series have).')
        st.dataframe(wide.corr().round(2), width='stretch')

with tab_table:
    table = eh.wide_table(df)
    table.index = table.index.strftime('%Y-%m-%d')
    st.dataframe(table.iloc[::-1], width='stretch')  # newest first

#download what's on screen: transformed values, one column per series
csv = eh.wide_table(df).reset_index().to_csv(index=False).encode()
st.sidebar.download_button('Download data (CSV)', csv, file_name=f'econ_data_{how}.csv', mime='text/csv')


# ---- Footer ------------------------------------------------------------------

as_of = df.groupby('label')['date'].max()
st.caption(
    'Data from [FRED](https://fred.stlouisfed.org/) (St. Louis Fed), [Yahoo Finance](https://finance.yahoo.com/) and '
    '[Zillow Research](https://www.zillow.com/research/data/). Grey bands are NBER recessions. '
    f'Latest reading in this view: {as_of.max():%B %d, %Y}; data pulled {df_all["pulled_at"].max():%B %d, %Y}. '
    'Code by Michael Ng on [GitHub](https://github.com/mjng93/Econ-Dashboard).'
)
