"""Economic and Business Data: Streamlit version of the R Shiny 'sandbox'.

Run locally:   conda activate econ && streamlit run app.py
Data comes from data/econ_data.parquet, written by notebooks/01_data_pull.ipynb.
"""
from datetime import date

import pandas as pd
import plotly.express as px
import streamlit as st

import econ_helpers as eh

st.set_page_config(page_title='Economic and Business Data', page_icon='📈', layout='wide')


@st.cache_data
def load_data():
    return pd.read_parquet(eh.DATA_FILE)


df_all = load_data()

#one row per series, in catalog order, for the picker
series = (df_all.drop_duplicates('series_id')[['series_id', 'label', 'category', 'frequency', 'units', 'source']]
          .set_index('label'))
FREQ_NAME = {'W': 'weekly', 'M': 'monthly', 'Q': 'quarterly'}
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
    st.header('Economic Data')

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

st.title('Economic and Business Data')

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
    plot_df = df.sort_values('date')
    if chart_type == 'Line':
        fig = px.line(plot_df, x='date', y='value', color='label')
    else:
        fig = px.bar(plot_df, x='date', y='value', color='label', barmode='group')
    fig.update_traces(hovertemplate='%{x|%b %d, %Y}<br>%{y:,.2f}')
    if plot_df['value'].min() <= 0 <= plot_df['value'].max():  # zero line when the chart crosses zero
        fig.add_hline(y=0, line_width=1, line_color='grey', opacity=0.7)
    fig.update_layout(
        title=eh.TRANSFORMS[how][0], xaxis_title=None, yaxis_title=y_title, legend_title=None,
        legend=dict(orientation='h', yanchor='top', y=-0.12, xanchor='left', x=0),
        hovermode='x unified', height=520, margin=dict(t=50, b=10),
    )
    st.plotly_chart(fig, use_container_width=True, theme='streamlit')

with tab_summary:
    summary = eh.summary_table(df)
    summary.insert(1, 'Units', [series.loc[lab, 'units'] if how == 'levels' else eh.TRANSFORMS[how][1]
                                for lab in summary['Series']])
    st.caption('Summary statistics over the selected dates. Each reading shows its own date.')
    st.dataframe(summary, hide_index=True, use_container_width=True,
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
        st.dataframe(wide.corr().round(2), use_container_width=True)

with tab_table:
    table = eh.wide_table(df)
    table.index = table.index.strftime('%Y-%m-%d')
    st.dataframe(table.iloc[::-1], use_container_width=True)  # newest first

#download what's on screen: transformed values, one column per series
csv = eh.wide_table(df).reset_index().to_csv(index=False).encode()
st.sidebar.download_button('Download data (CSV)', csv, file_name=f'econ_data_{how}.csv', mime='text/csv')


# ---- Footer ------------------------------------------------------------------

as_of = df.groupby('label')['date'].max()
st.caption(
    'Data from [FRED](https://fred.stlouisfed.org/) (St. Louis Fed) and '
    '[Zillow Research](https://www.zillow.com/research/data/). '
    f'Latest reading in this view: {as_of.max():%B %d, %Y}; data pulled {df_all["pulled_at"].max():%B %d, %Y}. '
    'Code by Michael Ng on [GitHub](https://github.com/mjng93/Econ-Dashboard).'
)
