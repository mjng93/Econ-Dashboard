"""Company financials from SEC filings (XBRL), standardized so companies can be compared.

To add a company: add a row to companies.csv (ticker, name, SEC CIK number, web domain for the logo, groups
separated by ';'). Look up a CIK at https://www.sec.gov/edgar/searchedgar/companysearch. The next refresh pulls it.

What "standardized" means here:
  - One definition per metric (METRICS below): the XBRL tags that mean the same thing across companies, in
    order of preference. Companies switch tags over time (often when they restate), so for each quarter the
    most recently filed figure across a metric's tags wins, then the preferred tag. Each value keeps the tag
    and filing it came from (columns `tag`, `form`, `filed`, `accn`), so it can be checked.
  - EPS isn't additive, so quarters without a reported figure (most Q4s) use net income / diluted shares
    (method = 'derived'). EPS and share counts are adjusted for stock splits made after the filing they came
    from, so they line up with today's share count (and with split-adjusted prices).
  - Valuations (Yahoo Finance prices x SEC figures), for each calendar quarter as of its last trading day (for
    the current quarter, the latest close), using the latest four reported quarters: share price, market cap
    (price x diluted shares), EPS (TTM), P/E (TTM; blank when earnings are negative), P/S (TTM) and FCF yield.
  - Quarters, always. Companies report cash-flow items (capex, operating cash flow) year to date and Q4 only
    inside the annual report, so single quarters are derived as YTD minus the previous YTD
    (method = 'derived'); figures reported for 3 months directly are method = 'reported'.
  - Calendar quarters: each fiscal quarter is assigned to the calendar quarter that holds most of it
    (e.g. NVIDIA's quarter ending late October -> Q3; Oracle's ending in November -> Q4).
  - Latest figures: when a company restates a period, the most recent filing wins.
  - Dollars as reported (USD); EPS in dollars per share. Derived: free cash flow = operating cash flow - capex.

Saved as data/company_financials.parquet, one row per company x metric x quarter. Query it with load() and
table(), e.g.   table(['AMZN', 'MSFT'], ['revenue', 'capex'], start='2022')
The app's Companies page browses and downloads the same table.
"""
import time

import pandas as pd
import requests

import econ_helpers as eh

COMPANIES_FILE = eh.ROOT / 'companies.csv'
FIN_FILE = eh.DATA_DIR / 'company_financials.parquet'
FACTS_URL = 'https://data.sec.gov/api/xbrl/companyfacts/CIK{cik:010d}.json'
#SEC asks automated clients to identify themselves; a generic name is used (no personal details)
SEC_HEADERS = {'User-Agent': 'EconDashboard research-bot admin@example.org'}
FILINGS_URL = 'https://www.sec.gov/cgi-bin/browse-edgar?action=getcompany&CIK={cik}&type=10-Q&dateb=&owner=include&count=40'
LOGO_URL = 'https://www.google.com/s2/favicons?domain={domain}&sz=64'

#metric -> (display name, US-GAAP tags in order of preference, additive over time?)
METRICS = {
    'revenue': ('Revenue', ['Revenues', 'RevenueFromContractWithCustomerExcludingAssessedTax',
                            'RevenueFromContractWithCustomerIncludingAssessedTax', 'SalesRevenueNet'], True),
    'gross_profit': ('Gross profit', ['GrossProfit'], True),
    'operating_income': ('Operating income', ['OperatingIncomeLoss'], True),
    'net_income': ('Net income', ['NetIncomeLoss', 'ProfitLoss'], True),
    'eps_diluted': ('EPS (diluted)', ['EarningsPerShareDiluted'], False),
    'rd_expense': ('R&D expense', ['ResearchAndDevelopmentExpense',
                                   'ResearchAndDevelopmentExpenseExcludingAcquiredInProcessCost'], True),
    'sbc': ('Stock-based comp.', ['ShareBasedCompensation', 'AllocatedShareBasedCompensationExpense'], True),
    'operating_cash_flow': ('Operating cash flow', ['NetCashProvidedByUsedInOperatingActivities'], True),
    'capex': ('Capex', ['PaymentsToAcquirePropertyPlantAndEquipment', 'PaymentsToAcquireProductiveAssets'], True),
    'diluted_shares': ('Diluted shares', ['WeightedAverageNumberOfDilutedSharesOutstanding'], False),
}
UNITS = {'eps_diluted': 'USD/shares', 'diluted_shares': 'shares'}  # everything else is USD
VALUATION = {'price': 'Share price', 'market_cap': 'Market cap', 'eps_ttm': 'EPS (TTM)', 'pe_ttm': 'P/E (TTM)',
             'ps_ttm': 'P/S (TTM)', 'fcf_yield': 'FCF yield (TTM)'}
DERIVED = {'free_cash_flow': 'Free cash flow'} | VALUATION
#how to show each metric: (divide by, unit label)
DISPLAY = {'eps_diluted': (1, '$'), 'eps_ttm': (1, '$'), 'price': (1, '$'), 'diluted_shares': (1e6, 'M'),
           'pe_ttm': (1, 'x'), 'ps_ttm': (1, 'x'), 'fcf_yield': (1, '%')}


def display(metric):
    return DISPLAY.get(metric, (1e9, '$B'))
METRIC_NAMES = {m: v[0] for m, v in METRICS.items()} | DERIVED
COLS = ['ticker', 'name', 'metric', 'quarter', 'date', 'period_start', 'period_end', 'value', 'unit', 'method',
        'tag', 'form', 'filed', 'accn']


def load_companies():
    c = pd.read_csv(COMPANIES_FILE, dtype={'cik': int})
    c['groups'] = c['groups'].fillna('').str.split(';')
    return c


def calendar_quarter(end):
    """The calendar quarter holding most of a ~3-month period that ends on `end`."""
    return (pd.Timestamp(end) - pd.Timedelta(days=45)).to_period('Q')


def quarters_from_facts(facts, additive=True):
    """Single-quarter values from one tag's facts (a list of dicts from companyfacts)."""
    f = pd.DataFrame(facts)
    if f.empty or 'start' not in f:
        return pd.DataFrame()
    f = f[f['form'].astype(str).str.match(r'(10-Q|10-K)')].dropna(subset=['start']).copy()
    f['start'], f['end'], f['filed'] = pd.to_datetime(f['start']), pd.to_datetime(f['end']), pd.to_datetime(f['filed'])
    f['days'] = (f['end'] - f['start']).dt.days
    every = f.copy()  # all vintages, for deriving quarters from a matched pair (below)
    f = f.sort_values('filed').drop_duplicates(['start', 'end'], keep='last')  # restated values win
    #3-month figures from 10-Qs. Those inside 10-Ks are a fallback only: they are where tagging errors live
    #(e.g. Oracle's 2020-22 10-Ks tag full-year revenue on a 3-month period), and Q4 can be derived instead
    three = f[f['days'].between(80, 100)].assign(method='reported')
    q = three[three['form'].str.startswith('10-Q')]
    if additive:  # quarters missing a 3-month figure: YTD minus the YTD one quarter earlier (same start)
        have = set(q['end'])
        rows = []
        for (s, e), cur in every[every['days'] >= 170].groupby(['start', 'end']):
            if e in have:
                continue
            prev = every[(every['start'] == s) & ((e - every['end']).dt.days.between(80, 100))]
            if prev.empty:
                continue
            #take the two figures filed closest together, so both come from the same vintage (a restated
            #annual figure minus an unrestated 9-month one gives nonsense, e.g. eBay after the PayPal spin-off)
            pairs = cur.assign(k=1).merge(prev.assign(k=1), on='k', suffixes=('', '_p'))
            pairs['gap'] = (pairs['filed'] - pairs['filed_p']).abs()
            best = pairs.sort_values(['gap', 'filed'], ascending=[True, False]).iloc[0]
            rows.append({'start': best['end_p'] + pd.Timedelta(days=1), 'end': e, 'val': best['val'] - best['val_p'],
                         'method': 'derived', 'form': best['form'], 'filed': best['filed'], 'accn': best['accn']})
        q = pd.concat([q, pd.DataFrame(rows)], ignore_index=True) if rows else q
    #10-K 3-month figures only where nothing else covers the quarter, and at most 2.5x a typical quarter
    #(a guard against a full year, ~4x, tagged as a quarter)
    fallback = three[~three['form'].str.startswith('10-Q') & ~three['end'].isin(set(q['end']))]
    if len(fallback) and len(q) and q['val'].abs().median() > 0:
        fallback = fallback[fallback['val'].abs() <= 2.5 * q['val'].abs().median()]
    q = pd.concat([q, fallback], ignore_index=True) if len(fallback) else q
    return q[['start', 'end', 'val', 'method', 'form', 'filed', 'accn']]


def company_financials(row, facts):
    """Standardized quarterly table for one company (its companyfacts JSON)."""
    gaap = facts.get('facts', {}).get('us-gaap', {})
    out = []
    for metric, (_, tags, additive) in METRICS.items():
        found = []
        unit = UNITS.get(metric, 'USD')
        for prio, tag in enumerate(tags):
            q = quarters_from_facts(gaap.get(tag, {}).get('units', {}).get(unit, []), additive)
            if q.empty:
                continue
            q['quarter'] = q['end'].map(calendar_quarter)
            found.append(q.sort_values('filed').drop_duplicates('quarter', keep='last').assign(tag=tag, unit=unit, prio=prio))
        best = None
        if found:
            #per quarter: the most recently filed figure across tags (companies switch tags when they restate),
            #then the preferred tag when filed together
            best = (pd.concat(found).sort_values(['filed', 'prio'], ascending=[False, True])
                    .drop_duplicates('quarter', keep='first').drop(columns='prio'))
        if best is not None:
            if metric in ('revenue', 'capex'):  # can't be negative: a derived one that is came from mismatched filings
                best = best[~((best['method'] == 'derived') & (best['val'] < 0))]
            out.append(best.assign(metric=metric))
    if not out:
        return pd.DataFrame()
    df = pd.concat(out, ignore_index=True).rename(columns={'start': 'period_start', 'end': 'period_end', 'val': 'value'})
    #free cash flow where both pieces exist
    w = df.pivot_table(index='quarter', columns='metric', values='value', aggfunc='last')
    if {'operating_cash_flow', 'capex'} <= set(w.columns):
        fcf = (w['operating_cash_flow'] - w['capex']).dropna()
        base = df[df['metric'] == 'operating_cash_flow'].set_index('quarter').loc[fcf.index]
        df = pd.concat([df, base.reset_index().assign(metric='free_cash_flow', value=fcf.values, tag='derived: OCF - capex',
                                                      method='derived')], ignore_index=True)
    df['ticker'], df['name'] = row['ticker'], row['name']
    return df  # quarters as Periods; finish() turns them into labels and dates


def finish(df, row):
    df = df.copy()
    df['date'] = df['quarter'].map(lambda p: p.start_time)
    df['quarter'] = df['quarter'].astype(str)
    df['ticker'], df['name'] = row['ticker'], row['name']
    return df.reindex(columns=COLS)


def with_valuations(fin, row, prices, splits):
    """Split-adjust EPS and shares, fill missing EPS, add the valuation rows, then finish the table."""
    if fin.empty:
        return pd.DataFrame(columns=COLS)
    fin = fill_eps(split_adjust(fin, splits))
    val = valuation_rows(fin, prices)
    return finish(pd.concat([fin, val], ignore_index=True) if len(val) else fin, row)


def split_adjust(df, splits):
    """Restate EPS and diluted shares for stock splits made after the filing each figure came from
    (splits: Series of split ratios indexed by date, e.g. NVIDIA 10.0 on 2024-06-10)."""
    if splits is None or splits.empty:
        return df
    df = df.copy()
    rows = df['metric'].isin(['eps_diluted', 'diluted_shares']) & df['filed'].notna()
    factor = pd.Series(1.0, index=df.index)
    factor[rows] = df.loc[rows, 'filed'].map(lambda d: float(splits[splits.index > d].prod()))
    eps, sh = df['metric'] == 'eps_diluted', df['metric'] == 'diluted_shares'
    df.loc[eps, 'value'] = df.loc[eps, 'value'] / factor[eps]
    df.loc[sh, 'value'] = df.loc[sh, 'value'] * factor[sh]
    changed = factor.index[factor != 1]
    df.loc[changed, 'tag'] = df.loc[changed, 'tag'] + ' (split-adjusted)'
    return df


def fill_eps(df):
    """EPS for quarters without a reported figure (most Q4s): net income / diluted shares of that quarter
    (or the quarter before, when Q4 shares aren't reported)."""
    w = df.pivot_table(index='quarter', columns='metric', values='value', aggfunc='last').sort_index()
    if not {'net_income', 'diluted_shares'} <= set(w.columns):
        return df
    shares = w['diluted_shares'].reindex(pd.period_range(w.index.min(), w.index.max(), freq='Q')).ffill(limit=1)
    eps = w['eps_diluted'] if 'eps_diluted' in w else pd.Series(index=w.index, dtype=float)
    missing = w.index[eps.reindex(w.index).isna() & w['net_income'].notna()]
    new = [{'metric': 'eps_diluted', 'quarter': q, 'value': w.at[q, 'net_income'] / shares.get(q),
            'unit': 'USD/shares', 'method': 'derived', 'tag': 'derived: net income / diluted shares'}
           for q in missing if pd.notna(shares.get(q)) and shares.get(q) > 0]
    return pd.concat([df, pd.DataFrame(new)], ignore_index=True) if new else df


def valuation_rows(df, prices):
    """Valuation metrics per calendar quarter (as of its last close, or the latest close for the current
    quarter), from the latest four reported quarters up to it. prices: split-adjusted daily closes."""
    if prices is None or prices.empty or df.empty:
        return pd.DataFrame()
    w = df.pivot_table(index='quarter', columns='metric', values='value', aggfunc='last').sort_index()
    last_close = prices.index.max()
    rows = []
    for q in pd.period_range(w.index.min() + 3, pd.Period(last_close, 'Q'), freq='Q'):
        asof = min(q.end_time.normalize(), last_close)
        price = prices.asof(asof)
        done = w[w.index <= q]
        if pd.isna(price) or len(done) < 4 or done.index[-1] < q - 1:  # need recent results
            continue
        last4 = done.tail(4)
        if (last4.index[-1] - last4.index[0]).n != 3:  # four quarters in a row
            continue
        ttm = lambda k: last4[k].sum(min_count=4) if k in last4 else float('nan')
        shares = done['diluted_shares'].dropna().iloc[-1] if done.get('diluted_shares', pd.Series()).notna().any() else float('nan')
        mcap = price * shares
        eps = ttm('eps_diluted')
        vals = {'price': price, 'market_cap': mcap, 'eps_ttm': eps, 'pe_ttm': price / eps if eps > 0 else float('nan'),
                'ps_ttm': mcap / ttm('revenue'), 'fcf_yield': ttm('free_cash_flow') / mcap * 100}
        for m, v in vals.items():
            if pd.notna(v):
                rows.append({'metric': m, 'quarter': q, 'value': v, 'period_end': asof, 'method': 'derived',
                             'unit': {'price': 'USD', 'market_cap': 'USD', 'eps_ttm': 'USD/shares'}.get(m, 'ratio' if m != 'fcf_yield' else '%'),
                             'tag': f'Yahoo close {asof:%Y-%m-%d} x SEC figures (results through {done.index[-1]})'})
    return pd.DataFrame(rows)


def prices_and_splits(ticker):
    """Daily closes adjusted for splits only (not dividends), and the split history, from Yahoo Finance."""
    import yfinance as yf
    h = yf.Ticker(ticker).history(period='max', auto_adjust=False)
    h.index = h.index.tz_localize(None).normalize()
    splits = h.loc[h['Stock Splits'] > 0, 'Stock Splits']
    return h['Close'].dropna(), splits


def pull(companies=None, log=print):
    """Fetch every company in companies.csv from SEC EDGAR, plus prices from Yahoo for the valuations.
    Returns (table, failures)."""
    companies = load_companies() if companies is None else companies
    frames, failed = [], []
    for _, row in companies.iterrows():
        try:
            r = requests.get(FACTS_URL.format(cik=row['cik']), headers=SEC_HEADERS, timeout=60)
            r.raise_for_status()
            fin = company_financials(row, r.json())
        except Exception as e:
            failed.append(f"SEC {row['ticker']}: {str(e)[:80]}")
            continue
        try:  # valuations need prices; without them the financials are still kept
            prices, splits = prices_and_splits(row['ticker'])
        except Exception as e:
            prices, splits = None, None
            failed.append(f"Yahoo {row['ticker']}: {str(e)[:80]}")
        fin = with_valuations(fin, row, prices, splits)
        frames.append(fin)
        time.sleep(0.2)  # SEC allows 10 requests a second
    fin = pd.concat(frames, ignore_index=True) if frames else pd.DataFrame(columns=COLS)
    log(f"SEC: {fin['ticker'].nunique()} of {len(companies)} companies, {len(fin):,} rows")
    return fin, failed


def save(fin):
    tmp = FIN_FILE.with_suffix('.tmp')
    fin.to_parquet(tmp, index=False)
    tmp.replace(FIN_FILE)


def load():
    return pd.read_parquet(FIN_FILE) if FIN_FILE.exists() else pd.DataFrame(columns=COLS)


def table(tickers=None, metrics=None, start=None, wide=True, fin=None):
    """Query the saved table. wide=True: one row per company x quarter, one column per metric."""
    fin = load() if fin is None else fin
    if tickers is not None:
        fin = fin[fin['ticker'].isin(tickers)]
    if metrics is not None:
        fin = fin[fin['metric'].isin(metrics)]
    if start is not None:
        fin = fin[fin['date'] >= pd.Timestamp(start)]
    if not wide:
        return fin
    w = fin.pivot_table(index=['ticker', 'name', 'quarter'], columns='metric', values='value', aggfunc='last')
    return w[[m for m in METRIC_NAMES if m in w.columns]].reset_index()


def scorecard(fin, tickers):
    """Latest quarter per company: revenue, growth, margins, profit, capex, FCF (trailing 4 quarters for the
    last two), each vs a year earlier. Dollars in billions."""
    w = table(tickers, fin=fin)
    rows = []
    for t, g in w.groupby('ticker', sort=False):
        g = g.set_index('quarter').sort_index()
        #valuation now: the latest quarter that has one (the current quarter, priced at the latest close)
        val = g[g['market_cap'].notna()].iloc[-1] if 'market_cap' in g and g['market_cap'].notna().any() else pd.Series(dtype=float)
        vget = lambda k: val.get(k, float('nan'))
        g = g[g.get('revenue').notna()] if 'revenue' in g else g
        if g.empty:
            continue
        q = g.index[-1]
        yago = str(pd.Period(q) - 4)
        cur, old = g.loc[q], g.loc[yago] if yago in g.index else pd.Series(dtype=float)
        get = lambda s, k: s.get(k, float('nan'))
        ttm = lambda k: g[k].tail(4).sum(min_count=4) if k in g and len(g) >= 4 else float('nan')
        ttm_old = lambda k: g[k].iloc[-8:-4].sum(min_count=4) if k in g and len(g) >= 8 else float('nan')
        rows.append({'ticker': t, 'Quarter': q, 'Revenue $B': get(cur, 'revenue') / 1e9,
                     'Rev. YoY %': (get(cur, 'revenue') / get(old, 'revenue') - 1) * 100,
                     'Op. margin %': get(cur, 'operating_income') / get(cur, 'revenue') * 100,
                     'Margin chg. (pp)': (get(cur, 'operating_income') / get(cur, 'revenue')
                                          - get(old, 'operating_income') / get(old, 'revenue')) * 100,
                     'Net income $B': get(cur, 'net_income') / 1e9,
                     'Capex $B': get(cur, 'capex') / 1e9,
                     'Capex YoY %': (get(cur, 'capex') / get(old, 'capex') - 1) * 100,
                     'Capex / revenue %': get(cur, 'capex') / get(cur, 'revenue') * 100,
                     'FCF 4Q $B': ttm('free_cash_flow') / 1e9,
                     'FCF 4Q yr ago $B': ttm_old('free_cash_flow') / 1e9,
                     'Mkt cap $B': vget('market_cap') / 1e9, 'P/E (TTM)': vget('pe_ttm'), 'EPS (TTM) $': vget('eps_ttm'),
                     'P/S (TTM)': vget('ps_ttm'), 'FCF yield %': vget('fcf_yield'), 'Price $': vget('price')})
    return pd.DataFrame(rows)


#series added to the main data file (so the charts, Explorer and summaries can use them): name, divide by, units
SERIES_METRICS = {'revenue': ('Revenue', 1e9, 'Bil. $'), 'operating_income': ('Operating income', 1e9, 'Bil. $'),
                  'net_income': ('Net income', 1e9, 'Bil. $'), 'capex': ('Capex', 1e9, 'Bil. $'),
                  'free_cash_flow': ('Free cash flow', 1e9, 'Bil. $'), 'market_cap': ('Market cap', 1e9, 'Bil. $'),
                  'eps_ttm': ('EPS (TTM)', 1, '$ per share'), 'pe_ttm': ('P/E (TTM)', 1, 'Ratio')}


def to_series(fin, companies=None):
    """Long rows in the main data format: CO_{TICKER}_{METRIC} (see SERIES_METRICS), CO_{TICKER}_OPMARGIN (%),
    and CO_HYPERSCALERS_CAPEX: capex summed over the 'Hyperscaler' group, for quarters every one has reported."""
    companies = load_companies() if companies is None else companies
    out = []
    for c in companies.itertuples():
        g = fin[fin['ticker'] == c.ticker]
        group = c.groups[0] if c.groups and c.groups[0] else 'Other'
        for m, (name, div, units) in SERIES_METRICS.items():
            s = g[g['metric'] == m]
            out.append(pd.DataFrame({'series_id': f'CO_{c.ticker}_{m.upper()}', 'label': f'{c.name}: {name}',
                                     'category': f'Companies - {group}', 'frequency': 'Q', 'units': units,
                                     'source': 'SEC', 'date': s['date'], 'value': s['value'] / div}))
        w = g.pivot_table(index='date', columns='metric', values='value', aggfunc='last')
        if {'revenue', 'operating_income'} <= set(w.columns):
            m = (w['operating_income'] / w['revenue'] * 100).dropna()
            out.append(pd.DataFrame({'series_id': f'CO_{c.ticker}_OPMARGIN', 'label': f'{c.name}: Operating margin',
                                     'category': f'Companies - {group}', 'frequency': 'Q', 'units': '%',
                                     'source': 'SEC', 'date': m.index, 'value': m.values}))
    hyper = [c.ticker for c in companies.itertuples() if 'Hyperscaler' in c.groups]
    cap = fin[(fin['metric'] == 'capex') & fin['ticker'].isin(hyper)].pivot_table(index='date', columns='ticker', values='value')
    total = cap.dropna().sum(axis=1) / 1e9
    out.append(pd.DataFrame({'series_id': 'CO_HYPERSCALERS_CAPEX', 'label': 'Hyperscalers: Capex (total)',
                             'category': 'Companies - Hyperscaler', 'frequency': 'Q', 'units': 'Bil. $', 'source': 'SEC',
                             'date': total.index, 'value': total.values}))
    return pd.concat(out, ignore_index=True).dropna(subset=['value'])
