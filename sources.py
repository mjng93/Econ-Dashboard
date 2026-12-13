"""Sources and citations for every chart.

FRED series: the agency behind each one (BLS, BEA, Census, ...) comes from FRED's own release records,
looked up once and saved in data/sources.json (refresh.py keeps it current). Other sources and the research
behind the analytical charts are listed here by hand, with links (all checked Dec 2026).
"""
import json
import time

import pandas as pd

import econ_helpers as eh

SOURCES_FILE = eh.DATA_DIR / 'sources.json'

FRED_SERIES = 'https://fred.stlouisfed.org/series/{id}'
FRED_RELEASE = 'https://fred.stlouisfed.org/release?rid={id}'

#sources that aren't FRED: (name, link)
OTHER = {
    'Yahoo': ('Yahoo Finance', 'https://finance.yahoo.com/quote/{id}'),
    'Zillow': ('Zillow Home Value Index', 'https://www.zillow.com/research/data/'),
    'Indeed': ('Indeed Hiring Lab Wage Tracker', 'https://github.com/hiring-lab/indeed-wage-tracker'),
    'BIS': ('BIS data portal', 'https://data.bis.org/topics/{topic}'),
    'SEC': ('SEC EDGAR company filings (10-Q / 10-K)', 'https://www.sec.gov/edgar'),
    'NY Fed': ('New York Fed: Measuring the Natural Rate of Interest', 'https://www.newyorkfed.org/research/policy/rstar'),
    'SF Fed': ('San Francisco Fed: quarterly TFP (Fernald)',
               'https://www.frbsf.org/research-and-insights/data-and-indicators/total-factor-productivity-tfp/'),
}

#research cited on the charts: key -> (citation, link)
PAPERS = {
    'figura_waller': ('Figura & Waller (2022), FEDS Notes',
                      'https://www.federalreserve.gov/econres/notes/feds-notes/what-does-the-beveridge-curve-tell-us-about-the-likelihood-of-a-soft-landing-20220729.html'),
    'bds': ('Blanchard, Domash & Summers (2022), PIIE', 'https://www.piie.com/publications/policy-briefs/bad-news-fed-beveridge-space'),
    'blm': ('Ball, Leigh & Mishra (2022), Brookings Papers', 'https://www.brookings.edu/articles/understanding-u-s-inflation-during-the-covid-era/'),
    'bb': ('Bernanke & Blanchard (2023), Brookings', 'https://www.brookings.edu/articles/what-caused-the-u-s-pandemic-era-inflation/'),
    'be': ('Benigno & Eggertsson (2023), NBER w31197', 'https://www.nber.org/papers/w31197'),
    'fj': ('Faberman & Justiniano (2015), Chicago Fed Letter 337', 'https://www.chicagofed.org/publications/chicago-fed-letter/2015/337'),
    'mpv': ('Moscarini & Postel-Vinay (2023), NBER w31466', 'https://www.nber.org/papers/w31466'),
    #long run (r*, u*, productivity, labor share)
    'hlw': ('Holston, Laubach & Williams (2023), NY Fed Staff Report 1063', 'https://www.newyorkfed.org/research/staff_reports/sr1063'),
    'fernald': ('Fernald (2012), "A Quarterly, Utilization-Adjusted Series on TFP", SF Fed',
                'https://www.frbsf.org/research-and-insights/data-and-indicators/total-factor-productivity-tfp/'),
    'syverson': ('Syverson (2017), "Challenges to Mismeasurement Explanations for the US Productivity Slowdown", JEP',
                 'https://www.aeaweb.org/articles?id=10.1257/jep.31.2.165'),
    'jcurve': ('Brynjolfsson, Rock & Syverson (2018), "The Productivity J-Curve", NBER w25148', 'https://www.nber.org/papers/w25148'),
    'superstar': ('Autor, Dorn, Katz, Patterson & Van Reenen (2017), "The Fall of the Labor Share and the Rise of Superstar Firms", NBER w23396',
                  'https://www.nber.org/papers/w23396'),
    'kn': ('Karabarbounis & Neiman (2013), "The Global Decline of the Labor Share", NBER w19136', 'https://www.nber.org/papers/w19136'),
    #tech and AI
    'acemoglu_ai': ('Acemoglu (2024), "The Simple Macroeconomics of AI", NBER w32487', 'https://www.nber.org/papers/w32487'),
    'gen_ai_work': ('Brynjolfsson, Li & Raymond (2023), "Generative AI at Work", NBER w31161', 'https://www.nber.org/papers/w31161'),
    'gpts': ('Eloundou, Manning, Mishkin & Rock (2023), "GPTs are GPTs", arXiv 2303.10130', 'https://arxiv.org/abs/2303.10130'),
    'canaries': ('Brynjolfsson, Chandar & Chen (2025), "Canaries in the Coal Mine?", Stanford Digital Economy Lab',
                 'https://digitaleconomy.stanford.edu/publications/canaries-in-the-coal-mine/'),
    'humlum': ('Humlum & Vestergaard (2025), "Still Waters, Rapid Currents", NBER w33777', 'https://www.nber.org/papers/w33777'),
    'adoption': ('Bick, Blandin & Deming (2024), "The Rapid Adoption of Generative AI", NBER w32966', 'https://www.nber.org/papers/w32966'),
    #e-commerce and marketplaces
    'goolsbee_klenow': ('Goolsbee & Klenow (2018), "Internet Rising, Prices Falling", NBER w24649', 'https://www.nber.org/papers/w24649'),
    'p2p': ('Einav, Farronato & Levin (2015), "Peer-to-Peer Markets", NBER w21496', 'https://www.nber.org/papers/w21496'),
}

#custom panels: extra sources (name, link) and research keys, on top of the series they draw
PANELS = {
    'fed_watch': ([('Federal Reserve: FOMC calendar and statements', 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm'),
                   ('Summary of Economic Projections via FRED', FRED_RELEASE.format(id=326))], []),
    'recession_risk': ([('New York Fed: yield curve as a leading indicator', 'https://www.newyorkfed.org/research/capital_markets/ycfaq')], []),
    'inflation_nowcast': ([('Cleveland Fed: inflation nowcasting', 'https://www.clevelandfed.org/indicators-and-data/inflation-nowcasting')], []),
    'revisions': ([('ALFRED (archival FRED, every past release)', 'https://alfred.stlouisfed.org/')], []),
    'beveridge': ([], ['figura_waller', 'bds']),
    'vu_phillips': ([('Atlanta Fed Wage Growth Tracker', 'https://www.atlantafed.org/chcs/wage-growth-tracker')], ['blm', 'bb', 'be']),
    'quits_wages': ([('Atlanta Fed Wage Growth Tracker', 'https://www.atlantafed.org/chcs/wage-growth-tracker')], ['fj', 'mpv']),
    'gdp_mix': ([('BEA: GDP by industry', 'https://www.bea.gov/data/gdp/gdp-industry')], []),
    'jobs_mix': ([('BLS: Current Employment Statistics', 'https://www.bls.gov/ces/')], []),
    'state_map': ([('BLS: state unemployment and payrolls', 'https://www.bls.gov/lau/'),
                   ('FHFA House Price Index', 'https://www.fhfa.gov/data/hpi')], []),
    'metro_homes': ([('Zillow Home Value Index', 'https://www.zillow.com/research/data/')], []),
    'global_snapshot': ([('BIS: policy rates', 'https://data.bis.org/topics/CBPOL'), ('BIS: consumer prices', 'https://data.bis.org/topics/CPI')], []),
    'hyperscaler_capex': ([], ['acemoglu_ai', 'jcurve']),
    'big_tech': ([], []),
    'anthropic': ([('Anthropic IPO prospectus and filings (SEC EDGAR)', 'https://www.sec.gov/cgi-bin/browse-edgar?action=getcompany&CIK=2130357&type=&dateb=&owner=include&count=40')], []),
    'ecommerce_companies': ([], ['p2p']),
    'productivity_eras': ([('BLS: Productivity and Costs', 'https://www.bls.gov/productivity/')], ['fernald', 'syverson', 'jcurve']),
    #tuple panels (matched by title in ph.panel)
    'The neutral rate of interest (r*)': ([], ['hlw']),
    'r* around the world': ([], ['hlw']),
    'Unemployment vs its natural rate (u*)': ([('CBO: budget and economic data', 'https://www.cbo.gov/data/budget-economic-data')], []),
    'Output gap': ([('CBO: budget and economic data', 'https://www.cbo.gov/data/budget-economic-data')], ['hlw']),
    'Trend growth': ([], ['hlw']),
    'Productivity growth': ([], ['fernald', 'jcurve']),
    "Labor's share of income": ([], ['superstar', 'kn']),
    'Pay and productivity': ([], []),
    'Tech investment and GDP growth': ([], ['jcurve', 'acemoglu_ai']),
    'Job postings in AI-exposed fields': ([], ['gpts', 'canaries', 'humlum']),
    'Tech jobs': ([], ['gen_ai_work', 'adoption']),
    'Online share of retail': ([('Census: Quarterly Retail E-Commerce Sales', 'https://www.census.gov/retail/ecommerce.html')], ['goolsbee_klenow']),
}


def update(log=print):
    """Look up the release and source agency of every FRED series in the catalog (only new ones hit the API)."""
    import fed_watch as fw
    catalog = pd.read_csv(eh.CATALOG_FILE)
    ids = fw.release_ids(catalog.loc[catalog['source'] == 'FRED', 'series_id'].tolist())
    old = load()
    releases = old.get('releases', {})
    for rid in {str(v['id']) for v in ids.values()} - set(releases):
        try:
            src = fw.fred_json('release/sources', release_id=rid)['sources']
            releases[rid] = [{'name': s['name'], 'link': s.get('link', '')} for s in src]
        except Exception:
            releases[rid] = []
        time.sleep(0.3)
    out = {'series': {sid: {'release': v['name'], 'release_id': v['id']} for sid, v in ids.items()}, 'releases': releases}
    tmp = SOURCES_FILE.with_suffix('.tmp')
    tmp.write_text(json.dumps(out, indent=1))
    tmp.replace(SOURCES_FILE)
    log(f'sources: {len(out["series"])} FRED series across {len(releases)} releases')


def load():
    return json.loads(SOURCES_FILE.read_text()) if SOURCES_FILE.exists() else {}


def links(series_ids, catalog, saved, panel=None, max_series=12, as_parts=False):
    """Source line for a chart: the agencies (from FRED's release records) with links, each series linked on FRED
    (or Yahoo / BIS / ...), and any research the chart draws on. Markdown text, or the pieces with as_parts=True."""
    agencies, series, notes = {}, [], []
    for sid in dict.fromkeys(series_ids):
        if sid not in catalog.index:
            continue
        kind = catalog.at[sid, 'source']
        if kind == 'FRED':
            rel = saved.get('series', {}).get(sid)
            if rel:
                for a in saved.get('releases', {}).get(str(rel['release_id']), []):
                    agencies.setdefault(a['name'], a['link'])
            series.append((sid, FRED_SERIES.format(id=sid)))
        elif kind == 'Yahoo':
            series.append((sid, OTHER['Yahoo'][1].format(id=sid)))
            agencies.setdefault('Yahoo Finance', 'https://finance.yahoo.com/')
        elif kind == 'BIS':
            topic = 'CBPOL' if 'POLICY' in sid else 'CPI'
            series.append((catalog.at[sid, 'label'].split(': ')[-1] + (' policy rate' if topic == 'CBPOL' else ' CPI'),
                           OTHER['BIS'][1].format(topic=topic)))
            agencies.setdefault('Bank for International Settlements', 'https://data.bis.org/')
        elif kind in OTHER:
            agencies.setdefault(*OTHER[kind])
        elif kind == 'Derived':
            notes.append(f'{catalog.at[sid, "label"]} computed from FRED series.')
    extra, papers = PANELS.get(panel, ([], []))
    for name, url in extra:
        agencies.setdefault(name, url)
    parts = {'agencies': list(agencies.items()), 'series': series[:max_series], 'more': max(0, len(series) - max_series),
             'notes': notes, 'papers': [PAPERS[p] for p in papers]}
    if as_parts:
        return parts if (parts['agencies'] or parts['series'] or parts['papers']) else None
    md = lambda name, url: f'[{name}]({url})' if url else name
    out = []
    if parts['agencies']:
        out.append('Source: ' + ', '.join(md(*x) for x in parts['agencies']))
    if parts['series']:
        out.append('Series: ' + ', '.join(md(*x) for x in parts['series']) + (f" and {parts['more']} more" if parts['more'] else ''))
    out += notes
    if parts['papers']:
        out.append('Research: ' + '; '.join(md(*x) for x in parts['papers']))
    return '. '.join(o.rstrip('.') for o in out) + '.' if out else ''
