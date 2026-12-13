"""New economic research, for the Research page and "related research" on each Deep Dive section.

Sources (each pulled on its own, so one being down doesn't stop the others):
  Fed Board      FEDS Notes, FEDS working papers, IFDP (RSS)
  NY Fed         Liberty Street Economics (RSS)
  SF Fed         Economic Letter (listing page; not in their RSS feed)
  Brookings      articles (RSS; covers every topic, so Claude drops the non-economics ones)
  PIIE           policy briefs, working papers, Realtime Economics (research page; no RSS)
  NBER           new working papers via Crossref (NBER blocks scripts; Crossref has titles + authors, no abstracts)
  AEA journals   AER, AER: Insights, JEP, AEJs via Crossref (with abstracts)
  arXiv          economics / finance / computers-and-society preprints on AI, platforms, e-commerce and
                 productivity (arXiv API; the newest work on these topics often appears here first)

Then Claude reads each new item once:
  tag_items()     Sonnet 5.5: relevant to the dashboard's audience? importance 1-3, a 2-sentence plain-English
                  takeaway, and which dashboard sections it speaks to
  weekly_picks()  Opus 5.5, once a week: the 5 most worth reading, each with why it matters now

Stored in data/research.parquet (one row per item, kept a year) and data/research_picks.json.
Run by refresh.py; notebooks/04_research_feed.ipynb shows each source.
"""
import html
import json
import re
import time
from datetime import datetime

import pandas as pd
import requests

import econ_helpers as eh
from sections import DEEP_DIVE

RESEARCH_FILE = eh.DATA_DIR / 'research.parquet'
PICKS_FILE = eh.DATA_DIR / 'research_picks.json'
TAG_MODEL = 'claude-sonnet-5-5'
PICKS_MODEL = 'claude-opus-5-5'
KEEP_DAYS = 365
UA = {'User-Agent': 'Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) '
                    'Chrome/120 Safari/537.36'}
#dashboard sections plus a few research topics that don't have their own section
TOPICS = list(DEEP_DIVE) + ['Fiscal policy', 'Trade & international', 'Banking & finance', 'Other']
COLS = ['url', 'source', 'kind', 'title', 'authors', 'date', 'abstract']


def clean(text, limit=1500):
    """Plain text from HTML / JATS XML, trimmed."""
    text = html.unescape(re.sub(r'<[^>]+>', ' ', text or ''))
    return re.sub(r'\s+', ' ', text).strip()[:limit]


# ---- fetchers: each returns a frame with COLS ---------------------------------------------------

def from_rss(source, url, kind, drop_prefix=''):
    import feedparser
    feed = feedparser.parse(requests.get(url, headers=UA, timeout=60).content)
    rows = [{'url': e.link, 'source': source, 'kind': kind, 'title': clean(e.title).removeprefix(drop_prefix),
             'authors': clean(e.get('author', '')), 'date': pd.Timestamp(*e.published_parsed[:6]),
             'abstract': clean(e.get('summary', ''))} for e in feed.entries]
    return pd.DataFrame(rows, columns=COLS)


def from_crossref(source, path, kind, rows=60, date_field='published'):
    """Crossref's free API (no key). path is e.g. 'prefixes/10.3386' (NBER) or 'journals/0002-8282' (AER)."""
    r = requests.get(f'https://api.crossref.org/{path}/works', timeout=60,
                     params={'sort': 'created', 'order': 'desc', 'rows': rows,
                             'select': 'title,DOI,created,published,abstract,author,container-title'})
    r.raise_for_status()
    out = []
    for i in r.json()['message']['items']:
        title = clean((i.get('title') or [''])[0])
        if not title or re.match(r'(Retraction|Correction|Erratum|Front Matter|Recent Books|Notes|Report of)', title):
            continue
        if date_field == 'created':
            date = pd.Timestamp(i['created']['date-time']).tz_localize(None)
        else:
            parts = i['published']['date-parts'][0] + [1, 1]
            date = pd.Timestamp(*parts[:3])
        authors = ', '.join(f"{a.get('given', '')} {a.get('family', '')}".strip() for a in i.get('author', [])[:6])
        out.append({'url': f"https://doi.org/{i['DOI']}", 'source': source, 'kind': kind, 'title': title,
                    'authors': authors, 'date': date, 'abstract': clean(i.get('abstract', ''))})
    return pd.DataFrame(out, columns=COLS)


ARXIV_URL = 'https://export.arxiv.org/api/query'
#economics, finance and computers & society, filtered to the topics the Tech & AI and E-commerce sections cover
ARXIV_QUERY = ('(cat:econ.GN OR cat:econ.EM OR cat:econ.TH OR cat:q-fin.GN OR cat:cs.CY) AND '
               '(abs:"artificial intelligence" OR abs:"generative AI" OR abs:"large language model" OR abs:"e-commerce" '
               'OR abs:marketplace OR abs:"online platform" OR abs:"two-sided" OR abs:automation OR abs:"labor market" '
               'OR abs:productivity OR abs:"data center")')


def from_arxiv(rows=80):
    import feedparser
    r = requests.get(ARXIV_URL, headers=UA, timeout=60, params={'search_query': ARXIV_QUERY, 'sortBy': 'submittedDate',
                                                               'sortOrder': 'descending', 'max_results': rows})
    r.raise_for_status()
    feed = feedparser.parse(r.content)
    out = [{'url': re.sub(r'v\d+$', '', e.link), 'source': 'arXiv',
            'kind': 'Preprint (' + e.get('arxiv_primary_category', {}).get('term', 'arXiv') + ')',
            'title': clean(e.title), 'authors': ', '.join(a.get('name', '') for a in e.get('authors', [])[:6]),
            'date': pd.Timestamp(*e.published_parsed[:6]), 'abstract': clean(e.get('summary', ''))} for e in feed.entries]
    return pd.DataFrame(out, columns=COLS)


def page_meta(url):
    """Title, description and publish date from a page's metadata."""
    t = requests.get(url, headers=UA, timeout=60).text
    g = lambda p: m.group(1) if (m := re.search(p, t, re.S)) else ''
    date = (g(r'"datePublished":\s*"([^"]+)"') or g(r'<meta property="article:published_time" content="([^"]*)"')
            or g(r'<time[^>]*datetime="([^"]+)"'))
    return {'title': clean(g(r'<meta property="og:title" content="([^"]*)"')).removesuffix(' - San Francisco Fed'),
            'abstract': clean(g(r'<meta (?:name|property)="(?:og:)?description" content="([^"]*)"')),
            'date': pd.Timestamp(date).tz_localize(None) if date and pd.Timestamp(date).tz is None else
                    pd.Timestamp(date).tz_convert(None) if date else pd.NaT}


def from_listing(source, listing_url, pattern, kind, known, base='', max_new=15):
    """Sites with no feed: find item links on a listing page, then read each new one's metadata."""
    page = requests.get(listing_url, headers=UA, timeout=60).text
    links = [base + l for l in dict.fromkeys(re.findall(pattern, page))]
    rows = []
    for url in [l for l in links if l not in known][:max_new]:
        rows.append({'url': url, 'source': source, 'kind': kind, 'authors': '', **page_meta(url)})
        time.sleep(1)
    return pd.DataFrame(rows, columns=COLS)


def fetch_all(known=()):
    """New items from every source. Returns (frame, {source: count or error})."""
    known = set(known)
    fed = 'https://www.federalreserve.gov/feeds/'
    jobs = {
        'FEDS Notes': lambda: from_rss('Fed Board', fed + 'feds_notes.xml', 'FEDS Note', 'FEDS Note: '),
        'FEDS': lambda: from_rss('Fed Board', fed + 'feds.xml', 'FEDS working paper', 'FEDS Paper: '),
        'IFDP': lambda: from_rss('Fed Board', fed + 'ifdp.xml', 'IFDP working paper', 'IFDP Paper: '),
        'Liberty Street': lambda: from_rss('NY Fed', 'https://libertystreeteconomics.newyorkfed.org/feed/', 'Liberty Street Economics'),
        'SF Fed': lambda: from_listing('SF Fed', 'https://www.frbsf.org/research-and-insights/publications/economic-letter/',
                                       r'href="(https://www\.frbsf\.org/research-and-insights/publications/economic-letter/20\d\d/\d\d/[^"]+)"',
                                       'Economic Letter', known),
        #Brookings' feed holds only the latest 10 articles: read a few pages back (more on the first run)
        'Brookings': lambda: pd.concat([from_rss('Brookings', f'https://www.brookings.edu/feed/?post_type=article&paged={n}', 'Article')
                                        for n in range(1, 3 if known else 8)]),
        'PIIE': lambda: from_listing('PIIE', 'https://www.piie.com/research',
                                     r'href="(/(?:publications/(?:policy-briefs|working-papers)|blogs/realtime-economics)/20\d\d/[^"#?]+)"',
                                     'Policy brief / paper', known, base='https://www.piie.com'),
        'NBER': lambda: from_crossref('NBER', 'prefixes/10.3386', 'Working paper', rows=80, date_field='created'),
        'arXiv': lambda: from_arxiv(),
    }
    for name, issn in [('AER', '0002-8282'), ('AER: Insights', '2640-205X'), ('JEP', '0895-3309'),
                       ('AEJ: Macro', '1945-7707'), ('AEJ: Policy', '1945-7731'), ('AEJ: Applied', '1945-7782')]:
        jobs[name] = lambda issn=issn, name=name: from_crossref('AEA', f'journals/{issn}', name, rows=20)
    frames, counts = [], {}
    for name, job in jobs.items():
        try:
            df = job()
            df = df[~df['url'].isin(known)]
            if name == 'Brookings':  # its feed has no summary ("The post ... appeared first on Brookings"): use the description on the article page
                df = df.drop_duplicates('url')
                df['abstract'] = [time.sleep(1) or page_meta(u)['abstract'] for u in df['url']]
            if name == 'PIIE':  # the PIIE listing has no clean kind, so read it off the URL
                df['kind'] = df['url'].str.extract(r'/(policy-briefs|working-papers|realtime-economics)/')[0].map(
                    {'policy-briefs': 'Policy brief', 'working-papers': 'Working paper', 'realtime-economics': 'Realtime Economics'})
            frames.append(df)
            counts[name] = len(df)
        except Exception as e:
            counts[name] = f'failed: {str(e)[:80]}'
    new = pd.concat(frames, ignore_index=True).drop_duplicates('url') if frames else pd.DataFrame(columns=COLS)
    new = new[new['date'] >= pd.Timestamp.today() - pd.Timedelta(days=KEEP_DAYS)]
    return new, counts


# ---- Claude: tag new items, pick the week's best -------------------------------------------------

TAG_SYSTEM = f"""You screen new economics research for a dashboard read by business executives and economists
(U.S. macro, labor, inflation, consumers, business, rates, credit, markets and housing), run by the data lead of an
e-commerce marketplace. Give extra weight to work on AI and its economic effects (adoption, productivity, jobs,
investment and data centers), technology firms, online platforms and marketplaces, e-commerce, pricing and
digital consumers. arXiv preprints are not peer reviewed: count them as relevant when they bring data or careful
empirical work on these topics, and drop purely technical machine-learning papers with no economic angle.

For each item (title, source, abstract when available):
- relevant: true if it is economics or finance research/analysis this audience might read; false for
  everything else (foreign policy, governance, health or education studies with no economic angle, events, etc.).
- importance: 1 = niche or narrow, 2 = solid and useful, 3 = should be on a busy economist's radar this week
  (new evidence on a live policy question, a widely discussed topic, or an influential author or venue).
- takeaway: two plain-English sentences: what it finds and why it matters. Only what the title and abstract
  support; if there is no abstract, say what the paper studies rather than inventing findings.
- sections: 1-3 topics from this list: {', '.join(TOPICS)}."""


def tag_schema():
    item = {'type': 'object', 'additionalProperties': False,
            'required': ['id', 'relevant', 'importance', 'takeaway', 'sections'],
            'properties': {'id': {'type': 'integer'}, 'relevant': {'type': 'boolean'},
                           'importance': {'type': 'integer', 'enum': [1, 2, 3]}, 'takeaway': {'type': 'string'},
                           'sections': {'type': 'array', 'items': {'type': 'string', 'enum': TOPICS}}}}
    return {'type': 'object', 'additionalProperties': False, 'required': ['items'],
            'properties': {'items': {'type': 'array', 'items': item}}}


def claude_json(client, model, system, prompt, schema, effort):
    """One Claude call with JSON output; Opus/Sonnet 5.5 fall back server-side if they decline."""
    response = client.beta.messages.create(
        model=model, max_tokens=16000, system=system,
        messages=[{'role': 'user', 'content': prompt}],
        output_config={'effort': effort, 'format': {'type': 'json_schema', 'schema': schema}},
        betas=['server-side-fallback-2026-07-01'], fallbacks='default',
    )
    if response.stop_reason in ('refusal', 'max_tokens'):
        raise RuntimeError(f'Claude stopped early: {response.stop_reason}')
    return json.loads(next(b.text for b in response.content if b.type == 'text'))


def tag_items(items, client, batch=25):
    """Adds relevant / importance / takeaway / sections to items (a frame of new, untagged rows)."""
    items = items.reset_index(drop=True).copy()
    for col in ['relevant', 'importance', 'takeaway', 'sections']:
        items[col] = None
    for start in range(0, len(items), batch):
        chunk = items.iloc[start:start + batch]
        prompt = '\n\n'.join(f"[{i}] {r.title}\nSource: {r.source} ({r.kind}), {r.date:%b %d, %Y}"
                             + (f'\nAuthors: {r.authors}' if r.authors else '')
                             + (f'\nAbstract: {r.abstract}' if r.abstract else '\n(no abstract)')
                             for i, r in chunk.iterrows())
        out = claude_json(client, TAG_MODEL, TAG_SYSTEM, prompt + '\n\nTag every item above.', tag_schema(), 'low')
        for t in out['items']:
            if t['id'] in chunk.index:
                items.at[t['id'], 'relevant'] = t['relevant']
                items.at[t['id'], 'importance'] = t['importance']
                items.at[t['id'], 'takeaway'] = t['takeaway']
                items.at[t['id'], 'sections'] = ', '.join(t['sections'])
    items['tagged_at'] = pd.Timestamp.now().floor('s')
    return items


PICKS_SYSTEM = """You pick this week's five most worthwhile reads in new economics research for business executives
and economists. Prefer new evidence on live questions (inflation, the Fed, the labor market, AI and productivity,
tariffs and trade, housing, consumers, financial stability), a mix of sources, and work a busy reader would
regret missing. The reader runs data at an e-commerce marketplace, so include at least one pick on AI, tech,
platforms or e-commerce when a good one exists. For each pick write one sentence on why it matters now, from the takeaway given; no new facts."""


def weekly_picks(df, client, days=14):
    recent = df[(df['relevant'] == True) & (df['date'] >= pd.Timestamp.today() - pd.Timedelta(days=days))]
    recent = recent.sort_values(['importance', 'date'], ascending=False).head(80).reset_index(drop=True)
    prompt = '\n\n'.join(f'[{i}] {r.title} ({r.source}, {r.date:%b %d}; importance {r.importance})\n{r.takeaway}'
                         for i, r in recent.iterrows())
    schema = {'type': 'object', 'additionalProperties': False, 'required': ['picks'],
              'properties': {'picks': {'type': 'array', 'items': {
                  'type': 'object', 'additionalProperties': False, 'required': ['id', 'why'],
                  'properties': {'id': {'type': 'integer'}, 'why': {'type': 'string'}}}}}}
    out = claude_json(client, PICKS_MODEL, PICKS_SYSTEM, prompt + '\n\nPick five.', schema, 'high')
    picks = [{'url': recent.at[p['id'], 'url'], 'why': p['why']} for p in out['picks'] if p['id'] in recent.index][:5]
    return {'week': f'{datetime.now():%G-W%V}', 'generated_at': datetime.now().isoformat(timespec='seconds'),
            'model': PICKS_MODEL, 'picks': picks}


# ---- run (from refresh.py) -----------------------------------------------------------------------

def load():
    return pd.read_parquet(RESEARCH_FILE) if RESEARCH_FILE.exists() else pd.DataFrame(columns=COLS)


def load_picks():
    return json.loads(PICKS_FILE.read_text()) if PICKS_FILE.exists() else None


def update(client=None, log=print):
    """Fetch new items, tag them (if there's a client), refresh the weekly picks once a week, save."""
    old = load()
    new, counts = fetch_all(old['url'])
    log(f'research: {len(new)} new items ' + str({k: v for k, v in counts.items() if v}))
    for col in ['relevant', 'importance', 'takeaway', 'sections', 'tagged_at']:
        new[col] = None
    df = pd.concat([old, new], ignore_index=True) if len(old) else new
    df = df[df['date'] >= pd.Timestamp.today() - pd.Timedelta(days=KEEP_DAYS)].sort_values('date', ascending=False)
    #Claude screens everything not yet tagged (today's items, plus any fetched while there was no key).
    #If that fails, the items are still saved untagged and get tagged on the next run
    untagged = df['relevant'].isna()
    if client is not None and untagged.any():
        try:
            df = pd.concat([df[~untagged], tag_items(df[untagged], client)], ignore_index=True).sort_values('date', ascending=False)
            log(f'research: Claude tagged {untagged.sum()} items')
        except Exception as e:
            counts['tagging'] = f'failed: {str(e)[:80]}'
            client = None  # no picks either
    tmp = RESEARCH_FILE.with_suffix('.tmp')
    df.to_parquet(tmp, index=False)
    tmp.replace(RESEARCH_FILE)

    picks = load_picks()
    if client is not None and (picks is None or picks['week'] != f'{datetime.now():%G-W%V}'):
        picks = weekly_picks(df, client)
        PICKS_FILE.write_text(json.dumps(picks, indent=2))
        log(f"research: weekly picks for {picks['week']}")
    failed = [k for k, v in counts.items() if isinstance(v, str)]
    return failed
