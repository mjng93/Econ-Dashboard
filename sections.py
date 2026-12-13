"""What each page shows, in one place: the Home tiles and the Deep Dive panels.
The pages draw these, and ai_summary.py writes its summaries from the same series, so the text
always matches what's on screen.

Home tile:        (series_id, transform, title, number format, good direction[, scale])
Deep Dive panel:  (title, caption, [(series_id, transform, short name), ...], number format, y-axis title, extras)
                  or the name of a custom panel drawn in deep_dive.py ('fed_watch', 'yield_curve', 'sectors', 'stocks',
                  'recession_risk', 'inflation_nowcast', 'revisions:<series_id>', 'beveridge', 'vu_phillips',
                  'quits_wages', 'market_moves', 'gdp_mix', 'jobs_mix', 'state_map', 'metro_homes', 'global_snapshot',
                  'hyperscaler_capex', 'big_tech', 'anthropic', 'ecommerce_companies', 'productivity_eras')
extras: kind='line' | 'bar' | 'bar_first' | 'stack', ref={name: y}, table='headline' | 'returns'.
Chart rule: changes over a quarter or less (MoM, QoQ, monthly job gains) are bars; YoY and levels are lines.
"""

HOME_TILES = {
    '🏭 Growth': [
        ('A191RL1Q225SBEA', 'levels', 'Real GDP (QoQ ann.)', '{:.1f}%', 'up'),
        ('GDPC1', 'yoy', 'Real GDP (YoY)', '{:.1f}%', 'up'),
        ('GDPNOW', 'levels', 'GDPNow (current qtr)', '{:.1f}%', 'up'),
        ('CP', 'yoy', 'Corporate profits (YoY)', '{:.1f}%', 'up'),
    ],
    '👷 Labor': [
        ('PAYEMS', 'diff', 'Payrolls (monthly chg.)', '{:+,.0f}K', 'up'),
        ('UNRATE', 'levels', 'Unemployment rate', '{:.1f}%', 'down'),
        ('IC4WSA', 'levels', 'Initial claims (4-wk avg)', '{:,.0f}K', 'down', 1e-3),
        ('CES0500000003', 'yoy', 'Avg. hourly earnings (YoY)', '{:.1f}%', None),
    ],
    '🛒 Inflation & Consumer': [
        ('CPIAUCSL', 'yoy', 'CPI (YoY)', '{:.1f}%', 'down'),
        ('CPILFESL', 'yoy', 'Core CPI (YoY)', '{:.1f}%', 'down'),
        ('PCEPILFE', 'yoy', 'Core PCE (YoY, Fed target 2%)', '{:.1f}%', 'down'),
        ('CPILFESL', 'ann3m', 'Core CPI (3-mo ann.)', '{:.1f}%', 'down'),
        ('PCEC96', 'yoy', 'Real consumer spending (YoY)', '{:.1f}%', 'up'),
        ('RSXFS', 'pct', 'Retail sales (MoM)', '{:.1f}%', 'up'),
        ('UMCSENT', 'levels', 'Consumer sentiment (UM)', '{:.1f}', 'up'),
        ('PSAVERT', 'levels', 'Personal saving rate', '{:.1f}%', None),
    ],
    '⚙️ Business': [
        ('INDPRO', 'yoy', 'Industrial production (YoY)', '{:.1f}%', 'up'),
        ('NEWORDER', 'ann3m', 'Core capex orders (3-mo ann.)', '{:.1f}%', 'up'),
        ('DGORDER', 'yoy', 'Durable goods orders (YoY)', '{:.1f}%', 'up'),
        ('ECOMPCTSA', 'levels', 'E-commerce share of retail', '{:.1f}%', None),
    ],
    '💹 Rates & Markets': [
        ('DFEDTARU', 'levels', 'Fed funds (upper bound)', '{:.2f}%', None),
        ('DGS2', 'levels', '2-year Treasury', '{:.2f}%', None),
        ('DGS10', 'levels', '10-year Treasury', '{:.2f}%', None),
        ('T10Y2Y', 'levels', 'Yield curve (10y - 2y)', '{:.2f}%', None),
        ('^GSPC', 'ytd', 'S&P 500 (YTD)', '{:.1f}%', 'up'),
        ('NASDAQ100', 'ytd', 'Nasdaq 100 (YTD)', '{:.1f}%', 'up'),
        ('BAMLH0A0HYM2', 'levels', 'High-yield spread', '{:.2f}%', 'down'),
        ('VIXCLS', 'levels', 'VIX', '{:.1f}', 'down'),
        ('DTWEXBGS', 'yoy', 'Dollar (YoY)', '{:.1f}%', None),
        ('DCOILWTICO', 'levels', 'Oil (WTI)', '${:.2f}', None),
        ('GC=F', 'ytd', 'Gold (YTD)', '{:.1f}%', None),
        ('CBBTCUSD', 'ytd', 'Bitcoin (YTD)', '{:.1f}%', None),
    ],
    '🏠 Housing': [
        ('MORTGAGE30US', 'levels', '30-yr mortgage rate', '{:.2f}%', 'down'),
        ('HOUST', 'levels', 'Housing starts (ann. rate)', '{:,.0f}K', 'up'),
        ('EXHOSLUSM495S', 'levels', 'Existing home sales (ann. rate)', '{:.2f}M', 'up', 1e-6),
        ('CSUSHPISA', 'yoy', 'Home prices: Case-Shiller (YoY)', '{:.1f}%', None),
    ],
}


PCT = '{:.1f}%'
DEEP_DIVE = {
    'Growth': [
        ('Real GDP growth', 'Quarterly growth at an annual rate (the headline number), with the Atlanta Fed GDPNow '
         'estimate for the quarter in progress.',
         [('A191RL1Q225SBEA', 'levels', 'Real GDP (QoQ ann.)'), ('GDPNOW', 'levels', 'GDPNow'), ('GDPC1', 'yoy', 'Real GDP (YoY)')],
         PCT, '%', dict(kind='bar_first')),
        'recession_risk',
        ('What drives growth', 'Contributions to real GDP growth (percentage points at an annual rate): the bars add up '
         'to the grey line. Inventories and net exports swing a lot from quarter to quarter; consumer spending and '
         'business investment are the underlying signal.',
         [('A191RL1Q225SBEA', 'levels', 'Real GDP growth'), ('DPCERY2Q224SBEA', 'levels', 'Consumer spending'),
          ('A008RY2Q224SBEA', 'levels', 'Business investment'), ('A011RY2Q224SBEA', 'levels', 'Housing'),
          ('A014RY2Q224SBEA', 'levels', 'Inventories'), ('A019RY2Q224SBEA', 'levels', 'Net exports'),
          ('A822RY2Q224SBEA', 'levels', 'Government')], '{:+.2f}', 'pp (ann. rate)', dict(kind='stack')),
        ('GDP components, year over year', 'Year-over-year growth of the main GDP components.',
         [('PCEC96', 'yoy', 'Real consumer spending'), ('GPDIC1', 'yoy', 'Real private investment'),
          ('PNFIC1', 'yoy', 'Business fixed investment'), ('GCEC1', 'yoy', 'Government')], PCT, 'YoY %', {}),
        ('Productivity', 'Output per hour (nonfarm business) drives wages without inflation. Bars: quarterly growth at an '
         'annual rate; line: year over year.',
         [('PRS85006092', 'levels', 'Productivity (QoQ ann.)'), ('OPHNFB', 'yoy', 'Productivity (YoY)')], PCT, '%',
         dict(kind='bar_first')),
        ('Corporate profits', 'Profits drive hiring and capex.', [('CP', 'yoy', 'Corporate profits')], PCT, 'YoY %', {}),
        'revisions:A191RL1Q225SBEA',
    ],
    'Labor': [
        ('Payroll gains', 'Monthly change in nonfarm payrolls (thousands of jobs), the headline of the jobs report.',
         [('PAYEMS', 'diff', 'Payrolls (monthly chg.)')], '{:+,.0f}K', 'Thousands', dict(kind='bar')),
        'revisions:PAYEMS',
        ('Unemployment and the Sahm rule', 'The Sahm rule flags a recession when the 3-month average unemployment rate '
         'rises 0.5 points above its low of the past year.',
         [('UNRATE', 'levels', 'Unemployment (U-3)'), ('U6RATE', 'levels', 'Underemployment (U-6)'),
          ('SAHMREALTIME', 'levels', 'Sahm rule indicator')], PCT, '%', dict(ref={'Sahm trigger 0.5': 0.5})),
        ('Jobless claims', 'Weekly, so the earliest read on layoffs (initial) and how hard it is to find work (continued).',
         [('ICSA', 'levels', 'Initial claims'), ('IC4WSA', 'levels', 'Initial claims (4-wk avg)')], '{:,.0f}', 'Claims', {}),
        ('JOLTS: openings, hires, quits and layoffs', 'Rates as a % of employment. Openings and hires measure demand; '
         'quits measure worker confidence (people quit when outside offers are easy to find) and lead wage growth; '
         'layoffs are the recession signal.',
         [('JTSJOR', 'levels', 'Openings rate'), ('JTSHIR', 'levels', 'Hires rate'), ('JTSQUR', 'levels', 'Quits rate'),
          ('JTSLDR', 'levels', 'Layoffs rate')], PCT, '% of employment', {}),
        ('Tightness: job openings per unemployed person', 'The vacancy-to-unemployment ratio (V/U), the slack measure in '
         'recent Phillips-curve research (Ball, Leigh & Mishra 2022; Bernanke & Blanchard 2023). Above 1 means more '
         'openings than job seekers.',
         [('VU_RATIO', 'levels', 'Openings per unemployed (V/U)')], '{:.2f}', 'Ratio', dict(ref={'1 opening per job seeker': 1})),
        'beveridge',
        'vu_phillips',
        'quits_wages',
        ('Job postings (Indeed)', "Daily job postings on Indeed (index, Feb 1 2020 = 100): a real-time read on hiring "
         "demand that runs weeks ahead of JOLTS. Software development shown for tech hiring.",
         [('IHLIDXUS', 'levels', 'All postings'), ('IHLIDXNEWUS', 'levels', 'New postings'),
          ('IHLIDXUSTPSOFTDEVE', 'levels', 'Software development')], '{:.1f}', 'Index (Feb 2020 = 100)',
         dict(ref={'Pre-pandemic (100)': 100})),
        ('Participation', 'Prime-age (25-54) rates avoid the drag from retirements.',
         [('LNS12300060', 'levels', 'Prime-age employment rate'), ('LNS11300060', 'levels', 'Prime-age participation'),
          ('CIVPART', 'levels', 'Participation (all 16+)')], PCT, '%', {}),
        ('Wages', "Wage growth vs inflation sets real income; ECI is the Fed's preferred cost measure. The Atlanta Fed "
         'tracker follows the same people over a year, so it is not skewed by who is employed.',
         [('CES0500000003', 'yoy', 'Avg. hourly earnings'), ('ECIALLCIV', 'yoy', 'Employment Cost Index'),
          ('FRBATLWGT3MMAUMHWGO', 'levels', 'Atlanta Fed wage tracker')], PCT, 'YoY %', {}),
        ('Who gets raises: job switchers vs stayers, and posted wages', 'Atlanta Fed: median wage growth of people who '
         'changed jobs vs stayed (a wide gap = a hot market where moving pays). Indeed: wages offered in new job '
         'postings, which lead the official measures.',
         [('FRBATLWGT3MMAUMHWGJMJSW', 'levels', 'Job switchers'), ('FRBATLWGT3MMAUMHWGJMJST', 'levels', 'Job stayers'),
          ('INDEED_WAGES_US', 'levels', 'Posted wages (Indeed)')], PCT, 'YoY %', {}),
    ],
    'Inflation': [
        ('Headline vs core', 'Year-over-year inflation. The Fed targets 2% on PCE prices.',
         [('CPIAUCSL', 'yoy', 'CPI'), ('CPILFESL', 'yoy', 'Core CPI'), ('PCEPI', 'yoy', 'PCE prices'),
          ('PCEPILFE', 'yoy', 'Core PCE')], PCT, 'YoY %', dict(ref={'2% target': 2})),
        ('Monthly prints', 'Month-over-month change, the number markets react to on CPI day. About 0.17% a month is '
         'a 2% annual pace.',
         [('CPILFESL', 'pct', 'Core CPI'), ('CPIAUCSL', 'pct', 'CPI')], '{:.2f}%', 'MoM %',
         dict(kind='bar', ref={'2% pace': 0.165})),
        'inflation_nowcast',
        ('Momentum', '3-month annualized rates show turns before year-over-year does. "Supercore" is services less '
         'shelter, which the Fed watches for wage-driven inflation.',
         [('CPILFESL', 'ann3m', 'Core CPI'), ('PCEPILFE', 'ann3m', 'Core PCE'),
          ('CUSR0000SASL2RS', 'ann3m', 'Supercore CPI')], PCT, '3-mo ann. %', dict(ref={'2% target': 2})),
        ('Shelter', 'The largest CPI component; market rents lead the official measure by about a year.',
         [('CUSR0000SAH1', 'yoy', 'CPI shelter'), ('CUSR0000SEHA', 'yoy', 'CPI rent'), ('ZHVI_United_States', 'yoy', 'Home values (Zillow)')],
         PCT, 'YoY %', {}),
        ('Expectations', 'Households (Michigan, 1-year) and markets (breakevens, 5y5y forward).',
         [('MICH', 'levels', '1-year (households)'), ('T10YIE', 'levels', '10-year breakeven'),
          ('T5YIFR', 'levels', '5y5y forward')], '{:.2f}%', '%', dict(ref={'2% target': 2})),
        ('Pipeline', 'Producer prices for final demand, an early read on consumer prices.',
         [('PPIFIS', 'yoy', 'PPI final demand')], PCT, 'YoY %', {}),
    ],
    'Consumer': [
        ('Real spending', 'Inflation-adjusted consumer spending, about two-thirds of GDP.',
         [('PCEC96', 'yoy', 'Total'), ('PCEDGC96', 'yoy', 'Durable goods'), ('PCENDC96', 'yoy', 'Nondurable goods'),
          ('PCESC96', 'yoy', 'Services')], PCT, 'YoY %', {}),
        ('Retail sales and e-commerce', 'Nominal retail sales; nonstore is mostly online.',
         [('RSXFS', 'yoy', 'Retail ex. food services'), ('RSNSR', 'yoy', 'Nonstore retailers'),
          ('RSFSDP', 'yoy', 'Restaurants & bars'), ('RRSFS', 'yoy', 'Real retail & food services')], PCT, 'YoY %', {}),
        ('Retail sales, month to month', 'Monthly change in nominal retail sales (the headline of the release).',
         [('RSXFS', 'pct', 'Retail ex. food services'), ('RSNSR', 'pct', 'Nonstore retailers')], '{:.1f}%', 'MoM %',
         dict(kind='bar')),
        'revisions:RSXFS',
        ('E-commerce share', 'Share of retail sales made online (quarterly).',
         [('ECOMPCTSA', 'levels', 'E-commerce share')], PCT, '% of retail', {}),
        ('Income and saving', 'Real income growth and the cushion households hold.',
         [('DSPIC96', 'yoy', 'Real disposable income'), ('W875RX1', 'yoy', 'Real income ex. transfers'),
          ('PSAVERT', 'levels', 'Saving rate')], PCT, '%', {}),
        ('Sentiment', 'University of Michigan consumer sentiment.', [('UMCSENT', 'levels', 'Consumer sentiment')], '{:.1f}', 'Index', {}),
        ('Credit stress', 'Delinquency rates at commercial banks (quarterly).',
         [('DRCCLACBS', 'levels', 'Credit cards'), ('DRCLACBS', 'levels', 'Consumer loans'),
          ('DRSFRMACBS', 'levels', 'Mortgages')], '{:.2f}%', '%', {}),
    ],
    'Business': [
        ('Production', 'Industrial production and the capital-goods cycle (core = nondefense ex. aircraft).',
         [('INDPRO', 'yoy', 'Industrial production'), ('NEWORDER', 'yoy', 'Core capex orders'),
          ('ANXAVS', 'yoy', 'Core capex shipments')], PCT, 'YoY %', {}),
        ('Industrial production, month to month', 'Monthly change in industrial output.',
         [('INDPRO', 'pct', 'Industrial production')], '{:.1f}%', 'MoM %', dict(kind='bar')),
        'revisions:INDPRO',
        ('Orders momentum', '3-month annualized growth in orders, the usual way capex momentum is quoted.',
         [('NEWORDER', 'ann3m', 'Core capex orders'), ('DGORDER', 'ann3m', 'Durable goods orders')], PCT, '3-mo ann. %', {}),
        ('Weekly activity', 'Dallas Fed Weekly Economic Index: scaled to 4-quarter GDP growth.',
         [('WEI', 'levels', 'Weekly Economic Index')], '{:.2f}', 'Index', {}),
        ('Inventories', 'Inventory-to-sales ratio for wholesalers; rising ratios can signal slowing demand.',
         [('WHLSLRIRSA', 'levels', 'Wholesale inventories / sales')], '{:.2f}', 'Ratio', {}),
    ],
    'Tech & AI': [
        'hyperscaler_capex',
        'big_tech',
        'anthropic',
        ('Tech investment and GDP growth', 'How many percentage points of real GDP growth (annual rate) came from '
         'business investment in information processing equipment (computers, servers, chips, networking) and in '
         'software, the national-accounts footprint of the AI build-out. Much of the hardware is imported, so part '
         'of the boost is offset in net exports. Grey line = total real GDP growth, for scale: the bars are gross '
         'contributions, so in a quarter where they rival the line, other parts of the economy (imports included) netted to little.',
         [('A191RL1Q225SBEA', 'levels', 'Real GDP growth (total)'),
          ('Y034RY2Q224SBEA', 'levels', 'Info. processing equipment'), ('B985RY2Q224SBEA', 'levels', 'Software')],
         '{:+.2f}', '% / pp, annual rate', dict(kind='stack')),
        ('Tech investment', 'Real business investment, % change from a year earlier.',
         [('Y034RX1Q020SBEA', 'yoy', 'Info. processing equipment'), ('B985RX1Q020SBEA', 'yoy', 'Software'),
          ('A679RX1Q020SBEA', 'yoy', 'Both')], PCT, 'YoY %', {}),
        ('Chips and hardware', 'Output of semiconductors and electronic components (Fed industrial production) and new '
         'orders for computers and electronic products (Census), % YoY.',
         [('IPG3344S', 'yoy', 'Semiconductor output'), ('A34SNO', 'yoy', 'Computer & electronics orders')], PCT, 'YoY %', {}),
        ('Prices of compute and power', 'Producer prices for cloud hosting and data processing, and for chips; consumer '
         'electricity prices, which data-center demand is starting to push on in some regions. % YoY.',
         [('PCU518210518210', 'yoy', 'Cloud & data hosting (PPI)'), ('PCU334413334413', 'yoy', 'Semiconductors (PPI)'),
          ('CUSR0000SEHF01', 'yoy', 'Electricity (CPI)')], PCT, 'YoY %', {}),
        ('Job postings in AI-exposed fields', 'Indeed job postings, index Feb 2020 = 100. Software, data and IT work '
         'is the most exposed to generative AI (Eloundou et al. 2023); Brynjolfsson, Chandar & Chen (2025) find '
         'employment falling for young workers in exposed jobs. Nursing is a low-exposure comparison.',
         [('IHLIDXUS', 'levels', 'All postings'), ('IHLIDXUSTPSOFTDEVE', 'levels', 'Software development'),
          ('IHLIDXUSTPMATH', 'levels', 'Data & math'), ('IHLIDXUSTPITOPHE', 'levels', 'IT operations'),
          ('IHLIDXUSTPCUSTSERV', 'levels', 'Customer service'), ('IHLIDXUSTPNURS', 'levels', 'Nursing')],
         '{:.1f}', 'Index (Feb 2020 = 100)', dict(ref={'Feb 2020': 100})),
        ('Tech jobs', 'Payroll jobs, % change from a year earlier.',
         [('CES5051800001', 'yoy', 'Data centers & hosting'), ('CES6054150001', 'yoy', 'Computer systems design'),
          ('USINFO', 'yoy', 'Information sector')], PCT, 'YoY %', {}),
        ('Big Tech valuations', 'P/E ratio: share price at each quarter end (latest close for the current quarter) over '
         'diluted EPS for the last four reported quarters, from SEC filings and Yahoo prices (split-adjusted).',
         [('CO_NVDA_PE_TTM', 'levels', 'NVIDIA'), ('CO_MSFT_PE_TTM', 'levels', 'Microsoft'), ('CO_AAPL_PE_TTM', 'levels', 'Apple'),
          ('CO_GOOGL_PE_TTM', 'levels', 'Alphabet (Google)'), ('CO_AMZN_PE_TTM', 'levels', 'Amazon'), ('CO_META_PE_TTM', 'levels', 'Meta'),
          ('CO_ANT_PE_TTM', 'levels', 'Anthropic')],
         '{:.1f}x', 'P/E (x)', {}),
        ('Big Tech stocks', 'Indexed to 100 at the start of the selected period.',
         [('NVDA', 'index', 'NVIDIA'), ('MSFT', 'index', 'Microsoft'), ('AAPL', 'index', 'Apple'), ('GOOGL', 'index', 'Alphabet (Google)'),
          ('AMZN', 'index', 'Amazon'), ('META', 'index', 'Meta'), ('AVGO', 'index', 'Broadcom'), ('SMH', 'index', 'Chip stocks (SMH)')],
         '{:.1f}', 'Index (start = 100)', dict(table='returns')),
    ],
    'E-commerce': [
        ('Online share of retail', 'E-commerce as a share of retail sales (Census, quarterly, seasonally adjusted). '
         'Goolsbee & Klenow (2018) find online prices rise more slowly than official inflation suggests.',
         [('ECOMPCTSA', 'levels', 'E-commerce share')], '{:.1f}%', '% of retail sales', {}),
        'ecommerce_companies',
        ('Online vs total retail sales', 'Monthly retail sales, % change from a year earlier: nonstore retailers '
         '(mostly online) vs all retail excluding food services.',
         [('RSNSR', 'yoy', 'Nonstore retailers'), ('MRTSSM4541USS', 'yoy', 'Online & mail-order stores'),
          ('RSXFS', 'yoy', 'All retail')], PCT, 'YoY %', {}),
        ('Delivery and warehousing costs', 'Producer prices for couriers & express delivery and for warehousing, % YoY: '
         'the cost of getting orders to the door.',
         [('PCU492110492110', 'yoy', 'Couriers & express delivery'), ('PCU493110493110', 'yoy', 'Warehousing & storage')],
         PCT, 'YoY %', {}),
        ('Warehouse and delivery jobs', 'Payroll jobs, thousands. Both roughly doubled with online shopping.',
         [('CES4349300001', 'levels', 'Warehousing & storage'), ('CES4349200001', 'levels', 'Couriers & messengers')],
         '{:,.0f}K', 'Thousands', {}),
        ('E-commerce and marketplace stocks', 'Indexed to 100 at the start of the selected period.',
         [('AMZN', 'index', 'Amazon'), ('SHOP', 'index', 'Shopify'), ('MELI', 'index', 'MercadoLibre'), ('EBAY', 'index', 'eBay'),
          ('ETSY', 'index', 'Etsy'), ('W', 'index', 'Wayfair'), ('CHWY', 'index', 'Chewy'), ('DASH', 'index', 'DoorDash')],
         '{:.1f}', 'Index (start = 100)', dict(table='returns')),
    ],
    'Rates & Credit': [
        'fed_watch',
        'yield_curve',
        ('Policy rate and Treasuries', 'The Fed sets the overnight rate; markets set the rest.',
         [('DFEDTARU', 'levels', 'Fed funds (upper)'), ('DGS2', 'levels', '2-year'), ('DGS10', 'levels', '10-year'),
          ('DGS30', 'levels', '30-year')], '{:.2f}%', '%', {}),
        ('Curve spreads', 'Inversions (below zero) have preceded every recession since the 1970s, with long and variable lags.',
         [('T10Y2Y', 'levels', '10y - 2y'), ('T10Y3M', 'levels', '10y - 3m')], '{:.2f}%', '% pts', {}),
        ('Real yields and term premium', 'TIPS yield (rate after expected inflation) and the NY Fed ACM term premium.',
         [('DFII10', 'levels', '10-year real yield'), ('THREEFYTP10', 'levels', '10-year term premium')], '{:.2f}%', '%', {}),
        ('Credit spreads', 'Extra yield over Treasuries (ICE BofA; FRED only shares the last 3 years).',
         [('BAMLH0A0HYM2', 'levels', 'High yield'), ('BAMLC0A4CBBB', 'levels', 'BBB'),
          ('BAMLC0A0CM', 'levels', 'Investment grade')], '{:.2f}%', '% pts', {}),
        ('Corporate yields (long history)', "Moody's seasoned Aaa and Baa yields vs the 10-year Treasury.",
         [('DAAA', 'levels', 'Aaa'), ('DBAA', 'levels', 'Baa'), ('DGS10', 'levels', '10-year Treasury')], '{:.2f}%', '%', {}),
        ('Financial conditions', 'Above zero = tighter than average (both indexes).',
         [('NFCI', 'levels', 'Chicago Fed NFCI'), ('STLFSI4', 'levels', 'St. Louis Fed stress')], '{:.2f}', 'Index', {}),
        ('Fed balance sheet and money', 'Quantitative tightening shows up as a shrinking balance sheet.',
         [('WALCL', 'yoy', 'Fed total assets'), ('M2SL', 'yoy', 'M2')], PCT, 'YoY %', {}),
    ],
    'Markets': [
        'market_moves',
        ('Equity indexes', 'Indexed to 100 at the start of the selected period.',
         [('^GSPC', 'index', 'S&P 500'), ('NASDAQ100', 'index', 'Nasdaq 100'), ('^RUT', 'index', 'Russell 2000'),
          ('VEU', 'index', 'International ex-US')], '{:.1f}', 'Index (start = 100)', dict(table='returns')),
        'sectors',
        'stocks',
        ('Volatility', 'The VIX: expected S&P 500 volatility over the next 30 days.',
         [('VIXCLS', 'levels', 'VIX')], '{:.1f}', 'Index', dict(ref={'Long-run avg ~20': 20})),
        ('Dollar, oil, gold and bitcoin', 'Indexed to 100 at the start of the selected period.',
         [('DTWEXBGS', 'index', 'Dollar (broad)'), ('DCOILWTICO', 'index', 'Oil (WTI)'), ('GC=F', 'index', 'Gold'),
          ('CBBTCUSD', 'index', 'Bitcoin')], '{:.1f}', 'Index (start = 100)', dict(table='returns')),
    ],
    'Housing': [
        ('Mortgage rates', 'Freddie Mac 30- and 15-year averages vs the 10-year Treasury.',
         [('MORTGAGE30US', 'levels', '30-year fixed'), ('MORTGAGE15US', 'levels', '15-year fixed'),
          ('DGS10', 'levels', '10-year Treasury')], '{:.2f}%', '%', {}),
        ('Construction and new-home sales', 'Thousands of units at an annual rate.',
         [('HOUST', 'levels', 'Housing starts'), ('PERMIT', 'levels', 'Building permits'),
          ('COMPUTSA', 'levels', 'Completions'), ('HSN1F', 'levels', 'New home sales')], '{:,.0f}K', 'Thousands (ann. rate)', {}),
        ('Existing home sales', 'Annual rate. FRED now shares only the last 12 months of this NAR series, so there is no longer history.',
         [('EXHOSLUSM495S', 'levels', 'Existing home sales')], '{:,.0f}', 'Annual rate', {}),
        ('Prices', 'Home price growth: Case-Shiller (lags ~2 months) and Zillow.',
         [('CSUSHPISA', 'yoy', 'Case-Shiller national'), ('ZHVI_United_States', 'yoy', 'Zillow (U.S.)')], PCT, 'YoY %', {}),
        ('Supply', "Active listings (YoY) and months' supply of new homes.",
         [('ACTLISCOUUS', 'yoy', 'Active listings (YoY %)'), ('MSACSR', 'levels', "New homes: months' supply")], '{:.1f}', '', {}),
    ],
    'Regional': [
        'state_map',
        ('⭐ Maryland & DC: unemployment', 'The DC region vs the nation (BLS, seasonally adjusted). DC\'s rate runs high '
         'partly because it is all city; the Washington metro area is lower.',
         [('UNRATE', 'levels', 'United States'), ('MDUR', 'levels', 'Maryland'), ('DCUR', 'levels', 'District of Columbia')],
         PCT, '%', {}),
        ('⭐ Maryland & DC: jobs', 'Nonfarm payrolls, % change from a year earlier. Federal jobs are a big share of both, '
         'so federal hiring and cuts show up here first.',
         [('PAYEMS', 'yoy', 'United States'), ('MDNA', 'yoy', 'Maryland'), ('DCNA', 'yoy', 'District of Columbia')],
         PCT, 'YoY %', {}),
        ('⭐ Maryland & DC: home prices', 'Home price growth, % YoY: FHFA state indexes (quarterly) and Zillow\'s '
         'Washington and Baltimore metro values (monthly), vs the U.S. (Zillow).',
         [('ZHVI_United_States', 'yoy', 'United States (Zillow)'), ('ZHVI_Washington_DC', 'yoy', 'Washington metro'),
          ('ZHVI_Baltimore_MD', 'yoy', 'Baltimore metro'), ('MDSTHPI', 'yoy', 'Maryland (FHFA)'),
          ('DCSTHPI', 'yoy', 'DC (FHFA)')], PCT, 'YoY %', {}),
        ('Unemployment in the largest states', 'The six most populous states vs the U.S. rate (BLS, seasonally adjusted).',
         [('UNRATE', 'levels', 'United States'), ('CAUR', 'levels', 'California'), ('TXUR', 'levels', 'Texas'),
          ('FLUR', 'levels', 'Florida'), ('NYUR', 'levels', 'New York'), ('PAUR', 'levels', 'Pennsylvania'),
          ('ILUR', 'levels', 'Illinois')], PCT, '%', {}),
        ('Job growth in the largest states', 'Nonfarm payrolls, % change from a year earlier.',
         [('PAYEMS', 'yoy', 'United States'), ('CANA', 'yoy', 'California'), ('TXNA', 'yoy', 'Texas'),
          ('FLNA', 'yoy', 'Florida'), ('NYNA', 'yoy', 'New York'), ('PANA', 'yoy', 'Pennsylvania'),
          ('ILNA', 'yoy', 'Illinois')], PCT, 'YoY %', {}),
        'metro_homes',
    ],
    'Global': [
        'global_snapshot',
        ('Growth', 'Real GDP, % change from a year earlier. (China does not publish quarterly real GDP levels that FRED '
         'carries, so it is left out here.)',
         [('GDPC1', 'yoy', '🇺🇸 United States'), ('CLVMNACSCAB1GQEA19', 'yoy', '🇪🇺 Euro area'), ('CLVMNACSCAB1GQDE', 'yoy', '🇩🇪 Germany'),
          ('NGDPRSAXDCGBQ', 'yoy', '🇬🇧 United Kingdom'), ('JPNRGDPEXP', 'yoy', '🇯🇵 Japan'), ('NGDPRSAXDCCAQ', 'yoy', '🇨🇦 Canada')],
         PCT, 'YoY %', {}),
        ('Inflation', 'Consumer prices, % change from a year earlier, as compiled by the BIS from national sources '
         '(euro area = HICP).',
         [('BIS_CPI_US', 'levels', '🇺🇸 United States'), ('BIS_CPI_XM', 'levels', '🇪🇺 Euro area'), ('BIS_CPI_GB', 'levels', '🇬🇧 United Kingdom'),
          ('BIS_CPI_JP', 'levels', '🇯🇵 Japan'), ('BIS_CPI_CA', 'levels', '🇨🇦 Canada'), ('BIS_CPI_CN', 'levels', '🇨🇳 China'),
          ('BIS_CPI_MX', 'levels', '🇲🇽 Mexico')], PCT, 'YoY %', dict(ref={'2% target': 2})),
        ('Policy rates', 'Central bank policy rates at the end of each month (BIS). U.S. = midpoint of the fed funds range; '
         'China = 1-year loan prime rate.',
         [('BIS_POLICY_US', 'levels', '🇺🇸 Federal Reserve'), ('BIS_POLICY_XM', 'levels', '🇪🇺 ECB'), ('BIS_POLICY_GB', 'levels', '🇬🇧 Bank of England'),
          ('BIS_POLICY_JP', 'levels', '🇯🇵 Bank of Japan'), ('BIS_POLICY_CA', 'levels', '🇨🇦 Bank of Canada'), ('BIS_POLICY_CN', 'levels', "🇨🇳 People's Bank of China"),
          ('BIS_POLICY_MX', 'levels', '🇲🇽 Banxico')], '{:.2f}%', '%', {}),
        ('10-year government bond yields', 'Monthly averages (OECD); Germany stands in for the euro area.',
         [('DGS10', 'levels', '🇺🇸 United States'), ('IRLTLT01DEM156N', 'levels', '🇩🇪 Germany'), ('IRLTLT01GBM156N', 'levels', '🇬🇧 United Kingdom'),
          ('IRLTLT01JPM156N', 'levels', '🇯🇵 Japan'), ('IRLTLT01CAM156N', 'levels', '🇨🇦 Canada')], '{:.2f}%', '%', {}),
        ('Unemployment', 'Harmonized unemployment rates (OECD). The euro-area series on FRED stopped in 2023.',
         [('UNRATE', 'levels', '🇺🇸 United States'), ('LRHUTTTTGBM156S', 'levels', '🇬🇧 United Kingdom'),
          ('LRHUTTTTJPM156S', 'levels', '🇯🇵 Japan'), ('LRHUTTTTCAM156S', 'levels', '🇨🇦 Canada')], PCT, '%', {}),
        ('Stock markets', 'Indexed to 100 at the start of the selected period, in local currency.',
         [('^GSPC', 'index', '🇺🇸 S&P 500'), ('^STOXX50E', 'index', '🇪🇺 Euro Stoxx 50'), ('^FTSE', 'index', '🇬🇧 FTSE 100'),
          ('^N225', 'index', '🇯🇵 Nikkei 225'), ('^GSPTSE', 'index', '🇨🇦 S&P/TSX'), ('000001.SS', 'index', '🇨🇳 Shanghai'),
          ('^MXX', 'index', '🇲🇽 IPC (Mexico)'), ('EEM', 'index', '🌏 Emerging markets (EEM)')], '{:.1f}', 'Index (start = 100)',
         dict(table='returns')),
        ('The dollar vs other currencies', 'Foreign currency per U.S. dollar, indexed to 100 at the start of the period: '
         'up = a stronger dollar.',
         [('EUR_PER_USD', 'index', '🇪🇺 Euro'), ('GBP_PER_USD', 'index', '🇬🇧 Pound'), ('DEXJPUS', 'index', '🇯🇵 Yen'),
          ('DEXCHUS', 'index', '🇨🇳 Yuan'), ('DEXCAUS', 'index', '🇨🇦 Canadian dollar'), ('DEXMXUS', 'index', '🇲🇽 Peso')],
         '{:.1f}', 'Index (start = 100)', dict(table='returns')),
    ],
    'Economy Mix': [
        'gdp_mix',
        'jobs_mix',
    ],
    'Long Run': [
        ('The neutral rate of interest (r*)', 'r* is the real interest rate that neither speeds up nor slows the economy. '
         'The NY Fed estimates it each quarter from GDP, inflation and rates (its Holston-Laubach-Williams model); the FOMC\'s own read is '
         'its longer-run funds rate minus 2% inflation (SEP median, since 2012). The 10-year TIPS yield is a market cousin. '
         'Real fed funds above r* = restrictive policy.',
         [('HLW_RSTAR_US', 'levels', 'NY Fed r*'), ('FED_LR_REAL', 'levels', 'FOMC longer-run real rate'),
          ('DFII10', 'levels', '10-year TIPS yield')], '{:.2f}%', '%', {}),
        ('r* around the world', 'NY Fed estimates for the U.S., Canada and the euro area (Holston-Laubach-Williams model, updated quarterly).',
         [('HLW_RSTAR_US', 'levels', '🇺🇸 United States'), ('HLW_RSTAR_CA', 'levels', '🇨🇦 Canada'),
          ('HLW_RSTAR_EA', 'levels', '🇪🇺 Euro area')], '{:.2f}%', '%', {}),
        ('Unemployment vs its natural rate (u*)', 'u* is the unemployment rate consistent with stable inflation. CBO\'s '
         'estimate (noncyclical rate) and the FOMC\'s longer-run median, vs the actual rate.',
         [('UNRATE', 'levels', 'Unemployment rate'), ('NROU', 'levels', 'CBO u*'), ('UNRATEMDLR', 'levels', 'FOMC longer run')],
         PCT, '%', {}),
        ('Output gap', 'How far real GDP is above (+) or below (-) its potential, % of potential: CBO\'s potential GDP and '
         'the NY Fed\'s estimate (from its r* model).',
         [('OUTPUT_GAP_CBO', 'levels', 'vs CBO potential'), ('HLW_GAP_US', 'levels', 'NY Fed estimate')], '{:+.1f}%', '% of potential', {}),
        ('Trend growth', 'The economy\'s sustainable growth rate: the NY Fed\'s trend growth estimate, CBO potential GDP growth (YoY) and '
         'the FOMC\'s longer-run GDP growth median.',
         [('HLW_G_US', 'levels', 'NY Fed trend growth'), ('GDPPOT', 'yoy', 'CBO potential growth'),
          ('GDPC1MDLR', 'levels', 'FOMC longer run')], PCT, '%', {}),
        'productivity_eras',
        ('Productivity growth', 'Output per hour in the nonfarm business sector (BLS), % YoY, and the SF Fed\'s '
         'utilization-adjusted total factor productivity (Fernald), 4-quarter average at an annual rate. TFP strips out '
         'capital deepening and how hard firms run their workers and machines, so it is the closest to "ideas".',
         [('OPHNFB', 'yoy', 'Labor productivity (YoY)'), ('TFP_UTIL_4Q', 'levels', 'TFP, util.-adjusted (4q avg)')],
         PCT, '%', {}),
        ("Labor's share of income", 'Share of nonfarm business income paid to workers (BLS, index 2017 = 100). Its long '
         'decline is often tied to "superstar" firms (Autor et al.) and cheaper capital (Karabarbounis & Neiman).',
         [('PRS85006173', 'levels', 'Labor share')], '{:.1f}', 'Index (2017 = 100)', {}),
        ('Pay and productivity', 'Output per hour vs real hourly compensation (nonfarm business, BLS), both indexed to '
         '100 at the start of the selected period. A widening gap = workers getting a smaller share of the gains.',
         [('OPHNFB', 'index', 'Productivity'), ('COMPRNFB', 'index', 'Real hourly pay')], '{:.1f}', 'Index (start = 100)', {}),
        ('Unit labor costs', 'Labor cost per unit of output, % YoY: wage growth net of productivity, the part of pay '
         'that pressures prices.',
         [('ULCNFB', 'yoy', 'Unit labor costs')], PCT, 'YoY %', {}),
    ],
}

#Deep Dive tab order
_ORDER = ['Growth', 'Labor', 'Inflation', 'Consumer', 'Business', 'Tech & AI', 'E-commerce', 'Rates & Credit', 'Markets',
          'Housing', 'Regional', 'Global', 'Economy Mix', 'Long Run']
DEEP_DIVE = {k: DEEP_DIVE[k] for k in _ORDER}


#Economy Mix: sectors grouped the same way for GDP (BEA value added by industry) and jobs (BLS payroll
#supersectors), so a sector has the same name and colour in both. Nine groups: eight colours + grey for government.
#(Payrolls count utilities in trade & transportation and leave out farm jobs.)
MIX_GROUPS = {
    'Manufacturing': (['VAPGDPMA'], ['MANEMP']),
    'Construction, mining & utilities': (['VAPGDPC', 'VAPGDPM', 'VAPGDPAFH', 'VAPGDPU'], ['USCONS', 'USMINE']),
    'Trade & transportation': (['VAPGDPW', 'VAPGDPR', 'VAPGDPT'], ['USTPU']),
    'Information': (['VAPGDPI'], ['USINFO']),
    'Finance & real estate': (['VAPGDPFIRL'], ['USFIRE']),
    'Professional & business services': (['VAPGDPPBS'], ['USPBS']),
    'Education & health': (['VAPGDPESHS'], ['USEHS']),
    'Leisure & other services': (['VAPGDPAERAF', 'VAPGDPOSEG'], ['USLAH', 'USSERV']),
    'Government': (['VAPGDPG'], ['USGOVT']),
}

#Market moves panel: the assets compared over 1 day to 1 year
MARKET_MOVES = [('^GSPC', 'S&P 500'), ('NASDAQ100', 'Nasdaq 100'), ('^DJI', 'Dow Jones'), ('^RUT', 'Russell 2000'),
                ('VEU', 'International ex-US'), ('DTWEXBGS', 'Dollar (broad)'), ('DCOILWTICO', 'Oil (WTI)'),
                ('GC=F', 'Gold'), ('CBBTCUSD', 'Bitcoin')]

#Global snapshot: the series behind each economy's row (None = not available on a current basis)
COUNTRIES = {
    '🇺🇸 United States': dict(gdp='GDPC1', cpi='BIS_CPI_US', policy='BIS_POLICY_US', y10='DGS10', unemp='UNRATE', fx='USD', stocks='^GSPC'),
    '🇪🇺 Euro area': dict(gdp='CLVMNACSCAB1GQEA19', cpi='BIS_CPI_XM', policy='BIS_POLICY_XM', y10='IRLTLT01DEM156N', unemp=None,
                      fx='EUR_PER_USD', stocks='^STOXX50E'),
    '🇬🇧 United Kingdom': dict(gdp='NGDPRSAXDCGBQ', cpi='BIS_CPI_GB', policy='BIS_POLICY_GB', y10='IRLTLT01GBM156N',
                           unemp='LRHUTTTTGBM156S', fx='GBP_PER_USD', stocks='^FTSE'),
    '🇯🇵 Japan': dict(gdp='JPNRGDPEXP', cpi='BIS_CPI_JP', policy='BIS_POLICY_JP', y10='IRLTLT01JPM156N', unemp='LRHUTTTTJPM156S',
                  fx='DEXJPUS', stocks='^N225'),
    '🇨🇦 Canada': dict(gdp='NGDPRSAXDCCAQ', cpi='BIS_CPI_CA', policy='BIS_POLICY_CA', y10='IRLTLT01CAM156N', unemp='LRHUTTTTCAM156S',
                   fx='DEXCAUS', stocks='^GSPTSE'),
    '🇨🇳 China': dict(gdp=None, cpi='BIS_CPI_CN', policy='BIS_POLICY_CN', y10=None, unemp=None, fx='DEXCHUS', stocks='000001.SS'),
    '🇲🇽 Mexico': dict(gdp=None, cpi='BIS_CPI_MX', policy='BIS_POLICY_MX', y10=None, unemp=None, fx='DEXMXUS', stocks='^MXX'),
}

#icons shown on the Deep Dive section tabs
SECTION_ICONS = {'Growth': '🏭', 'Labor': '👷', 'Inflation': '💲', 'Consumer': '🛒', 'Business': '⚙️', 'Tech & AI': '🤖',
                 'E-commerce': '📦', 'Rates & Credit': '🏦', 'Markets': '💹', 'Housing': '🏠', 'Regional': '🗺️', 'Global': '🌍',
                 'Economy Mix': '🧩', 'Long Run': '🧭'}

#highlighted on the map and in the state table (where the dashboard's owner lives)
# Deep Dive sections that show event lines (Ukraine, SVB, tariffs...) by default; viewers can turn them on anywhere
EVENT_SECTIONS = ['Growth', 'Labor', 'Inflation', 'Consumer', 'Business', 'Rates & Credit', 'Markets', 'Housing', 'Long Run']

# Which way is good news, for the shading of the "10y %ile" column in Deep Dive tables (by panel title).
# Only panels where the direction is clear-cut; the rest get a neutral tint that just shows how extreme the reading is.
_UP = ['Real GDP growth', 'What drives growth', 'GDP components, year over year', 'Productivity', 'Corporate profits',
       'Payroll gains', 'Job postings (Indeed)', 'Participation', 'Real spending', 'Retail sales and e-commerce',
       'Retail sales, month to month', 'Sentiment', 'Production', 'Industrial production, month to month', 'Orders momentum',
       'Weekly activity', 'Tech investment and GDP growth', 'Tech investment', 'Chips and hardware', 'Tech jobs',
       'Construction and new-home sales', 'Existing home sales', '⭐ Maryland & DC: jobs', 'Job growth in the largest states',
       'Growth', 'Productivity growth', 'Online vs total retail sales', 'Online share of retail', 'E-commerce share']
_DOWN = ['Unemployment and the Sahm rule', 'Jobless claims', 'Headline vs core', 'Monthly prints', 'Momentum', 'Shelter',
         'Expectations', 'Pipeline', 'Credit stress', 'Credit spreads', 'Financial conditions', 'Volatility',
         '⭐ Maryland & DC: unemployment', 'Unemployment in the largest states', 'Inflation', 'Unemployment']
GOOD_DIRECTION = {**{t: 'up' for t in _UP}, **{t: 'down' for t in _DOWN}}

HOME_STATES = ['MD', 'DC']
HOME_METROS = ['Washington, DC', 'Baltimore, MD']

#what each Economy Mix sector covers (examples), shown under the jobs chart
SECTOR_NOTES = {
    'Manufacturing': 'Factories: cars and aircraft, chips and computers, chemicals and drugs, food and beverages, machinery.',
    'Construction, mining & utilities': 'Homebuilders and contractors; oil, gas and mining; electric, gas and water utilities. '
                                        '(Farms, forestry and fishing count here in the GDP chart.)',
    'Trade & transportation': 'Wholesalers; stores and online retailers (Amazon\'s retail side); trucking, airlines, rail, '
                              'warehouses and couriers. (Payrolls also put utilities here.)',
    'Information': 'Software publishers, data centers and cloud hosting, internet platforms, telecom, movies, TV, music and news.',
    'Finance & real estate': 'Banks, insurers, asset managers, real estate agents, landlords and rental/leasing. In GDP it '
                             'includes the rent homeowners "pay themselves", so its GDP share far exceeds its jobs share.',
    'Professional & business services': 'Lawyers, accountants, consultants, engineers, computer systems design, advertising, '
                                        'corporate headquarters, plus staffing agencies, call centers, security and cleaning.',
    'Education & health': 'Private schools and universities, hospitals, doctors\' and dentists\' offices, nursing homes, '
                          'home health and child care. (Public schools are in government.)',
    'Leisure & other services': 'Restaurants and bars, hotels, arts, sports, amusement and gyms; plus repair shops, salons, '
                                'laundries, and religious and civic groups.',
    'Government': 'Federal, state and local: public school teachers, police and fire, public hospitals and the Postal Service. '
                  '(Payrolls exclude the uniformed military; the GDP measure includes it.)',
}

#company panels: which group from companies.csv each one shows
COMPANY_PANELS = {'big_tech': 'Big Tech', 'ecommerce_companies': 'E-commerce'}
