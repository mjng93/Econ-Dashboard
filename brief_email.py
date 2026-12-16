"""The morning brief by email: Claude's summary, key numbers, what came out and what's coming, the research picks.

Sent by refresh.py after a successful morning run, once a day, if ~/.config/econ/email.toml exists:

    smtp_host = "smtp.gmail.com"
    smtp_port = 465
    user = "you@gmail.com"
    app_password = "xxxx xxxx xxxx xxxx"   # Gmail: Google Account > Security > App passwords
    to = ["you@gmail.com"]
    dashboard_url = "https://....streamlit.app"   # optional, for the links

    python brief_email.py --preview   # writes data/raw/brief_preview.html to look at, sends nothing
    python brief_email.py --send      # send now
"""
import argparse
import html
import smtplib
import tomllib
from email.mime.multipart import MIMEMultipart
from email.mime.text import MIMEText
from pathlib import Path

import pandas as pd

import ai_summary as ai
import econ_helpers as eh
import fed_watch as fw
import research as rs
from sections import HOME_TILES

CONFIG_FILE = Path.home() / '.config' / 'econ' / 'email.toml'
#tiles in the email (a subset of Home): (series_id, transform, title, format, scale)
KEY_NUMBERS = ['A191RL1Q225SBEA', 'GDPNOW', 'PAYEMS', 'UNRATE', 'CPIAUCSL', 'PCEPILFE', 'RSXFS', 'INDPRO',
               'DFEDTARU', 'DGS10', '^GSPC', 'BAMLH0A0HYM2', 'MORTGAGE30US', 'HOUST']


def config():
    """Email settings, or None when the file is missing or malformed (a bad file must never stop the refresh)."""
    if not CONFIG_FILE.exists():
        return None
    try:
        return tomllib.loads(CONFIG_FILE.read_text())
    except tomllib.TOMLDecodeError as e:
        print(f'email settings in {CONFIG_FILE} are not valid TOML ({e}); no email sent', flush=True)
        return None


def key_numbers(df):
    """Latest value and change vs the prior reading for the email's tiles, formatted like the Home page."""
    tiles = {t[0]: t for tiles in HOME_TILES.values() for t in tiles}
    rows = []
    for sid in KEY_NUMBERS:
        if sid not in tiles:
            continue
        _, how, title, f, good, *scale = tiles[sid]
        scale = scale[0] if scale else 1
        g = df[df['series_id'] == sid]
        s = eh.transform(g, how).set_index('date')['value'].dropna() * scale
        if len(s) < 2:
            continue
        freq = g['frequency'].iloc[0]
        if how == 'diff':  # e.g. payrolls: the 3-month average, as on Home
            change = f.replace('{:+', '{:').replace('{:', '{:+').format(s.iloc[-3:].mean()) + ' 3-mo avg'
        else:
            delta = s.iloc[-1] - s.iloc[-6 if freq == 'D' else -2]
            decimals = f.split('.')[1][0] if '.' in f else '0'
            change = (f'{delta:+.{decimals}f} pp' if f.endswith('%') else f.replace('{:+', '{:').replace('{:', '{:+').format(delta).replace('$', ''))
            change += ' vs last week' if freq == 'D' else ''
        rows.append((title, ai.when(s.index[-1], freq), f.format(s.iloc[-1]), change))
    return rows


def build(today=None):
    """(subject, html) for today's brief."""
    today = pd.Timestamp(today or pd.Timestamp.today()).normalize()
    cfg = config() or {}
    url = cfg.get('dashboard_url', '')
    s = ai.load()
    df = pd.read_parquet(eh.DATA_FILE)
    esc = html.escape
    p = lambda t: f'<p style="margin:0 0 12px">{esc(t)}</p>'
    h = lambda t: f'<h3 style="margin:24px 0 8px;font-size:16px;color:#333">{t}</h3>'
    parts = [f'<div style="font-family:-apple-system,Helvetica,Arial,sans-serif;max-width:680px;color:#222;line-height:1.45">',
             f'<div style="font-size:12px;color:#777">Economy at a Glance · {today:%A %B %d, %Y}</div>']
    if s:
        parts += [f'<h2 style="margin:6px 0 12px;font-size:20px">{esc(s["headline"])}</h2>'] + [p(x) for x in s['home']]
        parts.append(f'<div style="font-size:11px;color:#888">Written by Claude Opus 5.5 from the dashboard\'s data. '
                     'AI-generated: check key figures against the source.</div>')
    rows = ''.join(f'<tr><td style="padding:4px 8px">{esc(t)}</td><td style="padding:4px 8px;color:#777">{esc(d)}</td>'
                   f'<td style="padding:4px 8px;text-align:right;font-weight:600">{esc(v)}</td>'
                   f'<td style="padding:4px 8px;text-align:right;color:#777">{esc(c)}</td></tr>' for t, d, v, c in key_numbers(df))
    parts += [h('Key numbers'), f'<table style="border-collapse:collapse;font-size:14px">{rows}</table>']

    rel = pd.read_parquet(eh.RELEASES_FILE) if eh.RELEASES_FILE.exists() else pd.DataFrame()
    if len(rel):
        week = rel[rel['released'] >= today - pd.Timedelta(days=7)].sort_values('released', ascending=False)
        week = week[week['series_id'].isin(KEY_NUMBERS + ['JTSJOL', 'UMCSENT', 'PPIFIS', 'CSUSHPISA', 'EXHOSLUSM495S', 'ICSA'])]
        if len(week):
            parts += [h('Out in the last week'), '<ul style="margin:0;padding-left:18px">' + ''.join(
                f'<li>{esc(r.label)} ({ai.when(r.latest_date, r.frequency)}, {r.released:%a %b %d})</li>' for r in week.itertuples()) + '</ul>']
    cal, fed = fw.load_calendar(), fw.load()
    labels = df[df['series_id'].isin(KEY_NUMBERS + ['JTSJOL', 'UMCSENT', 'PPIFIS', 'CSUSHPISA'])]['label'].unique()
    soon = cal[(cal['date'] <= today + pd.Timedelta(days=7)) & cal['series'].apply(lambda x: any(l in x for l in labels))]
    soon = soon.drop_duplicates('release')
    items = [f'{esc(r.release)} ({r.date:%a %b %d})' for r in soon.itertuples()]
    nxt = next((m for m in (fed or {}).get('meetings', []) if pd.Timestamp(m['decision_date']) >= today), None)
    if nxt:
        items.append(f"FOMC decision ({esc(nxt['label'])}, in {(pd.Timestamp(nxt['decision_date']) - today).days} days)")
    if items:
        parts += [h('Coming up'), '<ul style="margin:0;padding-left:18px">' + ''.join(f'<li>{i}</li>' for i in items) + '</ul>']

    research, picks = rs.load(), rs.load_picks()
    if picks and picks.get('picks') and len(research):
        by_url = research.set_index('url')
        lis = ''.join(f'<li style="margin-bottom:8px"><a href="{esc(x["url"])}">{esc(by_url.at[x["url"], "title"])}</a> '
                      f'<span style="color:#777">({esc(by_url.at[x["url"], "source"])})</span><br>{esc(x["why"])}</li>'
                      for x in picks['picks'] if x['url'] in by_url.index)
        parts += [h('Five worth reading this week'), f'<ul style="margin:0;padding-left:18px">{lis}</ul>']
    if url:
        parts.append(f'<p style="margin-top:24px"><a href="{esc(url)}">Open the dashboard</a></p>')
    parts.append('</div>')
    subject = f"Econ brief {today:%a %b %d}" + (f": {s['headline']}" if s else '')
    return subject, '\n'.join(parts)


def send(subject, body, cfg=None):
    cfg = cfg or config()
    msg = MIMEMultipart('alternative')
    msg['Subject'], msg['From'], msg['To'] = subject, cfg['user'], ', '.join(cfg['to'])
    msg.attach(MIMEText(body, 'html'))
    with smtplib.SMTP_SSL(cfg.get('smtp_host', 'smtp.gmail.com'), cfg.get('smtp_port', 465), timeout=60) as smtp:
        smtp.login(cfg['user'], cfg['app_password'])
        smtp.sendmail(cfg['user'], cfg['to'], msg.as_string())


if __name__ == '__main__':
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument('--preview', action='store_true')
    ap.add_argument('--send', action='store_true')
    args = ap.parse_args()
    subject, body = build()
    if args.send:
        send(subject, body)
        print('sent:', subject)
    else:
        out = eh.DATA_DIR / 'raw' / 'brief_preview.html'
        out.write_text(f'<h4>{html.escape(subject)}</h4>' + body)
        print('preview:', out)
