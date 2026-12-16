"""Daily refresh: pull every series, rebuild the release dates, update the research feed, Fed watch and release
calendar, then write the AI summaries.
The same steps as notebooks/01_data_pull.ipynb (without the EDA), as one script for the scheduler.

    python refresh.py                 # run everything now
    python refresh.py --if-due        # what the scheduler runs: skips unless today's run is due (see is_due)
    python refresh.py --skip-pull     # summaries only, from the data already saved
    python refresh.py --skip-summary  # data only (plus research)
    python refresh.py --skip-research # no research feed
    python refresh.py --dry-run       # pull and print the fact sheet, but don't call Claude or save anything

Guards: the data file is only replaced if the pull looks complete (see check_pull), so a FRED or
Yahoo outage leaves yesterday's data in place. Each run's outcome is kept in data/refresh_status.json.
"""
import argparse
import sys
import json
import time
import traceback
from datetime import date, datetime

import pandas as pd

import ai_summary as ai
import sources as src
import cloud
import companies as co
import brief_email as brief
import econ_helpers as eh
import fed_watch as fw
import research as rs
import revisions as rv
import nowcasts as nc

STATUS_FILE = eh.DATA_DIR / 'refresh_status.json'
START_HOUR = 7       # first run of the day from 7:00 (local time)
MAX_TRIES = 3        # a day, if runs fail
COLS = ['series_id', 'label', 'category', 'frequency', 'units', 'source', 'date', 'value']


def log(msg):
    print(f'{datetime.now():%Y-%m-%d %H:%M:%S}  {msg}', flush=True)


# ---- schedule ------------------------------------------------------------------------------------

def load_status():
    return json.loads(STATUS_FILE.read_text()) if STATUS_FILE.exists() else {}


def is_due(status, now=None):
    """Weekdays from START_HOUR, until one run succeeds, at most MAX_TRIES tries a day.
    (Weekends are skipped: markets are closed and agencies don't publish.)"""
    now = now or datetime.now()
    today = now.date().isoformat()
    if now.weekday() >= 5 or now.hour < START_HOUR:
        return False
    if status.get('last_success') == today:
        return False
    tries = status.get('tries', {})
    return tries.get('date') != today or tries.get('count', 0) < MAX_TRIES


def record(status, ok, steps):
    today = date.today().isoformat()
    tries = status.get('tries', {})
    count = tries.get('count', 0) + 1 if tries.get('date') == today else 1
    status.update({'last_run': datetime.now().isoformat(timespec='seconds'), 'last_ok': ok, 'steps': steps,
                   'tries': {'date': today, 'count': count}})
    if ok:
        status['last_success'] = today
    STATUS_FILE.write_text(json.dumps(status, indent=2))


# ---- steps ---------------------------------------------------------------------------------------

def pull_all():
    """FRED + Yahoo + Zillow, in the long format the app reads. Returns the frame and a list of problems."""
    key = eh.fred_key()
    catalog = pd.read_csv(eh.CATALOG_FILE)
    fred = catalog[catalog.source == 'FRED']

    frames, failed = [], []
    for row in fred.itertuples():
        try:
            df = eh.pull_fred(row.series_id, key)
            df['series_id'] = row.series_id
            frames.append(df)
        except Exception as e:
            failed.append(f'{row.series_id}: {str(e)[:80]}')
        time.sleep(0.5)  # FRED allows 120 requests/minute
    df_fred = pd.concat(frames).merge(catalog, on='series_id')
    df_fred = df_fred[df_fred['date'] <= pd.Timestamp.today()]  # CBO potential GDP and u* run 10 years ahead
    log(f'FRED: {df_fred.series_id.nunique()} of {len(fred)} series')

    yahoo = catalog[catalog.source == 'Yahoo']
    df_yahoo = eh.pull_yahoo(yahoo['series_id']).merge(catalog, on='series_id')
    log(f'Yahoo: {df_yahoo.series_id.nunique()} of {len(yahoo)} tickers')

    df_zillow, zillow_raw = eh.pull_zillow()
    (eh.DATA_DIR / 'raw').mkdir(exist_ok=True)
    zillow_raw.to_csv(eh.DATA_DIR / 'raw' / f'zhvi_metro_{date.today():%Y-%m-%d}.csv', index=False)
    log(f'Zillow: {df_zillow.series_id.nunique()} metros')

    #Indeed posted wages (GitHub file) and series computed from the pulls above (V/U ratio)
    extra = []
    for name, pull in [('INDEED_WAGES_US', eh.pull_indeed_wages), ('BIS', eh.pull_bis), ('NY Fed r*', eh.pull_hlw),
                       ('SF Fed TFP', eh.pull_tfp)]:
        try:
            extra.append(pull())
        except Exception as e:
            failed.append(f'{name}: {str(e)[:80]}')
    extra.append(eh.add_derived(df_fred))
    df_extra = pd.concat(extra).merge(catalog, on='series_id')

    #company financials from SEC filings (companies.csv): saved as their own table, and key series added here
    fin, sec_failed = co.pull(log=log)
    failed += sec_failed
    if len(fin):
        co.save(fin)
    df_co = co.to_series(fin if len(fin) else co.load())

    df_all = pd.concat([df_fred[COLS], df_yahoo[COLS], df_zillow[COLS], df_extra[COLS], df_co[COLS]], ignore_index=True)
    df_all['pulled_at'] = pd.Timestamp.now().floor('s')
    return df_all, df_fred, failed


def check_pull(new, failed):
    """Refuse to replace the saved data if this pull lost series or history (a partial outage)."""
    problems = list(failed)
    if eh.DATA_FILE.exists():
        old = pd.read_parquet(eh.DATA_FILE, columns=['series_id', 'date'])
        #company series come and go with companies.csv, so they don't count as lost
        lost = sorted(s for s in set(old.series_id) - set(new.series_id) if not s.startswith('CO_'))
        if lost:
            problems.append(f'{len(lost)} series missing vs the saved data: {lost[:10]}')
        if len(new) < 0.97 * len(old):
            problems.append(f'only {len(new):,} rows vs {len(old):,} saved')
    if new.groupby('label')['series_id'].nunique().max() > 1:
        problems.append('a label maps to more than one series')
    if new.duplicated(['series_id', 'date']).any():
        problems.append('duplicate series/date rows')
    return problems


def save_data(df):
    tmp = eh.DATA_FILE.with_suffix('.tmp')
    df.to_parquet(tmp, index=False)
    tmp.replace(eh.DATA_FILE)  # swap in whole, so the app never reads a half-written file
    log(f'saved {len(df):,} rows, {df.series_id.nunique()} series')


def build_releases(df_fred):
    """FRED's 'last updated' date per (non-daily) series = its release day. One request per series."""
    key = eh.fred_key()
    #state series share their national release dates, so they're left out (saves ~150 requests)
    national = df_fred[(df_fred.frequency != 'D') & ~df_fred.category.str.startswith('Regional')]
    releases = (national.groupby(['series_id', 'label', 'category', 'frequency'])
                .agg(latest_date=('date', 'max')).reset_index())
    released = []
    for sid in releases['series_id']:
        try:
            released.append(eh.fred_last_updated(sid, key))
        except Exception:
            released.append(pd.NaT)
        time.sleep(0.3)
    releases['released'] = released
    tmp = eh.RELEASES_FILE.with_suffix('.tmp')
    releases.to_parquet(tmp, index=False)
    tmp.replace(eh.RELEASES_FILE)
    log(f'release dates for {releases.released.notna().sum()} series')


def write_summaries(dry_run=False):
    df = pd.read_parquet(eh.DATA_FILE)
    releases = pd.read_parquet(eh.RELEASES_FILE) if eh.RELEASES_FILE.exists() else None
    sheet = ai.fact_sheet(df, releases)
    if dry_run:
        print(sheet)
        return
    result = ai.summarize(sheet)
    ai.save(result, df['date'].max())
    unmatched = ai.unmatched_numbers(result, sheet)
    if unmatched:
        log(f'numbers to check (not in the fact sheet as quoted): {unmatched}')
    log(f"summaries written by {result['model']} ({result['usage']['input_tokens']:,} in / "
        f"{result['usage']['output_tokens']:,} out tokens): {result['headline']}")


# ---- run -----------------------------------------------------------------------------------------

def main():
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument('--if-due', action='store_true', help='skip unless today\'s run is due')
    p.add_argument('--skip-pull', action='store_true')
    p.add_argument('--skip-summary', action='store_true')
    p.add_argument('--skip-research', action='store_true')
    p.add_argument('--publish', action='store_true', help='after a full run that worked, upload the data to S3 (ECON_S3_BUCKET)')
    p.add_argument('--dry-run', action='store_true', help='print the fact sheet; no Claude call, nothing saved')
    args = p.parse_args()

    status = load_status()
    if args.if_due and not is_due(status):
        return
    log('refresh started')
    steps, ok = {}, True

    if not args.skip_pull:
        try:
            df_all, df_fred, failed = pull_all()
            problems = check_pull(df_all, failed)
            if problems:
                raise RuntimeError('pull looks incomplete, keeping the saved data: ' + '; '.join(problems))
            if not args.dry_run:
                save_data(df_all)
                build_releases(df_fred)
                try:
                    src.update(log=log)  # who publishes each series, for the chart source lines
                except Exception as e:
                    log(f'sources: lookup failed ({e}); keeping the saved list')
            steps['pull'] = 'ok'
        except Exception as e:
            traceback.print_exc()
            steps['pull'] = f'failed: {e}'[:300]
            ok = False

    #research feed: new papers from the Fed, NBER, Brookings, PIIE, AEA; Claude tags them if there's a key.
    #A source being down is logged, not a failure (the rest still update)
    if not args.skip_research and not args.dry_run:
        try:
            failed_sources = rs.update(ai.anthropic_client() if ai.have_key() else None, log=log)
            steps['research'] = 'ok' + (f' (sources down: {failed_sources})' if failed_sources else '')
        except Exception as e:
            traceback.print_exc()
            steps['research'] = f'failed: {e}'[:300]
            ok = False

    #Fed watch + release calendar (before the summaries, which quote them)
    if not args.skip_research and not args.dry_run:
        try:
            fw.update(ai.anthropic_client() if ai.have_key() else None, log=log)
            steps['fed_watch'] = 'ok'
        except Exception as e:
            traceback.print_exc()
            steps['fed_watch'] = f'failed: {e}'[:300]
            ok = False

    #revisions (ALFRED): first print vs latest for payrolls, GDP, retail sales, industrial production
    if not args.skip_pull and not args.dry_run:
        try:
            rv.update(log=log)
            steps['revisions'] = 'ok'
        except Exception as e:
            traceback.print_exc()
            steps['revisions'] = f'failed: {e}'[:300]
            ok = False

    #nowcasts (published, no models of ours): NY Fed recession probability, Cleveland Fed inflation nowcast
    if not args.skip_pull and not args.dry_run:
        try:
            nc.update(log=log)
            steps['nowcasts'] = 'ok'
        except Exception as e:
            traceback.print_exc()
            steps['nowcasts'] = f'failed: {e}'[:300]
            ok = False

    #summaries run even if the pull failed (from the saved data), unless there is nothing new to say.
    #No Anthropic key yet: skip them without failing the run (the pages just leave them out)
    if not args.skip_summary and not args.dry_run and not ai.have_key():
        log('no Anthropic API key (~/.config/econ/anthropic_key): skipping the AI summaries')
        steps['summary'] = 'skipped: no API key'
    elif not args.skip_summary and (ok or not args.if_due):
        try:
            write_summaries(dry_run=args.dry_run)
            steps['summary'] = 'ok'
        except Exception as e:
            traceback.print_exc()
            steps['summary'] = f'failed: {e}'[:300]
            ok = False

    full_run = not (args.dry_run or args.skip_pull or args.skip_summary or args.skip_research)
    #hosted app: upload today's files to S3 (the app checks for new ones every 10 minutes)
    if args.publish and ok and not args.dry_run:
        try:
            cloud.publish(cloud.bucket() or sys.exit('set ECON_S3_BUCKET'), log=log)
            steps['publish'] = 'ok'
        except Exception as e:
            traceback.print_exc()
            steps['publish'] = f'failed: {e}'[:300]
            ok = False
    #morning email (after the upload, so an email problem can't hold back the site): once a day, after a full run that worked, if ~/.config/econ/email.toml is set up
    if full_run and ok and brief.config() and status.get('email_sent') != date.today().isoformat():
        try:
            brief.send(*brief.build())
            status['email_sent'] = date.today().isoformat()
            steps['email'] = 'sent'
        except Exception as e:
            traceback.print_exc()
            steps['email'] = f'failed: {e}'[:300]
    if full_run:  # only a full run counts as the day's run
        record(status, ok, steps)
    log(f'refresh {"done" if ok else "FAILED"}: {steps}')
    if not ok and args.if_due:  # scheduled run failed: say so on screen (it retries on the next start, up to 3 a day)
        failed = ', '.join(k for k, v in steps.items() if str(v).startswith('failed'))
        notify('Econ dashboard refresh failed', f'{failed}. Log: ~/Library/Logs/econ-dashboard/refresh.log')


def notify(title, message):
    """A macOS notification (like the NBA job's), plus an email if the morning email is set up."""
    import html, shutil, subprocess
    if shutil.which('osascript'):
        subprocess.run(['osascript', '-e', f'display notification "{message.replace(chr(34), chr(39))}" with title "{title}"'], check=False)
    cfg = brief.config()
    if cfg and cfg.get('app_password'):
        try:
            brief.send(f'⚠️ {title}', f'<p>{html.escape(message)}</p><p>The job tries again in 30 minutes (up to 3 tries a day).</p>', cfg)
        except Exception as e:
            log(f'failure email not sent: {e}')


if __name__ == '__main__':
    main()
