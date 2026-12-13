"""Cloud copy of the data, for the hosted app (same setup as the NBA site: S3 + Streamlit Community Cloud).

The Mac's morning run (refresh.py --publish) uploads the files the app reads to s3://<bucket>/. The hosted app
has no data of its own: every 10 minutes it downloads any file that is newer in the bucket (sync_down), and the
pages pick up the new copies (page_helpers.reload_if_refreshed). Run locally without a bucket and nothing changes.

Bucket name: ECON_S3_BUCKET (environment, or Streamlit secrets on the hosted app).
Uploads use the Mac's AWS profile (~/.aws); the hosted app uses a read-only key in its Streamlit secrets:
    ECON_S3_BUCKET = "..."
    AWS_ACCESS_KEY_ID = "..."
    AWS_SECRET_ACCESS_KEY = "..."
    AWS_DEFAULT_REGION = "us-east-1"
"""
import os

import econ_helpers as eh

#everything the pages read (all small: ~6 MB in total)
FILES = ['econ_data.parquet', 'releases.parquet', 'summaries.json', 'research.parquet', 'research_picks.json',
         'fed_watch.json', 'calendar.parquet', 'revisions.parquet', 'nowcasts.json', 'recession_probs.parquet',
         'sources.json', 'company_financials.parquet']


def bucket(secrets=None):
    return (secrets or {}).get('ECON_S3_BUCKET') or os.environ.get('ECON_S3_BUCKET')


def client(secrets=None):
    import boto3
    s = secrets or {}
    if s.get('AWS_ACCESS_KEY_ID'):
        return boto3.client('s3', aws_access_key_id=s['AWS_ACCESS_KEY_ID'], aws_secret_access_key=s['AWS_SECRET_ACCESS_KEY'],
                            region_name=s.get('AWS_DEFAULT_REGION', 'us-east-1'))
    return boto3.client('s3')  # the Mac's ~/.aws profile


def publish(name, log=print):
    """Upload the app's files to the bucket (from the Mac, after the morning run)."""
    s3 = client()
    sent = 0
    for f in FILES:
        path = eh.DATA_DIR / f
        if path.exists():
            s3.upload_file(str(path), name, f)
            sent += 1
    log(f'published {sent} files to s3://{name}/')


def sync_down(secrets):
    """On the hosted app: download any file that is newer in the bucket than the local copy."""
    name = bucket(secrets)
    s3 = client(secrets)
    eh.DATA_DIR.mkdir(exist_ok=True)
    got = 0
    for obj in s3.list_objects_v2(Bucket=name).get('Contents', []):
        path = eh.DATA_DIR / obj['Key']
        if obj['Key'] in FILES and (not path.exists() or path.stat().st_mtime < obj['LastModified'].timestamp()):
            tmp = path.with_suffix('.tmp')
            s3.download_file(name, obj['Key'], str(tmp))
            tmp.replace(path)
            got += 1
    return got
