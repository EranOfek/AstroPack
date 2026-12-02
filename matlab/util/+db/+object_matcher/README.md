# db.object_matcher — Object Matcher clients (synced from astro-clickhouse)

**Do not edit `ApiClient.m`, `FileDropClient.m`, `TableDumpClient.m`, `MatcherQueueClient.m`, `prepareTable.m`, `schemas/` or `+debug/` here.** Source of truth is astro-clickhouse; re-run `matlab/astropack_sync` after pulling that repo.

## Which route to use

| MATLAB runs | Client | Route | `resp.submit_status` |
|---|---|---|---|
| on the manager's machine (primary) | `TableDumpClient` | `matlab_table_dump` queue, highest speed, keeps column types | `submitted`, `duplicate` |
| on the manager's machine (fallback) | `FileDropClient` | Parquet and job files in the manager's folders | `submitted` |
| on another machine | `ApiClient` | HTTP, with an offline outbox | `submitted`, `saved_offline`, `duplicate` |

All three have `insertSources(tbl, 'RequestId', id, ...)`. A returned call means the batch was handed over
(or saved offline), not that it is stored in ClickHouse: do not mark input data as ingested on
`saved_offline`. Use a repeatable `RequestId` (e.g. visit and table), so a rerun is recognised.

`ApiClient` and `FileDropClient` send Parquet through `prepareTable`, which changes some integer types (a
`uint64` column with a value above the `int64` range becomes `double`). `TableDumpClient` sends the MATLAB
types unchanged and needs `ra`, `dec`, `jd` (or `timestamp`) and a `Domain` of the manager's feeder list.

```matlab
client = db.object_matcher.TableDumpClient();      % queue roots: OM_QUEUE_SHM_ROOT, OM_QUEUE_DISK_ROOT
resp = client.insertSources(tbl, 'RequestId', 'visit-raw123', 'Domain', 'src2b', 'Family', 'visit');
```

`TableDumpClient` uses the general library `matlab/util/+matlab_table_dump/`; build its MEX writer once per
machine with `matlab_table_dump.build_mex`.

## LAST pipeline tables: `MatcherQueueClient`

For `src_visit` / `src_proc` (domain `last1`) use the table-aware queue client: it checks and casts the columns
against `schemas/<table>.json`, publishes one batch (shared memory first, disk as fallback) and waits for the
manager's answer. `pipeline.last.insertDB.insertArchiveSourceCatalogs2DB` uses it by default (`Route="matcher"`).

```matlab
client = db.object_matcher.MatcherQueueClient('last1');
result = client.publishAndWait('src_visit', TV);   % result.status, n_new, n_matched, n_unmatched
```

## Usage of the HTTP client

Requires AstroPack `startup` (adds `matlab/util` to the path):

```matlab
client = db.object_matcher.ApiClient();
client.Verbose = true;
client.health();

tbl = table(ra, dec, magnitude, flux, flags, timestamp, ...
    'VariableNames', {'ra','dec','magnitude','flux','flags','timestamp'});
resp = client.insertSources(tbl, 'RequestId', 'visit-raw123');

if isfield(resp, 'queued') && resp.queued
    % Service unreachable — request persisted under ASTROPACK_DATA_PATH
else
    job = client.waitJob(resp.job_id);
end
```

## Environment

| Variable | Default | Purpose |
|----------|---------|---------|
| `US_BASE_URL` | `http://127.0.0.1:8151` | Full URL or alias `local` / `euclid` |
| `US_API_KEY` | (empty) | Optional locally; required on Euclid |
| `ASTROPACK_DATA_PATH` | OS-specific fallback | Parent for offline outbox (see below) |

### Named hosts (`US_BASE_URL` or constructor arg)

| Alias | URL |
|-------|-----|
| `local` | `http://127.0.0.1:8151` |
| `euclid` | `http://euclid/unique-sources` |

## Offline outbox

When the service is unreachable (connection refused, timeout, DNS), mutating calls (`insertSources`, `insertParquetFile`, `matchSources`) are **write-ahead persisted** and return `queued=true` with empty `job_id` — no exception.

```
$ASTROPACK_DATA_PATH/sources/outbox/
  pending/<timestamp>_<request_id>/
    meta.json
    payload.parquet    # insert only
  failed/              # HTTP 4xx/5xx (non-transport)
```

- **Auto-flush:** `flushPending()` runs at the start of insert/match and after a successful `health()`.
- **Explicit flush:** `client.flushPending()` replays pending entries FIFO.
- **waitJob** requires a live `job_id`; do not call it on queued responses.

## Debug walkthroughs

See [`+debug/README.md`](+debug/README.md) — smoke insert, continuous realistic batches.

## Service repo

Python client, FastAPI service and the native manager (Object Matcher) live in **astro-clickhouse**: `python/services/object_matcher/`.

## Library: `matlab_table_dump`

`matlab/util/+matlab_table_dump/` writes a table as one columnar file into a queue folder; `TableDumpClient` adds
the Object Matcher routing. The queue and the file format are described in astro-clickhouse
`python/services/object_matcher/docs/operations/MATLAB_TABLE_DUMP_INPUT.md`.
Do not edit `+matlab_table_dump/` or `mex/` here: they are synced from astro-clickhouse (`matlab/astropack_sync/`).
