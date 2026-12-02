# Handoff: continue and test on euclid (Linux)

State on 2026-12-01, after work on a Windows laptop. This note is for continuing on euclid, where
everything is to be tested locally.

Rules for the work on euclid:

- Do not commit or push unless asked.
- Do not write to production databases (`last`, `last1`, `last2`, `last_test`). Write tests go into a
  temporary database named `tmp_...`, which is dropped afterwards.
- Never stamp real archive visit folders in a test: use `'StampStatus',false`.
- Turn the central log off in tests: `pipeline.last.insertDB.util.ingestLogger('ChLog',false)`.

## What changed

### `+insertDB`

- `insertArchiveSourceCatalogs2DB` and `insertArchiveImageHeaders2DB` read their column lists from
  [`config/`](../config/README.md) by default. A discussion number (`Spec`, `VisitSpec`, `ProcSpec`)
  is for development only and is logged as a warning. Production must not depend on GitHub.
- Tools moved to [`+util/`](../+util/): `discussion2sql`, `discussion2csv`, `readColumnsCsv`,
  `loadColumnSpec`, `ghDiscussionField`, `ingestLogger`, `ingestLog`.
- `+create_proc_mat` moved to `+perf/+create_proc_mat`.
- The source ingest also got comments, logs, a performance log (`Perf`), warnings for values filled
  with defaults, and `DbConnector` (`"mex"` default, or `"http"`: `db.http.ClickHouseHttpClient`),
  `DbPort` (from the connector) and `DbPass`.

### Object Matcher clients

`db.sources` is now `db.object_matcher`: `TableDumpClient` (new, primary on euclid), `FileDropClient`
(was `SourcesClientLocal`), `ApiClient` (was `SourcesClient`). All reply with `resp.submit_status`.
The source of truth is astro-clickhouse `python/services/object_matcher/client_matlab/`; see
[the client README](../../../../../util/+db/+object_matcher/README.md).
`insertArchiveSourceCatalogs2DB` sends the `src_visit` / `src_proc` tables through the object matcher by
default (`Route="matcher"`, `MatcherQueueClient`); `Route="db"` is the direct ClickHouse insert, which any
test with a `DbName` must ask for.

## What was tested, and where

| Checked on Windows | Result |
|---|---|
| Dry run of the source ingest, visit `LAST.01.01.01/2026/11/04/proc/154524v1` | 79,733 coadd and 898,336 epoch rows |
| Real insert over **HTTP** into a temporary database | all columns but `ingestion_time_jd` read back equal |
| Image header ingest, dry run, same visit | 24 coadd and 480 epoch rows, equal to the previous code |
| `db.object_matcher` clients, offline | tests pass |

**Not tested:** the MEX insert path of both ingest functions, writing stamps with `su`, any Object
Matcher client against a running manager, the `matlab_table_dump` MEX writer.

## Tests on euclid, in order

### 1. Setup

```matlab
which('inpop21a_TDB_m100_p100_mat_pos_Ear.mat')     % INPOP must be on the path
which('finals2000A.data.csv')                       % Earth orientation tables too
which('db.mex.clickhouse_mex')
```

The password comes from `~/.astropack/Passwords.yml`, entry `last`. The snippets below also use the
environment variable `CLICKHOUSE_PASSWORD`.

### 2. Unit tests

```matlab
cd(getenv('ASTROPACK_PATH'))
R = runtests({'tests/image/pipeline/last/insertDB', 'tests/util/db'}, 'IncludeSubfolders',true);
table(R)
```

Optional environment variables: `ASTROPACK_CH_TEST_HOST` (runs the HTTP client server tests, which
create and drop temporary databases) and `ASTROPACK_DB_DESIGN_XLSX` (path of the design xlsx file).
Tests that lack them are skipped.

### 3. Dry runs on a real visit

Check the archive path; `/bigdata3/...` is the assumed Linux form of the share used on Windows.

```matlab
Root = '/bigdata3/projects/last/data/LAST.01.01.01/2026/11/04';
Opt  = {'ProcDirTemplate','/proc/154524v1*', 'MaxVisits',1};
L    = pipeline.last.insertDB.util.ingestLogger('ChLog',false);
Rs = pipeline.last.insertDB.insertArchiveSourceCatalogs2DB(Root, Opt{:}, 'DryRun',true, 'Logger',L);
Ri = pipeline.last.insertDB.insertArchiveImageHeaders2DB(Root, Opt{:}, 'DryRun',true, 'Logger',L);
```

`runInsertSourceCatalogsTest` has a Windows default path and uses the HTTP connector; give `RootDir`
if you use it.

### 4. MEX insert into a temporary database

```matlab
Pass = getenv('CLICKHOUSE_PASSWORD');
DB   = db.mex.ClickHouseClient('euclid', 9000, 'default', Pass, struct('compression', db.mex.Compression.ZSTD));
Db   = "tmp_insertdb_" + string(floor(posixtime(datetime('now'))));
DB.query("CREATE DATABASE " + Db);
Drop = onCleanup(@() DB.query("DROP DATABASE IF EXISTS " + Db));
Pkg  = fileparts(which('pipeline.last.insertDB.insertArchiveSourceCatalogs2DB'));
for Table = ["src_visit", "src_proc"]
    Sql = regexprep(fileread(fullfile(Pkg, 'sql', char(Table + ".sql"))), ';\s*$', '');
    DB.query(string(strrep(Sql, 'last_test.', char(Db + "."))));
end
R = pipeline.last.insertDB.insertArchiveSourceCatalogs2DB(Root, Opt{:}, 'Route',"db", 'DbName',char(Db), ...
        'DbPass',Pass, 'StampStatus',false, 'Logger',L);
DB.query("SELECT count() AS n FROM " + Db + ".src_visit")
DB.query("SELECT count() AS n FROM " + Db + ".src_proc")
clear Drop
```

Compare the counts with the dry run, and a sample of values. Repeat with `sql/image_visit.sql`,
`sql/image_proc.sql` and `insertArchiveImageHeaders2DB` (it has no `DbPass`: it uses the passwords
file).

### 5. Performance

Stages are written to `~/matlab/log/last/insertArchive/insertDB_perf.log`. On the laptop (network
share, HTTP) one visit took 14.6 s: reading 7.8 s, barycentric 2.3 s, convert 0.7 s, insert 3.8 s.
Measure on euclid before optimising.

### 6. Object Matcher routes

```matlab
matlab_table_dump.build_mex      % once; do not commit the binary
matlab_table_dump.selftest
runtests('tests/util/db/object_matcher')
```

Then, on a scratch domain only, send the same table through all three clients and compare the stored
values. In astro-clickhouse, `scripts/run_tests.sh --e2e` runs the real manager against a throw-away
database.

## Open items

| # | Item |
|---|---|
| 1 | **Decision:** remove the HTTP connector (`DbConnector`, `DbPass`, `+db/+http` and its tests) now that testing moves to euclid? Recommended; not decided. The test snippet above uses `DbPass` |
| 2 | Bug: a table built from **one** catalogue fails (`repelem` gives a row vector in `catalogs2columns`), so the visit is skipped as a read error. Fix: `reshape(repelem(...), [], 1)` for the ID and `jd` |
| 3 | `discussion2csv` deletes its temporary text file only on success; restore `onCleanup` |
| 4 | `readColumnsCsv` accepts text and date types in the source columns file too; the source ingest handles numbers only |
| 5 | Data logic, unchanged: the schema check compares names, not types; a visit without coadd catalogues loses its epoch rows (source ingest); default `RemoteUser` stamping happens after the insert; the MEX client retries inserts |
| 6 | `insertTranDBTransients2DB` has a hardcoded password |
| 7 | Object Matcher: `src_visit` / `src_proc` are not in `config/feeders.toml`, and their columns have no object id. Decide whether they need matching at all |
| 8 | If they do: choose the route in one place in the ingest, and stamp a visit only after the insert is confirmed (`saved_offline` and `submitted` do not mean stored) |
| 9 | `FileDropClient` defaults (`Domain` `last`, table `last.proc_src`) are not listed feeders |
| 10 | Check cron jobs and scripts for old names: `db.sources`, `+create_proc_mat`, the tools now in `+util` |

`_backup/` holds an older copy of the source ingest; it is not meant to be committed.
