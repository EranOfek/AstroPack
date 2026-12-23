# On-demand forced photometry: ClickHouse storage and result reuse (design proposal)

Author: Chen Tishler <chen@tishler.dev>. Created: 2026-12-22.

**Status: first iteration implemented with a mock calculator** in
`python_client/forced_photometry/`. Requests run one at a time. Column names are placeholders
until the science function is defined. The open questions in section 10 still apply.

Decided: one position and a JD range per request; the science function finds the images; a new
algorithm version recalculates; equal means equal after rounding; **Python owns ClickHouse and
the reuse check, and MATLAB does not access ClickHouse.**

## 1. Goals

- Keep every forced photometry request and its results in ClickHouse.
- Do not calculate again what was already calculated.

## 2. Who does what

| Part | Does |
|------|------|
| Science Portal (Python) | Its own request tracking in Postgres |
| Python store module (shared) | Hash, ClickHouse lookup and insert |
| MATLAB worker | Calculates and writes files in the workdir |

The store module is proposed next to `python_client/on_demand_client.py`. Every client uses
it; a client that bypasses it gets no reuse and stores nothing.

### Two tables joined by `request_id`

| Table | Rows | Content |
|-------|------|---------|
| `forced_phot_requests` | One per request | Parameters, hash, status, timing |
| `forced_phot_results` | One or more per computed request | Measurements |

Parameters are not repeated in the result rows.

## 3. Identifiers

- `request_id`: unique per request, a UUID. A time-ordered UUID (version 7) is also possible.
  The creation time is its own column. The id is also the workdir name, so SPEC section 3
  (which prefers `YYYYMMDD-HH-MM-SS-<suffix>`) and the Python client change with it.
- `params_hash`: SHA-256 of the canonical form of the science parameters (section 5).
  It is not unique: repeated requests have the same hash.

## 4. Tables (draft)

`<db>` is not decided.

```sql
CREATE TABLE IF NOT EXISTS <db>.forced_phot_requests
(
    request_id        UUID,
    created_at        DateTime64(3,'UTC'),
    completed_at      DateTime64(3,'UTC'),
    requester         LowCardinality(String),
    status            LowCardinality(String),   -- 'ok' | 'partial' | 'error'
    message           String,

    -- science parameters (placeholders)
    ra_deg            Float64,
    dec_deg           Float64,
    jd_start          Float64,
    jd_end            Float64,
    params_json       String,                   -- full request as received

    -- reuse
    params_hash       FixedString(64),
    algo_version      LowCardinality(String),
    source_request_id UUID,                     -- own id if computed here
    result_rows       UInt32,

    -- provenance
    code_version      LowCardinality(String),
    host              LowCardinality(String),
    elapsed_sec       Float32
)
ENGINE = MergeTree()
ORDER BY (params_hash, algo_version, created_at);

CREATE TABLE IF NOT EXISTS <db>.forced_phot_results
(
    request_id   UUID,
    row_index    UInt32,
    image_id     String,
    jd           Float64,
    ra_deg       Float64,
    dec_deg      Float64,
    flux_psf     Float64,
    fluxerr_psf  Float64,
    mag_psf      Float32,
    magerr_psf   Float32,
    sn           Float32,
    flags        UInt32,
    extra_json   String                          -- columns not yet fixed
)
ENGINE = MergeTree()
ORDER BY (request_id, row_index);
```

Columns that are queried often get their own type. The rest stay in `params_json` and
`extra_json` until they are stable.

## 5. The hash

The hash must cover **everything that can change the result**, and nothing else.

| Included | Not included |
|----------|--------------|
| Coordinates, JD range | `request_id`, times, requester |
| Filter, aperture, other science options | Output folder, retention, timeout |
| Calibration identity, if selectable | `dry_run` (never stored or reused) |
| `hash_version` | Host, worker id |

Canonical form, so that equal requests give equal hashes:

- Fixed field order, fixed field list, defaults filled in before hashing.
- Numbers as text with fixed decimals. Proposed: coordinates 7 decimals (0.36 mas),
  JD 6 decimals (0.09 s). RA is wrapped to 0 to 360.
- A `hash_version` as the first field, so the rules can change later.

Rounding is not a tolerance match: two values on different sides of a rounding boundary give
different hashes. That only costs one extra calculation.

The hash is computed only in the Python store module.

**Algorithm version.** `algo_version` is separate from the hash. It changes when the science
result changes, not on every commit. The worker writes it in its state file
(`workers/<host>.json`), so Python knows it before submitting, and in `result.json`, which is
the value stored. If the workers publish different versions, or none is found, nothing is
reused.

**Images that arrive later.** The same position and JD range can give more rows next week,
and Python does not know which images exist. So a stored result is reused only if `jd_end`
was already older than a settling time (proposed: 7 days) when it was calculated. Images
added or reprocessed later than that are handled by `force_recompute` or a new
`algo_version`.

A separate "find images" call to MATLAB could replace this rule later: the sorted image ids
would enter the hash. It costs a round trip to a free worker before each lookup.

## 6. Flow

1. Python validates the request and computes `params_hash`. The caller (the portal) sends
   its own `request_id`, a UUID. An id that was already sent is not submitted again: Python
   returns the stored result or waits for the job, and rejects other parameters.
2. It looks for a `requests` row with the same `params_hash` and `algo_version`,
   `status = 'ok'`, `source_request_id = request_id` (a computed one), and `completed_at` at
   least the settling time after `jd_end`.
3. **Hit:** Python reads the result rows and inserts one `requests` row with
   `source_request_id` set to the earlier id. MATLAB is not called. Result rows are not
   copied.
4. **Miss:** Python submits to MATLAB. The worker writes `result.json` and the result table.
5. Python inserts the result rows first, then the `requests` row.

The `requests` row is the commit mark: results without it are ignored.

To read the results of any request, join on `source_request_id`:

```sql
SELECT r.request_id, p.*
FROM <db>.forced_phot_requests AS r
INNER JOIN <db>.forced_phot_results AS p ON p.request_id = r.source_request_id
WHERE r.request_id = {id:UUID};
```

A request may set `force_recompute: true` to skip step 2.

### What the worker hands to Python

| File in the workdir | Content |
|---------------------|---------|
| `result.json` | Status, message, `algo_version`, `code_version`, host, elapsed time, failed images, table file name |
| `forced_photometry.parquet` | The result rows (MATLAB `parquetwrite`) |

Python adds `request_id` and `row_index`. It takes the request parameters from what it
submitted, so the worker writes no request table. No `.mat` files are exchanged.

## 7. ClickHouse behaviour to design for

- There are no unique constraints. Two equal requests running at the same time are both
  calculated. This is accepted; the lookup takes the newest one.
- Rows are appended, never updated. Queued and running states stay in `status.json`.
- There are no transactions across tables, hence the order in step 5. A retry after a
  failure can leave duplicate result rows for one `request_id`: read one row per
  `row_index`.
- Many tiny inserts are costly. Use one batch per request, and `async_insert` with
  `wait_for_async_insert` if requests are frequent.

## 8. Failures

- **ClickHouse not available:** the lookup counts as a miss, the request is calculated, and
  the insert is retried later. A database problem does not fail a request.
- **Portal stops before inserting:** the files stay in the workdir. A periodic job compares
  the portal's finished requests with ClickHouse and inserts the missing ones. It skips
  requests that already have a `requests` row.
- `work_retention_days` must be longer than the longest delay of that job.

## 9. Code placement

- All ClickHouse access is in the Python store module. MATLAB has none.
- The connection comes from the portal configuration or environment variables. No passwords
  in request files.
- The portal host must be able to reach the ClickHouse server. **Check this first.**

## 10. Open questions

1. Can the portal host reach ClickHouse? Which server and database?
2. Which project first: LAST, ULTRASAT, or both?
3. Is the 7-day settling time right for how images arrive and are reprocessed?
4. Should results be reused **per image**, so that an overlapping JD range only calculates
   the new images? It needs the "find images" call and a function that accepts a list of
   images.
5. Which science options does a request have?
6. Should failed requests be stored? Proposed: yes, and never reused.
7. How long is the data kept? Forever, or with a TTL?
8. Expected number of requests per day, and images per request?
9. May requesters see and reuse each other's results?
