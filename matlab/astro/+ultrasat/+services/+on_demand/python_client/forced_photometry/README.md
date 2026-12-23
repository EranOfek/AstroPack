# Forced photometry Python client

Author: Chen Tishler <chen@tishler.dev>. Created: 2026-12-22.

Returns a stored result from ClickHouse, or submits the request to the MATLAB worker and
stores what it wrote. Design: [../../docs/DATABASE.md](../../docs/DATABASE.md). The MATLAB
calculation is currently a **mock** (`algo_version = mock-1`). Requests run one at a time.

## Setup

```bash
python -m pip install -r requirements.txt
```

| Variable | Default | Purpose |
|----------|---------|---------|
| `ON_DEMAND_PATH` | required | Share root, the same as the worker's |
| `CH_PASSWORD` | required | ClickHouse password; never put it in a file |
| `CH_HOST` | `euclid` | Server |
| `CH_HTTP_PORT` | `8123` | HTTP port (`CH_PORT` is not used) |
| `CH_USER` | `default` | User |
| `CH_DATABASE` | `last1` | Database |

## Command line (from the `python_client` folder)

```bash
python -m forced_photometry.cli init-tables
python -m forced_photometry.cli run --ra 10 --dec 20 --jd-start 2460000.5 --jd-end 2460003.5
python -m forced_photometry.cli sync
```

`run` needs a worker:
`ultrasat.services.on_demand.on_demand_service('Type', 'forced_photometry')`.
`sync` stores finished workdirs that are missing from ClickHouse; run it periodically.

## From the portal

```python
from on_demand_client import OnDemandClient
from forced_photometry import ForcedPhotParams, ForcedPhotService, ForcedPhotStore

service = ForcedPhotService(OnDemandClient(), ForcedPhotStore.from_env())
params = ForcedPhotParams(10.0, 20.0, 2460000.5, 2460003.5)
out = service.run(params, request_id=portal_uuid, requester="me")
print(out.status, out.reused, out.rows)
```

`request_id` is the portal's UUID (one is generated when omitted). Calling again with the
same id and parameters never submits a second job: it returns the stored result, or waits
for the job already sent. So after `timeout`, call again with the same id. The same id with
other parameters, or a string that is not a UUID, raises `ValueError`. To retry a request
that ended in `error`, use a new id.

A stored result is reused only when the hash and the worker's `algo_version` match, the
earlier request fully succeeded, and it was calculated at least 7 days after `jd_end`.

## Tests

```bash
pytest forced_photometry/test_forced_photometry.py       # no server needed
FP_CH_TEST=1 pytest forced_photometry/test_forced_photometry.py   # also uses ClickHouse
```

The ClickHouse test creates its own `tmp_fp_*` tables and drops them.
