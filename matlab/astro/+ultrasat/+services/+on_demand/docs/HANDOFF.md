# On demand: handoff

Author: Chen Tishler <chen@tishler.dev>. Created: 2026-12-23.

State of the forced photometry work when it was paused. Paths are relative to
`matlab/astro/+ultrasat/+services/+on_demand/`.

## Status

The first iteration works with a **mock** calculator, one request at a time. It was tested on a
Windows laptop with MATLAB R2025b and ClickHouse on `euclid`.

## Decisions

- A request is one position (RA, Dec) and a JD range. The science function finds the images.
- Science Portal keeps its own Postgres requests table, generates a UUID per request and
  sends it.
- ClickHouse database `last1`: `forced_phot_requests` and `forced_phot_results`, joined by
  `request_id`.
- Python owns ClickHouse, including reuse by parameter hash. MATLAB never accesses it.
- No parallel processing until the last stage.

## Where things are

| Path | Content |
|------|---------|
| `docs/DATABASE.md` | Tables, hash, reuse, flow, failures, open questions |
| `docs/FORCED_PHOTOMETRY.md` | Request and result of forced photometry |
| `docs/PARALLEL.md` | Parallel options (deferred) |
| `+forced_photometry/` | MATLAB handler, validation, mock, `algoVersion.m` |
| `python_client/forced_photometry/` | Client, ClickHouse store, CLI, tests; see its README |

## How to run

1. Set `ON_DEMAND_PATH` (both sides) and `CH_PASSWORD` (Python; never put it in a file).
2. MATLAB: `ultrasat.services.on_demand.on_demand_service('Type', 'forced_photometry')`
3. From `python_client/`:
   `python -m forced_photometry.cli run --ra 10 --dec 20 --jd-start 2460000.5 --jd-end 2460003.5`
4. Tests: `pytest forced_photometry/test_forced_photometry.py test_on_demand_client.py`
   (`FP_CH_TEST=1` also uses ClickHouse).

The two tables already exist in `last1` and were empty after testing.

## Next steps

1. Replace the mock (`+forced_photometry/calculateMock.m`) with the science function, and
   change `algoVersion.m` with every change of the algorithm, so old results are not reused.
2. Fix the input and output columns with the science team (`docs/DATABASE.md`, open questions).
3. Science Portal: call `ForcedPhotService.run(params, request_id=...)`.
4. Run `python -m forced_photometry.cli sync` periodically.
5. Deploy on the Linux server.
6. Parallel processing (`docs/PARALLEL.md`).

## Not tested or unknown

- Linux server deployment.
- Network access from the portal host to ClickHouse on `euclid`.
- A real ClickHouse outage (only simulated with a fake store).
- Parallel Computing Toolbox license and core count of the server.

## Known limit

If a submit stops after the work folder is created but before the inbox trigger is written,
calling again with the same `request_id` waits and returns `timeout`. Use a new id.
