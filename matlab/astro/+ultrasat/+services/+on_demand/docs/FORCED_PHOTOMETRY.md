# On-demand forced photometry (design proposal)

Author: Chen Tishler <chen@tishler.dev>. Created: 2026-12-22.

**Status: first iteration implemented with a mock calculator** (`+forced_photometry/`).
The science function is still being developed and is treated here as a black box. Parallel
work (section 4) is left for the last stage.
See also [PARALLEL.md](PARALLEL.md) and [SPEC.md](SPEC.md) section 10.1.
Storage in ClickHouse and reuse of earlier results: [DATABASE.md](DATABASE.md). A request
gives one sky position and a JD range; the science function finds the images.

## 1. Scope

This document defines the request, the result, and how one request is split into pieces.
It does not define the photometry algorithm.

## 2. Science interface (proposed)

The science function takes the position and JD range and finds the files itself. It is not
written by this service. The service needs from it:

```matlab
% Input  : Request - struct: ra_deg, dec_deg, jd_start, jd_end, params
% Output : Result  - struct: table (one row per image), image_ids, warnings
Result = <science function>(Request);   % name not known yet
```

Wishes for its author:

- Optionally, a separate, cheap call that only returns the image ids for a request
  ([DATABASE.md](DATABASE.md) section 5).
- Optionally, accept a list of images, so the work can be split.
- No IPC, `status.json` or database access inside.
- To run on thread workers: no `evalin`, `assignin`, `global`, `persistent`, Java or figures,
  and thread-safe MEX files.

## 3. Request (`request.json`)

One request is **one position and a JD range**. It does not name images.

| Field | Required | Meaning |
|-------|----------|---------|
| `action`, `request_id` | yes | As today; `request_id` is a UUID |
| `ra_deg`, `dec_deg` | yes | J2000 position |
| `jd_start`, `jd_end` | yes | Range of image times, inclusive |
| `params` | no | Science options, such as filter and aperture (not defined yet) |
| `force_recompute` | no | Skip reuse of stored results (used by Python, not by MATLAB) |
| `retention_days`, `dry_run` | no | As today |

This replaces the v1 fields `image_file`, `sources`, `psf_file` and `mask_file` of SPEC 10.1.
The current validator requires `image_file` and `sources`, so it changes with this design,
as do the example files and the Python client.

## 4. Running in parallel

- One request is one piece, and different requests run concurrently.
- Splitting one request into a piece per image is possible only if the function accepts a
  list of images. Then a limit on pieces per request (proposed: `pool_size - 1`) keeps one
  long request from blocking short ones.

## 5. Result

`result.json`:

```json
{
  "action": "forced_photometry",
  "request_id": "3f2b8c1e-9d4a-4f6e-8b1a-2c5d7e9f0a13",
  "algo_version": "1",
  "images_found": 3,
  "images_ok": 2,
  "table_file": "forced_photometry.parquet",
  "failed": [ { "image_file": "c.fits", "message": "no WCS" } ]
}
```

The table has one row per image. Proposed columns: `image_id`, `image_file`, `jd`,
`ra_deg`, `dec_deg`, `x`, `y`, `flux_psf`, `fluxerr_psf`, `mag_psf`, `magerr_psf`, `sn`,
`chi2dof`, `flag_pos`, `flags`. The final list follows the science code.

Status of the whole request:

| Images | `status` |
|--------|----------|
| All succeeded | `ok` |
| Some failed | `ok`, with `failed` filled and a message |
| All failed, or invalid request | `error` |
| No image covers the position in the range | `ok`, with an empty table (proposed) |

The worker does not access ClickHouse. Python reads these files and stores them; a request
with failed images is stored as `partial` and is not reused ([DATABASE.md](DATABASE.md)).

Failures per image need the science function to report them. Progress counts
(`images_done`) are possible only if the request is split (section 4).

## 6. Limits (proposed, to confirm)

| Limit | Value |
|-------|-------|
| Images per request | 500 |
| Request time | `timeout_sec` of the trigger, else `job_timeout_sec` |

A request over a limit is rejected at validation.

## 7. Open questions

- What will the science function be called, and who writes it?
- Are images already calibrated, with WCS, PSF, background and variance?
- Is subtraction photometry (`imProc.sub.forcedPhotSub`) needed as a separate mode?
- Is a partial success acceptable to the portal as `ok`?
