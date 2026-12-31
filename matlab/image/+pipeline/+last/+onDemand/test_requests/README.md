# Test requests for on-demand forced photometry and coadd

26 request files for testing the on-demand jobs:
- 9 forced-photometry jobs;
- 9 coadd jobs;
- 8 malformed requests that must be refused.

Every file was run on archimedes on 2026-12-30 through `pipeline.last.phot.forcedPhotOnDemand` or `pipeline.last.coadd.coaddOnDemand`. The tables below give what each run returned.

## How to run one

```matlab
Req = jsondecode(fileread('fp01_fast_25_images.json'));
R   = pipeline.last.phot.forcedPhotOnDemand(Req);   % action "forced_photometry"
R   = pipeline.last.coadd.coaddOnDemand(Req);       % action "custom_coadd"
```

Each file has the service's `request.json` fields (`action`, `request_id`, `requester`) and our fields (`job_id`, `output_dir`), so it can be used either way.
- `job_id` is the same UUID as `request_id`.
- `output_dir` is `/tmp/ondemand_tests/<file name>`; change it if needed. Through the service, the handler sets it to the work folder.
- The summary `<job_id>.json` in `output_dir` holds the status and the counts below.

To run several or all of them and get one line per request (outcome, run time, status, summary):

```matlab
R = pipeline.last.onDemand.runTestRequests;                                  % all 26
R = pipeline.last.onDemand.runTestRequests('Names',"fp01_fast_25_images");   % one
```

Outputs go to `fullfile(tempdir,'ondemand_tests')` (option `OutputRoot`). Running all takes about 1.5 hours and, for `co04`, about 180 GB of memory.

## Forced photometry

| File | What it tests | Status | Images measured | Time |
|---|---|---|---|---|
| `fp01_fast_25_images` | Short JD range (10 days) | ok | 25 | 4 s |
| `fp02_typical_395_images` | 200-day range | ok | 395 | 38 s |
| `fp03_slow_1618_images` | Dense field (DQ Her), 8 days | ok | 1618 | 4 min |
| `fp04_very_slow_8833_images` | Dense field, 40 days | ok | 8833 | 29 min |
| `fp05_quality_limits_csv` | `max_fwhm` 4, `min_limmag` 20, `max_airmass` 1.5; CSV output; `fixed_pos` false | ok | 251 of 395 | 58 s |
| `fp06_image_ids` | List of 5 image IDs | ok | 5 | 3 s |
| `fp07_image_ids_some_not_found` | 4 IDs with `max_airmass` 1.4: one does not exist, one has airmass 1.51 | ok | 2 | 1 s |
| `fp08_all_dates` | No JD range, so all images | ok | 533 | 32 s |
| `fp09_no_images` | Position at Dec −80, never observed | no_measurement | 0 | 1 s |

- In `fp07`, the summary lists the two rejected IDs in `image_ids_not_found`, with a warning.
- Each job writes `<job_id>.parquet` (or `.csv`) and `<job_id>.json`. `fp09` writes an empty table.
- Memory is about 2.5 GB for every job.

## Coadd

| File | What it tests | Status | Visits stacked | Time | Memory (est.) |
|---|---|---|---|---|---|
| `co01_fast_10_image_ids` | 10 image IDs, 512 px | ok | 10 | 17 s | ~5 GB |
| `co02_cutout_radius_120` | `radius` 120″, 512 px, `max_fwhm` 4 | ok | 48 of 67 (19 rejected by FWHM) | 2 min | ~11 GB |
| `co03_typical_100_visits` | Default 1716 px, `max_nepoch` 100 | ok | 100 of 400 | 3 min | ~20 GB |
| `co04_slow_1000_visits_all_dates` | All defaults, all dates, dense field | ok | 1000 of 12,699 | 33 min | ~180 GB |
| `co05_large_3432_pix` | 3432 px (the maximum), `max_nepoch` 50 | ok | 50 of 2385 | 5 min | ~33 GB |
| `co06_catalog_only_csv` | `products` ["catalog"], CSV; `max_fwhm` 4, `min_limmag` 20; `max_nepoch` 100 | ok | 100 of 328 | 5 min | ~20 GB |
| `co07_diff_requested` | `products` ["image", "diff"] | ok | 25 | 74 s | ~7 GB |
| `co08_no_coverage` | Position at Dec −80 | no_coadd | 0 | 4 s | — |
| `co09_radius_enlarges_size` | `radius` 600″ with `size_pix` 512, so the size becomes 960 px | ok | 25 | 21 s | ~7 GB |

- Each finished job writes `<job_id>_Image.fits`, `_Mask.fits`, `_PSF.fits`, `_Cat.parquet` (or `.csv`), and `<job_id>.json`.
- `co06` writes only the catalog, `co07` only the image files, and `co08` only the summary.
- Every calibrated coadd has `zp_source` = `calib` and zero point 25.00–25.03.
- The default `products` are `image` and `catalog`. A request that includes `diff` (here only `co07`) gets the warning "The difference image is not made yet".
- Memory is estimated from the benchmark: 3 GB + 0.17 GB per visit at 1716 px, and 0.63 GB per visit at 3432 px.

## Malformed requests

Each must stop with a MATLAB error before any database access, and write no files. The error ID is `pipeline:last:phot:forcedPhotOnDemand:request` or `pipeline:last:coadd:coaddOnDemand:request`.

| File | Job | Error message |
|---|---|---|
| `err01_missing_job_id` | forced | job_id must be a text |
| `err02_jd_and_image_ids` | forced | Give either jd_start/jd_end or image_ids, not both |
| `err03_job_id_not_uuid` | forced | job_id must be a UUID, e.g. 123e4567-e89b-12d3-a456-426614174000 |
| `err04_unknown_param` | forced | Unknown params: max_seeing |
| `err05_jd_end_before_start` | forced | jd_end is before jd_start |
| `err06_only_jd_start` | forced | jd_start and jd_end must be given together |
| `err07_size_too_large` | coadd | params.size_pix must be an integer from 16 to 3432 |
| `err08_bad_output_format` | coadd | params.output_format must be 'parquet' or 'csv' |

Both jobs check the request with the same code, so the first six also apply to the coadd.

## Notes

- **Times are from one run on archimedes and may be optimistic.** Some input files had been read shortly before, so they were already in memory. For a first run, expect about 0.25 s per image for forced photometry and 2.1 s per visit for a coadd.
- **Counts can grow.** `fp08` and `co04` use all dates, so their counts increase as new images enter the database.
- **What the service accepts today:**
  - **Forced photometry:** the service requires `jd_start`/`jd_end`, so it refuses `fp06`, `fp07` and `fp08`.
  - **Coadd:** the service's `custom_coadd` still expects the old request with `image_files`, so it refuses every coadd file.
  - These files run when called directly through the functions above.
- **Positions:**
  - SN 2025qfh: RA 260.5709627, Dec 58.8638455.
  - DQ Her: RA 272.1216, Dec 45.7095, about 12,700 visits.
  - Never observed: RA 100, Dec −80.
