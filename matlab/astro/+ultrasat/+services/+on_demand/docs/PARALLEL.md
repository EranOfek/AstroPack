# On-demand: parallel jobs in one worker (design proposal)

Author: Chen Tishler <chen@tishler.dev>. Created: 2026-12-22.

**Status: deferred to the last stage (decided 2026-12-22).** Requests run one at a time.
Nothing here is implemented or measured. The normative contract stays [SPEC.md](SPEC.md).

## 1. Question and short answer

Can one MATLAB worker process run several long jobs at once and use the server cores,
without the overhead of several MATLAB processes?

- **Today: no.** `OnDemandFileIpc.processSingleInputFile` claims one trigger and runs the
  handler inside `tick`. The next trigger waits until the handler returns.
- **Possible: a thread pool** inside the same process. Whether our science code runs on
  thread workers is unknown and must be tested.
- **Already true: one job uses several cores** in part, through OpenMP MEX and MATLAB's
  built-in multithreading (section 3).

## 2. Current behaviour and its limits for long jobs

- The watchdog file is written only between jobs. The deploy default `WATCHDOG_MAX_AGE` for
  `on_demand` is 3600 s, so systemd restarts a worker whose single job runs longer.
- `status.json` `heartbeat_at` is written once, at the start of the job.
- Reclaim of a claimed trigger uses `max(ClaimTimeoutSec, timeout_sec)`. Another worker can
  take over a job that is still running if it exceeds that limit.
- The health action waits behind a running job.

## 3. Options

### A. One job at a time, many cores per job (no new mechanism)

- `imUtil.cut.mex.imageCutouts` and the three `psfPhotCube_*_mex` files have OpenMP loops.
- MATLAB runs many array operations multithreaded.
- The loop over images in `imProc.sources.forcedPhot` is serial.
- Simple and safe. Short jobs still wait behind long ones, and serial parts use one core.

### B. Thread pool: `parpool('Threads')` and `parfeval`

- One process. Threads share memory, and data is passed without copies.
- More than one thread worker needs Parallel Computing Toolbox. Without it,
  `backgroundPool` has one worker.
- Only a subset of MATLAB functions runs on thread workers (section 4).
- A crash in a MEX file ends the whole process, with all running jobs.

### C. Process pool: `parpool('Processes')`

- Full language support, and a crashing job does not take the main process down.
- Each pool worker is a separate MATLAB process. This is the overhead to avoid.

### D. Several service processes (works today)

- The claim by rename already lets N services share one inbox.
- Same overhead as C, plus one service unit and watchdog per process. The heartbeat and
  state files are per host, so two workers of one type on one host would share them.

**Recommendation:** build the executor of section 5 so that A, B and C are a configuration
choice. Keep A as the default. Choose B only after the test of section 7 passes.

## 4. What MathWorks states about thread workers (R2025b)

| Item | Statement |
|------|-----------|
| `fopen`, `fread`, `fileread`, `parfeval` | Fully supported |
| `fitsread`, `h5read`, `maxNumCompThreads` | Not stated |
| `matlab.io.fits` | Not checked |
| MEX files | Not stated; external libraries must be thread safe |
| External language interfaces (includes Java) | "In general" not supported |
| `cancel` on a future | Cannot stop some operations |

Sources:
[thread or process environments](https://www.mathworks.com/help/releases/R2025b/parallel-computing/choose-between-thread-based-and-process-based-environments.html),
[functions on threads](https://www.mathworks.com/help/releases/R2025b/matlab/matlab_prog/run-functions-on-threads.html).

Risks in our code:

- `HDF5.load_check` caches the catsHTM index with `evalin` and `assignin` in the base
  workspace. We expect this to fail on a thread worker. `forcedPhot` calls
  `catsHTM.cone_search` by default (`AddRefStarsDist = 500`).
- `loadWorkRequest` uses `java.io.File`, so it must stay in the main process.
- The OpenMP MEX files have not been run from thread workers.

## 5. Proposed design: non-blocking worker with a job executor

### 5.1 Who does what

| Main process | Pool worker |
|--------------|-------------|
| Claim, validate, path check | Compute only |
| `status.json`, `result.json`, `.out.json` | Writes science output files in the workdir |
| Heartbeat, worker state, reclaim, cleanup | No IPC, no logging to shared files |
| Submit, collect, time out | Returns a result struct or raises an error |

The forced photometry function finds and reads its files itself, so the main process cannot
load data for it. If it does not run on a thread worker, that handler uses `processes` or
`inline`.

### 5.2 Executor

Selected by a new config key `executor`:

| Value | Behaviour |
|-------|-----------|
| `inline` (default) | Today's behaviour: run in the main process, one at a time |
| `threads` | `parpool('Threads')` |
| `processes` | `parpool('Processes')` |

New config keys (proposed):

| Key | Default | Meaning |
|-----|---------|---------|
| `executor` | `inline` | See above |
| `max_concurrent_jobs` | 1 | Claimed and unfinished requests |
| `pool_size` | 1 | Pool workers |
| `threads_per_job` | 0 (MATLAB default) | Cap for multithreading inside one job |
| `job_timeout_sec` | 3600 | Used when the trigger has no `timeout_sec` |

### 5.3 Tick

1. Run maintenance if due.
2. For each running job: finished, collect and write the response; over its time, cancel
   and write an error.
3. If fewer than `max_concurrent_jobs` are running, claim one trigger and submit it.
4. Refresh the watchdog, the worker state and each job's `heartbeat_at`.

A worker claims only what it can start, so other hosts can take the remaining triggers.

### 5.4 Job record (in memory)

`request_id`, `work_folder`, claimed trigger path, list of futures (one per piece, see
[FORCED_PHOTOMETRY.md](FORCED_PHOTOMETRY.md)), start time, timeout.

### 5.5 Failures

| Case | Behaviour |
|------|-----------|
| One piece raises an error | Other pieces continue; the result lists the failed piece |
| Timeout | `cancel` the futures; `status: error`, message `timeout` |
| Cancel does not stop the code | Stop claiming, finish the other jobs, exit; systemd restarts |
| Pool fails to start | Log, and do not claim |
| Process dies | Claimed triggers stay in the inbox and are reclaimed later |

Two changes are required with concurrent jobs:

- Reclaim must skip triggers that this worker is running.
- Reclaim by another worker must respect a recent `heartbeat_at` (SPEC 5.4, so far optional).

The worker state file must list all running requests, not one `request_id`.

A job that keeps crashing the process would be reclaimed without end. Fail it when
`reclaim_count` reaches a limit (proposed: 2). The code does not set `reclaim_count` today.

## 6. Cores and memory

- Keep `pool_size * threads_per_job` at or below the number of physical cores.
- OpenMP in MEX files may not follow `maxNumCompThreads`; `OMP_NUM_THREADS` may be needed.
  Verify on the server.
- Memory grows with concurrent images. The systemd default `MemoryMax` is 8G. Set it from
  the measured peak of one job times `max_concurrent_jobs`.

## 7. Feasibility test (before choosing threads)

Run on the server, on R2025b, with a fixed set of images and source positions.

Environment:

```matlab
ver('parallel')
license('test', 'Distrib_Computing_Toolbox')
feature('numcores')
maxNumCompThreads
```

Steps, each on one thread worker:

1. Read a FITS image into an `AstroImage`, including header and WCS.
2. Call each OpenMP MEX file.
3. Run `imProc.sources.forcedPhot` with `AddRefStarsDist = 0`.
4. The same with catalog search on (expected to fail).
5. Cancel a running job.

Then time the same set of jobs under `inline`, `threads` and `processes`, and record wall
time, CPU use and peak memory.

**Choose `threads` if:** steps 1 to 3 pass, results equal the `inline` results within
numerical tolerance, no crash in repeated runs (proposed: 100), and throughput is clearly
better than `inline` (proposed: at least 2 times with 4 or more jobs).

## 8. Open questions

- Is Parallel Computing Toolbox licensed on the server, and for how many workers?
- How many cores and how much memory can this service use, next to the other workers?
- How long is a typical request, and how many arrive at the same time?
- Should `custom_coadd` share the same pool? Today it is a separate service, so a separate
  process.
