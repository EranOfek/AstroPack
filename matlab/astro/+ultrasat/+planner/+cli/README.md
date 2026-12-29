# ULTRASAT Planner: command line

`ultrasat.planner.cli.PlannerCli` creates, builds, saves and submits HCS and LCS plans without the GUI.

## Usage

```matlab
p = ultrasat.planner.cli.PlannerCli('UserName', 'chen');

p.newPlan('HCS', 'Title', 'my_hcs', 'StartTime', '2029-02-01', 'EndTime', '2029-02-02');
p.listTargets()
p.build('Target', 'HCS_S1');        % name or index, default: first target
p.saveToFile('hcs.mat');
p.exportPlan('hcs.json');           % file for MCS import, no login

p.newPlan('LCS');
p.build();                          % all targets, or 'TargetList', [indices]
p.saveToFile('lcs.mat');

p.login();                          % or p.login(user, password, namespace)
p.savePlan();
p.submit('AllowUnvalidated', true);
p.logout();
```

Open a saved file in the GUI with "load from file". `p.loadFromFile(file)` reads files from either side.

## Scripts (no login needed)

One script per plan type. Both start on 2027-01-13; later arguments replace the defaults.

```bat
planner_cli_hcs.bat                       :: HCS, 6 months, .mat and .json
planner_cli_lcs.bat                       :: LCS, 420 days, .mat and .json
planner_cli_hcs.bat --start 2029-02-01 --months 3 --out C:\tmp\plans
planner_cli_lcs.bat --submit              :: login, save to database and submit
```

```bash
./planner_cli_hcs.sh
./planner_cli_lcs.sh --start 2029-02-01
```

By default nothing contacts the server. `--login` also saves to the database, `--submit` also submits;
both use the `ULTRASAT_PLANNER_*` variables. If `SOC_PATH` is not reachable, the scripts log to a
temporary folder. The same from MATLAB: `ultrasat.planner.cli.runPlannerCli('hcs')`.
`planner_cli_common.*` is the shared part, not meant to be run directly.

## Environment

| Variable | Needed for |
|---|---|
| `ASTROPACK_DATA_PATH` | data files (Windows) |
| `SOC_PATH` | logging; `config/services.json` for `login` |
| `SOC_API_KEY` | server calls |
| `ULTRASAT_PLANNER_USER`, `_PASSWORD`, `_NAMESPACE` | `login()` without arguments; `_USER` is also the default `UserName` (else the OS user) |

## Design

```
PlannerCli
  -> uplanner, PlanData, LcsHelper_v4_findPlans   (plan logic)
  -> API clients via ClientFactory                (only after login)
```

- The `+guiutils` helpers are not used: they need the app window (dialogs, tables). `PlannerCli`
  repeats their short sequences. **A change in a helper's create, build or save steps must be
  repeated here.**
- `MainModule` is not used, because its constructor contacts the server.
- Create, build and file save/load need no login.
- Errors are thrown (identifiers `PlannerCli:*`); there are no prompts.

## Behaviour

| Method | Notes |
|---|---|
| `newPlan` | Targets from `HCS_fields.csv` / `LCS_fields.csv` (`BaseDataDir`, else `+planner/data`). Default start 2029-02-01. Default end: HCS start + 1 day (the GUI dialog offers 2030-03-28), LCS start + 420 days. |
| `build` | HCS schedules one target. LCS: needs about 420 days (six months is rejected). If the build does not work on the start date, the first later date that works, up to 60 days on, is used and printed; never an earlier one (`findLcsStartDate`). On failure the previous plan is restored. |
| `saveToFile` | Saves variable `PlanData`, as the GUI does, but without the API clients. |
| `savePlan` | `/save-plan`, then `/save-matlab-mat`. |
| `submit` | Saves, then stores the plan with status `submitted`. The command line does not run validation, so `AllowUnvalidated` is required. |

## Submit

There is no submit endpoint in the Plans Manager client. `PlansManagerClient.submitPlan` saves the plan
with `status='submitted'` through `/save-plan`, as the obsolete `MissionApiClient` did. Before this,
the GUI Submit button called a method that did not exist.

## Comments on existing code (not changed)

- `MainModule`'s constructor uses `obj.GuiHelper` before creating it. This fails when the server
  returns exactly one namespace.
- `buildLCS1` always schedules from the day after `StartTime`, while the GUI feasibility check tests
  the day of `StartTime`. The GUI can accept a date and then fail to build. The command line checks
  the day `buildLCS1` uses.
- The GUI check (`LcsHelper_v4_findPlans`) reads `LCS_fields.csv`, but the build uses `UniqTarg`, whose
  `A_U` is computed by `uplanner` and differs from the file. Some dates (for example mid January) pass
  the check and give an empty plan. The command line checks with `UniqTarg`.

## Export to MCS

`exportPlan(file)` writes JSON for the **Import plan** button of the MCS Submitted Plans form, for testing
MCS when the planner cannot reach its backend.

```json
{"format": "ultrasat-plan", "version": 1, "exported_time": "...", "plan": { }}
```

`plan` is exactly what `/save-plan` receives (`pk` null), written as indented JSON.
`'IncludeMatlabMat', true` adds `matlab_mat`, the planner object in base64. It is off by default; without it
the imported plan can be reviewed in MCS but not opened from the database in the MATLAB planner.

## Windows MEX

Adding targets needs `celestial.healpix.mex.ang2pix_nested`. Where no `.mexw64` exists, build it in
`matlab/astro/+celestial/+healpix/+mex`: `mex ang2pix_nested.cpp`.

## Not covered

DDT, TOO, AllSS, validation, editing targets or plan parameters (exposure, tiles, daily window),
opening a plan from the database.

## Tests

```matlab
runtests('tests/astro/ultrasat/TestPlannerCli.m')   % offline
debug.ultrasat.planner.cli.debug_PlannerCli()       % writes cli_hcs.mat, cli_lcs.mat
```
