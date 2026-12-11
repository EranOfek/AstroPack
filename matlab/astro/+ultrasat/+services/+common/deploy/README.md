# MATLAB workers: systemd installation and monitoring (Linux)

One set of files for all SOC MATLAB workers, run from the AstroPack checkout.

| Worker | Unit | Heartbeat limit | Needs besides `SOC_PATH` |
|---|---|---|---|
| `alerts_filter` | `soc-alerts-filter-matlab` | 600 s | - |
| `slew_calc` | `soc-slew-calc-matlab` | 120 s | - |
| `snr_calc` | `soc-snr-calc-matlab` | 120 s | `ASTROPACK_DATA_PATH` (source mode) |
| `too_planner` | `soc-too-planner-matlab` | 3600 s | `ASTROPACK_DATA_PATH` |
| `on_demand:forced_photometry` | `soc-on-demand-forced-photometry-matlab` | 3600 s | `ON_DEMAND_PATH` |
| `on_demand:custom_coadd` | `soc-on-demand-custom-coadd-matlab` | 3600 s | `ON_DEMAND_PATH` |

State: the scripts were checked on Windows (Git Bash, stand-ins for systemd).
They have not run on a Linux server yet.

## Monitoring

| Failure | Handled by |
|---|---|
| MATLAB exits or crashes | systemd, `Restart=always` after 10 s |
| MATLAB runs but is stuck | `soc-matlab-watchdog.timer`, every 30 s: restart when `<name>.watchdog` is missing or older than the limit |
| Web application in Docker | Docker restart policy; no script needed |

- The worker writes the heartbeat every 10 s, **but not during a calculation**.
  Set `WATCHDOG_MAX_AGE` above the longest request.
- No check during the first 300 s after a start, while a unit is stopped, or
  when the heartbeat folder is not accessible (a warning is logged). The check
  runs as root: on a share that root cannot read, those workers are only
  restarted when they exit.
- A request that hangs or crashes MATLAB stays in `input/` and is processed
  again after the restart. Remove the file by hand if a worker keeps restarting.

The `on_demand` heartbeat is per host: `$ON_DEMAND_PATH/<type>/workers/<host>.watchdog`.

## First installation

1. Check that MATLAB runs **without a login prompt** for the service user:
   `sudo -u soc -H /usr/local/MATLAB/R2025b/bin/matlab -batch "disp(1)"`.
   With interactive-only licensing the source mode does not work; `snr_calc` can
   use `RUN_MODE=compiled` (see `+snr_calc/scripts/compile_linux.sh`).
2. Make **one production clone of AstroPack per host**, used by all its workers.
   Never run them from a development tree.
   ```bash
   sudo -u soc git clone https://github.com/EranOfek/AstroPack.git /data2/soc/matlab_services/AstroPack.git
   ```
   Its path is `ASTROPACK_PATH` in `/etc/ultrasat/matlab.env` (step 3).
   Copy the data files (for `snr_calc` see `+snr_calc/README.md`).
3. Settings:
   ```bash
   sudo mkdir -p /etc/ultrasat
   sudo cp matlab.env.example /etc/ultrasat/matlab.env
   sudo nano /etc/ultrasat/matlab.env
   ```
4. Run one worker by hand first, as the service user:
   `bash ../../+slew_calc/scripts/run_service_linux.sh`
   (with `SOC_PATH` and `MATLAB_EXE` set).
5. Preview, then install the workers of this host:
   ```bash
   ./install_services.sh --dry-run /tmp/soc-units slew_calc too_planner
   sudo ./install_services.sh slew_calc too_planner
   ```

The installer removes the older `soc-<service>-watchdog` units (slew_calc,
snr_calc, too_planner, alerts_filter), some of which restart the wrong service.
Install every worker that should stay monitored. Older worker units with the
same names are overwritten.

### Per worker settings

`/etc/ultrasat/matlab-<name>.env`, for example a compiled `snr_calc`:

```bash
RUN_MODE=compiled
MATLAB_RUNTIME=/usr/local/MATLAB/MATLAB_Runtime/R2025b
```

With the web application in Docker, `SOC_PATH` must be the same as in its env
file, and `SOC_USER` must be the user of the container.

## Update the code

All workers share one clone, so stop all of them, update, and start them again.
Do not pull while a worker runs: it loads functions as it needs them and would
mix old and new code.

```bash
UNITS="soc-slew-calc-matlab soc-too-planner-matlab soc-alerts-filter-matlab"   # those of this host
CLONE=/data2/soc/matlab_services/AstroPack.git

sudo -u soc git -C $CLONE log -1 --oneline      # note it, for a rollback
sudo systemctl stop $UNITS
sudo -u soc git -C $CLONE pull --ff-only
sudo systemctl start $UNITS
```

The watchdog does not restart a stopped worker. Check with `./status_services.sh`
and send a real request.

Rollback: stop, `sudo -u soc git -C $CLONE checkout <commit>`, start. Before the
next update run `sudo -u soc git -C $CLONE switch main`.

## Operation

| Task | Command |
|---|---|
| state and heartbeat age | `./status_services.sh` |
| follow a worker | `journalctl -u soc-slew-calc-matlab -f` |
| watchdog decisions | `journalctl -u soc-matlab-watchdog` |
| restart / stop | `sudo systemctl restart soc-slew-calc-matlab` / `stop` |
| update the code | see [Update the code](#update-the-code) |
| after a change of settings or of these files | `sudo ./install_services.sh <services>` |
| remove | `sudo ./install_services.sh --remove slew_calc` |

---

_Last updated: 2026-12_
