# too_planner: scripts

| Script | Purpose |
|---|---|
| `run_service_windows.bat` | run the worker from source on Windows |
| `run_service_linux.sh` | the same on Linux; `--once` is used by systemd |

Both call the shared runner in [../../+common/scripts](../../+common/scripts).

systemd units, watchdog and installation:
[../../+common/deploy/README.md](../../+common/deploy/README.md).
