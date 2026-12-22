# On-demand pipeline

MATLAB file-IPC workers rooted at **`ON_DEMAND_PATH`** (not `$SOC_PATH/runtime/exchange`).

- **User guide:** [docs/USER_GUIDE.md](docs/USER_GUIDE.md) (import to Google Docs)
- **Documentation:** [docs/README.md](docs/README.md) · [docs/SPEC.md](docs/SPEC.md)
- **Python client:** [python_client/on_demand_client.py](python_client/on_demand_client.py) (single file for portal)
- **Run:** one worker per processing type (`forced_photometry` or `custom_coadd`)
- **Forced photometry:** MATLAB mock in [+forced_photometry/](+forced_photometry/); storage and reuse in [python_client/forced_photometry/](python_client/forced_photometry/README.md)

```bat
set SOC_PATH=c:\soc
set ON_DEMAND_PATH=c:\soc\on_demand
scripts\run_service_windows.bat forced_photometry
```

```bash
export SOC_PATH=~/soc ON_DEMAND_PATH=<folder>
bash scripts/run_service_linux.sh forced_photometry
```

Production (systemd and watchdog): [../+common/deploy/README.md](../+common/deploy/README.md).

From a MATLAB session:

```matlab
ultrasat.services.on_demand.on_demand_service('Type', 'forced_photometry')
```