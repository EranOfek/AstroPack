# ***************************************************************************
# Project     : ULTRASAT SOC
# Filename    : +snr_calc/webapp/app/config.py
# Author      : Chen Tishler
# Created     : 29/11/2026
# Modified    : 29/11/2026
# Description : Load the TOML configuration files
# ***************************************************************************
"""
Configuration is read from two TOML files. Each file is looked up separately in:

1. $SNR_CALC_CONFIG_DIR   (when set, the file must be there or in 3.)
2. $SOC_PATH/config
3. the ``config`` folder of the application (defaults)
"""

import os
import sys
import tomllib
from dataclasses import dataclass
from pathlib import Path

APP_ROOT = Path(__file__).resolve().parent.parent
DEFAULT_CONFIG_DIR = APP_ROOT / "config"

WEB_CONFIG_NAME = "snr_calc_web.toml"
GUI_CONFIG_NAME = "snr_gui.toml"

NUMBER_FIELDS = ("ExpTime", "NumImages", "SnrMagnitude", "LimitingMagnitude")
LIST_FIELDS = ("R", "PicklesModels", "BlackBodyTemperature")


@dataclass(frozen=True)
class Settings:
    """All settings of the web application."""

    soc_path: Path
    server: dict
    matlab: dict
    logging: dict
    ui: dict
    fields: dict
    web_config_file: Path
    gui_config_file: Path

    @property
    def exchange_path(self) -> Path:
        """Folder shared with the MATLAB worker."""
        return self.soc_path / "runtime" / "exchange" / "snr_calc"

    @property
    def log_path(self) -> Path:
        return self.soc_path / "log" / "snr_calc_web"


def get_soc_path() -> Path:
    """SOC_PATH environment variable, with the same defaults as other SOC tools."""
    value = os.getenv("SOC_PATH")
    if value:
        return Path(value)
    return Path("c:/soc") if sys.platform == "win32" else Path.home() / "soc"


def find_config_file(name: str, soc_path: Path) -> Path:
    """Return the first existing configuration file called ``name``."""
    folders = []
    if os.getenv("SNR_CALC_CONFIG_DIR"):
        folders.append(Path(os.environ["SNR_CALC_CONFIG_DIR"]))
    else:
        folders.append(soc_path / "config")
    folders.append(DEFAULT_CONFIG_DIR)

    for folder in folders:
        candidate = folder / name
        if candidate.is_file():
            return candidate
    raise FileNotFoundError(f"configuration file {name} not found in: {folders}")


def _read_toml(path: Path) -> dict:
    with path.open("rb") as file:
        return tomllib.load(file)


def _check_fields(fields: dict, source: Path) -> None:
    """Fail at startup, not on the first request, when the GUI file is wrong."""
    for name in NUMBER_FIELDS:
        field = fields.get(name)
        if not field or not {"label", "min", "max", "default"} <= field.keys():
            raise ValueError(f"{source}: [fields.{name}] needs label, min, max, default")
        if not field["min"] <= field["default"] <= field["max"]:
            raise ValueError(f"{source}: [fields.{name}] default is outside min..max")
    for name in LIST_FIELDS:
        field = fields.get(name)
        if not field or not {"label", "values", "default"} <= field.keys() or not field["values"]:
            raise ValueError(f"{source}: [fields.{name}] needs label, values, default")
    for name in ("PicklesModels", "BlackBodyTemperature"):
        if fields[name]["default"] not in fields[name]["values"]:
            raise ValueError(f"{source}: [fields.{name}] default is not in values")
    if not 1 <= fields["R"]["default"] <= len(fields["R"]["values"]):
        raise ValueError(f"{source}: [fields.R] default must be 1..{len(fields['R']['values'])}")


def load_settings() -> Settings:
    """Read both configuration files."""
    soc_path = get_soc_path()
    web_file = find_config_file(WEB_CONFIG_NAME, soc_path)
    gui_file = find_config_file(GUI_CONFIG_NAME, soc_path)
    web = _read_toml(web_file)
    gui = _read_toml(gui_file)
    _check_fields(gui.get("fields", {}), gui_file)

    # Defaults come from the packaged file, so a host file may hold only overrides
    defaults = _read_toml(DEFAULT_CONFIG_DIR / WEB_CONFIG_NAME)
    sections = {
        name: {**defaults[name], **web.get(name, {})}
        for name in ("server", "matlab", "logging")
    }
    return Settings(
        soc_path=soc_path,
        ui=gui.get("ui", {}),
        fields=gui["fields"],
        web_config_file=web_file,
        gui_config_file=gui_file,
        **sections,
    )
