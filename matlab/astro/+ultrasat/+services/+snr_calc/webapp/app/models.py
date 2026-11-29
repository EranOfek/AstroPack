# ***************************************************************************
# Project     : ULTRASAT SOC
# Filename    : +snr_calc/webapp/app/models.py
# Author      : Chen Tishler
# Created     : 29/11/2026
# Modified    : 29/11/2026
# Description : Request and response models of the SNR calculator API
# ***************************************************************************
"""
Flat JSON API. Field names are the ones the MATLAB calculator expects, and the
same JSON is written to the exchange folder for the worker.
"""

from typing import Literal

from pydantic import BaseModel, ConfigDict, Field, field_validator

SOURCE_PICKLES = "PicklesModels"
SOURCE_BLACKBODY = "BlackBody"


class SnrCalcRequest(BaseModel):
    """Request of POST /snr_calc. Ranges are checked against snr_gui.toml."""

    model_config = ConfigDict(extra="forbid")

    action: Literal["snr"] = "snr"
    ExpTime: float = Field(allow_inf_nan=False, description="Exposure time of one image [s]")
    NumImages: int = Field(description="Number of images")
    R: int = Field(description="1-based position in the radial distance list")
    Source: Literal["PicklesModels", "BlackBody"]
    PicklesModels: str | None = None
    BlackBodyTemperature: str | None = None
    SnrMagnitude: float = Field(allow_inf_nan=False, description="Source AB magnitude")
    LimitingMagnitude: float = Field(allow_inf_nan=False, description="Detection SNR")

    @field_validator("BlackBodyTemperature", mode="before")
    @classmethod
    def temperature_as_text(cls, value):
        if isinstance(value, int) and not isinstance(value, bool):
            return str(value)
        return value

    def check_against(self, fields: dict) -> None:
        """Raise ValueError when a value is outside the configured limits."""
        for name in ("ExpTime", "NumImages", "SnrMagnitude", "LimitingMagnitude"):
            low, high = fields[name]["min"], fields[name]["max"]
            if not low <= getattr(self, name) <= high:
                raise ValueError(f"{fields[name]['label']} must be between {low} and {high}")

        count = len(fields["R"]["values"])
        if not 1 <= self.R <= count:
            raise ValueError(f"R must be between 1 and {count}")

        # The source selects which of the two spectrum fields is required
        name = "PicklesModels" if self.Source == SOURCE_PICKLES else "BlackBodyTemperature"
        value = getattr(self, name)
        if value is None:
            raise ValueError(f"{name} is required when Source is {self.Source}")
        if value not in fields[name]["values"]:
            raise ValueError(f"unknown {fields[name]['label']}: {value}")

    def to_worker(self) -> dict:
        """The JSON object sent to the worker: only the fields of the selected source."""
        unused = "BlackBodyTemperature" if self.Source == SOURCE_PICKLES else "PicklesModels"
        return self.model_dump(exclude={unused})


class SnrCalcResponse(BaseModel):
    """Reply of POST /snr_calc."""

    status: Literal["ok", "error"]
    message: str
    result_snr: float | None = None
    result_limiting_magnitude: float | None = None
