"""Shared fixtures: a temporary SOC_PATH and a fake MATLAB worker."""

import json
import os
import sys
import threading
import time
from dataclasses import replace
from pathlib import Path

import pytest
from fastapi.testclient import TestClient

sys.path.insert(0, str(Path(__file__).resolve().parent.parent))

from app.config import load_settings  # noqa: E402
from app.main import create_app  # noqa: E402

OK_REPLY = {
    "status": "ok",
    "message": "calcSNR: OK",
    "result_snr": 6.42,
    "result_limiting_magnitude": 22.35,
}


class FakeWorker:
    """Answers request files the way ultrasat.services.common.JsonFileIpc does."""

    def __init__(self, exchange: Path):
        self.input = exchange / "input"
        self.processed = exchange / "processed"
        self.requests: list[dict] = []
        self.errors: list[str] = []
        self.reply = lambda request: OK_REPLY
        self._stop = threading.Event()
        self._thread = threading.Thread(target=self._run, daemon=True)

    def start(self):
        self.input.mkdir(parents=True, exist_ok=True)
        self.processed.mkdir(parents=True, exist_ok=True)
        self._thread.start()

    def stop(self):
        self._stop.set()
        self._thread.join(timeout=5)

    def _run(self):
        while not self._stop.is_set():
            for path in sorted(self.input.glob("*.json")):
                if path.name.endswith(".out.json"):
                    continue
                try:
                    request = json.loads(path.read_text(encoding="utf-8"))
                except OSError:
                    continue
                self.requests.append(request)
                reply = self.reply(request)
                tmp = path.with_name(path.stem + ".out.json.tmp")
                text = reply if isinstance(reply, str) else json.dumps(reply)
                tmp.write_text(text, encoding="utf-8")
                os.replace(tmp, path.with_name(path.stem + ".out.json"))
                # Same order as the real worker: reply first, then archive the
                # request. The delay lets the web server react in between.
                time.sleep(0.05)
                try:
                    os.replace(path, self.processed / path.name)
                except OSError as ex:
                    self.errors.append(f"cannot archive {path.name}: {ex}")
            time.sleep(0.01)


@pytest.fixture
def settings(tmp_path, monkeypatch):
    monkeypatch.setenv("SOC_PATH", str(tmp_path))
    monkeypatch.delenv("SNR_CALC_CONFIG_DIR", raising=False)
    loaded = load_settings()
    return replace(loaded, matlab={**loaded.matlab, "timeout_sec": 3, "poll_interval_sec": 0.01})


@pytest.fixture
def app(settings):
    return create_app(settings)


@pytest.fixture
def client(app):
    with TestClient(app) as test_client:
        yield test_client


@pytest.fixture
def worker(settings):
    fake = FakeWorker(settings.exchange_path)
    fake.start()
    yield fake
    fake.stop()
    assert fake.errors == [], "the web server removed a request the worker still needed"


@pytest.fixture
def request_body():
    return {
        "ExpTime": 300,
        "NumImages": 3,
        "R": 1,
        "Source": "PicklesModels",
        "PicklesModels": "A 0.0 V",
        "SnrMagnitude": 22,
        "LimitingMagnitude": 5,
    }
