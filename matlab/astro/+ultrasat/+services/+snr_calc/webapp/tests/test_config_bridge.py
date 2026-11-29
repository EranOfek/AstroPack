"""Configuration lookup and concurrency of the exchange."""

import asyncio
import shutil

import pytest

from app.config import DEFAULT_CONFIG_DIR, load_settings
from app.main import create_app
from app.matlab_bridge import MatlabBridge


@pytest.fixture
def soc(tmp_path, monkeypatch):
    monkeypatch.setenv("SOC_PATH", str(tmp_path))
    monkeypatch.delenv("SNR_CALC_CONFIG_DIR", raising=False)
    (tmp_path / "config").mkdir()
    return tmp_path


def test_packaged_defaults(soc):
    settings = load_settings()
    assert settings.server["port"] == 8077
    assert settings.web_config_file.parent == DEFAULT_CONFIG_DIR
    assert len(settings.fields["R"]["values"]) == 25
    assert len(settings.fields["PicklesModels"]["values"]) == 35
    assert len(settings.fields["BlackBodyTemperature"]["values"]) == 8


def test_host_file_may_hold_only_overrides(soc):
    (soc / "config" / "snr_calc_web.toml").write_text(
        '[server]\nport = 9000\nframe_ancestors = ["https://example.org"]\n', encoding="utf-8")
    settings = load_settings()
    assert settings.server["port"] == 9000
    assert settings.server["host"] == "0.0.0.0"
    assert settings.matlab["timeout_sec"] == 30

    from fastapi.testclient import TestClient
    with TestClient(create_app(settings)) as client:
        csp = client.get("/").headers["content-security-policy"]
    assert "frame-ancestors https://example.org" in csp


def test_config_dir_variable_wins(soc, tmp_path, monkeypatch):
    folder = tmp_path / "other"
    folder.mkdir()
    shutil.copy(DEFAULT_CONFIG_DIR / "snr_gui.toml", folder)
    monkeypatch.setenv("SNR_CALC_CONFIG_DIR", str(folder))
    settings = load_settings()
    assert settings.gui_config_file == folder / "snr_gui.toml"
    assert settings.web_config_file.parent == DEFAULT_CONFIG_DIR


def test_wrong_gui_file_fails_at_startup(soc):
    text = (DEFAULT_CONFIG_DIR / "snr_gui.toml").read_text(encoding="utf-8")
    (soc / "config" / "snr_gui.toml").write_text(
        text.replace("default = 300", "default = 3"), encoding="utf-8")
    with pytest.raises(ValueError, match="ExpTime"):
        load_settings()


def test_parallel_requests_get_their_own_reply(settings, worker):
    worker.reply = lambda request: {"status": "ok", "message": str(request["n"])}
    bridge = MatlabBridge(settings.exchange_path, timeout_sec=5, poll_interval_sec=0.01, max_pending=50)

    async def run():
        return await asyncio.gather(*(bridge.call({"n": n}) for n in range(30)))

    replies = asyncio.run(run())
    assert [reply["message"] for reply in replies] == [str(n) for n in range(30)]
    assert bridge.pending == 0


def test_locked_reply_is_read_again(settings, worker, monkeypatch):
    from pathlib import Path

    original = Path.read_text
    failures = []

    def flaky(self, *args, **kwargs):
        if self.name.endswith(".out.json") and len(failures) < 3:
            failures.append(self.name)
            raise PermissionError("locked")
        return original(self, *args, **kwargs)

    monkeypatch.setattr(Path, "read_text", flaky)
    bridge = MatlabBridge(settings.exchange_path, timeout_sec=5, poll_interval_sec=0.01)
    reply = asyncio.run(bridge.call({"n": 1}))
    assert reply["status"] == "ok"
    assert len(failures) == 3


def test_cancelled_request_is_removed(settings):
    bridge = MatlabBridge(settings.exchange_path, timeout_sec=5, poll_interval_sec=0.01)

    async def run():
        task = asyncio.create_task(bridge.call({"n": 1}))
        await asyncio.sleep(0.1)
        assert list(bridge.input_path.glob("*.json"))
        task.cancel()
        with pytest.raises(asyncio.CancelledError):
            await task

    asyncio.run(run())
    assert list(bridge.input_path.iterdir()) == []
    assert bridge.pending == 0
