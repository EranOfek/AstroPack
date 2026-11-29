"""API, pages and health checks, with the fake MATLAB worker."""

import json
import os
import time

import pytest

from conftest import OK_REPLY


def input_files(settings):
    return sorted(p.name for p in (settings.exchange_path / "input").iterdir())


def test_calculation(client, worker, settings, request_body):
    response = client.post("/snr_calc", json=request_body)

    assert response.status_code == 200
    assert response.json() == OK_REPLY
    assert response.headers["cache-control"] == "no-store"
    # Flat JSON, only the fields of the selected source
    assert worker.requests == [{**request_body, "action": "snr"}]
    # The reply is archived here, the request by the worker
    processed = settings.exchange_path / "processed"
    assert len(list(processed.rglob("*.out.json"))) == 1
    deadline = time.time() + 2
    while input_files(settings) and time.time() < deadline:
        time.sleep(0.01)
    assert input_files(settings) == []
    assert len([p for p in processed.rglob("*.json") if not p.name.endswith(".out.json")]) == 1


def test_black_body_sends_only_temperature(client, worker, request_body):
    body = {**request_body, "Source": "BlackBody", "BlackBodyTemperature": 20000}
    assert client.post("/snr_calc", json=body).status_code == 200
    sent = worker.requests[0]
    assert sent["BlackBodyTemperature"] == "20000"
    assert "PicklesModels" not in sent


@pytest.mark.parametrize("position", [1, 13, 25])
def test_radius_index_is_sent_unchanged(client, worker, request_body, position):
    # The old UniGUI added 1 twice and shifted every radius by one step
    assert client.post("/snr_calc", json={**request_body, "R": position}).status_code == 200
    assert worker.requests[0]["R"] == position


def test_worker_error_is_passed_on_without_results(client, worker, request_body):
    worker.reply = lambda request: {"status": "error", "message": "unknown source"}
    response = client.post("/snr_calc", json=request_body)
    assert response.status_code == 200
    assert response.json() == {"status": "error", "message": "unknown source"}


def test_missing_value_is_null(client, worker, request_body):
    worker.reply = lambda request: {**OK_REPLY, "result_snr": None}
    reply = client.post("/snr_calc", json=request_body).json()
    assert reply["status"] == "ok"
    assert reply["result_snr"] is None


@pytest.mark.parametrize("change", [
    {"ExpTime": 4}, {"ExpTime": 9001}, {"ExpTime": "abc"}, {"ExpTime": None},
    {"NumImages": 0}, {"NumImages": 1.5}, {"NumImages": 1000},
    {"R": 0}, {"R": 26},
    {"SnrMagnitude": 0.5}, {"SnrMagnitude": 31},
    {"LimitingMagnitude": 0}, {"LimitingMagnitude": 10000},
    {"Source": "Other"}, {"PicklesModels": "Z 9"}, {"PicklesModels": None},
    {"Source": "BlackBody"}, {"Source": "BlackBody", "BlackBodyTemperature": "1234"},
    {"action": "health"}, {"unknown_field": 1},
])
def test_invalid_input_never_reaches_matlab(client, worker, request_body, change):
    response = client.post("/snr_calc", json={**request_body, **change})
    assert response.status_code == 422
    assert response.json()["status"] == "error"
    assert response.json()["message"]
    assert worker.requests == []


@pytest.mark.parametrize("text", ["not json", "[1]", "", '{"ExpTime": NaN}'])
def test_malformed_body(client, text):
    response = client.post("/snr_calc", content=text, headers={"Content-Type": "application/json"})
    assert response.status_code == 422
    assert response.json()["status"] == "error"


def test_timeout_removes_request(app, client, settings, request_body):
    app.state.bridge.timeout_sec = 0.2
    response = client.post("/snr_calc", json=request_body)
    assert response.status_code == 504
    assert input_files(settings) == []
    assert app.state.bridge.pending == 0


def test_busy(app, client, request_body):
    app.state.bridge.pending = app.state.bridge.max_pending
    assert client.post("/snr_calc", json=request_body).status_code == 503


@pytest.mark.parametrize("reply", ["{broken", "[1, 2]", '{"status": "ok", "result_snr": "x"}'])
def test_unusable_reply(client, worker, request_body, reply):
    worker.reply = lambda request: reply
    response = client.post("/snr_calc", json=request_body)
    assert response.status_code == 502
    assert response.json()["status"] == "error"


def test_health_does_not_need_matlab(client):
    assert client.get("/health").json() == {"status": "ok"}
    assert client.head("/health").status_code == 200


def test_matlab_health_follows_watchdog(client, settings):
    assert client.get("/health/matlab").status_code == 503

    watchdog = settings.exchange_path / "snr_calc.watchdog"
    watchdog.write_text("x", encoding="utf-8")
    response = client.get("/health/matlab")
    assert response.status_code == 200
    assert response.json()["status"] == "ok"

    old = time.time() - 600
    os.utime(watchdog, (old, old))
    assert client.get("/health/matlab").status_code == 503


def test_calculator_page(client, settings):
    response = client.get("/")
    assert response.status_code == 200
    page = response.text
    # 25 radius options, numbered from 1
    assert 'value="1" data-deg="0.00" selected' in page
    assert 'value="25" data-deg="10.13"' in page
    for model in settings.fields["PicklesModels"]["values"]:
        assert f'<option value="{model}"' in page
    assert 'name="ExpTime" min="5" max="9000"' in page


def test_help_page(client):
    page = client.get("/help").text
    assert "Limiting magnitude" in page
    assert "built-in method" not in page


def test_page_can_be_framed(client):
    headers = client.get("/").headers
    assert "x-frame-options" not in headers
    assert "frame-ancestors" not in headers["content-security-policy"]


def test_static_files(client):
    for name in ("app.js", "theme.js", "app.css", "header.jpg", "ultrasat.png", "favicon.svg"):
        assert client.get(f"/static/{name}").status_code == 200


def test_api_docs_disabled(client):
    assert client.get("/docs").status_code == 404
    assert client.get("/openapi.json").status_code == 404


def test_old_endpoint_is_gone(client):
    assert client.post("/snr1", json={}).status_code == 404


def test_log_file(client, worker, settings, request_body):
    client.post("/snr_calc", json=request_body)
    text = (settings.log_path / "snr_calc_web.log").read_text(encoding="utf-8")
    assert "request " in text and "reply " in text
    assert json.dumps(OK_REPLY) in text
