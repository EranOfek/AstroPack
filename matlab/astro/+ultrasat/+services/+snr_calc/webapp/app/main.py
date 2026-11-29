# ***************************************************************************
# Project     : ULTRASAT SOC
# Filename    : +snr_calc/webapp/app/main.py
# Author      : Chen Tishler
# Created     : 29/11/2026
# Modified    : 29/11/2026
# Description : FastAPI application: web pages, API and health checks
# ***************************************************************************
"""
Run from the ``webapp`` folder:

    python -m app.main

Routes: ``/`` calculator, ``/help``, ``POST /snr_calc``, ``/health``,
``/health/matlab``.
"""

import logging
from contextlib import asynccontextmanager
from logging.handlers import RotatingFileHandler

from fastapi import FastAPI, Request
from fastapi.exceptions import RequestValidationError
from fastapi.responses import JSONResponse
from fastapi.staticfiles import StaticFiles
from fastapi.templating import Jinja2Templates

from . import __version__
from .config import APP_ROOT, Settings, load_settings
from .matlab_bridge import (
    MatlabBridge,
    MatlabBridgeError,
    MatlabBusyError,
    MatlabTimeoutError,
)
from .models import SnrCalcRequest, SnrCalcResponse

logger = logging.getLogger("snr_calc")

NO_CACHE = {"Cache-Control": "no-store"}


def setup_logging(settings: Settings) -> None:
    """Log to the console (docker logs) and to a rotating file under SOC_PATH."""
    formatter = logging.Formatter("%(asctime)s [%(levelname)s] %(name)s: %(message)s")
    handlers: list[logging.Handler] = [logging.StreamHandler()]
    file_error = None
    try:
        settings.log_path.mkdir(parents=True, exist_ok=True)
        handlers.append(RotatingFileHandler(
            settings.log_path / "snr_calc_web.log",
            maxBytes=settings.logging["max_bytes"],
            backupCount=settings.logging["backup_count"],
            encoding="utf-8",
        ))
    except OSError as ex:
        file_error = ex

    # Our own loggers only; uvicorn keeps its access log, copied into the file
    names = (__package__, "snr_calc", "uvicorn", "uvicorn.access")
    for name in names:
        target = logging.getLogger(name)
        for old in [h for h in target.handlers if getattr(h, "_snr_calc", False)]:
            target.removeHandler(old)
            old.close()
        own = name in (__package__, "snr_calc")
        for handler in handlers:
            is_file = isinstance(handler, RotatingFileHandler)
            if own or is_file:
                handler.setFormatter(formatter)
                handler._snr_calc = True
                target.addHandler(handler)
        if own:
            target.setLevel(settings.logging["level"])
            target.propagate = False
    if file_error:
        logger.error("file logging disabled: %s", file_error)


def error_reply(status_code: int, message: str) -> JSONResponse:
    """Every API failure has the same shape as a failed calculation."""
    return JSONResponse(
        status_code=status_code,
        content={"status": "error", "message": message},
        headers=NO_CACHE,
    )


def create_app(settings: Settings | None = None) -> FastAPI:
    settings = settings or load_settings()
    bridge = MatlabBridge(settings.exchange_path, **settings.matlab)
    templates = Jinja2Templates(directory=APP_ROOT / "templates")

    @asynccontextmanager
    async def lifespan(_app: FastAPI):
        setup_logging(settings)
        logger.info("SNR calculator web %s starting", __version__)
        logger.info("web config: %s", settings.web_config_file)
        logger.info("gui config: %s", settings.gui_config_file)
        logger.info("exchange folder: %s", settings.exchange_path)
        try:
            bridge.create_folders()
        except OSError as ex:
            logger.error("cannot create the exchange folders: %s", ex)
        yield
        logger.info("SNR calculator web stopped")

    docs = settings.server["enable_api_docs"]
    app = FastAPI(
        title="ULTRASAT SNR Calculator",
        version=__version__,
        lifespan=lifespan,
        docs_url="/docs" if docs else None,
        redoc_url=None,
        openapi_url="/openapi.json" if docs else None,
    )
    app.state.settings = settings
    app.state.bridge = bridge
    app.mount("/static", StaticFiles(directory=APP_ROOT / "static"), name="static")

    # No X-Frame-Options: the page is shown in an iframe on the Weizmann site
    csp = "default-src 'self'; img-src 'self' data:; base-uri 'none'; form-action 'self'"
    if settings.server["frame_ancestors"]:
        csp += "; frame-ancestors " + " ".join(settings.server["frame_ancestors"])

    @app.middleware("http")
    async def security_headers(request: Request, call_next):
        response = await call_next(request)
        if not request.url.path.startswith("/docs"):
            response.headers["Content-Security-Policy"] = csp
        response.headers["X-Content-Type-Options"] = "nosniff"
        response.headers["Referrer-Policy"] = "strict-origin-when-cross-origin"
        # Browsers must revalidate, so that an update is visible at once
        response.headers.setdefault("Cache-Control", "no-cache")
        return response

    @app.exception_handler(RequestValidationError)
    async def invalid_request(_request: Request, ex: RequestValidationError):
        parts = []
        for error in ex.errors():
            where = ".".join(str(item) for item in error["loc"][1:])
            parts.append(f"{where}: {error['msg']}" if where else error["msg"])
        message = "invalid request: " + "; ".join(parts)
        logger.warning("%s", message)
        return error_reply(422, message)

    def page(request: Request, name: str):
        return templates.TemplateResponse(
            request,
            name,
            {"ui": settings.ui, "fields": settings.fields, "version": __version__},
        )

    @app.api_route("/", methods=["GET", "HEAD"], include_in_schema=False)
    def home(request: Request):
        return page(request, "calculator.html")

    @app.get("/help", include_in_schema=False)
    def help_page(request: Request):
        return page(request, "help.html")

    @app.post("/snr_calc", response_model=SnrCalcResponse)
    async def snr_calc(item: SnrCalcRequest):
        try:
            item.check_against(settings.fields)
        except ValueError as ex:
            logger.warning("invalid request: %s", ex)
            return error_reply(422, str(ex))

        try:
            reply = await bridge.call(item.to_worker())
        except MatlabBusyError as ex:
            logger.warning("busy: %s", ex)
            return error_reply(503, "The calculator is busy, please try again in a moment")
        except MatlabTimeoutError as ex:
            logger.error("timeout: %s (watchdog age: %s)", ex, bridge.watchdog_age())
            return error_reply(504, "The calculation service did not answer in time")
        except MatlabBridgeError as ex:
            logger.error("bridge error: %s", ex)
            return error_reply(502, "Cannot communicate with the calculation service")

        status = "ok" if reply.get("status") == "ok" else "error"
        try:
            result = SnrCalcResponse(
                status=status,
                message=str(reply.get("message", "")),
                result_snr=reply.get("result_snr"),
                result_limiting_magnitude=reply.get("result_limiting_magnitude"),
            )
        except ValueError as ex:
            logger.error("unexpected reply: %s - %s", reply, ex)
            return error_reply(502, "Unexpected reply from the calculation service")
        return JSONResponse(content=result.model_dump(exclude_none=status == "error"), headers=NO_CACHE)

    @app.api_route("/health", methods=["GET", "HEAD"])
    def health():
        """Liveness of the web server (load balancer). Does not depend on MATLAB."""
        return JSONResponse(content={"status": "ok"}, headers=NO_CACHE)

    @app.get("/health/matlab")
    def health_matlab():
        """State of the MATLAB worker, from the age of its watchdog file."""
        age = bridge.watchdog_age()
        alive = bridge.is_worker_alive()
        return JSONResponse(
            status_code=200 if alive else 503,
            content={
                "status": "ok" if alive else "error",
                "message": "MATLAB worker is running" if alive else "MATLAB worker is not running",
                "watchdog_age_sec": None if age is None else round(age, 1),
            },
            headers=NO_CACHE,
        )

    return app


def main() -> None:
    import uvicorn

    settings = load_settings()
    # One process: the pending-request limit is counted in memory
    uvicorn.run(
        create_app(settings),
        host=settings.server["host"],
        port=settings.server["port"],
        proxy_headers=True,
        server_header=False,
    )


if __name__ == "__main__":
    main()
