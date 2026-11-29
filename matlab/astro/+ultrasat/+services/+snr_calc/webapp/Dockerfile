# ***************************************************************************
# ULTRASAT SNR Calculator - web application image
# The MATLAB worker is NOT in this image, it runs on the host under systemd.
# Build context: this folder (see docker-compose.yaml)
# ***************************************************************************
FROM python:3.11-slim

ENV PYTHONDONTWRITEBYTECODE=1 \
    PYTHONUNBUFFERED=1 \
    SOC_PATH=/soc

WORKDIR /srv/snr_calc

COPY requirements.txt .
RUN pip install --no-cache-dir -r requirements.txt

COPY app ./app
COPY config ./config
COPY static ./static
COPY templates ./templates

# The user is set by docker compose to the user of the MATLAB worker, so that
# both can read and write the exchange folder
USER 1000:1000

EXPOSE 8077

HEALTHCHECK --interval=30s --timeout=5s --start-period=10s --retries=3 \
    CMD ["python", "-m", "app.healthcheck"]

CMD ["python", "-m", "app.main"]
