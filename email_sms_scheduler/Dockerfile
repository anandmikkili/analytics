FROM python:3.12-slim AS base

ENV PYTHONDONTWRITEBYTECODE=1 \
    PYTHONUNBUFFERED=1 \
    PIP_NO_CACHE_DIR=1 \
    PIP_DISABLE_PIP_VERSION_CHECK=1

WORKDIR /app

RUN groupadd --system appgroup && useradd --system --gid appgroup --home /app appuser

COPY requirements.txt ./
RUN pip install --no-cache-dir -r requirements.txt

COPY app ./app
COPY templates ./templates

RUN chown -R appuser:appgroup /app
USER appuser

ENV TEMPLATES_DIR=/app/templates \
    RECIPIENTS_FILE=/app/recipients.yaml

ENTRYPOINT ["python", "-m", "app.main"]
