FROM python:3.11-slim

WORKDIR /app

COPY requirements.txt .
RUN pip install --no-cache-dir -r requirements.txt

COPY spacefab/ ./spacefab/

RUN useradd --system --uid 10001 --create-home spacefab \
  && mkdir -p /app/data /app/models \
  && chown -R spacefab:spacefab /app

USER spacefab

EXPOSE 8787

HEALTHCHECK --interval=30s --timeout=5s --start-period=5s --retries=3 \
  CMD python3 -c "import urllib.request; urllib.request.urlopen('http://127.0.0.1:8787/api/health', timeout=3)" || exit 1

CMD ["python3", "-m", "spacefab", "--host", "0.0.0.0", "--port", "8787", "--data-dir", "/app/data", "--models-dir", "/app/models"]
