import multiprocessing
import os
from typing import Any

from psycogreen.gevent import patch_psycopg

# This file MUST NOT contain any TIM imports! Otherwise Gunicorn restart signal will not work properly.

bind = "0.0.0.0:5000"
workers = multiprocessing.cpu_count()
worker_class = (
    "gevent"  # Possible values: sync, gevent, eventlet, tornado, gaiohttp, gthread
)
limit_request_line = 0
timeout = 600
# A restart (HUP, as in an update, or max_requests) lets old workers finish
# their requests for this long before they are killed. The default 30 s cut
# long requests, such as a ZIP sync between TIMs, which may take minutes.
graceful_timeout = timeout
max_requests = int(os.environ.get("GUNICORN_MAX_REQUESTS", 2000))
max_requests_jitter = int(os.environ.get("GUNICORN_MAX_REQUESTS_JITTER", 200))


def post_fork(server: Any, worker: Any) -> None:
    patch_psycopg()
