"""Sets up logging for the application."""
import logging
import os
import sys
import time

from flask import Flask

from timApp.util.tim_log_file_handler import TIMRotatingLogFileHandler

tim_logger = logging.getLogger("tim")
tim_logger.setLevel(logging.DEBUG)

wz = logging.getLogger("werkzeug")
wz.setLevel(logging.ERROR)


IN_CELERY_WORKER_PROCESS = (
    sys.argv and sys.argv[0].endswith("celery") and "worker" in sys.argv
)


def setup_logging(app: Flask) -> None:
    if not app.config["TESTING"]:
        logging.getLogger("alembic").level = logging.INFO
    log_format = "%(asctime)s %(levelname)s: %(message)s "
    if IN_CELERY_WORKER_PROCESS:
        log_format = "%(asctime)s [CELERY] %(levelname)s: %(message)s "
    formatter = logging.Formatter(log_format)
    os.makedirs(app.config["LOG_DIR"], exist_ok=True)
    file_handler = TIMRotatingLogFileHandler(
        app.config["LOG_PATH"],
        when="D",
        interval=30,
        backupCount=app.config["LOG_BACKUP_KEEP_COUNT"],
    )
    file_handler.setLevel(app.config["LOG_LEVEL"])
    file_handler.setFormatter(formatter)
    global tim_logger
    tim_logger.handlers = []
    tim_logger.propagate = False
    tim_logger.addHandler(file_handler)
    app.logger.addHandler(file_handler)
    if app.config["LOG_LEVEL_STDOUT"] is not None:
        stdout_handler = logging.StreamHandler(stream=sys.stdout)
        stdout_handler.setLevel(app.config["LOG_LEVEL_STDOUT"])
        stdout_handler.setFormatter(
            logging.Formatter("%(asctime)s %(levelname)s: %(message)s")
        )
        tim_logger.addHandler(stdout_handler)


def enable_loggers() -> None:
    tim_logger.disabled = False
    wz.disabled = False


def log_debug(message: str) -> None:
    tim_logger.debug(message)


def log_info(message: str) -> None:
    tim_logger.info(message)


class StepTimer:
    """Log how long the steps of a long operation take, such as a ZIP import.

    Each step is logged as "<name>: <what> in <seconds> s", and done logs
    the whole time, so that the log tells where the time goes.
    """

    def __init__(self, name: str) -> None:
        """Start timing.

        :param name: What is timed, at the start of each line.
        """
        self.name = name
        self.started = self.last = time.monotonic()

    def step(self, what: str) -> None:
        """Log the time since the previous step.

        :param what: What was done in the step.
        """
        now = time.monotonic()
        log_info(f"{self.name}: {what} in {now - self.last:.1f} s")
        self.last = now

    def done(self, what: str = "done") -> None:
        """Log the time since the start.

        :param what: What was done in all.
        """
        log_info(f"{self.name}: {what} in {time.monotonic() - self.started:.1f} s")


def log_error(message: str) -> None:
    tim_logger.error(message)


def log_warning(message: str) -> None:
    tim_logger.warning(message)
