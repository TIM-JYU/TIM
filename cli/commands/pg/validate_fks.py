from argparse import ArgumentParser

from cli.config import get_config
from cli.docker.run import run_compose

info = {
    "help": "Validate foreign keys that are marked as NOT VALID",
    "description": """
Checks the existing rows of foreign keys that are marked as NOT VALID.

Large migrations leave foreign keys in this state to shorten the downtime.
TIM can be in use during the validation.
""",
}


class Arguments:
    test_db: bool


def run(args: Arguments) -> None:
    """Validates the foreign keys that are marked as NOT VALID.

    Each key is validated in its own transaction, so that the locks stay short.
    A key that has rows without a matching row is reported as a warning
    and left NOT VALID.
    psql runs in the database container, where it does not ask for a password.

    :param args: The command line arguments.
    """
    run_compose(
        [
            "exec",
            "-T",
            "postgresql-test" if args.test_db else "postgresql",
            "psql",
            "-h",
            "localhost",
            "-U",
            "postgres",
            "-d",
            "tim-test" if args.test_db else get_config().project_name,
            "-c",
            """
CREATE PROCEDURE pg_temp.validate_fks() LANGUAGE plpgsql AS $$
DECLARE r record;
BEGIN
  FOR r IN SELECT conrelid::regclass AS tbl, conname FROM pg_constraint
           WHERE contype = 'f' AND NOT convalidated ORDER BY 1, 2 LOOP
    BEGIN
      EXECUTE format('ALTER TABLE %s VALIDATE CONSTRAINT %I', r.tbl, r.conname);
      RAISE NOTICE 'Validated % (%)', r.conname, r.tbl;
    EXCEPTION WHEN foreign_key_violation THEN
      RAISE WARNING 'Not valid: % (%): %', r.conname, r.tbl, SQLERRM;
    END;
    COMMIT;
  END LOOP;
END $$
""",
            "-c",
            "CALL pg_temp.validate_fks()",
        ]
    )


def init(parser: ArgumentParser) -> None:
    """Adds the arguments of the command.

    :param parser: The parser of the command.
    """
    parser.add_argument(
        "--test-db",
        help="If specified, validate the foreign keys of the test database",
        dest="test_db",
        action="store_true",
    )
