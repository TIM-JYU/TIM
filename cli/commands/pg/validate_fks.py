from argparse import ArgumentParser

from cli.commands.pg.query import run_psql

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
    # Each key is validated in its own transaction to keep the locks short
    run_psql(
        [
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
        ],
        args.test_db,
    )


def init(parser: ArgumentParser) -> None:
    parser.add_argument(
        "--test-db",
        help="If specified, validate the foreign keys of the test database",
        dest="test_db",
        action="store_true",
    )
