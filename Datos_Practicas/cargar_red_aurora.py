from __future__ import annotations

import sqlite3
from pathlib import Path
import pandas as pd


TABLES = ("locations", "connections", "events", "measurements")


def load_csv(base_dir: str | Path = ".") -> dict[str, pd.DataFrame]:
    base = Path(base_dir)
    return {table: pd.read_csv(base / f"{table}.csv") for table in TABLES}


def load_sqlite(db_path: str | Path = "red_aurora.sqlite") -> dict[str, list[dict]]:
    con = sqlite3.connect(db_path)
    con.row_factory = sqlite3.Row
    try:
        return {
            table: [dict(row) for row in con.execute(f"SELECT * FROM {table}")]
            for table in TABLES
        }
    finally:
        con.close()
