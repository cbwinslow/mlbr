#!/usr/bin/env python3
"""Generate the mlbr data dictionary (every DuckDB view + every Parquet dataset).

Outputs
  data/manifest/data_dictionary.json          machine-readable, one entry per logical table
  data/manifest/data_dictionary_columns.csv   one row per table + column
  site/data_dictionary.qmd                    overview page (hand prose + generated index)
  site/data_dictionary/{bronze,silver,gold,conventions}.qmd   generated detail pages

Discovery
  * Views: `mlbr::lake_duckdb()` is run through Rscript and its `v_*` view SQL is
    replayed into a Python DuckDB connection, so the view list always matches the
    R package.
  * Parquet: every *.parquet under data/raw (Bronze), data/features + data/silver
    (Silver) and data/processed + data/gold (Gold). Hive folders (key=value) and
    year/month file series (statcast-YYYY-MM.parquet, schedule-YYYY.parquet, ...)
    are grouped into one logical table. A group whose files are exactly the files
    behind a view is merged into that view's entry.

Statistics
  Tables above --sample-rows rows are profiled on a reservoir sample
  (REPEATABLE seed) and flagged `stats_sampled: true`; distinct counts are the
  HyperLogLog `approx_unique` from DuckDB SUMMARIZE. Row counts and file sizes
  are exact (Parquet footer metadata and file sizes).

Descriptions
  Curated text comes from data/manifest/column_descriptions.yaml (hand-editable,
  every entry cites the repo file it was copied from). When no curated text
  exists, a column defined by a one-line `<expr> AS <col>` in the producing SQL /
  script is described by that expression, cited as file:line. Everything else is
  written as "UNDOCUMENTED". Nothing is guessed.

Usage
  python3 python/tools/generate_data_dictionary.py            # full run
  python3 python/tools/generate_data_dictionary.py --smoke    # 12 tables, no site pages
  python3 python/tools/generate_data_dictionary.py --list     # discovery only
Lake root: $MLBR_LAKE_ROOT, then $MLBR_DATA_PATH, then the repo containing this file.
"""
from __future__ import annotations

import argparse
import csv
import datetime as dt
import glob
import json
import os
import re
import subprocess
import sys
import tempfile
import time
from collections import Counter, OrderedDict
from pathlib import Path

import duckdb
import yaml

UNDOC = "UNDOCUMENTED"
TIER_DIRS = OrderedDict([
    ("data/raw", "Bronze"),
    ("data/features", "Silver"),
    ("data/silver", "Silver"),
    ("data/processed", "Gold"),
    ("data/gold", "Gold"),
])
NUMERIC_PREFIXES = ("TINYINT", "SMALLINT", "INTEGER", "BIGINT", "HUGEINT", "UTINYINT", "USMALLINT",
                    "UINTEGER", "UBIGINT", "FLOAT", "DOUBLE", "DECIMAL", "REAL")
TEMPORAL_PREFIXES = ("DATE", "TIMESTAMP", "TIME")
STRING_PREFIXES = ("VARCHAR",)
# Local research data that must not be published (R/ingest/AGENTS.md, ADR-021):
# schema is documented, example values and min/max are not.
SUPPRESS_VALUE_DIRS = ("data/raw/markets_history", "data/raw/markets_history_gapfill")

# Upstream source + ingest script per Bronze folder (R/ingest/AGENTS.md "Work Guidance").
BRONZE_SOURCES = {
    "statcast": ("Baseball Savant / Statcast", "R/ingest/ingest_statcast.R"),
    "retrosheet": ("Retrosheet", "R/ingest/ingest_retrosheet_github.R"),
    "fangraphs": ("FanGraphs", "R/ingest/ingest_fangraphs.R"),
    "chadwick": ("Chadwick Bureau register", "R/ingest/ingest_chadwick.R"),
    "lahman": ("Lahman", "R/ingest/ingest_lahman.R"),
    "ncaa": ("NCAA", "R/ingest/ingest_ncaa.R"),
    "espn": ("ESPN", "R/ingest/ingest_espn.R"),
    "mlbmeta": ("MLB StatsAPI / sportsdataverse data repo (via baseballr)", "R/ingest/ingest_mlb_meta.R"),
    "markets": ("Kalshi / Polymarket public snapshots", "R/ingest/archive_market_snapshots.py"),
    "markets_history": ("Kalshi / Polymarket (copied from the mlb-baseball Postgres database, ADR-021)",
                        "R/ingest/export_market_history.py"),
}
# Bronze tables written by a script other than the folder default (R/ingest/AGENTS.md).
BRONZE_SCRIPT_OVERRIDES = {
    "data/raw/mlbmeta/schedule_snapshots": ("MLB StatsAPI via baseballr::mlb_schedule()",
                                            "R/ingest/snapshot_schedule_daily.R"),
    "data/raw/mlbmeta/live_pitch_timestamps": ("MLB StatsAPI live feed (mlbr::mlb_live_timestamps_ingest())",
                                               "R/ingest/ingest_live_timestamps_daily.R"),
    "data/raw/mlbmeta/first_pitch": ("Public MLB Stats API", "R/ingest/fetch_first_pitch.py"),
}
SCRIPT_GLOBS = ("*.R", "*.py", "*.sql")
WRITE_TOKENS = re.compile(r"write_parquet|write_df|write_dataset|to_parquet|sink_parquet|COPY\s*\(|COPY \w|"
                          r"FORMAT\s*'?parquet|pq\.write_table|write_table\(")
# Semantic categories: same rule set as pkg/mlbr/R/ai_manifest.R (used when the
# column is not already in lake_manifest.json).
SEMANTIC_RULES = [
    ("PRIMARY_FOREIGN_KEY", {"game_pk", "game_id", "pitcher", "batter", "key_mlbam", "key_retro", "key_bbref",
                             "key_fangraphs", "playerid", "retro_id"}),
    ("PHYSICAL_COORDINATE_TRAJECTORY", {"release_speed", "release_pos_x", "release_pos_z", "release_pos_y", "pfx_x",
                                        "pfx_z", "plate_x", "plate_z", "vx0", "vy0", "vz0", "ax", "ay", "az",
                                        "effective_speed", "release_spin_rate", "release_extension"}),
    ("EVENT_OUTCOME_GROUND_TRUTH", {"events", "description", "type", "event_type", "event_tx"}),
    ("PITCH_CLASSIFICATION", {"pitch_type", "pitch_name"}),
    ("GAME_STATE_SITUATION", {"balls", "strikes", "outs_when_up", "inning", "inning_topbot", "fld_score",
                              "bat_score", "on_1b", "on_2b", "on_3b"}),
    ("BATTED_BALL_STATCAST", {"launch_speed", "launch_angle", "hit_distance_sc", "launch_speed_angle",
                              "estimated_ba_using_speedangle", "estimated_woba_using_speedangle", "bat_speed",
                              "swing_length"}),
]


def log(msg: str) -> None:
    print(msg, flush=True)


def lake_root() -> Path:
    for var in ("MLBR_LAKE_ROOT", "MLBR_DATA_PATH"):
        v = os.environ.get(var, "")
        if v:
            return Path(v).resolve()
    return Path(__file__).resolve().parents[2]


def q(ident: str) -> str:
    return '"' + ident.replace('"', '""') + '"'


def sql_str(s: str) -> str:
    return "'" + s.replace("'", "''") + "'"


# ----------------------------------------------------------------------------- views
def dump_views(root: Path) -> list[dict]:
    """Run mlbr::lake_duckdb() in R and return [{view_name, sql}] for every v_* view."""
    with tempfile.TemporaryDirectory() as td:
        out = Path(td) / "views.json"
        r = (
            "suppressMessages({con <- mlbr::lake_duckdb(Sys.getenv('DD_LAKE'))});"
            "v <- DBI::dbGetQuery(con, \"SELECT view_name, sql FROM duckdb_views() "
            "WHERE NOT internal AND starts_with(view_name, 'v_') ORDER BY view_name\");"
            "jsonlite::write_json(v, Sys.getenv('DD_OUT'), auto_unbox = TRUE);"
            "DBI::dbDisconnect(con, shutdown = TRUE)"
        )
        env = dict(os.environ, DD_LAKE=str(root), DD_OUT=str(out))
        res = subprocess.run(["Rscript", "-e", r], capture_output=True, text=True, env=env, timeout=600)
        if res.returncode != 0 or not out.exists():
            raise RuntimeError(f"mlbr::lake_duckdb() failed:\n{res.stderr[-2000:]}")
        return json.loads(out.read_text())


def view_globs(sql: str) -> list[str]:
    return re.findall(r"read_parquet\('([^']+)'", sql)


# --------------------------------------------------------------------------- parquet
YEAR_SUFFIX = re.compile(r"([-_](?:19|20)\d{2}(?:-\d{2}-\d{2})?)+(?:[-_]\d{2})?$")


def group_parquet(root: Path) -> "OrderedDict[str, dict]":
    """Group Parquet files into logical datasets keyed by a relative glob."""
    groups: "OrderedDict[str, dict]" = OrderedDict()
    for tier_dir, tier in TIER_DIRS.items():
        base = root / tier_dir
        if not base.is_dir():
            continue
        for f in sorted(base.rglob("*.parquet")):
            rel = f.relative_to(root).as_posix()
            parts = rel.split("/")
            hive_idx = next((i for i, p in enumerate(parts) if "=" in p), None)
            if hive_idx is not None:
                ds_dir = "/".join(parts[:hive_idx])
                depth = len(parts) - hive_idx
                pkeys = [p.split("=", 1)[0] for p in parts[hive_idx:] if "=" in p]
                key = ds_dir
                gl = ds_dir + "/" + "/".join(["*"] * (depth - 1) + ["*.parquet"])
                hive = True
            else:
                d = "/".join(parts[:-1])
                stem = parts[-1][: -len(".parquet")]
                if re.match(r"^(part|data)[-_]", stem):
                    key, gl, pkeys, hive = d, d + "/*.parquet", [], False
                else:
                    stripped = YEAR_SUFFIX.sub("", stem)
                    if stripped and stripped != stem:
                        sep = stem[len(stripped)]
                        key = f"{d}/{stripped}{sep}*"
                        gl = f"{d}/{stripped}{sep}*.parquet"
                    else:
                        key, gl = f"{d}/{stem}", f"{d}/{stem}.parquet"
                    pkeys, hive = [], False
            g = groups.setdefault(key, {"key": key, "glob": gl, "tier": tier, "tier_dir": tier_dir,
                                        "partition_keys": pkeys, "hive": hive, "files": []})
            g["files"].append(rel)
    # A series glob may also match an unrelated single file (umpires.parquet vs umpires-YYYY);
    # globs are only used for display and reading, so restrict reading to the grouped files.
    return groups


def table_name_for(g: dict) -> str:
    rel = g["key"][len(g["tier_dir"]) + 1:] if g["key"].startswith(g["tier_dir"] + "/") else g["key"]
    rel = rel.rstrip("*").rstrip("-_/")
    parts = [p for p in rel.split("/") if p]
    out: list[str] = []
    for p in parts:
        p = p.lower().replace("-", "_")
        # statcast/statcast -> statcast; kalshi/kalshi_candle -> kalshi_candle
        if out and (p == out[-1] or p.startswith(out[-1] + "_")):
            out[-1] = p
            continue
        out.append(p)
    name = "_".join(out)
    return name or g["tier_dir"].split("/")[-1]


# ------------------------------------------------------------------- script search
class ScriptIndex:
    """Find scripts that reference (and write) a dataset path."""

    def __init__(self, root: Path):
        self.root = root
        res = subprocess.run(["git", "ls-files", "--cached", "--others", "--exclude-standard", "--", *SCRIPT_GLOBS],
                             cwd=root, capture_output=True, text=True)
        files = [f for f in res.stdout.splitlines()
                 if not f.startswith(("site/docs/", "tests/", ".agents/"))
                 and not f.endswith("generate_data_dictionary.py")]
        self.text: dict[str, str] = {}
        for f in files:
            try:
                self.text[f] = (root / f).read_text(encoding="utf-8", errors="ignore")
            except OSError:
                continue

    def writers(self, token_re: re.Pattern) -> list[str]:
        hits = [f for f, t in self.text.items() if token_re.search(t) and WRITE_TOKENS.search(t)]
        rank = lambda f: (0 if f.startswith("R/ingest/") else 1 if f.startswith("R/materialize") else
                          2 if f.startswith("python/") else 3 if f.startswith("models/") else
                          4 if f.startswith("R/") else 5 if f.startswith("pkg/") else 6, f)
        return sorted(hits, key=rank)


def path_token(g: dict) -> re.Pattern:
    key = g["key"]
    last = key.rstrip("*").split("/")[-1]
    if key.endswith("*"):            # file series: "statcast-", "paper_ledger_"
        return re.compile(r"[\"'/]" + re.escape(last))
    if g["hive"] or re.match(r"^(part|data)[-_]", Path(g["files"][0]).name):   # dataset folder
        return re.compile(r"[\"'/]" + re.escape(last) + r"[\"'/]")
    return re.compile(r"[\"'/]" + re.escape(last) + r"(\.parquet|[\"'])")      # single file


# -------------------------------------------------------------- code definitions
def code_definitions(script_text: str, script: str) -> dict[str, tuple[str, str]]:
    """Map column -> (expression, file:line) for one-line `<expr> AS <col>` definitions."""
    out: dict[str, tuple[str, str]] = {}
    lines = script_text.splitlines()
    prev = ""
    for i, raw in enumerate(lines, 1):
        line = re.sub(r"\s--.*$", "", raw).rstrip()
        stripped = line.strip()
        # Is this line the start of a new select item? (previous code line ended a clause)
        starts_item = bool(re.search(r"(,|\(|\bSELECT|\bSELECT DISTINCT)\s*$", prev, re.I)) or \
            bool(re.match(r"(?i)^,?\s*SELECT\b", stripped)) or stripped.startswith(",")
        if stripped:
            prev = line
        for k, seg in enumerate(_split_top_level(stripped)):
            m = re.match(r"(?is)^(?:SELECT\s+(?:DISTINCT\s+)?)?(.+?)\s+AS\s+\"?([A-Za-z_][A-Za-z0-9_]*)\"?$", seg.strip())
            if not m:
                continue
            expr, col = m.group(1).strip(), m.group(2)
            if k == 0 and not starts_item:
                continue          # may be the tail of a multi-line expression
            if col in out or len(expr) > 220 or expr.lower() == col.lower():
                continue
            if re.match(r"(?i)^(END|ELSE|WHEN|THEN|AND|OR|FROM|JOIN|WITH|ON|[)+\-*/|])", expr):
                continue
            if "{" in expr or "}" in expr or expr.count("(") != expr.count(")"):
                continue          # f-string / template fragments, unbalanced pieces
            out[col] = (expr, f"{script}:{i}")
    return out


def _split_top_level(s: str) -> list[str]:
    """Split on commas outside parentheses and quotes."""
    parts, depth, quote, cur = [], 0, None, []
    for ch in s:
        if quote:
            cur.append(ch)
            if ch == quote:
                quote = None
            continue
        if ch in "'\"":
            quote = ch
        elif ch == "(":
            depth += 1
        elif ch == ")":
            depth -= 1
        elif ch == "," and depth == 0:
            parts.append("".join(cur))
            cur = []
            continue
        cur.append(ch)
    parts.append("".join(cur))
    return [p for p in parts if p.strip()]


# ------------------------------------------------------------------- descriptions
class Descriptions:
    def __init__(self, path: Path):
        self.path = path
        data = yaml.safe_load(path.read_text()) if path.exists() else {}
        data = data or {}
        self.defaults: dict = data.get("defaults", {}) or {}
        self.tables: dict = data.get("tables", {}) or {}

    def table_meta(self, name: str) -> dict:
        # a dataset that is not mounted as a view still picks up its view's entry
        return self.tables.get(name) or self.tables.get("v_" + name) or {}

    def column(self, table: str, col: str, seen: set | None = None) -> tuple[str, str] | None:
        seen = seen or set()
        if table in seen:
            return None
        seen.add(table)
        t = self.table_meta(table)
        c = (t.get("columns") or {}).get(col)
        if c and str(c.get("description", "")).strip():
            return str(c["description"]).strip(), str(c.get("source", UNDOC)).strip()
        for parent in t.get("inherit_from", []) or []:
            r = self.column(parent, col, seen)
            if r:
                return r[0], r[1]
        if not t.get("no_defaults"):
            d = self.defaults.get(col)
            if d and str(d.get("description", "")).strip():
                return str(d["description"]).strip(), str(d.get("source", UNDOC)).strip()
        return None


# -------------------------------------------------------------------------- stats
def is_type(t: str, prefixes: tuple) -> bool:
    t = t.upper()
    if t.endswith("]") or t.startswith(("STRUCT", "MAP", "UNION")):   # lists/arrays/nested
        return False
    return t.startswith(prefixes)


def profile(con, source_sql: str, total_rows: int, sample_rows: int, suppress_values: bool) -> tuple[list[dict], dict]:
    sampled = total_rows > sample_rows
    desc = con.execute(f"DESCRIBE SELECT * FROM {source_sql}").fetchall()
    cols = [(r[0], r[1]) for r in desc]
    con.execute("DROP TABLE IF EXISTS _dd_s")
    if sampled:
        # cheap pre-thinning on very large tables, then an exact-size reservoir sample
        pre = ""
        if total_rows > 20 * sample_rows:
            pct = min(100.0, 100.0 * 10 * sample_rows / total_rows)
            pre = f" USING SAMPLE {pct:.4f}% (system, 42)"
        con.execute(f"CREATE TEMP TABLE _dd_s AS SELECT * FROM (SELECT * FROM {source_sql}{pre}) "
                    f"USING SAMPLE reservoir({sample_rows} ROWS) REPEATABLE (42)")
    else:
        con.execute(f"CREATE TEMP TABLE _dd_s AS SELECT * FROM {source_sql}")
    n_s = con.execute("SELECT count(*) FROM _dd_s").fetchone()[0]
    # One aggregate pass (SUMMARIZE also computes quantiles, which is slow on 500-column tables).
    summ: dict[str, tuple] = {}
    for i in range(0, len(cols), 120):
        chunk = cols[i:i + 120]
        rng = lambda c, t: is_type(t, NUMERIC_PREFIXES) or is_type(t, TEMPORAL_PREFIXES)
        sel = []
        for c, t in chunk:
            sel.append(f"count({q(c)})")
            sel.append(f"approx_count_distinct({q(c)})")
            sel += ([f"CAST(min({q(c)}) AS VARCHAR)", f"CAST(max({q(c)}) AS VARCHAR)"] if rng(c, t)
                    else ["NULL", "NULL"])
        try:
            row = con.execute(f"SELECT {', '.join(sel)} FROM _dd_s").fetchone()
        except duckdb.Error:   # exotic nested types: fall back to non-null counts only
            row = con.execute("SELECT " + ", ".join(f"count({q(c)}), NULL, NULL, NULL" for c, _ in chunk)
                              + " FROM _dd_s").fetchone()
        for j, (c, _) in enumerate(chunk):
            nn, ad, mn, mx = row[4 * j: 4 * j + 4]
            null_pct = None if n_s == 0 else 100.0 * (n_s - nn) / n_s
            summ[c] = (c, None, mn, mx, ad, None, None, None, None, None, nn, null_pct)
    examples: dict[str, list[str]] = {}
    str_cols = [c for c, t in cols if is_type(t, STRING_PREFIXES)]
    if str_cols and not suppress_values:
        for i in range(0, len(str_cols), 200):
            chunk = str_cols[i:i + 200]
            sel = ", ".join(
                f"list_slice(list_sort(list_distinct(list(left({q(c)}, 60)) FILTER (WHERE {q(c)} IS NOT NULL))), 1, 3)"
                for c in chunk)
            row = con.execute(f"SELECT {sel} FROM (SELECT * FROM _dd_s LIMIT 20000)").fetchone()
            for c, v in zip(chunk, row):
                examples[c] = [str(x) for x in (v or [])]
    out = []
    for c, t in cols:
        s = summ.get(c)
        null_pct = float(s[11]) if s and s[11] is not None else None
        approx = int(s[4]) if s and s[4] is not None else None
        mn = mx = None
        if s and not suppress_values and (is_type(t, NUMERIC_PREFIXES) or is_type(t, TEMPORAL_PREFIXES)):
            mn, mx = (None if s[2] is None else str(s[2])), (None if s[3] is None else str(s[3]))
        out.append({"name": c, "type": t, "null_rate": None if null_pct is None else round(null_pct / 100.0, 6),
                    "approx_distinct": approx, "min": mn, "max": mx, "examples": examples.get(c, [])})
    con.execute("DROP TABLE IF EXISTS _dd_s")
    return out, {"stats_sampled": sampled, "stats_rows": n_s}


def semantic_category(manifest_cats: dict, view: str | None, col: str) -> str:
    if view and view in manifest_cats and col in manifest_cats[view]:
        return manifest_cats[view][col]
    lc = col.lower()
    for cat, names in SEMANTIC_RULES:
        if lc in names:
            return cat
    return "FEATURE_OR_METADATA"


# ---------------------------------------------------------------------------- main
def build(root: Path, args) -> dict:
    t0 = time.time()
    manifest = json.loads((root / "data/manifest/lake_manifest.json").read_text())
    manifest_cats = {v: {c: d.get("semantic_category") for c, d in spec.get("columns", {}).items()}
                     for v, spec in manifest.get("schema_catalog", {}).items()}
    descs = Descriptions(root / "data/manifest/column_descriptions.yaml")
    sidx = ScriptIndex(root)

    log("-> mounting views through mlbr::lake_duckdb()")
    views = dump_views(root)
    groups = group_parquet(root)
    log(f"-> {len(views)} views, {len(groups)} Parquet datasets ({sum(len(g['files']) for g in groups.values())} files)")

    # Merge Parquet groups that are exactly a view's files.
    file_to_group = {f: k for k, g in groups.items() for f in g["files"]}
    entries: list[dict] = []
    merged_keys: set[str] = set()
    for v in views:
        gls = view_globs(v["sql"])
        files = sorted({Path(p).resolve().relative_to(root).as_posix()
                        for gl in gls for p in glob.glob(gl)} if gls else set())
        gkeys = {file_to_group.get(f) for f in files}
        gkey = next(iter(gkeys)) if len(gkeys) == 1 and None not in gkeys and \
            sorted(groups[next(iter(gkeys))]["files"]) == files else None
        g = groups.get(gkey) if gkey else None
        if gkey:
            merged_keys.add(gkey)
        rel_globs = [Path(gl).resolve().relative_to(root).as_posix() if gl.startswith(str(root)) else gl for gl in gls]
        tier_dir = next((td for td in TIER_DIRS if any(rg.startswith(td + "/") for rg in rel_globs)), None)
        entries.append({"name": v["view_name"], "kind": "view", "view_sql_globs": rel_globs,
                        "tier": TIER_DIRS.get(tier_dir, "Silver"), "tier_dir": tier_dir, "group": g,
                        "files": files, "source_sql": v["view_name"]})
    # Parquet-only datasets
    names_used = {e["name"] for e in entries}
    base_names = Counter(table_name_for(g) for k, g in groups.items() if k not in merged_keys)
    for k, g in groups.items():
        if k in merged_keys:
            continue
        name = table_name_for(g)
        # umpires.parquet vs umpires-YYYY.parquet: the year series gets the suffix
        if base_names[name] > 1 and k.endswith("*"):
            name += "_by_season"
        if name in names_used:
            name += "_" + g["tier_dir"].split("/")[-1]
        names_used.add(name)
        flist = ", ".join(sql_str(str(root / f)) for f in g["files"])
        opts = "union_by_name = true" + (", hive_partitioning = true" if g["hive"] else "")
        entries.append({"name": name, "kind": "parquet", "tier": g["tier"], "tier_dir": g["tier_dir"], "group": g,
                        "files": g["files"], "source_sql": f"read_parquet([{flist}], {opts})"})

    if args.only:
        entries = [e for e in entries if e["name"] in set(args.only.split(","))]
    if args.smoke:
        keep = [e for e in entries if e["kind"] == "view"][:6] + [e for e in entries if e["kind"] == "parquet"][:6]
        entries = keep
    if args.list:
        for e in entries:
            log(f"{e['tier']:6s} {e['kind']:7s} {e['name']:60s} files={len(e['files'])}")
        sys.exit(0)

    con = duckdb.connect()
    con.execute(f"SET threads = {args.threads}")
    con.execute(f"SET memory_limit = '{args.memory}'")
    con.execute("SET preserve_insertion_order = false")
    for v in views:
        con.execute(v["sql"])

    tables, columns_rows, errors = [], [], []
    for i, e in enumerate(entries, 1):
        ts = time.time()
        meta = descs.table_meta(e["name"])
        g = e["group"]
        files = e["files"]
        size_mb = round(sum((root / f).stat().st_size for f in files) / 2**20, 2) if files else None
        rel_dir = (g["key"] if g else (e["view_sql_globs"][0] if e.get("view_sql_globs") else ""))
        suppress = any(f.startswith(SUPPRESS_VALUE_DIRS) for f in files[:1])
        # upstream source + producing script
        src_label, script = None, None
        cands: list[str] = []
        if e["tier"] == "Bronze" and files:
            sub = files[0].split("/")[2]
            for pref, (lab, scr) in BRONZE_SCRIPT_OVERRIDES.items():
                if files[0].startswith(pref):
                    src_label, script = lab, scr
            if not script and sub in BRONZE_SOURCES:
                src_label, script = BRONZE_SOURCES[sub]
        if g is not None:
            cands = sidx.writers(path_token(g))
        if not script:
            script = cands[0] if cands else "UNKNOWN"
        if not src_label:
            src_label = f"Derived by {script}" if script != "UNKNOWN" else "UNKNOWN"
        if meta.get("source"):
            src_label = meta["source"]
        if meta.get("producing_script"):
            script = meta["producing_script"]
        entry = OrderedDict([
            ("name", e["name"]), ("kind", e["kind"]), ("tier", e["tier"]),
            ("mounted_view", e["name"] if e["kind"] == "view" else None),
            ("storage", (g["glob"] if g else ", ".join(e.get("view_sql_globs", [])) or "computed view")),
            ("partition_keys", g["partition_keys"] if g else []),
            ("file_count", len(files)), ("size_mb", size_mb), ("total_rows", None),
            ("primary_key", meta.get("primary_key")), ("primary_key_source", meta.get("primary_key_source")),
            ("upstream_source", src_label), ("producing_script", script),
            ("producing_script_candidates", cands[:5]),
            ("description", meta.get("description", UNDOC)), ("description_source", meta.get("description_source", UNDOC if not meta.get("description") else "")),
            ("values_suppressed", suppress),
            ("stats_sampled", None), ("stats_rows", None), ("error", None), ("columns", []),
        ])
        try:
            if e["kind"] == "parquet" or files:
                flist = ", ".join(sql_str(str(root / f)) for f in files)
                nrows = con.execute(f"SELECT sum(num_rows) FROM parquet_file_metadata([{flist}])").fetchone()[0]
            else:
                nrows = con.execute(f"SELECT count(*) FROM {e['source_sql']}").fetchone()[0]
            entry["total_rows"] = int(nrows or 0)
            cols, st = profile(con, e["source_sql"], entry["total_rows"], args.sample_rows, suppress)
            entry["stats_sampled"], entry["stats_rows"] = st["stats_sampled"], st["stats_rows"]
            # code-defined columns from the producing script(s)
            defs: dict[str, tuple[str, str]] = {}
            for scr in [script] + list(meta.get("definition_scripts", []) or []):
                if scr in sidx.text:
                    for c, d in code_definitions(sidx.text[scr], scr).items():
                        defs.setdefault(c, d)
            for c in cols:
                d = descs.column(e["name"], c["name"])
                if d:
                    c["description"], c["description_source"] = d
                elif c["name"] in defs:
                    expr, where = defs[c["name"]]
                    c["description"], c["description_source"] = f"Computed in code as `{expr}`.", where
                else:
                    c["description"], c["description_source"] = UNDOC, UNDOC
                c["semantic_category"] = semantic_category(manifest_cats, e["name"] if e["kind"] == "view" else None,
                                                           c["name"])
                c["is_partition_key"] = c["name"] in entry["partition_keys"]
            entry["columns"] = cols
        except Exception as ex:  # one unreadable table must not stop the run
            entry["error"] = f"{type(ex).__name__}: {str(ex)[:400]}"
            errors.append({"table": e["name"], "error": entry["error"]})
        tables.append(entry)
        log(f"[{i}/{len(entries)}] {e['tier']:6s} {e['name']:55s} rows={entry['total_rows']} "
            f"cols={len(entry['columns'])} {time.time() - ts:5.1f}s" + (f"  ERROR {entry['error'][:120]}" if entry['error'] else ""))
    con.close()

    for t in tables:
        for c in t["columns"]:
            columns_rows.append({"table": t["name"], "tier": t["tier"], "column": c["name"], "type": c["type"],
                                 "null_rate": c["null_rate"], "approx_distinct": c["approx_distinct"],
                                 "min": c["min"], "max": c["max"], "examples": " | ".join(c["examples"]),
                                 "semantic_category": c["semantic_category"], "description": c["description"],
                                 "description_source": c["description_source"],
                                 "stats_sampled": t["stats_sampled"]})
    runtime = round(time.time() - t0, 1)
    tier_tables = Counter(t["tier"] for t in tables)
    tier_cols = Counter(r["tier"] for r in columns_rows)
    tier_undoc = Counter(r["tier"] for r in columns_rows if r["description"] == UNDOC)
    summary = OrderedDict([
        ("tables", len(tables)), ("columns", len(columns_rows)),
        ("tables_by_tier", dict(tier_tables)), ("columns_by_tier", dict(tier_cols)),
        ("undocumented_by_tier", {k: {"n": tier_undoc.get(k, 0), "pct": round(100 * tier_undoc.get(k, 0) / v, 1)}
                                  for k, v in tier_cols.items()}),
        ("undocumented_total", {"n": sum(tier_undoc.values()),
                                "pct": round(100 * sum(tier_undoc.values()) / max(len(columns_rows), 1), 1)}),
        ("errors", errors),
    ])
    return OrderedDict([
        ("generated_at", dt.datetime.now(dt.timezone.utc).isoformat(timespec="seconds")),
        ("generator", "python/tools/generate_data_dictionary.py"),
        ("stats_method", f"Tables with more than {args.sample_rows} rows are profiled on a reservoir sample of "
                         f"{args.sample_rows} rows (REPEATABLE 42; very large tables are pre-thinned with a system "
                         "sample). approx_distinct is DuckDB's HyperLogLog approx_unique. total_rows, file_count and "
                         "size_mb are exact."),
        ("runtime_seconds", runtime), ("summary", summary), ("views", [v["view_name"] for v in views]),
        ("tables", tables),
    ])


# ---------------------------------------------------------------------- writers
def write_machine(root: Path, d: dict) -> None:
    (root / "data/manifest/data_dictionary.json").write_text(json.dumps(d, indent=1, default=str))
    fields = ["table", "tier", "column", "type", "null_rate", "approx_distinct", "min", "max", "examples",
              "semantic_category", "description", "description_source", "stats_sampled"]
    with open(root / "data/manifest/data_dictionary_columns.csv", "w", newline="") as fh:
        w = csv.DictWriter(fh, fieldnames=fields)
        w.writeheader()
        for t in d["tables"]:
            for c in t["columns"]:
                w.writerow({"table": t["name"], "tier": t["tier"], "column": c["name"], "type": c["type"],
                            "null_rate": c["null_rate"], "approx_distinct": c["approx_distinct"], "min": c["min"],
                            "max": c["max"], "examples": " | ".join(c["examples"]),
                            "semantic_category": c["semantic_category"], "description": c["description"],
                            "description_source": c["description_source"], "stats_sampled": t["stats_sampled"]})


def cell(x) -> str:
    if x is None:
        return ""
    s = str(x).replace("\n", " ").replace("|", "\\|")
    return s


def code(x) -> str:
    s = cell(x)
    return f"`{s}`" if s else ""


def anchor(name: str) -> str:
    return "t-" + re.sub(r"[^a-z0-9_-]", "-", name.lower())


TIER_PAGE = {"Bronze": "bronze", "Silver": "silver", "Gold": "gold"}


def fmt_int(n) -> str:
    return "" if n is None else f"{int(n):,}"


def write_tier_pages(root: Path, d: dict) -> list[str]:
    outdir = root / "site/data_dictionary"
    outdir.mkdir(parents=True, exist_ok=True)
    written = []
    intro = {
        "Bronze": "Raw Parquet under `data/raw/` with full column fidelity (append-only; never rewritten).",
        "Silver": "Materialized feature tables under `data/features/` and `data/silver/`, keyed back to Bronze rows.",
        "Gold": "Aggregated model outputs, backtests and audits under `data/processed/` and `data/gold/`.",
    }
    for tier, page in TIER_PAGE.items():
        ts = [t for t in d["tables"] if t["tier"] == tier]
        L = ["---", f'title: "Data Dictionary: {tier} Tier"',
             f'subtitle: "{len(ts)} tables, generated by python/tools/generate_data_dictionary.py"',
             "format:", "  html:", "    toc: true", "    toc-depth: 2", "---", "",
             "<!-- GENERATED FILE: edit data/manifest/column_descriptions.yaml and re-run "
             "`make data-dictionary`; do not edit by hand. -->", "",
             intro[tier], "",
             f"Generated {d['generated_at']}. {d['stats_method']}", "",
             "Descriptions marked **UNDOCUMENTED** have no definition in the repository yet. Add one to "
             "`data/manifest/column_descriptions.yaml` with the file it comes from.", ""]
        for t in ts:
            L += [f"## {t['name']} {{#{anchor(t['name'])}}}", ""]
            L += [f"- **Kind:** {'DuckDB view' if t['kind'] == 'view' else 'Parquet dataset'}"
                  + (f" (`{t['name']}` in `mlbr::lake_duckdb()`)" if t['kind'] == 'view' else ""),
                  f"- **Storage:** `{cell(t['storage'])}`",
                  f"- **Partition keys:** {', '.join('`'+k+'`' for k in t['partition_keys']) or 'none'}",
                  f"- **Files:** {t['file_count']} | **Rows:** {fmt_int(t['total_rows'])} | **Size:** "
                  f"{'' if t['size_mb'] is None else t['size_mb']} MB",
                  f"- **Primary key:** " + (", ".join(f"`{k}`" for k in t["primary_key"]) + f" (source: `{t['primary_key_source']}`)"
                                           if t.get("primary_key") else "not documented"),
                  f"- **Upstream source:** {cell(t['upstream_source'])}",
                  f"- **Producing script:** `{cell(t['producing_script'])}`"
                  + (" (detected by path search; other candidates: " + ", ".join(f"`{c}`" for c in t["producing_script_candidates"][1:]) + ")"
                     if len(t.get("producing_script_candidates") or []) > 1 else ""),
                  ]
            if t.get("description") and t["description"] != UNDOC:
                L.append(f"- **Description:** {cell(t['description'])} (source: `{cell(t['description_source'])}`)")
            if t["stats_sampled"]:
                L.append(f"- **Statistics:** sampled ({fmt_int(t['stats_rows'])} rows)")
            if t["values_suppressed"]:
                L.append("- **Values suppressed:** local research data (R/ingest/AGENTS.md, ADR-021); "
                         "examples and min/max are not published.")
            if t["error"]:
                L.append(f"- **Could not be read:** `{cell(t['error'])}`")
            L.append("")
            if t["columns"]:
                L += ["| Column | Type | Null % | ~Distinct | Min | Max | Examples | Category | Description | Source |",
                      "|:--|:--|--:|--:|:--|:--|:--|:--|:--|:--|"]
                for c in t["columns"]:
                    nr = "" if c["null_rate"] is None else f"{100 * c['null_rate']:.1f}"
                    L.append("| " + " | ".join([
                        code(c["name"]), code(c["type"]), nr, fmt_int(c["approx_distinct"]),
                        cell(c["min"]), cell(c["max"]), cell(", ".join(c["examples"])),
                        cell(c["semantic_category"]), cell(c["description"]),
                        code(c["description_source"]) if c["description_source"] != UNDOC else UNDOC]) + " |")
                L.append("")
        p = outdir / f"{page}.qmd"
        p.write_text("\n".join(L) + "\n")
        written.append(str(p.relative_to(root)))
    return written


def write_conventions_page(root: Path, conv_path: Path) -> str:
    p = root / "site/data_dictionary/conventions.qmd"
    p.write_text(conv_path.read_text())
    return str(p.relative_to(root))


def write_overview(root: Path, d: dict, prose_path: Path) -> str:
    s = d["summary"]
    L = [prose_path.read_text().rstrip(), "", "---", "",
         "## Full Table Index (generated)", "",
         "<!-- Everything below is generated by python/tools/generate_data_dictionary.py. -->", "",
         f"Generated {d['generated_at']} by `make data-dictionary`. {s['tables']} tables, {s['columns']:,} columns. "
         f"Machine-readable copies: `data/manifest/data_dictionary.json` and "
         f"`data/manifest/data_dictionary_columns.csv`.", "",
         "| Tier | Tables | Columns | UNDOCUMENTED columns |", "|:--|--:|--:|--:|"]
    for tier in ("Bronze", "Silver", "Gold"):
        u = s["undocumented_by_tier"].get(tier, {"n": 0, "pct": 0})
        L.append(f"| [{tier}](data_dictionary/{TIER_PAGE[tier]}.qmd) | {s['tables_by_tier'].get(tier, 0)} | "
                 f"{s['columns_by_tier'].get(tier, 0):,} | {u['n']:,} ({u['pct']}%) |")
    L += ["", "Naming conventions and derived-feature formulas: "
          "[Conventions & Derived Features](data_dictionary/conventions.qmd).", ""]
    for tier in ("Bronze", "Silver", "Gold"):
        ts = [t for t in d["tables"] if t["tier"] == tier]
        L += [f"### {tier} tier", "", "| Table | Kind | Rows | Files | Size MB | Upstream source | Producing script |",
              "|:--|:--|--:|--:|--:|:--|:--|"]
        for t in ts:
            L.append("| " + " | ".join([
                f"[`{t['name']}`](data_dictionary/{TIER_PAGE[tier]}.qmd#{anchor(t['name'])})",
                "view" if t["kind"] == "view" else "parquet", fmt_int(t["total_rows"]), str(t["file_count"]),
                "" if t["size_mb"] is None else f"{t['size_mb']:,}", cell(t["upstream_source"]),
                code(t["producing_script"])]) + " |")
        L.append("")
    if s["errors"]:
        L += ["### Tables that could not be read", "", "| Table | Error |", "|:--|:--|"]
        L += [f"| `{e['table']}` | {cell(e['error'])} |" for e in s["errors"]]
        L.append("")
    p = root / "site/data_dictionary.qmd"
    p.write_text("\n".join(L) + "\n")
    return str(p.relative_to(root))


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--smoke", action="store_true", help="profile 12 tables, write nothing to site/")
    ap.add_argument("--list", action="store_true", help="print discovered tables and exit")
    ap.add_argument("--only", default="", help="comma-separated table names to profile (debugging)")
    ap.add_argument("--sample-rows", type=int, default=200_000)
    ap.add_argument("--threads", type=int, default=16)
    ap.add_argument("--memory", default="16GB")
    ap.add_argument("--no-site", action="store_true", help="skip the Quarto pages")
    args = ap.parse_args()
    root = lake_root()
    os.chdir(root)
    d = build(root, args)
    if args.smoke or args.only:
        out = Path(tempfile.gettempdir()) / "mlbr_data_dictionary_smoke.json"
        out.write_text(json.dumps(d, indent=1, default=str))
        log(f"-> smoke output (lake files untouched): {out}")
    else:
        write_machine(root, d)
        if not args.no_site:
            tmpl = root / "python/tools/data_dictionary_templates"
            write_overview(root, d, tmpl / "overview_prose.qmd")
            write_tier_pages(root, d)
            write_conventions_page(root, tmpl / "conventions.qmd")
    log(json.dumps(d["summary"], indent=1))
    log(f"-> runtime {d['runtime_seconds']}s")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
