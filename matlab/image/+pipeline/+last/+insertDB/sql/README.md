# LAST pipeline — draft ClickHouse DDL (AstroPack)

These four `.sql` files are **Sasha’s original table drafts** (`last_test.*`):

- `image_visit`, `image_proc`, `src_visit`, `src_proc`
- Column list, `COMMENT` clauses, `PARTITION BY` / `ORDER BY` only
- **No** skip indexes, projections, or production codecs

`image_ref.sql` is the DDL of `last1.image_ref` (reference images, discussion #1500), made by
`pipeline.last.insertDB.util.discussion2sql` from the frozen discussion text `image_ref_1500.md`,
which is also the column source of `pipeline.last.insertDB.insertRefImages2DB`.

## Schema ownership

MATLAB ingest in the parent [`+insertDB`](../README.md) folder is a **producer**
(insert scripts). Do not treat this `sql/` folder as the production schema master.

**Canonical masters** (indexed `create_*.sql` + verbatim as-is copies) live in the
astro-clickhouse repository at `sql/pipeline1/` — as-is files under
`sql/pipeline1/original-timestamped/2026-10-26/`.

When column order or names change here, update the matching pair in astro-clickhouse
before applying DDL in ClickHouse.
