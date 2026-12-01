# CLAUDE.md (+insertDB)

LAST archive ingest into ClickHouse. Package overview: [README.md](README.md).

Current work, test steps on euclid and open items: [docs/HANDOFF_euclid.md](docs/HANDOFF_euclid.md).

- Production code reads column lists from `config/`; it must not depend on GitHub or other internet services.
- Do not write to production databases or stamp real visit folders in tests.
- `matlab/util/+db/+object_matcher/` and `matlab/util/+matlab_table_dump/` are synced from astro-clickhouse: edit them there.
