# insertDB column specifications and design sheets

## Source tables (`src_visit`, `src_proc`)

`src_tables_columns.csv` is the frozen column list that
`pipeline.last.insertDB.insertArchiveSourceCatalogs2DB` reads by default
(production). It is generated from table-design discussion #1411; do not edit
it by hand. Its comment lines record the source, the date of the discussion
text and the date of generation.

Update it after the discussion changed (needs the `gh` tool, logged in), then
review the diff and commit it together with the matching table change:

```matlab
pipeline.last.insertDB.util.discussion2csv(1411, 'Overwrite',true)
```

Development, with the live discussion instead of the file (logged as a warning):

```matlab
pipeline.last.insertDB.insertArchiveSourceCatalogs2DB(RootDir, 'Spec',1411, 'DryRun',true)
```

## Dry run from a development computer

```matlab
R = pipeline.last.insertDB.runInsertSourceCatalogsTest;
```

It needs the INPOP ephemeris (`SolarSystem/INPOP`) and the Earth orientation
tables (`SolarSystem/Time`) on the MATLAB path. On Windows there is no ClickHouse
MEX: use `'Route',"db", 'DbConnector',"http"` (the runner does). When inserting from Windows,
also give `'RemoteUser',''`, as the stamps cannot be written with `su`.

## Image tables (`image_visit`, `image_proc`)

`image_tables_columns.csv` is the same for
`pipeline.last.insertDB.insertArchiveImageHeaders2DB`, generated from
discussions #1409 and #1413 (one per table). Update it with:

```matlab
pipeline.last.insertDB.util.discussion2csv([1409 1413], 'Set',"image", 'Overwrite',true)
```

Development, with the live discussions instead of the file:

```matlab
pipeline.last.insertDB.insertArchiveImageHeaders2DB(RootDir, 'VisitSpec',1409, 'ProcSpec',1413, 'DryRun',true)
```

## Design sheets of the legacy tables

`Design-Database-Pipeline-ClickHouse.<Sheet>.csv` are csv copies of the sheets
of the design xlsx file, readable by `db.util.read_xls2tableFormat`. They are
used only if given by name, or if the xlsx file is not found (with a warning).
Regenerate them after the xlsx changed:

```matlab
Dir = fileparts(which('pipeline.last.insertDB.insertArchiveSourceCatalogs2DB'));
db.util.xlsx2csv('Design-Database-Pipeline-ClickHouse.xlsx', ...   % full path of the xlsx
    'OutDir',fullfile(Dir, 'config'), 'Overwrite',true);
```
