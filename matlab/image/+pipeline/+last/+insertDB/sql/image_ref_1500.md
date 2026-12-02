We want a new ClickHouse table, `image_ref`, that keeps the header of every LAST reference image made by `pipeline.last.reference.buildRefImages` (one row per reference image and reference set), so that pipelineII and people can find and judge references without opening FITS files. The proposal follows the `image_visit` table (#1409): every keyword that a reference shares with a coadd keeps exactly the `image_visit` column name, type and default, the keywords that a reference does not have are left out, and a few reference-specific columns are added. The questions at the end were decided on 2 Dec 2026 (see **Decisions**), and the table `last1.image_ref` was created from this text; comments on the ✅/❌ choices are still welcome.

**Related:** #1409 (`image_visit`, the model for this table), #1498 (`Write2DB` of `buildRefImages` fails for v1 references), #1499 (gaps in the reference header that this table depends on). The existing table `last.ref_images` follows the 2024 design sheet and is not changed by this proposal.

### What the proposal is based on

- **Sample:** the primary headers of 212 reference images on archimedes:
  - 12 from the pipelineII-test reference set now being built (`/Data/refs_pII/out`, `main` 9669fa200, `rproper`): 9 stacks and 3 single-epoch references (`COADDOP 'best'`, fewer than 8 epochs);
  - 100 `rproper` and 100 `wrobust` references of the 100-field test of #1461 (`/Data/reftest5/out`, built before #1495).
  - The keyword sets differ only in the PSF-fit keywords (`PSF_FITN` etc.), which the `rproper` stacks do not have.
- **Columns of the tables below:** as in #1409, except:
  - **In the sample:** in how many of the 212 headers the keyword has a value, and in brackets the number of distinct values.
  - **Note:** why a choice differs from `image_visit`, or what is still missing.
- **Rule used for ❌:** the same as in #1409, plus keywords that are fixed by definition for a reference (`MOUNTNUM` and `CAMNUM` are 0, a reference is not a crop) or that hold a value with no meaning for a reference (`NODENUMB`, `SUBDIR`; see #1499).
- **Left out entirely:** 93 keywords of `image_visit` that no reference header has (mount, camera and detector state, raw and calibration image IDs, observation date and time of a single exposure, etc.). They are listed below the keyword table, so that the two tables can be compared.
- **Size:** the grid has 248,506 reference images, so a complete reference set is about 250,000 rows of about 240 columns, well under 1 GB. Several sets (test sets, rebuilds) can live in the same table.

### Sorting

The table is sorted by the grid area number (`ORDER BY refid`). Neighbouring grid rows are neighbouring areas of the same field, and all versions of one area sit together, so the main queries ("the reference of this area", "the references of this field") read few blocks. The alternative, partitioning by `upix_par` and sorting by `upix_low` as in `last.ref_images`, was not chosen (decision 1).

### Keyword table

Click a group to open it.

<details><summary><b>FITS structure</b> (2 of 7 kept)</summary>

| Keyword | Include | Data type | Default | Resolution | In the sample | Note |
|---|:---:|---|---|---|---|---|
| `SIMPLE` | ❌ | `UInt8` | 0 | — | 212 [1] | as in `image_visit` |
| `BITPIX` | ❌ | `Int8` | 0 | — | 212 [1] | as in `image_visit` |
| `NAXIS` | ❌ | `UInt8` | 0 | — | 212 [1] | as in `image_visit` |
| `NAXIS1` | ✅ | `UInt16` | 0 | 1 pix | 212 [1] | image size; in the header in memory since 923fc925f (#1498) |
| `NAXIS2` | ✅ | `UInt16` | 0 | 1 pix | 212 [1] | image size; in the header in memory since 923fc925f (#1498) |
| `EXTEND` | ❌ | `UInt8` | 0 | — | 212 [1] | as in `image_visit` |
| `BZERO` | ❌ | `Float32` | nan | — | 212 [1] | as in `image_visit` |

</details>

<details><summary><b>Identification, files and versions</b> (6 of 14 kept)</summary>

| Keyword | Include | Data type | Default | Resolution | In the sample | Note |
|---|:---:|---|---|---|---|---|
| `FILENAME` | ✅ | `String` | '' | full name | 212 [112] |  |
| `NODENUMB` | ❌ | `UInt8` | 0 | 1 | 212 [1] | a reference combines several nodes (header has 1, see the header issue) |
| `MOUNTNUM` | ❌ | `UInt8` | 0 | 1 | 212 [1] | always 0 for a reference |
| `CAMNUM` | ❌ | `UInt8` | 0 | 1 | 212 [1] | always 0 for a reference |
| `CROPID` | ❌ | `UInt8` | 0 | 1 | 0 [0] | a reference is not a crop (blank in all headers) |
| `CCDID` | ❌ | `UInt8` | 0 | 1 | 0 [0] | as in `image_visit` |
| `LEVEL` | ❌ | `LowCardinality(String)` | '' | — | 212 [1] | as in `image_visit` |
| `IMTYPE` | ❌ | `LowCardinality(String)` | '' | — | 212 [1] | as in `image_visit` |
| `SUBDIR` | ❌ | `String` | '' | — | 212 [111] | made-up visit folder, see the header issue |
| `FILETIME` | ✅ | `String` | '' | 1 ms | 212 [111] |  |
| `PIPEVER` | ✅ | `LowCardinality(String)` | '' | — | 0 [0] | not in the header yet: header fix |
| `REFID` | ✅ | `UInt32` | 0 | 1 | 212 [112] | new: grid row number (area number); written as a real number (`230491.`) |
| `ID_REF` | ✅ | `UInt64` | 0 | 1 | 212 [111] | new: unique ID of this reference product; text in the header |
| `REFGRID` | ✅ | `LowCardinality(String)` | '' | — | 0 [0] | new: proposed in the header issue: grid file, e.g. `LAST_RefIm_Grid_v3` |

</details>

<details><summary><b>Target and observation time</b> (7 of 7 kept)</summary>

| Keyword | Include | Data type | Default | Resolution | In the sample | Note |
|---|:---:|---|---|---|---|---|
| `OBJECT` | ✅ | `LowCardinality(String)` | '' | — | 212 [112] |  |
| `FIELDID` | ✅ | `LowCardinality(String)` | '' | — | 212 [96] |  |
| `MIDJD` | ✅ | `Float64` | nan | 1e-8 d | 212 [111] |  |
| `MINJD` | ✅ | `Float64` | nan | 1e-8 d | 212 [105] |  |
| `MAXJD` | ✅ | `Float64` | nan | 1e-8 d | 212 [108] |  |
| `EXPTIME` | ✅ | `Float32` | nan | 1 ms | 212 [100] |  |
| `FILTER` | ✅ | `LowCardinality(String)` | '' | — | 0 [0] | blank in all headers; the header issue proposes 'clear' |

</details>

<details><summary><b>Observatory and mount</b> (0 of 2 kept)</summary>

| Keyword | Include | Data type | Default | Resolution | In the sample | Note |
|---|:---:|---|---|---|---|---|
| `TIMEZONE` | ❌ | `Float32` | nan | — | 0 [0] | as in `image_visit` |
| `EQUINOX` | ❌ | `Float32` | nan | — | 212 [1] | as in `image_visit` |

</details>

<details><summary><b>Camera and detector</b> (1 of 1 kept)</summary>

| Keyword | Include | Data type | Default | Resolution | In the sample | Note |
|---|:---:|---|---|---|---|---|
| `GAIN` | ✅ | `Float32` | nan | 1e-5 e/ADU | 212 [212] |  |

</details>

<details><summary><b>Coaddition</b> (8 of 9 kept)</summary>

| Keyword | Include | Data type | Default | Resolution | In the sample | Note |
|---|:---:|---|---|---|---|---|
| `NCOADD` | ✅ | `UInt16` | 0 | 1 | 212 [96] | not `UInt8` as in `image_visit`: a reference combines up to a few thousand images (epochs × crop pieces; up to 6,999 in the pipelineII-test set) |
| `COADDOP` | ✅ | `LowCardinality(String)` | '' | — | 212 [3] |  |
| `AVNCOADD` | ✅ | `Float32` | nan | 1e-3 | 212 [194] |  |
| `MINCOADD` | ✅ | `UInt16` | 0 | 1 | 212 [110] | not `UInt8` as in `image_visit`: up to the number of stacked epochs (350 in the pipelineII-test set) |
| `MAXBCKD` | ✅ | `Float32` | nan | 0.01 e | 212 [110] |  |
| `SUBLEVEL` | ❌ | `LowCardinality(String)` | '' | — | 0 [0] | as in `image_visit` |
| `NEPOCH` | ✅ | `UInt16` | 0 | 1 | 0 [0] | new: proposed in the header issue: number of stacked epochs |
| `MAXEFWHM` | ✅ | `Float32` | nan | 0.01 arcsec | 0 [0] | new: proposed in the header issue: `MaxEpochFWHM` used |
| `MAXNEPOC` | ✅ | `UInt16` | 0 | 1 | 0 [0] | new: proposed in the header issue: `MaxNepoch` used (0 = no cap) |

</details>

<details><summary><b>Background and image statistics</b> (13 of 13 kept)</summary>

| Keyword | Include | Data type | Default | Resolution | In the sample | Note |
|---|:---:|---|---|---|---|---|
| `MEANBCK` | ✅ | `Float32` | nan | 0.01 e | 212 [212] |  |
| `MEDBCK` | ✅ | `Float32` | nan | 0.01 e | 212 [212] |  |
| `STDBCK` | ✅ | `Float32` | nan | 1e-3 e | 212 [212] |  |
| `MINBCK` | ✅ | `Float32` | nan | 0.01 e | 212 [212] |  |
| `MAXBCK` | ✅ | `Float32` | nan | 0.01 e | 212 [212] |  |
| `MEANVAR` | ✅ | `Float32` | nan | 1e-3 e² | 212 [104] |  |
| `MEDVAR` | ✅ | `Float32` | nan | 1e-3 e² | 212 [104] |  |
| `BCKMTHD` | ✅ | `UInt8` | 0 | 1 | 212 [1] |  |
| `VARMTHD` | ✅ | `UInt8` | 0 | 1 | 212 [2] |  |
| `BACKMAG` | ✅ | `Float32` | nan | 1e-3 mag | 0 [0] | present but blank in all headers |
| `N_STARS` | ✅ | `UInt32` | 0 | 1 | 212 [210] |  |
| `MAG_95Q` | ✅ | `Float32` | nan | 1e-3 mag | 210 [210] |  |
| `M_CHI2D` | ✅ | `Float32` | nan | 1e-3 | 212 [212] |  |

</details>

<details><summary><b>Astrometry and sky footprint</b> (19 of 19 kept)</summary>

| Keyword | Include | Data type | Default | Resolution | In the sample | Note |
|---|:---:|---|---|---|---|---|
| `RA` | ✅ | `Float64` | nan | 1e-7 deg | 212 [212] |  |
| `DEC` | ✅ | `Float64` | nan | 1e-7 deg | 212 [212] |  |
| `UPIX_PAR` | ✅ | `UInt64` | 0 | 1 | 0 [0] | not in the header yet: header fix |
| `UPIX_LOW` | ✅ | `UInt64` | 0 | 1 | 0 [0] | not in the header yet: header fix |
| `UPIX_HIG` | ✅ | `UInt64` | 0 | 1 | 0 [0] | not in the header yet: header fix |
| `AST_NSRC` | ✅ | `UInt16` | 0 | 1 | 212 [179] |  |
| `AST_ARMS` | ✅ | `Float32` | nan | 1e-5 arcsec | 212 [212] |  |
| `AST_ERRM` | ✅ | `Float32` | nan | 1e-6 arcsec | 212 [212] |  |
| `AST_CAT` | ✅ | `LowCardinality(String)` | '' | — | 212 [1] |  |
| `PIXSCALE` | ✅ | `Float32` | nan | 1e-5 arcsec | 212 [212] |  |
| `ROTAT` | ✅ | `Float32` | nan | 1e-4 deg | 212 [212] |  |
| `RA1` | ✅ | `Float64` | nan | 1e-7 deg | 0 [0] | not in the header yet: header fix |
| `RA2` | ✅ | `Float64` | nan | 1e-7 deg | 0 [0] | not in the header yet: header fix |
| `RA3` | ✅ | `Float64` | nan | 1e-7 deg | 0 [0] | not in the header yet: header fix |
| `RA4` | ✅ | `Float64` | nan | 1e-7 deg | 0 [0] | not in the header yet: header fix |
| `DEC1` | ✅ | `Float64` | nan | 1e-7 deg | 0 [0] | not in the header yet: header fix |
| `DEC2` | ✅ | `Float64` | nan | 1e-7 deg | 0 [0] | not in the header yet: header fix |
| `DEC3` | ✅ | `Float64` | nan | 1e-7 deg | 0 [0] | not in the header yet: header fix |
| `DEC4` | ✅ | `Float64` | nan | 1e-7 deg | 0 [0] | not in the header yet: header fix |

</details>

<details><summary><b>WCS solution</b> (28 of 36 kept)</summary>

| Keyword | Include | Data type | Default | Resolution | In the sample | Note |
|---|:---:|---|---|---|---|---|
| `CTYPE1` | ❌ | `LowCardinality(String)` | '' | — | 212 [1] | as in `image_visit` |
| `CTYPE2` | ❌ | `LowCardinality(String)` | '' | — | 212 [1] | as in `image_visit` |
| `WCSAXES` | ❌ | `UInt8` | 0 | — | 212 [1] | as in `image_visit` |
| `RADESYS` | ❌ | `LowCardinality(String)` | '' | — | 212 [1] | as in `image_visit` |
| `LONPOLE` | ❌ | `Float32` | nan | — | 212 [1] | as in `image_visit` |
| `LATPOLE` | ❌ | `Float32` | nan | — | 212 [1] | as in `image_visit` |
| `CUNIT1` | ❌ | `LowCardinality(String)` | '' | — | 212 [1] | as in `image_visit` |
| `CUNIT2` | ❌ | `LowCardinality(String)` | '' | — | 212 [1] | as in `image_visit` |
| `CRPIX1` | ✅ | `Float64` | nan | 1e-6 pix | 212 [212] |  |
| `CRPIX2` | ✅ | `Float64` | nan | 1e-6 pix | 212 [212] |  |
| `CRVAL1` | ✅ | `Float64` | nan | 1e-9 deg | 212 [212] |  |
| `CRVAL2` | ✅ | `Float64` | nan | 1e-9 deg | 212 [212] |  |
| `CD1_1` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |
| `CD1_2` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |
| `CD2_1` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |
| `CD2_2` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |
| `PV1_0` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |
| `PV1_1` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |
| `PV1_2` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |
| `PV1_4` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |
| `PV1_5` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |
| `PV1_6` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |
| `PV1_7` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |
| `PV1_8` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |
| `PV1_9` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |
| `PV1_10` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |
| `PV2_0` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |
| `PV2_1` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |
| `PV2_2` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |
| `PV2_4` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |
| `PV2_5` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |
| `PV2_6` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |
| `PV2_7` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |
| `PV2_8` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |
| `PV2_9` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |
| `PV2_10` | ✅ | `Float64` | nan | full (1e-12) | 212 [212] |  |

</details>

<details><summary><b>PSF</b> (17 of 17 kept)</summary>

| Keyword | Include | Data type | Default | Resolution | In the sample | Note |
|---|:---:|---|---|---|---|---|
| `FWHE` | ✅ | `Float32` | nan | 1e-3 arcsec | 103 [103] | blank in all rproper stacks (header issue) |
| `FWHM` | ✅ | `Float32` | nan | 1e-3 arcsec | 103 [103] | blank in all rproper stacks (header issue) |
| `PSF_FITN` | ✅ | `Float32` | nan | 1e-4 | 103 [103] |  |
| `PSF_FITA` | ✅ | `Float32` | nan | 1e-4 | 103 [103] |  |
| `PSF_FITB` | ✅ | `Float32` | nan | 1e-4 | 103 [103] |  |
| `PSF_FITT` | ✅ | `Float32` | nan | 0.01 deg | 103 [103] |  |
| `PSF_NST` | ✅ | `UInt16` | 0 | 1 | 212 [99] | 0 in all rproper stacks (header issue) |
| `PSF_NPK` | ✅ | `UInt8` | 0 | 1 | 103 [2] |  |
| `PSF_PKR` | ✅ | `Float32` | nan | 1e-3 | 1 [1] |  |
| `PSF_DPK` | ✅ | `Float32` | nan | 1e-3 pix | 1 [1] |  |
| `PSF_RPK` | ✅ | `Float32` | nan | 0.1 pix | 103 [1] |  |
| `PSF_ERR` | ✅ | `Float32` | nan | 1e-6 | 103 [103] | blank in all rproper stacks (header issue) |
| `PSF_S2` | ✅ | `Float32` | nan | 1e-6 | 103 [103] | blank in all rproper stacks (header issue) |
| `MED_X2` | ✅ | `Float32` | nan | 1e-4 pix² | 212 [212] |  |
| `MED_Y2` | ✅ | `Float32` | nan | 1e-4 pix² | 212 [212] |  |
| `MED_XY` | ✅ | `Float32` | nan | 1e-5 pix² | 212 [212] |  |
| `SNCHI2` | ✅ | `Float32` | nan | 1e-5 mag | 210 [210] |  |

</details>

<details><summary><b>Relative photometric calibration (PH_)</b> (8 of 9 kept)</summary>

| Keyword | Include | Data type | Default | Resolution | In the sample | Note |
|---|:---:|---|---|---|---|---|
| `PH_ZP` | ✅ | `Float32` | nan | 1e-4 mag | 212 [212] |  |
| `PH_COL1` | ✅ | `Float32` | nan | 1e-4 mag | 212 [212] |  |
| `PH_MEDC` | ✅ | `Float32` | nan | 1e-4 mag | 212 [162] |  |
| `PH_RMS` | ✅ | `Float32` | nan | 1e-4 mag | 212 [212] |  |
| `PH_NSRC` | ✅ | `UInt16` | 0 | 1 | 212 [164] |  |
| `PH_MAGSY` | ✅ | `LowCardinality(String)` | '' | — | 212 [1] |  |
| `PH_MAGT` | ✅ | `LowCardinality(String)` | '' | — | 212 [1] |  |
| `PH_MAGTE` | ❌ | `LowCardinality(String)` | '' | — | 212 [1] | as in `image_visit` |
| `PH_CAT` | ✅ | `LowCardinality(String)` | '' | — | 212 [1] |  |

</details>

<details><summary><b>Absolute photometric calibration (PT_): summary</b> (23 of 23 kept)</summary>

| Keyword | Include | Data type | Default | Resolution | In the sample | Note |
|---|:---:|---|---|---|---|---|
| `PT_ZP` | ✅ | `Float32` | nan | 1e-4 mag | 210 [210] |  |
| `PT_NORMU` | ✅ | `LowCardinality(String)` | '' | — | 210 [1] |  |
| `PT_FNORM` | ✅ | `Float32` | nan | 1e-5 | 210 [210] |  |
| `LIMMAG` | ✅ | `Float32` | nan | 1e-3 mag | 210 [210] |  |
| `LIMMAGER` | ✅ | `Float32` | nan | 1e-4 mag | 210 [210] |  |
| `PT_RMS` | ✅ | `Float32` | nan | 1e-4 mag | 210 [210] |  |
| `PT_ARMS` | ✅ | `Float32` | nan | 1e-4 mag | 203 [203] |  |
| `PT_CHI2` | ✅ | `Float32` | nan | 1e-3 | 210 [210] |  |
| `PT_DOF` | ✅ | `UInt16` | 0 | 1 | 210 [109] |  |
| `PT_NCALI` | ✅ | `UInt16` | 0 | 1 | 210 [110] |  |
| `PT_DZPAB` | ✅ | `Float32` | nan | 1e-5 mag | 210 [202] |  |
| `PT_CTA` | ✅ | `Float32` | nan | 1e-5 mag | 210 [207] |  |
| `PT_CTA2` | ✅ | `Float32` | nan | 1e-5 mag | 210 [208] |  |
| `PT_CTA3` | ✅ | `Float32` | nan | 1e-6 mag | 210 [210] |  |
| `PT_CTA4` | ✅ | `Float32` | nan | 1e-6 mag | 210 [210] |  |
| `PT_CTAE` | ✅ | `Float32` | nan | 1e-6 mag | 210 [208] |  |
| `PT_AREF` | ✅ | `LowCardinality(String)` | '' | — | 212 [1] |  |
| `PT_SPEC` | ✅ | `LowCardinality(String)` | '' | — | 212 [1] |  |
| `PT_CAT` | ✅ | `LowCardinality(String)` | '' | — | 212 [1] |  |
| `PT_REFSL` | ✅ | `Float32` | nan | 1e-3 | 212 [1] |  |
| `PT_REFPV` | ✅ | `Float32` | nan | 1 | 212 [1] |  |
| `PT_REFC` | ✅ | `Float32` | nan | 1e-3 | 212 [1] |  |
| `PT_CO2PP` | ✅ | `Float32` | nan | 1 ppm | 212 [1] |  |

</details>

<details><summary><b>Absolute photometric calibration (PT_): transmission-model parameters</b> (77 of 77 kept)</summary>

| Keyword | Include | Data type | Default | Resolution | In the sample | Note |
|---|:---:|---|---|---|---|---|
| `PT_1_N` | ✅ | `LowCardinality(String)` | '' | — | 212 [1] |  |
| `PT_1_V1` | ✅ | `Float32` | nan | 1e-5 | 210 [210] |  |
| `PT_1_F1` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_2_N` | ✅ | `LowCardinality(String)` | '' | — | 212 [1] |  |
| `PT_2_V1` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_2_F1` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_2_V2` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_2_F2` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_3_N` | ✅ | `LowCardinality(String)` | '' | — | 212 [1] |  |
| `PT_3_V1` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_3_F1` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_3_V2` | ✅ | `Float32` | nan | 1e-5 | 210 [200] |  |
| `PT_3_F2` | ✅ | `UInt8` | 0 | 1 | 210 [2] |  |
| `PT_3_V3` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_3_F3` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_4_N` | ✅ | `LowCardinality(String)` | '' | — | 212 [1] |  |
| `PT_4_V1` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_4_F1` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_4_V2` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_4_F2` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_5_N` | ✅ | `LowCardinality(String)` | '' | — | 212 [1] |  |
| `PT_5_V1` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_5_F1` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_5_V2` | ✅ | `Float32` | nan | 1e-5 | 210 [200] |  |
| `PT_5_F2` | ✅ | `UInt8` | 0 | 1 | 210 [2] |  |
| `PT_5_V3` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_5_F3` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_6_N` | ✅ | `LowCardinality(String)` | '' | — | 212 [1] |  |
| `PT_6_V1` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_6_F1` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_6_V2` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_6_F2` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_6_V3` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_6_F3` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_6_V4` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_6_F4` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_7_N` | ✅ | `LowCardinality(String)` | '' | — | 212 [1] |  |
| `PT_7_V1` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_7_F1` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_7_V2` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_7_F2` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_7_V3` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_7_F3` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_7_V4` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_7_F4` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_7_V5` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_7_F5` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_7_V6` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_7_F6` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_7_V7` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_7_F7` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_7_V8` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_7_F8` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_7_V9` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_7_F9` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_8_N` | ✅ | `LowCardinality(String)` | '' | — | 212 [1] |  |
| `PT_8_V1` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_8_F1` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_8_V2` | ✅ | `Float32` | nan | 1e-5 | 210 [200] |  |
| `PT_8_F2` | ✅ | `UInt8` | 0 | 1 | 210 [2] |  |
| `PT_8_V3` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_8_F3` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_8_V4` | ✅ | `Float32` | nan | 1e-5 | 210 [1] |  |
| `PT_8_F4` | ✅ | `UInt8` | 0 | 1 | 210 [1] |  |
| `PT_P_N` | ✅ | `LowCardinality(String)` | '' | — | 212 [1] |  |
| `PT_P_NX1` | ✅ | `Float32` | nan | 0.5 pix | 210 [1] |  |
| `PT_P_NX2` | ✅ | `Float32` | nan | 0.5 pix | 210 [1] |  |
| `PT_P_NY1` | ✅ | `Float32` | nan | 0.5 pix | 210 [1] |  |
| `PT_P_NY2` | ✅ | `Float32` | nan | 0.5 pix | 210 [1] |  |
| `PT_P_V1` | ✅ | `Float32` | nan | 1e-6 mag | 210 [1] |  |
| `PT_P_F1` | ✅ | `UInt8` | 0 | 1 | 210 [2] |  |
| `PT_P_V2` | ✅ | `Float32` | nan | 1e-6 mag | 210 [200] |  |
| `PT_P_F2` | ✅ | `UInt8` | 0 | 1 | 210 [2] |  |
| `PT_P_V3` | ✅ | `Float32` | nan | 1e-6 mag | 210 [200] |  |
| `PT_P_F3` | ✅ | `UInt8` | 0 | 1 | 210 [2] |  |
| `PT_P_V4` | ✅ | `Float32` | nan | 1e-6 mag | 210 [200] |  |
| `PT_P_F4` | ✅ | `UInt8` | 0 | 1 | 210 [2] |  |

</details>

<details><summary><b>Aperture corrections</b> (26 of 26 kept)</summary>

| Keyword | Include | Data type | Default | Resolution | In the sample | Note |
|---|:---:|---|---|---|---|---|
| `APC0_A1` | ✅ | `Float32` | nan | 1e-6 mag | 210 [210] |  |
| `APCX_A1` | ✅ | `Float32` | nan | 1e-6 mag | 210 [210] |  |
| `APCY_A1` | ✅ | `Float32` | nan | 1e-6 mag | 210 [210] |  |
| `APCXY_A1` | ✅ | `Float32` | nan | 1e-6 mag | 210 [210] |  |
| `APCC_A1` | ✅ | `Float32` | nan | 1e-6 mag | 0 [0] | present but blank in all headers |
| `APCCE_A1` | ✅ | `Float32` | nan | 1e-6 mag | 0 [0] | present but blank in all headers |
| `APC0_A2` | ✅ | `Float32` | nan | 1e-6 mag | 210 [210] |  |
| `APCX_A2` | ✅ | `Float32` | nan | 1e-6 mag | 210 [210] |  |
| `APCY_A2` | ✅ | `Float32` | nan | 1e-6 mag | 210 [210] |  |
| `APCXY_A2` | ✅ | `Float32` | nan | 1e-6 mag | 210 [210] |  |
| `APCC_A2` | ✅ | `Float32` | nan | 1e-6 mag | 0 [0] | present but blank in all headers |
| `APCCE_A2` | ✅ | `Float32` | nan | 1e-6 mag | 0 [0] | present but blank in all headers |
| `APC0_A4` | ✅ | `Float32` | nan | 1e-6 mag | 210 [210] |  |
| `APCX_A4` | ✅ | `Float32` | nan | 1e-6 mag | 210 [210] |  |
| `APCY_A4` | ✅ | `Float32` | nan | 1e-6 mag | 210 [210] |  |
| `APCXY_A4` | ✅ | `Float32` | nan | 1e-6 mag | 210 [210] |  |
| `APCC_A4` | ✅ | `Float32` | nan | 1e-6 mag | 0 [0] | present but blank in all headers |
| `APCCE_A4` | ✅ | `Float32` | nan | 1e-6 mag | 0 [0] | present but blank in all headers |
| `APC0_PS` | ✅ | `Float32` | nan | 1e-6 mag | 210 [210] |  |
| `APCX_PS` | ✅ | `Float32` | nan | 1e-6 mag | 210 [210] |  |
| `APCY_PS` | ✅ | `Float32` | nan | 1e-6 mag | 210 [210] |  |
| `APCXY_PS` | ✅ | `Float32` | nan | 1e-6 mag | 210 [210] |  |
| `APCC_PS` | ✅ | `Float32` | nan | 1e-6 mag | 0 [0] | present but blank in all headers |
| `APCCE_PS` | ✅ | `Float32` | nan | 1e-6 mag | 0 [0] | present but blank in all headers |
| `APCC_REF` | ✅ | `Float32` | nan | 1e-3 mag | 210 [1] |  |
| `APCOR_N` | ✅ | `UInt16` | 0 | 1 | 210 [201] |  |

</details>

### `image_visit` keywords that a reference does not have

| Group | Keywords |
|---|---|
| Identification, files and versions | `PROJNAME`, `VERSION`, `DIRYEAR`, `DIRMON`, `DIRDAY`, `TIME`, `GITASTRP`, `GIT_CAMR`, `GITFOCUS`, `ID_COADD`, `ID_PROCF`, `ID_PROCL`, `ID_RAW`, `BIAS_IM`, `ID_DARK`, `FLAT_IM`, `ID_FLAT`, `PSTATUS` |
| Target and observation time | `SCHEDULR`, `DATE-OBS`, `JD`, `JD_START`, `LST`, `CRDATE`, `EXPMODE`, `COUNTER`, `AIRMASS` |
| Observatory and mount | `OBSLON`, `OBSLAT`, `OBSALT`, `M_RA`, `M_HA`, `M_DEC`, `M_AZ`, `M_ALT`, `M_JRA`, `M_JDEC`, `M_ARA`, `M_AHA`, `M_ADEC`, `M_ADRA`, `M_ADHA`, `M_ADDEC`, `TRK_RA`, `TRK_DEC`, `MNTTEMP`, `FOCUS`, `PRVFOCUS`, `OPT_CLN` |
| Camera and detector | `CAMNAME`, `CAMTEMP`, `CAMCOOL`, `CAMMODE`, `CAMGAIN`, `CAMOFFS`, `ORIGGAIN`, `READNOI`, `DARKCUR`, `SATURVAL`, `NONLIN`, `BINX`, `BINY`, `LIGHTSEC`, `OVERSCAN`, `CCDSEC`, `ORIGSEC`, `ORIGUSEC`, `UNIQSEC`, `EXCLSEC`, `ORIGESEC` |
| Background and image statistics | `SPATQ50`, `SPATQ75`, `SPATQ90`, `SPATQ95` |
| Astrometry and sky footprint | `RP_MRMS`, `RP_MMRMS`, `RAU1`, `RAU2`, `RAU3`, `RAU4`, `DECU1`, `DECU2`, `DECU3`, `DECU4`, `GM_RATEX`, `GM_STDX`, `GM_RATEY`, `GM_STDY` |
| PSF | `PSF_AF_1`, `PSF_AF_2`, `PSF_AF_3`, `PSF_AF_4`, `QUICFWHM` |

### Columns computed or corrected at ingestion

The ingestion code has to compute or convert these columns. It has to give the same row whether it is called by `buildRefImages` at the end of a build or on a reference read from disk, so every column comes from the header, the grid table or an argument of the ingestion function.

| Column(s) | Type | What the ingestion code does |
|---|---|---|
| `refset` (new, not in the header) | `LowCardinality(String)` | Name of the reference set, given as an argument of the ingestion function (e.g. `'pII-test-2026-11'`). Tells apart several builds of the same area. Default `''`. |
| `telescope` (new, not in the header) | `UInt8` | Telescope of the field footprint (1-4), from the grid table row `REFID`. Default 0. |
| `grid_offset` (new, not in the header) | `UInt8` | Position of the image in the 7 × 5 layout of the telescope footprint (1-35, 18 = centre), from the grid table row `REFID` (column `offset`, renamed because `OFFSET` is an SQL keyword). Default 0. |
| `ingestion_time_jd` (new, not in the header) | `Float64` | JD (UTC) of the insertion, as in `image_visit`. Default `nan`. |
| `ID_REF` | `UInt64` | Text in the header (e.g. `'2225634393760727658'`); convert the text directly to an integer, never through a `double` (as `ID_COADD` in #1409). |
| `REFID`, `NEPOCH`, `MAXNEPOC` | `UInt32`/`UInt16` | Written as real numbers (`230491.`); convert to an integer. |
| `RA1`-`RA4`, `DEC1`-`DEC4`, `UPIX_PAR`, `UPIX_LOW`, `UPIX_HIG` | `Float64`/`UInt64` | From the header once #1499 is fixed. For references built before that (including the pipelineII-test set), the corners are taken from the grid table and the `UPIX_*` values are computed from `RA`/`DEC` as in `image_visit`. |
| `FIELDID` | `LowCardinality(String)` | As in #1409: store a numeric field without the trailing point. |
| All `Float32`/`Float64` columns | — | Blank values → `nan` (e.g. `FWHM` in the `rproper` stacks, see #1499). |
| All columns | — | A keyword missing from the header → the column default. |

### Decisions (2 Dec 2026)

1. **Sorting:** `ORDER BY refid`, as above.
2. **Reference sets:** the free-text column `refset` is enough; no separate table of sets.
3. **Calibration model:** all `PT_` columns are kept, as in `image_visit`.
4. **Write path:** one ingestion function, `pipeline.last.insertDB.insertRefImages2DB`, serves both `buildRefImages` (`Write2DB`) and references read from disk. It takes the columns from this text and checks them against the table. It replaces the present `ref_images` code and its spreadsheet template. The grid table gives `telescope`, `grid_offset` and, for references built before #1499, the corners.
5. **Image size:** `NAXIS1` and `NAXIS2` are kept.
6. **`NCOADD` and `MINCOADD`** are `UInt16` (2 Dec 2026): `UInt8`, as in `image_visit`, would cap them at 255, while references reach 6,999 and 350.
