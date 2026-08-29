# PLAN — Time-Varying City Boundaries → CZ and ZCTA Crosswalks (Austin, Dallas, San Antonio, 2010–2026)

**Status:** Ready to implement. Written for execution by a Sonnet model.
**Author:** EK  **Date:** 2026-08-28
**Scope:** Download annual Census TIGER/Line **Place** boundaries for Austin,
Dallas, and San Antonio (2010–2025), and produce two crosswalks assigning
**commuting zones** and **ZCTAs** to each city-year by areal intersection,
using **intersection area > 0** as the inclusion rule.

> **Read this whole document before writing code.** §1 records facts verified
> live against the Census server and against the files on disk on 2026-08-28.
> §1.5 reports a measured result that makes the CZ half of this task
> degenerate — read it before you design anything around CZ-level treatment.
> §2.1 describes an in-flight refactor by another session that you must not
> disturb.

---

## 0. TL;DR of the design

| Decision | Choice | Why |
|---|---|---|
| Boundary source | Census **TIGER/Line Places**, state 48, one vintage per year | Rebuilt annually from the Boundary & Annexation Survey → genuine legal-boundary time variation (§1.1) |
| Years | 2010–2025 downloaded; **2026 carried forward from 2025** | TIGER2026 is not published yet (§1.1) |
| Cities | GEOID `4805000` Austin, `4819000` Dallas, `4865000` San Antonio | Verified present in every sampled vintage (§1.2) |
| Area CRS | **EPSG:3083** (Texas Centric Albers Equal Area) | House standard — `11_get_zctas.py:82`, `02_get_commuting_zones.py:91` |
| Inclusion rule | `intersection_area > 0` | User instruction. Implemented literally; see §6.4 for the artifact guard |
| Shares stored | **Both directions**, always | `pct_of_city_area` and `pct_of_unit_area`, so a stricter threshold can be applied later without re-running (§4) |
| ZCTA era matching | city-year → ZCTA era containing that year | 2010–2019 → `zcta510`, 2020–2026 → `zcta520` (§1.4) |
| Script numbers | **30–32** | 21–25 are being deleted right now by another session (§2.1); starting at 30 avoids the collision |
| Outputs | 1 GeoPackage + 3 CSVs + 1 diagnostics CSV | §4 |

Total cost ≈ **5–10 minutes**, ~130 MB download (§8). This is well under both
`.claude/CLAUDE.md` cost gates — **no approval round is required before
running.**

---

## 1. Verified facts — do not re-litigate these

Each was checked live on 2026-08-28. Re-verify only if a step fails.

### 1.1 TIGER/Line Place availability across the full window

Probed with `curl -I`. All of 2011–2025 return HTTP 200 at the modern path;
**2010 uses a different path and filename**, and 2026 does not exist yet:

```
2010  https://www2.census.gov/geo/tiger/TIGER2010/PLACE/2010/tl_2010_48_place10.zip   200
2011  https://www2.census.gov/geo/tiger/TIGER2011/PLACE/tl_2011_48_place.zip          200
...   (2012, 2013, 2015, 2016, 2017, 2018, 2020, 2023, 2024, 2025 all sampled)        200
2026  https://www2.census.gov/geo/tiger/TIGER2026/PLACE/tl_2026_48_place.zip          404
```

File sizes range 6.8 MB (2010) → 9.8 MB (2025). Sixteen files ≈ 130 MB.

The panel runs to **2026-03-17**. Since TIGER2026 does not exist, the 2026
rows must reuse the **2025** boundary, with `vintage_year = 2025` and a
`carried_forward = True` flag so this is visible downstream rather than
implied. Do not silently label it 2026.

### 1.2 Schema differs by vintage — three variants, not two

Read directly from the downloaded zips:

| Vintage | ID / name columns | Notes |
|---|---|---|
| 2010 | `GEOID10`, `NAME10`, `NAMELSAD10`, `LSAD10`, `ALAND10`, `AWATER10` | Every field carries a `10` suffix |
| 2011–~2022 | `GEOID`, `NAME`, `NAMELSAD`, `LSAD`, `ALAND`, `AWATER` | Bare names |
| ~2023–2025 | same, **plus `GEOIDFQ`** | New fully-qualified GEOID column; 2025 also drops `PCINECTA` |

All vintages are **EPSG:4269**. All three target cities are present in every
sampled vintage with `LSAD = 25` (city). Normalize to a canonical schema
(§3.2) rather than branching on year downstream.

⚠ `GEOIDFQ` starts with `GEOID`. A naive
`[c for c in cols if c.startswith("GEOID")][0]` picks the wrong column
depending on column order. Select the ID column explicitly (§3.2).

### 1.3 The boundaries genuinely vary over time — and Dallas barely does

Measured area in EPSG:3083, eight sampled vintages:

| Year | Austin km² | Dallas km² | San Antonio km² |
|---|---|---|---|
| 2010 | 790.108 | 999.334 | 1208.780 |
| 2012 | 790.113 | 999.350 | 1208.778 |
| 2015 | 827.504 | 997.852 | 1208.777 |
| 2016 | 827.513 | 996.578 | 1208.777 |
| 2017 | 847.942 | 996.667 | 1208.718 |
| 2020 | 845.658 | 993.105 | 1306.982 |
| 2023 | 862.305 | 993.652 | 1307.203 |
| 2025 | 858.762 | 993.652 | 1307.203 |

Change 2010 → 2025: **Austin +8.69%**, **San Antonio +8.14%**,
**Dallas −0.57%**.

Two things to take from this:

- **Austin and San Antonio have real, large annexations, and they are
  staggered** — Austin grows in steps around 2013–2015, 2016–2017 and
  2020–2023; San Antonio is flat to within 0.005% through 2017 and then jumps
  8.1% between 2017 and 2020. Using a fixed boundary would misassign a
  meaningful share of each city.
- **Dallas's −0.57% drift is almost certainly measurement, not policy.**
  It is near-monotone, tiny, and spread across every vintage — the signature
  of TIGER spatial-accuracy improvements, not disannexation. Do not present
  small Dallas boundary changes as annexation events, and do not build a
  treatment indicator that reacts to them.

Polygon part counts also grow (Austin 2 → 14 parts, San Antonio 4 → 9,
Dallas 1 → 3) as detached annexed parcels accumulate. This is expected;
dissolve per city-year and do not explode to parts.

### 1.4 On-disk geographies this plan joins against

| Layer | Path | n | CRS | Key columns |
|---|---|---|---|---|
| CZ | `intermediate_data/cz_shapefiles/tx_commuting_zones_2020.gpkg` | 49 | **EPSG:4326** | `cz_id`, **`CZName`**, `area_km2` |
| ZCTA 2010s | `intermediate_data/zcta_shapefiles/tx_zcta510.gpkg` | 1,934 | **EPSG:4269** | `zcta5`, `zcta_vintage`, `area_km2`, `cz_id`, `cz_name` |
| ZCTA 2020s | `intermediate_data/zcta_shapefiles/tx_zcta520.gpkg` | 1,989 | **EPSG:4269** | same |

⚠ Three separate gotchas, all confirmed by reading the files:

1. The CZ layer's name column is **`CZName`**, not `cz_name`. The ZCTA layers
   use `cz_name`. Do not assume they match.
2. The CZ layer is **EPSG:4326**; the ZCTA layers and TIGER places are
   **EPSG:4269**. Reproject *everything* to EPSG:3083 explicitly before any
   overlay or area call. Never compute area in a geographic CRS.
3. The CZ layer includes CZs named for out-of-state anchors (e.g. `219`
   "Lake Charles, LA", `352` "Clovis, NM") because they contain Texas
   counties. That is correct and not a bug.

ZCTA eras come from `config.yaml → zcta.eras`: `zcta510` = 2010-01-01…
2019-12-31, `zcta520` = 2020-01-01…2026-03-17. A city-year must be matched to
the era containing it (§6.3).

### 1.5 ⚠ Measured result: the CZ assignment is degenerate

The `>0` rule was run against the real layers for 2010 and 2025. The result:

| City | Year | CZs with area > 0 | cz_id | % of city area in that CZ | % of that CZ's area in the city |
|---|---|---|---|---|---|
| Austin | 2010 | **1** | 482 (Austin, TX) | 100.0000% | 3.49% |
| Austin | 2025 | **1** | 482 | 100.0000% | 3.79% |
| Dallas | 2010 | **1** | 423 (Dallas city, TX) | 100.0000% | 4.08% |
| Dallas | 2025 | **1** | 423 | 100.0000% | 4.06% |
| San Antonio | 2010 | **1** | 480 (San Antonio, TX) | 100.0000% | 2.85% |
| San Antonio | 2025 | **1** | 480 | 100.0000% | 3.08% |

Each city lies **entirely inside exactly one CZ**, with no sliver overlaps at
all, in both eras. So:

- The `>0` inclusion rule, a 50% rule, and a 99% rule all return the same
  answer. There is no threshold sensitivity to explore on the CZ side.
- The city → CZ mapping is **constant over 2010–2026**. It carries no time
  variation, so the time-varying boundaries buy nothing here.
- **Each city is only 2.9–4.1% of its CZ's land area.** A CZ-level treatment
  indicator would mark a unit that is ~96% never-treated territory as treated.

Build the CZ crosswalk anyway — it is asked for, it is nearly free, and it is
the right object to *document* this fact with. But do not let its existence
imply that CZ is a usable treatment grain. See §11.

### 1.6 Measured result: the ZCTA `>0` rule, and its slivers

Same test, against the era-matched ZCTA layer:

| City | Year | ZCTAs `>0` | `>0.1%` of ZCTA | `>1%` | `>5%` | `>50%` | Smallest share |
|---|---|---|---|---|---|---|---|
| Austin | 2010 | 53 | 51 | 49 | 43 | 32 | 0.0105% |
| Dallas | 2010 | 89 | 83 | 66 | 61 | 47 | **0.00011%** |
| San Antonio | 2010 | 68 | 66 | 64 | 58 | 44 | 0.0107% |
| Austin | 2025 | 54 | 51 | 50 | 45 | 32 | 0.0044% |
| Dallas | 2025 | 89 | 80 | 67 | 62 | 47 | 0.0045% |
| San Antonio | 2025 | 69 | 67 | 64 | 60 | 43 | 0.00084% |

**Unlike the CZ side, `>0` is threshold-sensitive here.** Dallas 2010 has a
ZCTA whose overlap with the city is 0.00011% of the ZCTA — roughly 40 m² on a
~35 km² ZCTA. That is a boundary-alignment artifact between full-resolution
TIGER place edges and the 500k-generalized ZCTA polygons, not a real fact
about where Dallas is. Moving the threshold from `>0` to `>1%` drops Dallas
from 89 ZCTAs to 66 — a 26% swing in the treated set.

Implement `>0` as instructed. But §4 requires storing the continuous shares so
this can be revisited without re-running, and §6.4 requires reporting the
sliver counts so the choice stays visible.

Expected crosswalk sizes: ~210 ZCTA rows per year × 17 analysis years ≈
**3,600 rows**; CZ crosswalk exactly **51 rows** (3 cities × 17 analysis
years, 2010–2026).

### 1.7 Not all city area falls inside a ZCTA

Dallas 2010: the `>0` ZCTA set captures **98.972%** of city area. San Antonio
2025: **99.972%**. Austin: 100.000% in both years.

ZCTA polygons do not perfectly tile the state — water bodies and some
unpopulated tracts are unassigned. A few tenths of a percent of unmatched city
area is **expected and correct**, not a join failure. §7 check 5 sets the
tripwire at 98%, not 100%.

### 1.8 Environment

```
Python:  "Z:/ek559/nys_algal_bloom/NYS algal bloom/code2/Scripts/python.exe"
         3.13.1, geopandas 1.0.1   (no system Python on PATH)
Disk:    Z: has 265 GB free of 2.5 TB
```

---

## 2. What NOT to do

### 2.1 ⚠ Another session is mid-refactor in this directory — do not touch its files

`git status` at the time of writing (HEAD `073330b`, branch `zcta-ppt-panel`):

```
 M DeathStar/prism/10_download_clip_prism800.py
 M DeathStar/prism/12_extract_zcta_weather.py
 M DeathStar/prism/13_build_zcta_panel.py
 M DeathStar/prism/14_validate_zcta_panel.py
 M DeathStar/prism/16_build_zcta_health_panel.py
 M DeathStar/prism/PLAN_zcta_ppt.md
 M DeathStar/prism/config.yaml
 M DeathStar/prism/run_zcta_pipeline.sh
D  DeathStar/prism/21_download_clip_prism800_ppt.py  … through …
D  DeathStar/prism/25_validate_zcta_ppt.py
D  DeathStar/prism/run_zcta_ppt_pipeline.sh
```

A concurrent session is folding the standalone `ppt` chain into the main ZCTA
pipeline and has deleted scripts 21–25. Consequences for you:

1. **Use script numbers 30–32.** Numbers 21–25 are being freed, but their names
   appear throughout `logs/` (`step21_ppt_download_*.log`); reusing them would
   make the log history unreadable.
2. **Do not `git add -A` or `git commit -a`.** You would sweep an unfinished
   refactor into your commit. Stage only your own new files, by explicit path.
3. **Do not revert, re-add, or "fix" the deleted 21–25 scripts.** Their
   deletion is deliberate — `PLAN_zcta_ppt.md` has been marked SUPERSEDED.
4. **Ask the user before committing at all**, and suggest a separate branch
   such as `city-treatment-geography`. `.claude/CLAUDE.md` requires flagging a
   dirty tree before a multi-file editing session; this one is very dirty.

### 2.2 Do not modify any existing `config.yaml` key

Append the §3.1 block only. In particular do not touch `zcta.eras`,
`prism800.*`, or any `output*` block — the concurrent refactor is editing
`config.yaml` right now and an overlapping edit will conflict.

### 2.3 Do not re-run `11_get_zctas.py` or `02_get_commuting_zones.py`

Reuse the `.gpkg` files already on disk (§1.4). Regenerating them risks a
different ZCTA or CZ set and would invalidate the join against `zcta_meta.csv`
in §7 check 6.

### 2.4 Do not write a treatment indicator

This plan produces **geography crosswalks only**. Turning them into `city_ord`
requires ordinance effective dates, which are not settled — see §11. Assigning
treatment is a separate, user-approved task.

### 2.5 Do not use centroid-in-polygon as a shortcut

A ZCTA centroid rule is not the `>0` rule and would produce a materially
different set (compare the `>50%` column in §1.6 — 47 vs 89 for Dallas).
Compute real intersection areas.

---

## 3. Setup

### 3.1 Config additions (`config.yaml`)

Append one new top-level block. Modify nothing existing.

```yaml
# ============================================================
# City treatment geography (PLAN_city_treatment_geography.md) — additive.
# Time-varying TIGER/Line Place boundaries for the three ordinance
# cities, plus CZ and ZCTA crosswalks by areal intersection.
# ============================================================

cities:
  # TIGER/Line Place, state 48. 2010 uses a different path+suffix (plan §1.1).
  url_template:      "https://www2.census.gov/geo/tiger/TIGER{year}/PLACE/tl_{year}_48_place.zip"
  url_template_2010: "https://www2.census.gov/geo/tiger/TIGER2010/PLACE/2010/tl_2010_48_place10.zip"
  start_year: 2010
  end_year:   2025          # TIGER2026 not published as of 2026-08-28 (plan §1.1)
  carry_forward_to: 2026    # 2026 rows reuse the 2025 boundary, flagged
  area_crs: "EPSG:3083"     # Texas Centric Albers Equal Area (plan §1.4)

  targets:
    - {geoid: "4805000", city: "Austin"}
    - {geoid: "4819000", city: "Dallas"}
    - {geoid: "4865000", city: "San Antonio"}

  # Inclusion rule: intersection area strictly greater than this, in m^2.
  # 0.0 is the user-specified rule (plan §6.4). Raising it is a deliberate
  # analytic choice, not a bug fix — the shares are stored either way (§4).
  min_intersection_m2: 0.0

  shp_dir:   "Z:/ek559/DeathStar/intermediate_data/city_shapefiles"
  cache_dir: "Z:/ek559/DeathStar/intermediate_data/city_shapefiles/_raw_place"

output_cities:
  city_boundaries_gpkg: "Z:/ek559/DeathStar/intermediate_data/city_shapefiles/tx_city_boundaries.gpkg"
  city_meta_csv:        "Z:/ek559/DeathStar/clean_data/city_meta.csv"
  city_cz_xwalk_csv:    "Z:/ek559/DeathStar/clean_data/city_cz_xwalk.csv"
  city_zcta_xwalk_csv:  "Z:/ek559/DeathStar/clean_data/city_zcta_xwalk.csv"
  overlap_report_csv:   "Z:/ek559/DeathStar/intermediate_data/city_shapefiles/overlap_diagnostics.csv"
```

### 3.2 Canonical city schema

Every vintage normalizes to exactly this, so no downstream code branches on
year:

```
city_geoid (str)       city_name (str)        vintage_year (int)
lsad (str)             aland_m2 (int64)       awater_m2 (int64)
area_km2 (float)       n_parts (int)
centroid_lon (float)   centroid_lat (float)   geometry
```

Column selection must be explicit, not pattern-matched (§1.2):

```python
SUFFIX = "10" if year == 2010 else ""
ren = {f"GEOID{SUFFIX}": "city_geoid", f"NAME{SUFFIX}": "city_name",
       f"LSAD{SUFFIX}": "lsad", f"ALAND{SUFFIX}": "aland_m2",
       f"AWATER{SUFFIX}": "awater_m2"}
gdf = gdf.rename(columns=ren)[list(ren.values()) + ["geometry"]]
```

Taking `[c for c in cols if c.startswith("GEOID")][0]` would grab `GEOIDFQ` in
2023+ depending on column order. Do not do it.

---

## 4. Deliverables

| File | Rows | What it is |
|---|---|---|
| `intermediate_data/city_shapefiles/tx_city_boundaries.gpkg` | **48** | 3 cities × 16 vintage-years (2010–2025), canonical schema §3.2, stored in EPSG:4269 |
| `clean_data/city_meta.csv` | **48** | The gpkg's attribute table, no geometry — the area trajectory per city-year |
| `clean_data/city_cz_xwalk.csv` | **51** | city analysis-year × CZ, one row per included CZ (§1.5: exactly one each) |
| `clean_data/city_zcta_xwalk.csv` | **~3,600** | city analysis-year × ZCTA, one row per included ZCTA |
| `intermediate_data/city_shapefiles/overlap_diagnostics.csv` | ~51 | Per city-year QA summary (§6.4) |

The two crosswalks share a column contract:

```
city_geoid, city_name, analysis_year, vintage_year, carried_forward,
<unit_id>, <unit_name>,
int_area_km2, city_area_km2, unit_area_km2,
pct_of_city_area, pct_of_unit_area, in_city
```

where `<unit_id>/<unit_name>` is `cz_id`/`cz_name` for the CZ crosswalk and
`zcta5`/`zcta_vintage` for the ZCTA crosswalk.

`analysis_year` spans 2010–2026; `vintage_year` equals it except for 2026,
where it is 2025 with `carried_forward = True` (§5.3).

`in_city` is the boolean `>0` flag. Every emitted row has `in_city = True`
under the default `min_intersection_m2: 0.0`; the column exists so a stricter
threshold can be applied in place later without re-running the overlay.

**Storing both share directions is not optional.** `pct_of_unit_area` is what
lets a later analyst re-cut the treated set at 1% or 5% (§1.6);
`pct_of_city_area` is what lets them check the city is fully covered (§1.7).
Neither is recoverable from the other.

---

## 5. Step 30 — Download and normalize city boundaries (`30_get_city_boundaries.py`)

Model the header, config loading, and print style on `11_get_zctas.py`.

### 5.1 Download loop

For `year` in 2010…2025: pick `url_template_2010` if `year == 2010` else
`url_template`, download to `cache_dir/tl_{year}_48_place.zip`, and **skip if a
valid cached copy exists** — valid meaning openable by geopandas *and*
containing all three target GEOIDs, not merely present on disk.
`PLAN_zcta_panel.md` §3.2 records a real incident in this project where stub
files poisoned every re-run.

Read with `gpd.read_file(f"zip://{path}")` — no manual unzip needed. Sleep 1 s
between requests. This is 16 requests against a public Census endpoint, so no
concurrency and no backoff ladder is warranted.

### 5.2 Per-vintage processing

1. Normalize columns per §3.2.
2. Subset to the three `targets` GEOIDs. **Assert exactly 3 rows.** A missing
   city means a GEOID change or a bad download — stop and report.
3. Overwrite `city_name` from the config `targets` mapping. TIGER's `NAME` is
   `"San Antonio"` in every sampled vintage, but pinning it from config
   guarantees a stable join key regardless of vintage-to-vintage text changes.
4. `geometry = geometry.make_valid()`. TIGER place polygons can carry
   self-intersections that make `overlay` throw or silently drop parts.
5. Dissolve by `city_geoid`. This is a no-op for these three cities but
   guarantees one row per city even if a vintage ships split features.
6. Compute in EPSG:3083: `area_km2`, `n_parts`; centroid reprojected to
   EPSG:4326 for `centroid_lon`/`centroid_lat` — the exact idiom at
   `11_get_zctas.py:169-171`.
7. Set `vintage_year = year`.

Concatenate all years, store the layer in **EPSG:4269** (matching the ZCTA
layers on disk), write the gpkg, and write `city_meta.csv` as the same table
minus geometry.

### 5.3 The 2026 carry-forward

Do **not** add a 17th vintage row to the gpkg. It holds 48 rows for 2010–2025.
The boundary object is a 2025 measurement, and duplicating it under a 2026
label would let a later reader believe a 2026 BAS vintage was observed.

Instead, step 31 iterates over **analysis years 2010…2026**, mapping each to
the vintage to use:

```python
vintage_for = lambda y: min(y, cfg["cities"]["end_year"])   # 2026 -> 2025
```

and sets `carried_forward = (analysis_year != vintage_year)` on the crosswalk
rows.

---

## 6. Step 31 — Assign CZ and ZCTA (`31_assign_city_geographies.py`)

One script, two crosswalks. The overlay logic is identical and duplicating it
across two scripts would let the outputs drift apart.

### 6.1 The shared overlay routine

```python
def overlap(city_gdf, unit_gdf, min_m2):
    """Areal intersection of city-years with a unit layer.
    Both inputs must already be in EPSG:3083."""
    ov = gpd.overlay(city_gdf, unit_gdf, how="intersection", keep_geom_type=True)
    ov["int_area_m2"] = ov.geometry.area
    ov = ov[ov["int_area_m2"] > min_m2].copy()
    ov["int_area_km2"]     = ov["int_area_m2"] / 1e6
    ov["pct_of_city_area"] = 100 * ov["int_area_m2"] / ov["city_area_m2"]
    ov["pct_of_unit_area"] = 100 * ov["int_area_m2"] / ov["unit_area_m2"]
    ov["in_city"] = True
    return ov
```

`keep_geom_type=True` is **required**. Without it, a city that shares an edge
with a unit boundary produces `LineString` and `Point` intersection pieces
whose `.area` is `0.0`; whether those survive the `>0` test then depends on
floating-point noise rather than on geography.

Recompute `city_area_m2` and `unit_area_m2` from the **projected geometry** in
the same call. Do not reuse the `area_km2` column already stored in the
ZCTA/CZ gpkgs — recomputing keeps a single provenance and surfaces a CRS
mistake immediately.

### 6.2 CZ crosswalk

Load the CZ gpkg (EPSG:4326 → reproject to 3083) and rename `CZName` →
`cz_name` (§1.4 gotcha 1). Overlay against all 51 city analysis-years. Emit
`city_cz_xwalk.csv`.

Per §1.5 this must produce **exactly one row per city analysis-year** with
`pct_of_city_area` ≈ 100. If any city-year yields two or more CZs, or a
`pct_of_city_area` below 99.9, something is wrong with the CRS handling or the
CZ layer — stop and report rather than emitting it.

### 6.3 ZCTA crosswalk — era matching is mandatory

```python
era_for = lambda y: "zcta510" if y <= 2019 else "zcta520"
```

Group city-years by era, load that era's gpkg once (EPSG:4269 → 3083), and
overlay only the city-years in that era. Crossing a 2015 city boundary against
`zcta520` would produce a crosswalk describing a ZCTA delineation that did not
exist in 2015.

Carry `zcta_vintage` through to the output so every row states which
delineation it came from.

### 6.4 The `>0` rule and the artifact guard

`min_intersection_m2` defaults to `0.0`, which is the rule as specified: any
strictly positive intersection area includes the unit.

You must **not** silently raise this default. But you must report what it
admits. Print, and write to `overlap_diagnostics.csv`, the count of included
ZCTAs per city-year falling in each band of `pct_of_unit_area`:

```
(0, 0.01%]   (0.01%, 0.1%]   (0.1%, 1%]   (1%, 5%]   (5%, 50%]   (50%, 100%]
```

Per §1.6 the first band is non-empty — Dallas 2010 has a 0.00011% overlap. If
the first two bands together exceed 15% of a city-year's included ZCTAs, print
a warning naming that city-year. That is a signal worth the user seeing, not an
error, and the run must continue.

Also record per city-year: `n_zctas`, `sum(int_area_km2)`, `city_area_km2`,
and the coverage ratio used by §7 check 5.

### 6.5 Sort and dtypes

Sort by `city_geoid`, `analysis_year`, then `pct_of_unit_area` descending.

`zcta5`, `cz_id`, and `city_geoid` are **strings** — write them as such.
Commit `e5a1f5c` in this repo fixed a bug caused by exactly this dtype slipping
to int; a zero-padded ZCTA read back as an int loses its leading zero and will
never rejoin the panel.

---

## 7. Step 32 — Validate (`32_validate_city_geographies.py`)

Use `14_validate_zcta_panel.py`'s `check(name, condition, detail)` idiom and
exit non-zero on any failure.

1. **Boundary shape** — `tx_city_boundaries.gpkg` has exactly 48 rows; 16
   distinct `vintage_year` values 2010–2025; exactly 3 rows per year; the GEOID
   set is `{4805000, 4819000, 4865000}` in every year.
2. **Area trajectory** — reproduce §1.3 to within 0.01 km² for the eight
   sampled years. This is the single strongest check that CRS handling, the
   2010 suffix rename, and `make_valid` all behaved. **If Austin 2010 is not
   790.108 km², stop — everything downstream is wrong.**
3. **Monotone sanity** — flag (do not fail) any year-over-year area change
   exceeding ±10%; none is expected. Per §1.3, also report Dallas's total
   drift so the −0.57% goes on the record as measurement noise rather than
   disannexation.
4. **CZ crosswalk degeneracy** — exactly one CZ per city analysis-year;
   `pct_of_city_area > 99.9` on every row; each city's `cz_id` is constant
   across all years and equals `482` / `423` / `480` for Austin / Dallas /
   San Antonio.
5. **ZCTA city-area coverage** — for each city-year,
   `sum(int_area_km2) / city_area_km2 >= 0.98`. Per §1.7, 100% is *not*
   expected (Dallas 2010 measures 98.97%); a threshold of 1.0 would fail
   spuriously.
6. **ZCTA membership** — every `zcta5` in the crosswalk exists in
   `clean_data/zcta_meta.csv` for the matching `zcta_vintage`. This is the
   check that guarantees the crosswalk can actually join the ZCTA panel.
7. **Cross-check CZ against ZCTA** — for each city-year, take the modal
   `cz_id` among its included ZCTAs (weighted by `int_area_km2`, using
   `zcta_meta.cz_id`) and require it to equal the `cz_id` from the CZ
   crosswalk. Two independent routes to the same answer. Separately **report,
   do not assert,** the share of included ZCTAs assigned to a *different* CZ —
   those are edge ZCTAs extending beyond the metro, and a nonzero share is
   expected.
8. **No duplicates** — `(city_geoid, analysis_year, cz_id)` and
   `(city_geoid, analysis_year, zcta5)` are both unique.
9. **Spot check** — print Austin's included ZCTA count and city area for 2010,
   2017, and 2025, and confirm the count moves in the same direction as the
   area (53 → … → 54 per §1.6; area 790 → 848 → 859 km²). Also print the five
   largest-share ZCTAs for each city in 2025 and eyeball them: Austin should be
   dominated by `787xx`, Dallas by `752xx`, San Antonio by `782xx`. A `77xxx`
   (Houston) ZCTA in the Austin set means the era or CRS handling is broken.

---

## 8. Cost

| Step | Work | Time | Disk |
|---|---|---|---|
| 30 download + normalize | 16 HTTP requests, 16 shapefile reads | ~3–6 min | +130 MB cache, +2 MB gpkg |
| 31 assign | 51 city-years × 2 overlays over ≤1,989 polygons | ~1–2 min | +1 MB |
| 32 validate | re-reads the above | < 1 min | — |
| **Total** | | **~5–10 min** | **~135 MB** |

Z: has 265 GB free. This is **below both `.claude/CLAUDE.md` cost gates** (the
10-minute and large-export thresholds), so run it without a separate approval
round and report results when done.

The `cache_dir` zips are retained so the pipeline is re-runnable offline. Note
in the run log that deleting `_raw_place/` reclaims 130 MB and costs only the
re-download.

---

## 9. Execution order

```bash
cd Z:/ek559/DeathStar/DeathStar/prism
PY="Z:/ek559/nys_algal_bloom/NYS algal bloom/code2/Scripts/python.exe"

"$PY" 30_get_city_boundaries.py        # ~5 min
"$PY" 31_assign_city_geographies.py    # ~2 min
"$PY" 32_validate_city_geographies.py  # <1 min
```

No `run_*.sh` wrapper. Three fast, non-resumable steps do not need one, and
adding a shell script to this directory right now would collide with the
concurrent refactor's edits to `run_zcta_pipeline.sh` (§2.1).

Scripts go in `DeathStar/prism/` rather than `DeathStar/build/` because every
other geography script in this project (`02_get_commuting_zones.py`,
`02b_get_counties.py`, `11_get_zctas.py`) lives there and this one reads the
same `config.yaml`.

---

## 10. Rules for the implementing model

1. **Do not touch `raw_data/`.** Outputs go to
   `intermediate_data/city_shapefiles/` and `clean_data/`.
2. **Do not modify any existing script or any existing `config.yaml` key**
   (§2.1, §2.2). Append the §3.1 block only.
3. **Do not `git add -A` / `git commit -a`.** Another session's unfinished
   refactor is in the working tree. Stage only your new files, by path, and ask
   the user before committing.
4. **Do not re-run `11_get_zctas.py` or `02_get_commuting_zones.py`** (§2.3).
5. **Do not overwrite anything already in `clean_data/`.** All outputs are new
   filenames; if any already exists, stop and ask (`.claude/CLAUDE.md`).
6. **Reproject to EPSG:3083 before every area or overlay call** (§1.4). The
   three input layers arrive in two different geographic CRSs.
7. **Select the GEOID column explicitly** (§1.2, §3.2). `GEOIDFQ` will bite you.
8. **Keep `zcta5`, `cz_id`, `city_geoid` as strings** (§6.5).
9. **Store both share directions on every row** (§4). This is what makes the
   `>0` choice revisitable without a re-run.
10. **Every script gets the standard header block** (Script / Purpose / Inputs /
    Outputs / Author / Date), `snake_case` naming, and a timestamped log in
    `logs/` named `step30_*`, `step31_*`, `step32_*`.
11. **Run validation check 2 (the area trajectory) first when debugging.** It
    localizes almost every plausible failure in this pipeline to a single step.
12. If a verified fact in §1 turns out to be wrong at runtime, **stop and report
    it** rather than working around it silently.

---

## 11. Open questions for the user — raise these on delivery, do not resolve them yourself

1. **The CZ grain is probably unusable for this design (§1.5).** Each city is
   2.9–4.1% of its CZ's area, and the mapping never changes over 2010–2026. A
   CZ-level `city_ord` would treat a unit that is ~96% untreated, biasing any
   DiD estimate toward zero. The ZCTA crosswalk is the grain that can actually
   separate treated from untreated area, and the ZCTA panel already exists.
   Flag this explicitly rather than shipping the CZ crosswalk as if it were fit
   for treatment assignment.

2. **The `>0` ZCTA rule admits ~40 m² slivers (§1.6).** Moving to `>1%` changes
   Dallas from 89 ZCTAs to 66. The crosswalk stores the shares so this is a
   one-line filter later, but the user should know the number is
   threshold-sensitive before it goes into a regression.

3. **Population weighting is not implemented and may be what is actually
   wanted.** Areal share treats an empty annexed pasture the same as a dense
   downtown block. If treatment intensity should reflect exposed workers, the
   crosswalk needs a population- or employment-weighted share — Census
   block-level apportionment, or the BLS QCEW data already in
   `raw_data/bls_data/`. Out of scope here; ask.

4. **San Antonio's ordinance is not documented in this repo.**
   `DeathStar/.claude/CLAUDE.md` records only Austin 2010 and Dallas 2015. A
   treatment indicator cannot be built for San Antonio without its effective
   date, and `.claude/CLAUDE.md` should be updated once it is known.

5. **Limited-purpose annexation.** San Antonio's 8.1% jump between 2017 and
   2020 (§1.3) coincides with a period of large limited-purpose annexations.
   TIGER's place polygon does not distinguish full-purpose from limited-purpose
   jurisdiction, and a city ordinance may bind only in full-purpose territory.
   If that distinction matters legally, the city annexation-ordinance layers
   (`data.sanantonio.gov/dataset/annexation-ordinances`,
   `data.austintexas.gov/City-Government/Annexation-History/mbvh-ma49`) carry it
   and TIGER does not.
