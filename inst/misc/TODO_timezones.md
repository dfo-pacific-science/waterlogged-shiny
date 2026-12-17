# TODO: Time zone handling

Status as of 2026-12-17. Neither the `waterlogged` package nor the Shiny app
treats time zones. Every timestamp is parsed and labelled `UTC` regardless of
the logger header, and wall-clock times are carried through unchanged. This is
intentional (loggers are left in Pacific Standard Time year-round, and forcing
UTC prevents R from applying DST shifts) but the result is fragile and the
exported data is mislabelled.

## Current behaviour

- [ ] **Parsing is always UTC.** `parse_dt()` (`waterlogged/R/utils.R`) and
      `.parse_timestamp()` (`waterlogged-shiny/global.R`) hard-code `tz = "UTC"`.
- [ ] **Shiny never passes a zone.** All `bind_logger_files()` calls in
      `R/module_nav_*.R` omit `timestamp_timezone`, so the package default (UTC)
      applies to every upload.
- [ ] **HOBO header zone is read then ignored.** `extract_alldata_from_file()`
      captures `"GMT-07:00"` into a `timezone` column. `bind_logger_files()`
      normalises it into `tz_str` at `waterlogged/R/bind_logger_files.R:145`,
      never uses it, and drops the column at line 444.
- [ ] **No conversions anywhere.** Zero calls to `lubridate::with_tz()` or
      `force_tz()` in either repo.
- [ ] **Exports carry no zone.** `write_clean_data()` formats with `tz = "UTC"`,
      so the CSV shows wall-clock time labelled as UTC when it is really PST.

## Risks

- Files with different header offsets (e.g. GMT-07:00 and GMT-08:00) bind
  silently with a one-hour misalignment and no warning.
- Barometric compensation (water level, DO) joins on timestamp; a zone mismatch
  between baro and site loggers shifts the whole correction. Only defence today
  is help text on the Convert tab and the sub-interval offset detector in
  `add_nearest_baro()`, which does not catch whole-hour zone differences.
- Downstream users who trust the "UTC" label will be off by the logger offset.
- `normalize_tz()` does not recognise Windows zone names (test suite warns on
  "British Columbia Standard Time"). Only Olson names, `GMT+/-HH:MM`, and a few
  Pacific aliases are handled.

## Proposed fixes

### Package (`waterlogged`)

- [ ] In `bind_logger_files()`, parse each file's timestamps using its own
      header zone (`tz_str`), then `force_tz()`/`with_tz()` to a single project
      zone given by `timestamp_timezone`. Decide: keep wall-clock (`force_tz`)
      or convert instants (`with_tz`). Current intent is wall-clock, fixed
      offset, no DST (e.g. `Etc/GMT+8` for PST year-round).
- [ ] Warn (or stop) when files within one bind call have different header
      zones.
- [ ] Extend `normalize_tz()` to handle Windows display names and `GMT-7` /
      `UTC-07:00` variants.
- [ ] Keep a `timezone` (or `utc_offset`) column through to the bound output,
      or record it in the QA/QC log, so provenance is not lost.
- [ ] `write_clean_data()`: write the zone/offset into the output (column or
      ISO 8601 offset suffix) instead of a bare `UTC`-formatted string.
- [ ] `add_nearest_baro()`: before joining, check that site and baro series
      share a zone/offset and warn on mismatch.
- [ ] Add tests: mixed-offset bind warns; header-zone parse round-trips;
      Windows zone name normalises.

### Shiny app (`waterlogged-shiny`)

- [ ] Add a project time zone selector on each Import Data tab (default: fixed
      PST, `Etc/GMT+8`) and pass it as `timestamp_timezone` to
      `bind_logger_files()`.
- [ ] Surface the header zone(s) detected in uploaded files in the file summary
      table, and show a warning banner when they differ.
- [ ] Make `.parse_timestamp()` in `global.R` take the selected zone instead of
      hard-coding UTC, and use it for metadata deploy/remove and trim pickers so
      they stay comparable to the data.
- [ ] State the zone on plots (axis title or subtitle) and in export file
      metadata.
- [ ] Update the HOBOware export modal and vignette text to tell users to export
      with a fixed-offset zone and not to mix zones across files.
