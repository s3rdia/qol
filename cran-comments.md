# Resubmission qol 1.3.8
Last CRAN release was on 12.12.2026.

### New functions

* `qol_tjoat()`: Opens browser and goes to the Github learning material page.

### New functionality

* `summarise_plus()`: Now accepts variable vectors for `class` and `values` parameters.
* `load_file_multi()`: New parameter `reverse` reads in the provided files in reverse order. A `keep_list` assigned per file is reversed as well.
* `monitor_start()`, `monitor_end()`, `monitor_next()`: New `monitor` parameter decides whether to keep track of time stamps or to skip them.
* `export_data()`, `export_multi()`: New `header` parameter can add a single character steing or a multiline header on top of CSV or TXT files.
* `excel_output_style()`: New parameter `conditional_formatting` colors table values by rule (exact values, vectors, comparisons like `<=25`, or `between:x,y` bounds) in the same regions as the heatmap.

### Changed functionality

* `discrete_format()`: If the `.copy` keyword is used in combination with the `as_character` parameter then values ​​that are shorter than the maximum number of digits are padded with zeros.

## Fixed

* `summarise_plus()`, `any_table()`: When a named statistics list was passed, the statistic names leaked into the value variables, so the output columns were named after the statistics instead of the variables. This is fixed now.
* `compute.()`: In a do over loop, character vector entries which can't be resolved to a variable or an object are now treated as plain text instead of being turned into an invalid variable name.

## Optimization

* `summarise_plus()`: The `mean` `statistics` now uses the shortcut route by pre-aggregating their additive components (`sum` and `freq`, or a per-variable valid-weight denominator for weighted means) and reducing them again on the smaller formatted table. The `min` and `max` `statistics` now also use the shortcut route. This gives a massive speed boost and reduces memory allocation to a minimum especially when using multilabel formats.
* Message system: Plain text messages without bracket placeholders now skip the formatting/substitution work, message token handling no longer recomputes the call stack, and suppression checks are lighter. This reduces overhead and memory allocation when many messages are produced.
* `monitor_start()`, `monitor_end()`, `monitor_next()`: Time stamps are now only produced if the new `monitor` parameter is set to TRUE.

### Additionally

* Added link to `The Jack Of All tRades` to the starting message and also to the README.
* Added link to `The Jack Of All tRades` to the DESCRIPTION file.


## R CMD check results

0 errors | 0 warnings | 0 note
