# Changelog

## qol 1.3.8 - DEVELOPMENT

#### New functions

- [`qol_tjoat()`](https://s3rdia.github.io/qol/reference/qol_tjoat.md):
  Opens browser and goes to the Github learning material page.
  (16.12.2026)

#### New functionality

- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  Now accepts variable vectors for `class` and `values` parameters.
  (16.12.2026)
- [`load_file_multi()`](https://s3rdia.github.io/qol/reference/save_load.md):
  New parameter `reverse` reads in the provided files in reverse order.
  A `keep_list` assigned per file is reversed as well. (17.12.2026)
- [`monitor_start()`](https://s3rdia.github.io/qol/reference/monitor.md),
  [`monitor_end()`](https://s3rdia.github.io/qol/reference/monitor.md),
  [`monitor_next()`](https://s3rdia.github.io/qol/reference/monitor.md):
  New `monitor` parameter decides whether to keep track of time stamps
  or to skip them. (18.12.2026)
- [`export_data()`](https://s3rdia.github.io/qol/reference/import_export.md),
  [`export_multi()`](https://s3rdia.github.io/qol/reference/import_export.md):
  New `header` parameter can add a single character steing or a
  multiline header on top of CSV or TXT files. (20.12.2026)
- [`excel_output_style()`](https://s3rdia.github.io/qol/reference/excel_output_style.md):
  New parameter `conditional_formatting` colors table values by rule
  (exact values, vectors, comparisons like `<=25`, or `between:x,y`
  bounds) in the same regions as the heatmap. (25.12.2026)

#### Changed functionality

- [`discrete_format()`](https://s3rdia.github.io/qol/reference/formats.md):
  If the `.copy` keyword is used in combination with the `as_character`
  parameter then values ​​that are shorter than the maximum number of
  digits are padded with zeros. (20.12.2026)

### Fixed

- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md),
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  When a named statistics list was passed, the statistic names leaked
  into the value variables, so the output columns were named after the
  statistics instead of the variables. This is fixed now. (17.12.2026)
- [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md): In
  a do over loop, character vector entries which can’t be resolved to a
  variable or an object are now treated as plain text instead of being
  turned into an invalid variable name. (17.12.2026)

### Optimization

- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  The `mean` `statistics` now uses the shortcut route by pre-aggregating
  their additive components (`sum` and `freq`, or a per-variable
  valid-weight denominator for weighted means) and reducing them again
  on the smaller formatted table. The `min` and `max` `statistics` now
  also use the shortcut route. This gives a massive speed boost and
  reduces memory allocation to a minimum especially when using
  multilabel formats. (17.12.2026)
- Message system: Plain text messages without bracket placeholders now
  skip the formatting/substitution work, message token handling no
  longer recomputes the call stack, and suppression checks are lighter.
  This reduces overhead and memory allocation when many messages are
  produced. (18.12.2026)
- [`monitor_start()`](https://s3rdia.github.io/qol/reference/monitor.md),
  [`monitor_end()`](https://s3rdia.github.io/qol/reference/monitor.md),
  [`monitor_next()`](https://s3rdia.github.io/qol/reference/monitor.md):
  Time stamps are now only produced if the new `monitor` parameter is
  set to TRUE. (18.12.2026)

#### Additionally

- Added link to `The Jack Of All tRades` to the starting message and
  also to the README. (16.12.2026)
- Added link to `The Jack Of All tRades` to the DESCRIPTION file.
  (17.12.2026)

## qol 1.3.7

CRAN release: 2026-12-12

CRAN release on 12.12.2026

#### New functionality

- [`combine_into_workbook()`](https://s3rdia.github.io/qol/reference/combine_into_workbook.md),
  [`create_table_of_contents()`](https://s3rdia.github.io/qol/reference/create_table_of_contents.md):
  Are now able to set different colors for the subheader fonts.
  (07.11.2026)
- [`sub_string()`](https://s3rdia.github.io/qol/reference/sub_string.md):
  New parameters `include_from` and `include_to` control whether the
  text to find entered in `from` and `to` is included in the substring
  or not. (15.11.2026)
- [`sub_string()`](https://s3rdia.github.io/qol/reference/sub_string.md):
  New parameter `search_from_end` looks up the text to find entered in
  `from` and `to` from the end instead of the front to find last
  occurences. (15.11.2026)
- [`sub_string()`](https://s3rdia.github.io/qol/reference/sub_string.md):
  `from` and `to` now accept numeric vectors to enable individual
  positions. (15.11.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`ifelse_multi()`](https://s3rdia.github.io/qol/reference/ifelse_multi.md),
  [`where.()`](https://s3rdia.github.io/qol/reference/where..md),
  [`do_if()`](https://s3rdia.github.io/qol/reference/do_if.md),
  [`split_by()`](https://s3rdia.github.io/qol/reference/split_by.md): In
  the SAS like writing style it is now possible to negate conditions
  with the keyword `not` like `not (age < 18)`. (17.11.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  `var_labels` parameter now converts macro variables passed as
  character for the list names. In
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md)
  additionally for the `stat_labels`. (17.11.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md),
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md):
  Macro variables can now be used as variable names, if specific
  statistics per variable were passed into the `statistics` parameter.
  (17.11.2026)
- [`rename_multi()`](https://s3rdia.github.io/qol/reference/rename_multi.md):
  Macro variables can now be used in both the old and the new variable
  names. (25.11.2026)
- [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md):
  Macro variables can now be used in the names of newly created
  variables. (25.11.2026)
- [`multi_join()`](https://s3rdia.github.io/qol/reference/multi_join.md):
  Unquoted variables in the `on` parameter can now refer to parameters
  of an enclosing custom function. (25.11.2026)
- [`rename_multi()`](https://s3rdia.github.io/qol/reference/rename_multi.md):
  New `copy` parameter adds renamed copies of the old variables instead
  of renaming the originals. (30.11.2026)
- [`discrete_format()`](https://s3rdia.github.io/qol/reference/formats.md):
  New `.copy` keyword adds provided values as labels. (30.11.2026)
- [`discrete_format()`](https://s3rdia.github.io/qol/reference/formats.md),
  [`interval_format()`](https://s3rdia.github.io/qol/reference/formats.md):
  New `.total` keyword includes all values of the variable the format is
  applied to. In
  [`interval_format()`](https://s3rdia.github.io/qol/reference/formats.md)
  it behaves like `c("low", "high")`, in
  [`discrete_format()`](https://s3rdia.github.io/qol/reference/formats.md)
  it is resolved to the unique values of the variable when the format is
  applied. (30.11.2026)
- [`excel_output_style()`](https://s3rdia.github.io/qol/reference/excel_output_style.md):
  New parameter `heatmap_region` controls whether the
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md)
  heatmap is scaled across the whole table, per statistic block, per
  column, per row or per block of the first row variable. (03.12.2026)
- [`ifelse_multi()`](https://s3rdia.github.io/qol/reference/ifelse_multi.md):
  The assignments can now also be calculations and not just plain values
  or variables. (06.12.2026)
- [`load_file()`](https://s3rdia.github.io/qol/reference/save_load.md),
  [`save_file()`](https://s3rdia.github.io/qol/reference/save_load.md):
  The `keep` and `keep_list` parameters now support the same range
  writing styles as
  [`keep()`](https://s3rdia.github.io/qol/reference/keep_dropp.md) and
  [`dropp()`](https://s3rdia.github.io/qol/reference/keep_dropp.md),
  e.g. colon ranges (`age:education`) and hyphen pattern ranges
  (`age1-age3`). (06.12.2026)
- [`mark_case()`](https://s3rdia.github.io/qol/reference/retain.md): New
  `sort` parameter uses all provided `by` variables to form the group
  instead of only the last one. (06.12.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  The variable names created via the `compute` parameter can now be used
  as statistic names in the `statistics` parameter, so the computed
  variables can be sorted in a specific order,
  e.g. `statistics = c("myvar_max", "sum", "another_var_pct", "freq")`.
  (12.12.2026)

#### Changed functionality

- [`excel_output_style()`](https://s3rdia.github.io/qol/reference/excel_output_style.md):
  Reduced all font sizes which were 10 to 9 to. (04.11.2026)
- [`discrete_format()`](https://s3rdia.github.io/qol/reference/formats.md):
  The keyword `other` is now called `.other` and is resolved when the
  format is applied. (02.12.2026)
- [`running_number()`](https://s3rdia.github.io/qol/reference/retain.md),
  [`mark_case()`](https://s3rdia.github.io/qol/reference/retain.md),
  [`retain_value()`](https://s3rdia.github.io/qol/reference/retain.md):
  These functions no longer reorder the provided data frame.
  [`running_number()`](https://s3rdia.github.io/qol/reference/retain.md)
  and [`mark_case()`](https://s3rdia.github.io/qol/reference/retain.md)
  generate the groups without creating a sorted copy. (10.12.2026)
- [`multi_join()`](https://s3rdia.github.io/qol/reference/multi_join.md):
  NA values in join key variables are now sorted to the end.
  (12.12.2026)

#### Fixed

- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  The default `pct_group` now ignores the internal pseudo column
  variable. With an empty `columns` parameter the percentages are
  computed within the last real variable instead of every row adding up
  to 100 %. (29.10.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md),
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  The note about missing values being dropped for percentile
  calculations is now only printed once per value variable instead of
  once per computed statistic and variable combination. (29.10.2026)
- [`retain_stat()`](https://s3rdia.github.io/qol/reference/retain.md):
  Should now work within
  [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md)
  when using multiple `by` variables. (30.10.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Doesn’t error anymore when using the keywords `row_pct` and `col_pct`
  on their own in the `pct_group` parameter. (02.11.2026)
- [`set_labels()`](https://s3rdia.github.io/qol/reference/style_options.md):
  When entering NULL the function put out an error instead of resetting
  the labels. This is fixed now. (04.11.2026)
- [`combine_into_workbook()`](https://s3rdia.github.io/qol/reference/combine_into_workbook.md):
  When the `print_miss` parameter is used in one of the tables the
  respective first sheet of this table series is now used to clone the
  style from instead of the first sheet of the whole workbook.
  (05.11.2026)
- [`combine_into_workbook()`](https://s3rdia.github.io/qol/reference/combine_into_workbook.md):
  Individual table styles are now fully applied to the respective
  sheets. (05.11.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Formatted variables in the column header now have their expressions
  displayed in order of the format even if an expression is missing at
  the time of the table pivoting. (07.11.2026)
- [`export_multi()`](https://s3rdia.github.io/qol/reference/import_export.md):
  When passing a plain list without storing it into an object first,
  then now a generic filename is set instead of the function erroring.
  (07.11.2026)
- [`create_table_of_contents()`](https://s3rdia.github.io/qol/reference/create_table_of_contents.md):
  Empty titles caused the table of contents page to have a small column
  width for the title column. This is fixed now. (07.11.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  When a list with specific statistics per variable were passed into the
  `statistics` parameter, the variable names were always converted into
  lower case names. This could lead to variable names not found in the
  data frame, if they are not written in all lower case. Now they are
  kept as they are passed. (17.11.2026)
- [`discrete_format()`](https://s3rdia.github.io/qol/reference/formats.md):
  When the `other` keyword was used, numbers stored as texts were always
  converted into numeric values. Now they are kept as character, if
  `as_character` is TRUE. (17.11.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md),
  [`retain_value()`](https://s3rdia.github.io/qol/reference/retain.md):
  There seems to be a rare edge case bug happening when an unknown
  encoding of a character variable is passed to collapse grouping.
  Problem is, the bug isn’t reproducable reliable. So now there is an
  utf8 conversion happeinging before grouping to guarantee that there is
  always a known encodig. (17.11.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  In case value variables with a statistics extension are passed then
  they now don’t receive a second extension anymore, which broke the
  column header. (04.11.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md): In
  a do-over-loop situation the conditions printed in the console
  displayed the vector names instead of the vector elements. This is
  fixed now. (25.11.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  If variables in not pre summed datasets already had statistic
  extensions in their variable names, the column order was corrupted.
  This is fixed now. (25.11.2026)
- Argument conversion: Unevaluated function parameters are now inspected
  without forcing promises, preventing promise evaluation warnings.
  (25.11.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  `var_labels` no longer overwrite value expressions when a variable
  name is identical to a value expression. (30.11.2026)
- Argument conversion: General call expressions like `vekMerkmale[[i]]`
  passed to a custom wrapper function inside a loop are now evaluated to
  their actual values instead of being converted to their tokens.
  (01.12.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`where.()`](https://s3rdia.github.io/qol/reference/where..md):
  External variables are now also resolved in enclosing environments, so
  conditions using variables defined outside the calling frame work
  inside custom functions. (02.12.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md): Using
  the `delete` keyword no longer removes observations where the
  condition evaluates to NA. (02.12.2026)
- [`save_file_multi()`](https://s3rdia.github.io/qol/reference/save_load.md),
  [`load_file_multi()`](https://s3rdia.github.io/qol/reference/save_load.md):
  `keep_list` now also accepts a vector or a list of vectors stored in
  an object. (03.12.2026)
- [`macro()`](https://s3rdia.github.io/qol/reference/macro.md),
  [`apply_macro()`](https://s3rdia.github.io/qol/reference/macro.md):
  Macro variables passed through wrapper function arguments are now also
  resolved inside
  [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md).
  (04.12.2026)
- [`recode.()`](https://s3rdia.github.io/qol/reference/recode.md),
  [`recode_multi()`](https://s3rdia.github.io/qol/reference/recode.md):
  Variable names can now be passed through parameters of an enclosing
  custom function. This also works when
  [`recode.()`](https://s3rdia.github.io/qol/reference/recode.md) is
  used inside
  [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md).
  (04.12.2026)
- [`save_file()`](https://s3rdia.github.io/qol/reference/save_load.md),
  [`load_file()`](https://s3rdia.github.io/qol/reference/save_load.md):
  Unquoted variable names in the `keep` parameter are now resolved
  correctly instead of erroring. (06.12.2026)
- [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md):
  Variables created in one assignment are now also visible to qol
  functions used in later assignments of the same call,
  e.g. `compute.(BMI = ..., BMI_mean = retain_stat(BMI, statistics = "mean"))`.
  Before, these functions received a stale copy of the data frame and
  the new variable was reported as missing. (07.12.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  When no `values` were provided but a `weight` variable was, only the
  unweighted frequency was returned. Now weighted and unweighted
  frequencies are computed. (09.12.2026)
- [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md): In
  a do over loop, vectors of length 1 are now treated as fixed values
  instead of aborting because of unequal lengths. (09.12.2026)
- [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md):
  The pivoted columns are now put into the user provided order even if a
  category is missing in the first preserve group. Before, they were
  ordered by their first appearance. (09.12.2026)
- [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md):
  Notes, warnings and errors from qol functions used inside
  [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md) are
  now displayed. Before, they were suppressed, so failing calls could
  look like they ran without an error. (09.12.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md),
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md):
  Variables provided more than once in a `statistics` list are now
  deduplicated beforehand, so they no longer trigger a “variables are
  provided more than once” warning. (12.12.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Variables with underscores in their names passed into a `statistics`
  list are no longer silently dropped. (12.12.2026)
- [`combine_into_workbook()`](https://s3rdia.github.io/qol/reference/combine_into_workbook.md):
  Table of contents sheet wasn’t selected in older versions of
  `openxlsx2`. This is fixed now. (12.12.2026)

#### Optimization

- [`remove_blanks()`](https://s3rdia.github.io/qol/reference/remove_blanks.md):
  Blank removal is now only performed on the unique values which are
  matched back afterwards. (13.11.2026)
- [`concat()`](https://s3rdia.github.io/qol/reference/concat.md): Now
  using a lookup table to determine the paddings instead of building
  them per observation. (13.11.2026)
- [`running_number()`](https://s3rdia.github.io/qol/reference/retain.md),
  [`mark_case()`](https://s3rdia.github.io/qol/reference/retain.md),
  [`retain_value()`](https://s3rdia.github.io/qol/reference/retain.md):
  Groups are now computed directly with
  [`collapse::GRP()`](https://fastverse.org/collapse/reference/GRP.html)
  group ids and
  [`data.table::rowid()`](https://rdrr.io/pkg/data.table/man/rowid.html)
  instead of sorting a copy of the data frame. This removes the
  sorted-copy allocation and speeds up the `sort = TRUE` paths
  substantially. (10.12.2026)

#### Additionally

- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Added the `block` keywords within `var_labels` to the first example.
  (04.11.2026)
- [`create_table_of_contents()`](https://s3rdia.github.io/qol/reference/create_table_of_contents.md):
  Now sets the table of contents sheet to active, so the intended view
  is also achieved with openxlsx2 as of v1.31. (07.11.2026)
- [`else.()`](https://s3rdia.github.io/qol/reference/if_else.md): The
  condition label printed for an assignment now reads “Not handled by
  previous conditions”. (06.12.2026)
- `README`, `DESCRIPTION`: Removed `DeepWiki` link because it caused
  false positives in CRAN checks lately. (06.12.2026)
- [`combine_into_workbook()`](https://s3rdia.github.io/qol/reference/combine_into_workbook.md):
  The error message for an unknown object now names the corresponding
  object. (12.12.2026)

## qol 1.3.6

CRAN release: 2026-10-25

CRAN release on 25.10.2026

#### New functionality

- [`macro()`](https://s3rdia.github.io/qol/reference/macro.md): If a non
  character variable is passed it is now converted to character instead
  of aborting and throwing an error. (21.09.2026)
- [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md):
  In a wide to long transposition the `values` parameter can now take in
  a named list which carries custom variable expressions for the
  generated id variable. (21.09.2026)
- [`multi_join()`](https://s3rdia.github.io/qol/reference/multi_join.md):
  When joining multiple data frames on different variable names it is
  now possible to pass in a list of vectors for the first `on` list
  entry to enable joining each data frame on the first one on different
  variable names. (21.09.2026)
- [`drop_type_vars()`](https://s3rdia.github.io/qol/reference/drop_type_vars.md):
  When passing in a list of data frames, the function now removes the
  variables `TYPE`, `TYPE_NR` and `DEPTH` from all data frames within
  the list. (22.09.2026)
- [`retain_stat()`](https://s3rdia.github.io/qol/reference/retain.md):
  Can now generate cumulative values. (23.09.2026)
- [`multi_join()`](https://s3rdia.github.io/qol/reference/multi_join.md):
  Single variables passed to the `on` parameter can now be written
  without quotation marks. (25.09.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`excel_output_style()`](https://s3rdia.github.io/qol/reference/excel_output_style.md):
  The new `block_borders` style parameter enables to draw borders
  between statistic blocks within the table area. (25.09.2026)
- [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md):
  If specific `statistics` are chosen per variable then now the `values`
  parameter can be omitted. (26.09.2026)
- [`keep()`](https://s3rdia.github.io/qol/reference/keep_dropp.md),
  [`dropp()`](https://s3rdia.github.io/qol/reference/keep_dropp.md),
  [`retain_variables()`](https://s3rdia.github.io/qol/reference/retain.md),
  [`add_variable_range()`](https://s3rdia.github.io/qol/reference/add_variable_range.md):
  Are now able to select variable ranges by pattern. When writing
  e.g. age1-age10 (the hyphen triggers this behaviour) all “age”
  variables from 1 to 10 are selected regardless of where they are
  located in the data set. (29.09.2026)
- [`do_if()`](https://s3rdia.github.io/qol/reference/do_if.md): Is now
  also able to use the new writing style with conditions as characters
  introduced by
  [`ifelse_multi()`](https://s3rdia.github.io/qol/reference/ifelse_multi.md).
  (30.09.2026)
- [`rename_multi()`](https://s3rdia.github.io/qol/reference/rename_multi.md):
  Single variables and vectors of variable names can now be renamed in
  the same call. (30.09.2026)
- [`keep()`](https://s3rdia.github.io/qol/reference/keep_dropp.md),
  [`dropp()`](https://s3rdia.github.io/qol/reference/keep_dropp.md): Now
  also accept vectors. (30.09.2026)
- [`discrete_format()`](https://s3rdia.github.io/qol/reference/formats.md),
  [`interval_format()`](https://s3rdia.github.io/qol/reference/formats.md):
  Added `as_character` paramter which ensures that the value labels are
  kept as character. Meaning numbers like “00110” keep their leading
  zeros instead of beeing converted into numeric value 110. (30.09.2026)
- [`multi_join()`](https://s3rdia.github.io/qol/reference/multi_join.md):
  When joining more than two data frames the function is now able to
  join on key variables which are joined to the base data frame in the
  process. (06.10.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else.()`](https://s3rdia.github.io/qol/reference/if_else.md): Are
  now able to use custom package functions like
  [`recode.()`](https://s3rdia.github.io/qol/reference/recode.md) in the
  assignment. (08.10.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else.()`](https://s3rdia.github.io/qol/reference/if_else.md): Now
  add an attribute to the data frame which carries the currently active
  condition as a logical vector so that follow up statements can catch
  this and further work with an already handled condition. This enables
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md) and
  [`else.()`](https://s3rdia.github.io/qol/reference/if_else.md) to not
  only work on NA values. (12.10.2026)
- [`do_if()`](https://s3rdia.github.io/qol/reference/do_if.md),
  [`else_do()`](https://s3rdia.github.io/qol/reference/do_if.md),
  [`end_do()`](https://s3rdia.github.io/qol/reference/do_if.md),
  [`end_all_do()`](https://s3rdia.github.io/qol/reference/do_if.md):
  Instead of adding variables to the data fame these functions now also
  handle conditions as attributes attached to the data frame.
  (12.10.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md),
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  `values` and `class` parameters now support SAS macro variable writing
  style. (14.10.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  `by`, `box`, `pct_group`, `pct_value` and `pct_block` parameters now
  support SAS macro variable writing style. (16.10.2026)
- [`keep()`](https://s3rdia.github.io/qol/reference/keep_dropp.md),
  [`dropp()`](https://s3rdia.github.io/qol/reference/keep_dropp.md): Are
  now able to keep/drop columns with NA as name. (16.10.2026)
- [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md),
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`recode()`](https://s3rdia.github.io/qol/reference/recode.md),
  [`sort_plus()`](https://s3rdia.github.io/qol/reference/sort_plus.md),
  [`split_by()`](https://s3rdia.github.io/qol/reference/split_by.md),
  [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md),
  [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md):
  `formats` parameter now supports SAS macro variable writing style.
  (17.10.2026)
- [`split_by()`](https://s3rdia.github.io/qol/reference/split_by.md): Is
  now also able to use the new writing style with conditions as
  characters introduced by
  [`ifelse_multi()`](https://s3rdia.github.io/qol/reference/ifelse_multi.md).
  (20.10.2026)
- [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md),
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Are now able to handle value labels attached to variables. The result
  table will now display the labels instead of the plain values. Formats
  will always win over labels, meaning if a format is applied to a
  labelled variable, then the format values will be used. (22.10.2026)

#### Changed functionality

- [`first_row_as_names()`](https://s3rdia.github.io/qol/reference/first_row_as_names.md):
  Now also sets numeric values as variable names. (16.10.2026)
- [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md):
  The `variables` parameter was replaced by an ellipsis `...`. Variables
  can now be listed separated by commas without wrapping them in c().
  The vector writing style still works though. (23.10.2026)

#### Fixed

- [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md):
  Some custom functions didn’t work consistently in different
  situations. This is fixed now. (21.09.2026)
- Most of the functions couldn’t resolve custom parameters passed on
  from a wrapper function by themselves. This is hopefully fixed.
  (22.09.2026)
- [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md):
  Doesn’t error anymore when calculations are written on multiple lines.
  (24.09.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Variable labels weren’t set when the variable name contained a
  `statistics` keyword. This is fixed now. (25.09.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  When working with pre summarised data then now the value variables
  appear in user provided order instead of order of appearance within
  the given data frame. (25.09.2026)
- [`running_number()`](https://s3rdia.github.io/qol/reference/retain.md):
  Now considers all variables when passing a vector of variable names
  into `by`. (25.09.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`ifelse_multi()`](https://s3rdia.github.io/qol/reference/ifelse_multi.md),
  [`where.()`](https://s3rdia.github.io/qol/reference/where..md): Don’t
  error anymore on parsing variable names ending in a number.
  (25.09.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  In case the function was used inside a custom function, percentiles
  weren’t detected as `statistics`. This is fixed now. (25.09.2026)
- [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md):
  If specific `statistics` are chosen per variable then now variable
  vectors without quotation marks can be passed. (26.09.2026)
- [`dropp()`](https://s3rdia.github.io/qol/reference/keep_dropp.md): Now
  ignores ranges which consist of two invalid variables instead of
  returning an empty data frame. (29.09.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`ifelse_multi()`](https://s3rdia.github.io/qol/reference/ifelse_multi.md),
  [`where.()`](https://s3rdia.github.io/qol/reference/where..md): Now
  allow multi line character conditions instead of aborting with an
  error. (29.09.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`ifelse_multi()`](https://s3rdia.github.io/qol/reference/ifelse_multi.md),
  [`where.()`](https://s3rdia.github.io/qol/reference/where..md),
  [`do_if()`](https://s3rdia.github.io/qol/reference/do_if.md): In SAS
  like patterns like “15 \<= age \< 65” now formulas are accepted,
  e.g. “median \* 60 / 100 \<= income \< median \* 120 / 100”.
  (30.09.2026)
- [`keep()`](https://s3rdia.github.io/qol/reference/keep_dropp.md),
  [`dropp()`](https://s3rdia.github.io/qol/reference/keep_dropp.md):
  Don’t error anymore when duplicate variable names are passed or
  duplicates are generated in combination with variable ranges.
  (30.09.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`ifelse_multi()`](https://s3rdia.github.io/qol/reference/ifelse_multi.md),
  [`where.()`](https://s3rdia.github.io/qol/reference/where..md),
  [`do_if()`](https://s3rdia.github.io/qol/reference/do_if.md): German
  umlauts and ß should now work within character conditions.
  (03.10.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`ifelse_multi()`](https://s3rdia.github.io/qol/reference/ifelse_multi.md),
  [`where.()`](https://s3rdia.github.io/qol/reference/where..md),
  [`do_if()`](https://s3rdia.github.io/qol/reference/do_if.md):
  Conditions with the `in` operator can now handle parentheses within
  quoted strings and line breaks. (09.10.2026)
- [`macro()`](https://s3rdia.github.io/qol/reference/macro.md): German
  umlauts and ß should now work within macro variable names.
  (03.10.2026)
- [`print_step()`](https://s3rdia.github.io/qol/reference/messages.md):
  Multi line messages are now reduced to one liners to make sure they
  won’t be displayed twice. (14.10.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  Now uses a custom median function for the weighted median since
  collapse::fmedian, which was used before, has a rare edge case bug
  (<https://github.com/fastverse/collapse/issues/883>), which sometimes
  leads to wrong results. (16.10.2026)
- [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md),
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`recode()`](https://s3rdia.github.io/qol/reference/recode.md),
  [`sort_plus()`](https://s3rdia.github.io/qol/reference/sort_plus.md),
  [`split_by()`](https://s3rdia.github.io/qol/reference/split_by.md),
  [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md),
  [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md):
  When wrapping the functions inside a custom function, format names
  passed as parameter are now resolved correctly. (17.10.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`stack_data()`](https://s3rdia.github.io/qol/reference/stack_data.md):
  Functions shouldn’t error anymore, if value labels are attached to
  variables. (21.10.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Fixed a bug with deduplicating plain values. (22.10.2026)

#### Optimization

- [`multi_join()`](https://s3rdia.github.io/qol/reference/multi_join.md):
  Now sorts all variables on the `on` variables before joining, which
  has a big impact when joining larger data frames on multiple key
  variables. Smaller joins might suffer from a small penalty because of
  that, but this should be neglectable. (29.09.2026)

#### Additionally

- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else.()`](https://s3rdia.github.io/qol/reference/if_else.md): Now
  the messages also display the condition and not only target variable
  and value. (03.10.2026)
- [`test_package()`](https://s3rdia.github.io/qol/reference/reporter.md),
  [`test_single_file()`](https://s3rdia.github.io/qol/reference/reporter.md):
  Now print an install diolog instead of just a note if tinytest is not
  installed. (03.10.2026)
- [`rename_multi()`](https://s3rdia.github.io/qol/reference/rename_multi.md):
  Now throws a warning when a new variable name is already in the data
  frame. (08.10.2026)
- [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md):
  The duplicate variable name note now only displays the unique variable
  names. (08.10.2026)
- [`load_file_multi()`](https://s3rdia.github.io/qol/reference/save_load.md):
  Doesn’t run into
  [`stack_data()`](https://s3rdia.github.io/qol/reference/stack_data.md)
  anymore, if only one file is loaded. (14.10.2026)
- [`import_multi ()`](https://s3rdia.github.io/qol/reference/import_export.md):
  Doesn’t run into
  [`stack_data()`](https://s3rdia.github.io/qol/reference/stack_data.md)
  anymore, if only one file is loaded. (16.10.2026)

## qol 1.3.5

CRAN release: 2026-09-20

CRAN release on 20.09.2026

#### New functionality

- [`dummy_data()`](https://s3rdia.github.io/qol/reference/dummy_data.md):
  Can now generate a dummy data frame in wide format using the new
  `wide` parameter. (28.08.2026)
- [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md):
  Added `statistics` parameter which enables the function to not only
  transpose sums but any available `statistic`. Can also take in a named
  list to output specific stats per variable like in
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md)
  and
  [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md).
  (30.08.2026)
- [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md):
  Now also capture the meta styling information. (01.09.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md),
  [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  New `output` option “no” prevents any styling and additionally sets
  `print = FALSE` so that only the table and meta information are
  captured. (01.09.2026)
- [`combine_into_workbook()`](https://s3rdia.github.io/qol/reference/combine_into_workbook.md):
  Can now also combine
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md)
  and
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md)
  outputs. (01.09.2026)
- [`run_script()`](https://s3rdia.github.io/qol/reference/run_scripts.md),
  [`run_folder()`](https://s3rdia.github.io/qol/reference/run_scripts.md),
  [`run_project()`](https://s3rdia.github.io/qol/reference/run_scripts.md),
  [`run_project_parallel()`](https://s3rdia.github.io/qol/reference/run_scripts.md):
  Single files and entire folders can be silenced (code will not be
  executed) by adding a “\_” to the end of the file or folder name.
  (03.09.2026)
- [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md):
  Can now handle duplicate column names by making them unique.
  (10.09.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`ifelse_multi()`](https://s3rdia.github.io/qol/reference/ifelse_multi.md),
  [`where.()`](https://s3rdia.github.io/qol/reference/where..md): When
  using the “in” operator it is now possible to capture NA values with a
  “.” like “age in (1 2 3 4 .)”. (14.09.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  New `convert` parameter converts all class variables back to their
  original type after summarising. Formatted variables become character
  to keep their format labels, unformatted variables receive the type
  they had in the original data frame. (19.09.2026)
- [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md):
  In wide to long transposition, when putting variables side by side,
  then it is now possible to pass in multiple vectors of unequal length
  into `pivot`, if multilabel formats are applied which equalize the
  expression count. (20.09.2026)

#### Changed functionality

- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  When only passing `class` variables without `values` and using the
  default `statistics` then only frequencies will be calculated instead
  of sums and frequencies, which would be identical. (23.08.2026)
- [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md):
  Instead of aborting when no values are passed, the function now
  generates a variable to output unweighted results. (28.08.2026)
- [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md):
  Received a new parameter `summarise` which summarises the data before
  transposing. This is the default behaviour when using formats, but was
  not without formats. `summarise` is TRUE by default. (28.08.2026)
- [`rename_multi()`](https://s3rdia.github.io/qol/reference/rename_multi.md):
  Instead of throwing an error when a variable name already exists in
  the data frame, this renaming operation will be omitted without error
  instead. (10.09.2026)
- [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md):
  Now has a new default wide to long behaviour by setting variables
  beside each other. When setting the new `stack` parameter to TRUE, the
  old default behaviour is triggered. (12.09.2026)
- [`sub_string()`](https://s3rdia.github.io/qol/reference/sub_string.md):
  If a numeric variable is passed, then now the function doesn’t throw
  an error anymore, but rather takes the substring of the numeric
  values. (14.09.2026)
- [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md),
  [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else.()`](https://s3rdia.github.io/qol/reference/if_else.md): On a
  type mismatch the type of the newly calculated value now always wins
  instead of converting everything to character and emitting a warning.
  (17.09.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  Class variables are now converted to either character or numeric by
  default instead of being returned as factors. Set the new `convert`
  parameter to FALSE to get back the past behaviour. (19.09.2026)

#### Fixed

- [`combine_into_workbook()`](https://s3rdia.github.io/qol/reference/combine_into_workbook.md):
  Fixed table of contents example not working as intended. (21.08.2026)
- [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md):
  If a vector of variables is provided for `columns` then now the first
  variable will be picked instead of the second one. (26.08.2026)
- `else_if()`,
  [`else.()`](https://s3rdia.github.io/qol/reference/if_else.md): When
  assigning to multiple variables in a do-over-loop situation the
  functions would only consider the first assignment. This is fixed now.
  (26.08.2026)
- [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md):
  The function had a serious flaw. When transposing multiple variables
  at once the results were always picked from the all nested results
  even though they have to be picked from their respective combination.
  This is fixed now. (28.08.2026)
- [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md):
  If an invalid format is passed, this now throws a warning instead of
  removing all formats silently. (30.08.2026)
- [`remove_stat_extension()`](https://s3rdia.github.io/qol/reference/remove_stat_extension.md):
  When a vector was passed only the last element was considered. Now all
  passed stat extensions are removed. (30.08.2026)
- [`interval_format()`](https://s3rdia.github.io/qol/reference/formats.md):
  Include boundaries weren’t detected correctly, this is fixed now.
  (31.08.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  Doesn’t error anymore if the `class` variable is identical to the
  `values` variable. (31.08.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Tabulating pre summarised data ran into an error if the `value`
  variables had no statistic extensions. This is fixed now. (31.08.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Column header columns could be sorted in the wrong order if a
  statistic extension was also part of a label in some way. The sorting
  is now adjusted that only the real extensions are detected.
  (31.08.2026)
- [`recode_multi()`](https://s3rdia.github.io/qol/reference/recode.md):
  When recoding a variable into numeric values then the desired numeric
  values are output instead of the factor values. (01.09.2026)
- [`recode_multi()`](https://s3rdia.github.io/qol/reference/recode.md):
  When a variable is invalid then the function aborts with an error
  message instead of just crashing. (01.09.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`ifelse_multi()`](https://s3rdia.github.io/qol/reference/ifelse_multi.md),
  [`where.()`](https://s3rdia.github.io/qol/reference/where..md): When a
  variable inside a condition or an assignment is invalid then the
  function aborts with an error message instead of just crashing.
  (01.09.2026)
- [`import_data()`](https://s3rdia.github.io/qol/reference/import_export.md),
  [`import_multi()`](https://s3rdia.github.io/qol/reference/import_export.md):
  Should now detect csv and txt encoding correctly. (03.09.2026)
- [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  First column isn’t set up as row header column anymore it is now
  treated as part of the table. (03.09.2026)
- [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md): If
  the same variable name was used more than once for an assignment, the
  function now returns the last result for this variable instead of the
  first. (05.09.2026)
- [`concat()`](https://s3rdia.github.io/qol/reference/concat.md): Now
  throws an error if a variable name is not part of the data frame.
  (10.09.2026)
- [`concat()`](https://s3rdia.github.io/qol/reference/concat.md): Now
  also works within
  [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md).
  (10.09.2026)
- [`sub_string()`](https://s3rdia.github.io/qol/reference/sub_string.md):
  Now also works within
  [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md).
  (12.09.2026)
- [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md):
  When using multiple statistics the new variable names are now named as
  intended. (12.09.2026)
- [`ifelse_multi()`](https://s3rdia.github.io/qol/reference/ifelse_multi.md):
  Now also works within
  [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md).
  (14.09.2026)
- [`discrete_format()`](https://s3rdia.github.io/qol/reference/formats.md):
  When the keyword “other” is used while the original values are
  characters, they will now stay as provided instead of being translated
  into all lower case. (14.09.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  Numeric variables stored as character no longer lose their original
  characters (e.g. leading zeros) when a format is applied to another
  variable. They now stay as character variables. (19.09.2026)
- [`dummy_data()`](https://s3rdia.github.io/qol/reference/dummy_data.md):
  Fixed a rare edge case were fewer observations were generated than
  intended. (20.09.2026)
- [`multi_join()`](https://s3rdia.github.io/qol/reference/multi_join.md):
  When joining more than two data frames with different join methods,
  then now the observations which are added by a widening join
  (e.g. right, full, outer) are kept by the following joins instead of
  being dropped. (20.09.2026)

#### Optimization

- `apply_formats()`: Removed unnecessary calculation. Additionally
  optimzed checking for NA values for discrete formats. (29.08.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  With `nesting = "all" or "single` a list of logical vectors containing
  non NA observations is now computed once before generating all
  combinations, which allows to remove the individual data frame
  scanning per combination. (29.08.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md),
  [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  Moved column width and row height adjustments before the background
  coloring to make it run only over the table span instead of the whole
  sheet. (30.08.2026)

#### Additionally

- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md):
  The deduplicated variable names are now cleaned up so that they only
  receive one duplicate suffix. (12.09.2026)
- [`multi_join()`](https://s3rdia.github.io/qol/reference/multi_join.md):
  Now displays duplicated variable combinations in the error message.
  (20.09.2026)

## qol 1.3.4

CRAN release: 2026-08-21

CRAN release on 21.08.2026

#### New functions

- [`create_table_of_contents()`](https://s3rdia.github.io/qol/reference/create_table_of_contents.md):
  Creates a table of contents sheet with custom style based on the
  provided ‘Excel’ workbook. (02.08.2026, thanks to
  [@JanMarvin](https://github.com/JanMarvin))
- [`check_required_package()`](https://s3rdia.github.io/qol/reference/check_required_package.md):
  Check whether a certain package is required and ask the user whether
  it should be installed or not. (08.08.2026)
- [`run_script()`](https://s3rdia.github.io/qol/reference/run_scripts.md),
  [`run_folder()`](https://s3rdia.github.io/qol/reference/run_scripts.md),
  [`run_project()`](https://s3rdia.github.io/qol/reference/run_scripts.md),
  [`run_project_parallel()`](https://s3rdia.github.io/qol/reference/run_scripts.md):
  RStudio helper functions that run scripts, folders or whole folder
  structures via diolog selection. (13.08.2026)

#### New functionality

- [`load_file()`](https://s3rdia.github.io/qol/reference/save_load.md),
  [`load_file_multi()`](https://s3rdia.github.io/qol/reference/save_load.md):
  When passing a named vector or list into the `keep` parameter, the
  original variables will directly be renamed. (18.07.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Can now handle duplicate column names by making them unique (except NA
  columns). (18.07.2026)
- [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md):
  Now also receive a colored background. (22.07.2026)
- [`import_multi()`](https://s3rdia.github.io/qol/reference/import_export.md):
  Received a new paramter `stack_data` which can stack read in files and
  return them as a single data frame. (22.07.2026)
- [`import_multi()`](https://s3rdia.github.io/qol/reference/import_export.md):
  Can now handle a vector of sheet names and import only the specified
  ones. (22.07.2026)
- [`multi_join()`](https://s3rdia.github.io/qol/reference/multi_join.md):
  Variable names in the `on` parameter can now be passed without
  quotation marks. (23.07.2026)
- [`remove_stat_extension()`](https://s3rdia.github.io/qol/reference/remove_stat_extension.md):
  Statistic extensions can now be passed without quotation marks.
  (24.07.2026)
- [`set_style_options()`](https://s3rdia.github.io/qol/reference/style_options.md):
  Parameters, which are originally NULL, can now be reset by assigning a
  value of NULL. (24.07.2026)
- [`combine_into_workbook()`](https://s3rdia.github.io/qol/reference/combine_into_workbook.md):
  Can now create a custom styleable table of contents. (01.08.2026,
  thanks to [@JanMarvin](https://github.com/JanMarvin))
- [`excel_output_style()`](https://s3rdia.github.io/qol/reference/excel_output_style.md):
  Added parameters for the custom styleable table of contents.
  (01.08.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  When using `by` variables the special keyword `[by_var]` is now
  replaced with the actual `by` value in the titles and footnotes.
  (01.08.2026)
- [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md):
  Now also export the Excel workbook. (02.08.2026)
- [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md):
  When using `by` variables the special keyword `[by_var]` is now
  replaced with the actual `by` value in the titles and footnotes.
  (01.08.2026)
- [`where.()`](https://s3rdia.github.io/qol/reference/where..md): Added
  a html rendered view of the data frame as fallback, if the new window
  through [`utils::View()`](https://rdrr.io/r/utils/View.html) can’t be
  opened. (03.08.2026)
- [`where.()`](https://s3rdia.github.io/qol/reference/where..md): Is now
  also able to use the new writing style with conditions as characters
  introduced by
  [`ifelse_multi()`](https://s3rdia.github.io/qol/reference/ifelse_multi.md).
  (04.08.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Can now render the tables as html file and show it in a browser
  window. This can be controlled via the new `output` options `html` and
  `excel_html`. The function now also returns an additional html
  element. (07.08.2026)
- [`load_file()`](https://s3rdia.github.io/qol/reference/save_load.md),
  [`load_file_multi()`](https://s3rdia.github.io/qol/reference/save_load.md):
  Can now load fst files `by_reference`, which means files are not
  loaded into memory and instead the necessary values are only loaded on
  demand. (08.08.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md):
  Added new `full_precision` parameter, which ignores the decimal places
  given through the `style` parameter and outputs all values with all
  their decimal places. (10.08.2026)
- [`recode.()`](https://s3rdia.github.io/qol/reference/recode.md): Can
  now recode multiple variables into multiple new ones. (10.08.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Formats can now be applied to pre summarised data. (14.08.2026)
- [`rename_multi()`](https://s3rdia.github.io/qol/reference/rename_multi.md):
  Can now rename variables stored in vectors when passing them like:
  old_vektor = new_vektor. (14.08.2026)
- [`load_file()`](https://s3rdia.github.io/qol/reference/save_load.md),
  [`load_file_multi()`](https://s3rdia.github.io/qol/reference/save_load.md):
  New `keep_var_order` parameter enables to keep the original stored
  variable order, when using keep variables, instead of sorting them in
  provided order. (14.08.2026)
- [`load_file()`](https://s3rdia.github.io/qol/reference/save_load.md),
  [`save_file()`](https://s3rdia.github.io/qol/reference/save_load.md):
  `where` now works with old and renamed variable names. Additionally
  the parameter can now handle the new writing style with conditions as
  characters introduced by
  [`ifelse_multi()`](https://s3rdia.github.io/qol/reference/ifelse_multi.md).
  (14.08.2026)
- [`save_file()`](https://s3rdia.github.io/qol/reference/save_load.md):
  When passing a named vector or list into the `keep` parameter, the
  original variables will directly be renamed. (14.08.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md),
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md):
  The `print_miss` parameter now also has an effect when not using
  formats. (17.08.2026)

#### Changed functionality

- [`combine_into_workbook()`](https://s3rdia.github.io/qol/reference/combine_into_workbook.md):
  With the function making use of the new `style` parameter, the `file`
  parameter has been removed. Saving files now works with the `style`
  parameter like in the other tabulation functions. (03.08.2026)
- [`retain_value()`](https://s3rdia.github.io/qol/reference/retain.md):
  Without by variable the function now carries forward values through
  upcoming NA values instead of just writing the first value into all
  other cells. (08.08.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md),
  [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  The functions now set the font family per cell instead of a base font
  for the whole workbook. This enables different fonts per sheet in
  multi sheet workbooks, if the sheets are created with separate calls.
  (08.08.2026)
- [`recode_multi()`](https://s3rdia.github.io/qol/reference/recode.md):
  `convert` parameter is now set to TRUE by default. (11.08.2026)
- [`build_master()`](https://s3rdia.github.io/qol/reference/build_master.md):
  Uses a new compact layout as default. Additionally the full layout can
  now only be created as a whole. (13.08.2026)

#### Removed

- `get_integer_length()`: There is no real benefit in this function.
  (18.07.2026)

#### Fixed

- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Variables generated with the `compute` parameter now receive a default
  `statistics` extension, if they are missing one, so that the column
  header is generated correctly and a number format is applied.
  (17.07.2026)
- [`mark_case()`](https://s3rdia.github.io/qol/reference/retain.md):
  When marking `last` cases and the last expression within the `by`
  variable was NA, then the last case in the second to last expression
  became NA instead of TRUE. This is fixed now. (18.07.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md),
  [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  When different title or footnote styles where used, they were only
  applied, if multiple colors where used. Otherwise the formatting
  broke. This is fixed now. Additionally the code is now simplified and
  streamlined. (22.07.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md):
  The additional `by` title is now also taken into account with
  individual styling, when multiple titles are present. (22.07.2026)
- [`import_data()`](https://s3rdia.github.io/qol/reference/import_export.md):
  Fixed a Problem with encoding. (22.07.2026)
- [`close_file()`](https://s3rdia.github.io/qol/reference/style_options.md):
  Now sets the `file` entry in the global list of style elements
  actually to NULL instead of removing it. (24.07.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  Now keep on running and throw a warning, if a character variable is
  passed as `values`, instead of throwing a cryptic error. (30.07.2026)
- [`import_multi()`](https://s3rdia.github.io/qol/reference/import_export.md):
  Ran into an error when trying to import a not existing Excel workbook.
  Now the file path is checked before. (30.07.2026)
- [`convert_factor()`](https://s3rdia.github.io/qol/reference/convert_variables.md):
  Now uses [`unique()`](https://rdrr.io/r/base/unique.html) instead of
  `collapse:unique()` to identify german umlauts as they are seen on
  screen and not as they are stored in memory, which caused errors.
  (31.07.2026)
- [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md):
  When using interval formats without weight, the sum columns where
  displayed even though they were equal to the freq columns. This is
  fixed now. (31.07.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md),
  [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  Removed the extra empty row over the tables when no titles where set.
  Additionally there are no more empty named regions for titles and
  footnotes, if they are not present. (02.08.2026)
- [`combine_into_workbook()`](https://s3rdia.github.io/qol/reference/combine_into_workbook.md):
  Now uses the global options for `print` and `monitor` parameter.
  (02.08.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  `pct_block` values are now rounded. (07.08.2026)
- [`where.()`](https://s3rdia.github.io/qol/reference/where..md): Now
  shows the full data frame when condition is NULL instead of throwing
  an error. (08.08.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md): The
  function crashed when NA was assigned to a variable. NA is now
  assigned. (08.08.2026)
- `ifelse_multi.()`: When NA was assigned to a variable, all values
  became NA instead of just the ones for which the condition was TRUE.
  This is fixed now. (08.08.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  The column header got corrupted, if value variables had underscores in
  their names and were used in combination with `pct_block`. This is
  fixed now. (10.08.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  When using the `pct_block` parameter and formats have overlapping
  values, then they now will be kept in user provided order.
  (10.08.2026)
- Every function, that is able to apply formats, now keeps original
  values if they are not captured by the applied formats instead of
  setting uncovered values zo NA. (11.08.2026)
- [`recode.()`](https://s3rdia.github.io/qol/reference/recode.md): Now
  can also handle the “other” keyword. (11.08.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  `pct_block` percentages are now calculated on unrounded sums, to have
  maximum precision. (11.08.2026)

#### Additionally

- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md),
  [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  Extended `titles` and `footnotes` description according to the new
  functionality. (22.07.2026)
- [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md):
  Added some new messages on the styling progress. (22.07.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md),
  [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  Added named regions for titles, main title, footnotes, table header
  and row headers. (22.07.2026)
- Cleanup of a partial matches. (22.07.2026, thanks to
  [@JanMarvin](https://github.com/JanMarvin) and
  [@olivroy](https://github.com/olivroy))
- [`stack_data()`](https://s3rdia.github.io/qol/reference/stack_data.md):
  Swapped out a copypasta error message with the right one. (22.07.2026)
- [`combine_into_workbook()`](https://s3rdia.github.io/qol/reference/combine_into_workbook.md):
  Added example on how to save a file. (03.08.2026)
- [`dummy_data()`](https://s3rdia.github.io/qol/reference/dummy_data.md):
  `NUTS2` variable is now stored as an integer. (03.08.2026)
- [`load_file()`](https://s3rdia.github.io/qol/reference/save_load.md):
  Added example which shows how to directly rename variables.
  (03.08.2026)
- [`dummy_data()`](https://s3rdia.github.io/qol/reference/dummy_data.md):
  `NUTS3` variable is now stored as an integer. (05.08.2026)
- New suggested package `yyjsonr` added, which is required, for the new
  html view of
  [`where.()`](https://s3rdia.github.io/qol/reference/where..md).
  (08.08.2026)
- [`rename_multi()`](https://s3rdia.github.io/qol/reference/rename_multi.md):
  Clarified error message on old variable names not found in data frame.
  (08.08.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Updated `pct_block` parameter description and examples to make it more
  clear how this parameter works and has to be used. (10.08.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Now uses html output as fallback in case Excel is not available.
  (13.08.2026)
- Minimum `openxlsx2` version is now 1.29, which fixes a bug that caused
  damaged output when tabulating with by-Variables and `print_miss`.
  (20.08.2026)

## qol 1.3.3

CRAN release: 2026-07-16

CRAN release on 16.07.2026

#### New functions

- [`ifelse_multi()`](https://s3rdia.github.io/qol/reference/ifelse_multi.md):
  A variation of the [`ifelse()`](https://rdrr.io/r/base/ifelse.html)
  function which can handle multiple conditions in one go. The function
  takes in the conditions as characters. The conditions are parsed
  before evaluation to enable SAS like writing styles. (20.06.2026)

#### Renamed functions

- [`stack_data()`](https://s3rdia.github.io/qol/reference/stack_data.md):
  `set` was renamed to prevent masking errors in combination with
  `data.table`. (03.07.2026)

#### New functionality

- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md): Are
  now also able to use the new writing style with conditions as
  characters introduced by
  [`ifelse_multi()`](https://s3rdia.github.io/qol/reference/ifelse_multi.md).
  (20.06.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  With the new `compute` parameter all possibilities of the
  [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md)
  function can be used within
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md).
  (26.06.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  `order_by` parameter now allows to input a vector of variable names.
  (26.06.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  Variable combinations in rows, columns and types can now also take in
  variable combinations inside the brackets like “state + (age, sex +
  education, first_person)”. (26.06.2026)
- `All functions with filepaths`: Wherever a file path or name can be
  passed, macro variables can be used inside the path or name.
  (06.07.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  It is now possible to specify per variable which statistics should be
  output. Instead of passing a vector of statistics into the
  `statistics` parameter, it can now also be a named list of variable
  names, where the list entry names are the statistics and the list
  elements the variable names or vectors of variable names. (07.07.2026)

#### Changed functionality

- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  Variable combinations in rows, columns and types like “state + (age,
  sex + education, first_person)”, now have to use commas as separators
  in the brackets. (26.06.2026)
- [`import_data()`](https://s3rdia.github.io/qol/reference/import_export.md):
  Now uses Latin-1 encoding. (01.07.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md),
  [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  Now the whole background is filled white as default. The new default
  is set in
  [`excel_output_style()`](https://s3rdia.github.io/qol/reference/excel_output_style.md).
  (03.07.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  When `by` variables are provided that are also part of the `row` or
  `column` variables, the function now throws a warning instead of an
  error and keeps running without by variables. (07.07.2026)

#### Fixed

- [`multi_join()`](https://s3rdia.github.io/qol/reference/multi_join.md):
  Before joining it is now checked whether there will be duplicate
  variable names after the join. If so, these variables will be dropped
  before joining. Otherwise it was possible that a variable could show
  up in the final data frame with the exact same name multiple times.
  (21.06.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  The statistic `sum_wgt` couldn’t be renamed correctly. It can now be
  renamed by just doing `stat_labels = list("sum" = "Some label")`.
  (26.06.2026)
- [`stack_data()`](https://s3rdia.github.io/qol/reference/stack_data.md):
  When a data frame and a list was input, the function tried to hack the
  list into one of the data frame columns. Now all lists are flattened
  and data frames extracted to prevent this behaviour. (03.07.2026)
- [`print_start_message()`](https://s3rdia.github.io/qol/reference/messages.md):
  Now doesn’t reset start timer anymore when message is suppressed.
  (04.07.2026)
- [`print_start_message()`](https://s3rdia.github.io/qol/reference/messages.md):
  Doesn’t reset message stack anymore when called in a deeply nested
  situation, which was caused by the optimization introduced in the last
  update. (06.07.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md),
  [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  Footnote heights are applied again. (06.07.2026)
- [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  Excel number stored as text error is now ignored for the whole table.
  (06.07.2026)
- [`interval_format()`](https://s3rdia.github.io/qol/reference/formats.md):
  `include_lower` now works as intended and doesn’t include the lower
  bound anymore. (07.07.2026)

#### Optimization

- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  Brought percentiles up to more speed. (17.06.2026)
- I underestimated how big in size the call stack can get depending on
  what functions are called. Therefore the message stack now doesn’t
  receive the full call stack per message anymore but a condensed
  version and just as a list of character strings. (04.07.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  If types are selected, the loop to calculate all the combinations is
  now aborted early, if the maximum specified combination depth is
  surpassed. (07.07.2026)

#### Additionally

- [`multi_join()`](https://s3rdia.github.io/qol/reference/multi_join.md):
  Now displays the actual data frame names to be joined instead of just
  an iterative number in the console. (21.06.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Received some additional messages for computing stats. (26.06.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Received some additional messages for computing stats. (26.06.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  Added example for type combinations. (26.06.2026)
- Minimum `openxlsx2` version is now 1.28, which allows a faster
  background fill. (03.07.2026)
- [`load_file_multi()`](https://s3rdia.github.io/qol/reference/save_load.md):
  Added a message when files are stacked. (04.07.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  Output from these functions received a class name. (07.07.2026)

## qol 1.3.2

CRAN release: 2026-06-16

CRAN release on 16.06.2026

#### New functions

- [`code_statistics()`](https://s3rdia.github.io/qol/reference/code_statistics.md):
  Reads in a folder or entire folder structure, grabs all R script
  files, scans the contents for different patterns and outputs a small
  report. (04.06.2026)

#### Renamed functions

- [`retain_stat()`](https://s3rdia.github.io/qol/reference/retain.md):
  `retain_sum` got a new name because it can now generate any statistic
  not only sums with the new `statistics` parameter. (11.06.2026)
- [`set_labels()`](https://s3rdia.github.io/qol/reference/style_options.md),
  [`get_labels()`](https://s3rdia.github.io/qol/reference/style_options.md):
  The global setters and getters for variable and statistic labels
  `set_variable_labels()`, `get_variable_labels()` and
  `set_stat_labels()`, `get_stat_labels()` have been put together in one
  function. (12.06.2026)

#### New functionality

- [`running_number()`](https://s3rdia.github.io/qol/reference/retain.md):
  With the new `sort` parameter a vektor of variable names can be passed
  as `by`, which then is automatically sorted before generating the
  running number. There is also a new `group_nr` parameter which creates
  a running number for each group as a whole instead of a running number
  within the group. (26.05.2026)
- [`concat()`](https://s3rdia.github.io/qol/reference/concat.md): Can
  now concatenate variables inside a data frame with a separator.
  (03.06.2026)
- [`recode_multi()`](https://s3rdia.github.io/qol/reference/recode.md):
  New `convert` parameter converts recoded variables to numeric or
  character depending on the input format instead of leaving them as
  factors. (03.06.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`excel_output_style()`](https://s3rdia.github.io/qol/reference/excel_output_style.md):
  Can now apply a `background_color` to all cells which aren’t covered
  by any other background color parameter. (03.06.2026)
- [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md):
  The `number format` option `sum_decimals` within the
  [`excel_output_style()`](https://s3rdia.github.io/qol/reference/excel_output_style.md)
  function can now be used to set the decimal places in text outputs as
  well. (04.06.2026)
- [`libname()`](https://s3rdia.github.io/qol/reference/libname.md): With
  the new `recursive` parameter files can now also be retreived from
  subfolders. (04.06.2026)
- [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  Can now apply a `background_color` to all cells which aren’t covered
  by any other background color parameter. (11.06.2026)
- [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  Added a new `column_align` parameter with which every column alignment
  can be controlled individually. (11.06.2026)

#### Changed functionality

- [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md):
  Now handles calls sequential, so that a new variable generated within
  [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md) can
  directly be accesses and used within the same
  [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md)
  call. (13.06.2026)
- [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md): In
  a do over loop, if different values are assigned to the same variable,
  then now the last value is assigned instead of the first. (16.06.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  Percentiles are now calculated the SAS way, which is Type 2 described
  in [`quantile()`](https://rdrr.io/r/stats/quantile.html). (16.06.2026)

#### Fixed

- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else.()`](https://s3rdia.github.io/qol/reference/if_else.md): Do
  over loop couldn’t handle logical vectors. Additionally character
  expresions where always converted to symbols, which was fine if
  variable names were meant, but crashed if actual character values were
  passed. This is fixed now. (01.06.2026)
- [`print_step()`](https://s3rdia.github.io/qol/reference/messages.md):
  Doesn’t print empty lines anymore, when surrounding the function with
  [`suppressMessages()`](https://rdrr.io/r/base/message.html).
  (01.06.2026)
- [`sort_plus()`](https://s3rdia.github.io/qol/reference/sort_plus.md):
  Doesn’t crash anymore when trying to preserve factor variables.
  (03.06.2026)
- [`export_data()`](https://s3rdia.github.io/qol/reference/import_export.md):
  When exporting a csv file characters like ä, ö, ü are displayed
  correctly, when opening the file in Excel. (03.06.2026)
- [`libname()`](https://s3rdia.github.io/qol/reference/libname.md): When
  using the `extensions` parameter then now only files with these
  extensions are printed out to the console. Otherwise a `NOTE` is
  displayed stating that no file has been found. (04.06.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md): If
  a colon “:” was written somewhere in a character expression inside a
  condition the function crashed because it was looking for the return
  value of the special “:” symbol. This is fixed now. (09.06.2026)
- [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  Function doesn’t crash anymore, if a variable label is provided, but
  the corresponding variable doesn’t exist in the data frame.
  (11.06.2026)
- [`dummy_data()`](https://s3rdia.github.io/qol/reference/dummy_data.md):
  Variable `number_of_persons` now has the right values. Before it was
  generated too early. (11.06.2026)
- [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md),
  [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else.()`](https://s3rdia.github.io/qol/reference/if_else.md): If
  do-over-loop behavior is combined with normal variable generation,
  then the do over loop now doesn’t run for the normal variable
  generation and condition set up anymore. (13.06.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  The statistic `freq_g0` couldn’t be renamed correctly. It can now be
  renamed by just doing `stat_labels = list("freq" = "Some label")`.
  (15.06.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else.()`](https://s3rdia.github.io/qol/reference/if_else.md): If the
  variable to which a value should be assigned already existed in the
  data frame, then the existing values were overwritten with NA, if
  there were NA values in a variable that was used in the condition.
  Values are now preserved. (16.06.2026)

#### Optimization

- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md): Got rid
  of an unnecessary loop. (13.06.2026)
- [`print_step()`](https://s3rdia.github.io/qol/reference/messages.md),
  [`print_start_message()`](https://s3rdia.github.io/qol/reference/messages.md),
  [`print_headline()`](https://s3rdia.github.io/qol/reference/messages.md),
  [`print_closing()`](https://s3rdia.github.io/qol/reference/messages.md):
  Execution token is now only retrieved, if the print function is called
  from a low depth. Meaning deeply nested print statements wont retrieve
  the token because this becomes very resource heavy. (13.06.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  Tackled a performance nightmare in the core summarisation function.
  Basically every statistic operation is now up to 10+ times faster than
  before and uses less than half the memory. This also has an impact on
  all the tabulation functions. (14.06.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  The cell merging for the column and row headers was handled range by
  range, meaning a merge per range. Now the ranges to be merged are
  collected first and then merged in one go. This gives a massive
  performance gain for larger tables. (15.06.2026)

#### Additionally

- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  Updated examples. (19.05.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md),
  [`drop_type_vars()`](https://s3rdia.github.io/qol/reference/drop_type_vars.md):
  Updated documentation with a detailed description of the automatically
  generated variables TYPE, TYPE_NR and DEPTH when using the
  `nesting = "all"` or `nesting = "single"` option. (27.05.2026, thanks
  to [@cyklee](https://github.com/cyklee))
- [`expand_formats()`](https://s3rdia.github.io/qol/reference/expand_formats.md):
  Added a `NOTE`message if the cartesian product produces over 1 million
  rows. (02.06.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Added two new `NOTE` messages in case `pct_value` or `pct_block` is
  specified in statistics put corresponding parameter isn’t set. In this
  case the statistic will be removed. (08.06.2026)
- [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  Added some more messages informing the user about the formatting
  timings. (11.06.2026)
- Global options documentation received some more comments. Additionally
  the functions themselves received some messages stating whether
  options have been set. Also the getters which retrieve a list have a
  nicer output. (12.06.2026)

## qol 1.3.1

CRAN release: 2026-05-16

CRAN release on 16.05.2026

#### Renamed functions

- [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md),
  [`recode.()`](https://s3rdia.github.io/qol/reference/recode.md): Both
  functions have been renamed and now have a “.” at the end to prevent
  masking errors in combination with `dplyr`. (28.04.2026)

#### New functionality

- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md): The
  “:” can now be used in conditions as a placeholder for “starts with”
  (“text:”), “ends with” (“:text”) and “contains” (“:text:”).
  (21.03.2026)
- [`set_no_color()`](https://s3rdia.github.io/qol/reference/message_helpers.md):
  Suppresses the color codes so that messages can be printed clean. The
  option is auto controlled on load via the system variable `NO_COLOR`
  but can also be set individually by this function. Console output in
  e.g. RStudio vs. output to a logging system should be handled
  automatically rightnow. (25.04.2026, thanks to
  [@TroyHernandez](https://github.com/TroyHernandez))
- [`set_up_custom_message()`](https://s3rdia.github.io/qol/reference/messages.md):
  Waiting symbols as well as the color of the time stamps can now be
  customized. (25.04.2026)
- [`print_step()`](https://s3rdia.github.io/qol/reference/messages.md):
  Now has a new `in_place` parameter, which prints the message on the
  same line as before, instead of in the next line. This can e.g. be
  used inside loops as follows. (29.04.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  If the whole result list from these functions is passed for the
  `workbook` parameter, the functions now are able to extract the actual
  workbook from the list and run without error. Additionally if a list
  is passed, which is not a result list containing the workbook, the
  functions error and abort execution. (05.05.2026)
- [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md):
  In a wide to long transposition it is now possible to not only put
  results below each other, but also side by side. (11.05.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md):
  If ‘csv’ is specified as extension in the `file name` set in the
  global options or the style parameter the result table will then be
  exported as ‘csv’. Otherwise the actual workbook will be exported as
  `xlsx` as normal. (13.05.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md): If the
  new `delete` keyword is passed instead of a variable assignment, the
  provided condition deletes observations instead of keeping them.
  (15.05.2026)

#### Changed functionality

- [`set_up_custom_message()`](https://s3rdia.github.io/qol/reference/messages.md):
  The way custom messages are set up has slightly changed and will break
  existing code. Custom message types are now stored globally and are
  called within quotation marks like all the other built-in message
  types. See updated README for the new handling. (25.04.2026)
- [`interval_format()`](https://s3rdia.github.io/qol/reference/formats.md):
  The function had a flaw in that it always included the lower and upper
  bound values. The “workaround” in the examples to pass bounds like
  e.g. 0:499, 500:999, would miss values between 499 and 500 or 999
  and 1000. The function now got two new parameters `inlcude_lower`
  (TRUE) and `include_upper` (FALSE), which by default read as “from …
  to under …”. Which means bounds can be passed like 0:500, 500:1000
  without overlapping. (07.05.2026)
- [`recode.()`](https://s3rdia.github.io/qol/reference/recode.md):
  Interval formats can now be applied even though a variable has NA
  values. NA values are taken care of automatically instead of the
  function aborting with an error. Additionally multilabels are reduced
  so that no additional observations are created. (08.05.2026)

#### Fixed

- [`combine_into_workbook()`](https://s3rdia.github.io/qol/reference/combine_into_workbook.md):
  Titles and footnotes are now styled again. (18.04.2026)
- [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md): If
  a variable was all NA, a type miss match happend, leading to the
  function beeing aborted. This is fixed now. (24.04.2026)
- [`print_step()`](https://s3rdia.github.io/qol/reference/messages.md):
  Waiting character “?” is now drawn as intended in non-utf8 mode.
  (25.04.2026)
- [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md),
  [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else.()`](https://s3rdia.github.io/qol/reference/if_else.md): Now
  detect vectors for do-over-loops in every place. Previously do over
  loop was only detected, if the variable for assignment was a vector.
  (30.04.2026)
- [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md):
  Doesn’t crash anymore, if multiple values are assigned to the same
  variable in a do over loop. (30.04.2026)
- [`dummy_data()`](https://s3rdia.github.io/qol/reference/dummy_data.md):
  Variable `income_class` was miss matched in some places due to it
  being generated to early. This is fixed now. (30.04.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  If the `block` keyword was used in `var_labels` parameter and all
  `block` keywords weren’t written in lower case, the column header
  generation crashed. This is fixed now. (04.05.2026)
- [`interval_format()`](https://s3rdia.github.io/qol/reference/formats.md):
  Now preserves single values. (08.05.2026)
- [`dummy_data()`](https://s3rdia.github.io/qol/reference/dummy_data.md):
  `person_id` is now adjusted after taking sample to have continuous
  numbers. (08.05.2026)

#### Additionally

- Message time stamps are now drawn in a lighter grey to enhance
  visibility on darker themes. (20.04.2026)
- [`else_do()`](https://s3rdia.github.io/qol/reference/do_if.md),
  [`end_do()`](https://s3rdia.github.io/qol/reference/do_if.md),
  [`end_all_do()`](https://s3rdia.github.io/qol/reference/do_if.md):
  Functions now throw errors instead of warnings, if
  [`do_if()`](https://s3rdia.github.io/qol/reference/do_if.md) is
  missing. (23.04.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md),
  [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  If only the `save_path` or the `file name` is specified in the global
  options or the style parameter there will now be a note stating that
  something is missing. (13.05.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md):
  `&&` and `||` will now be converted into `&` and `|`. Additionally a
  warning is displayed. (15.05.2026)
- Set the used threads from data.table to 2 for the
  [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md)
  examples, because the CRAN server throws a NOTE for the
  r-devel-linux-x86_64-debian-gcc: “Examples with CPU time \> 2.5 times
  elapsed time”. (16.05.2026)

## qol 1.3.0

CRAN release: 2026-04-18

CRAN release on 18.04.2026

#### New functions

- [`row_calculation()`](https://s3rdia.github.io/qol/reference/row_calculation.md):
  Perform row wise calculations on numeric variables. (12.03.2026)
- [`do_if()`](https://s3rdia.github.io/qol/reference/do_if.md),
  [`else_do()`](https://s3rdia.github.io/qol/reference/do_if.md),
  [`end_do()`](https://s3rdia.github.io/qol/reference/do_if.md),
  [`end_all_do()`](https://s3rdia.github.io/qol/reference/do_if.md):
  These functions create overarching filter variables. When used with
  functions capable of handling these filter variables, it is possible
  to create more readable if-blocks without writing the same condition
  over and over again. (21.03.2026)
- [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md):
  Compute new variables without having to write the name of the data
  frame multiple times. (23.03.2026)
- [`save_file()`](https://s3rdia.github.io/qol/reference/save_load.md),
  [`save_file_multi()`](https://s3rdia.github.io/qol/reference/save_load.md):
  Saves fst and rds files. Offers variable selection and observation
  subsetting. By default the function has a write protection, which has
  to be explicitly turned off to be able to overwrite files.
  (28.03.2026)
- [`load_file()`](https://s3rdia.github.io/qol/reference/save_load.md),
  [`load_file_multi()`](https://s3rdia.github.io/qol/reference/save_load.md):
  Loads fst and rds files. Provided variables to keep are read in case
  insensitive and are returned in provided order. Additionally a subset
  can be defined directly. Loaded files in the multi version can be
  stacked or output as a list. (28.03.2026)
- [`set_threads()`](https://s3rdia.github.io/qol/reference/qol_options.md),
  [`get_threads()`](https://s3rdia.github.io/qol/reference/qol_options.md):
  Globally sets/gets the number of used threads for the save and load
  file functions. (28.03.2026)
- Base R message system:
  - [`print_message()`](https://s3rdia.github.io/qol/reference/messages.md),
    [`print_headline()`](https://s3rdia.github.io/qol/reference/messages.md),
    [`print_start_message()`](https://s3rdia.github.io/qol/reference/messages.md),
    [`print_closing()`](https://s3rdia.github.io/qol/reference/messages.md),
    [`print_step()`](https://s3rdia.github.io/qol/reference/messages.md):
    Print out different messages with custom styling to the console.
    (09.04.2026)
  - [`get_message_stack()`](https://s3rdia.github.io/qol/reference/message_helpers.md):
    Get the global message stack for inspection. (09.04.2026)
  - [`set_no_print()`](https://s3rdia.github.io/qol/reference/message_helpers.md):
    Prevents messages being printed to the console globally. Can e.g. be
    used in unit test situations. (09.04.2026)
  - [`print_stack_as_messages()`](https://s3rdia.github.io/qol/reference/message_helpers.md):
    Print the global message stack as message, warning or error to be
    able to receive their signals. (09.04.2026)
  - [`convert_square_brackets()`](https://s3rdia.github.io/qol/reference/message_helpers.md):
    Transforms the format symbols (like {b}{/b}) into the actual console
    readable formattings. (09.04.2026)
  - [`set_up_custom_message()`](https://s3rdia.github.io/qol/reference/messages.md):
    Sets up the basic items for a custom message. These custom types can
    be input into
    [`print_message()`](https://s3rdia.github.io/qol/reference/messages.md)
    and
    [`print_step()`](https://s3rdia.github.io/qol/reference/messages.md).
    (13.04.2026)
- [`hex_to_256()`](https://s3rdia.github.io/qol/reference/hex_ansi.md),
  [`hex_to_ansi()`](https://s3rdia.github.io/qol/reference/hex_ansi.md):
  Generate a 256-color 6x6x6 color cube and apply hex color and font
  weight to a text as ansi codes. (09.04.2026)
- [`round_multi()`](https://s3rdia.github.io/qol/reference/round_values.md):
  Rounds multiple variables at once inside a data frame. (09.04.2026)
- [`report_test_results()`](https://s3rdia.github.io/qol/reference/reporter.md),
  [`test_package()`](https://s3rdia.github.io/qol/reference/reporter.md),
  [`test_single_file()`](https://s3rdia.github.io/qol/reference/reporter.md):
  Print out tinytest results with custom reporting style. (15.04.2026)

#### New functionality

- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md): The
  “:” can now be used in conditions as a placeholder for “starts with”
  (“text:”), “ends with” (“:text”) and “contains” (“:text:”).
  (21.03.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else.()`](https://s3rdia.github.io/qol/reference/if_else.md): All
  functions are now able to handle vectors in a do over loop. Meaning,
  that if using vectors in conditions or assignments, the functions will
  iterate over each vector simultaneously. (21.03.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else.()`](https://s3rdia.github.io/qol/reference/if_else.md): Can be
  used within the new
  [`do_if()`](https://s3rdia.github.io/qol/reference/do_if.md) context.
  (21.03.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else.()`](https://s3rdia.github.io/qol/reference/if_else.md): Since
  the functions now make use of the new
  [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md),
  they are able to do more than just simple variable assignments and can
  also perform calculations. (23.03.2026)
- [`row_calculation()`](https://s3rdia.github.io/qol/reference/row_calculation.md):
  Now has an optional rounding parameter. (23.03.2026)
- [`dummy_data()`](https://s3rdia.github.io/qol/reference/dummy_data.md):
  Added `weight_per_year` variable. (25.03.2026)
- [`build_master()`](https://s3rdia.github.io/qol/reference/build_master.md):
  Added `with_monitor` parameter, which allows to visualize the time
  consumption of the individual scripts. (26.03.2026)
- [`split_by()`](https://s3rdia.github.io/qol/reference/split_by.md):
  Now also outputs NA values. (29.03.2026)
- [`import_data()`](https://s3rdia.github.io/qol/reference/import_export.md),
  [`import_multi()`](https://s3rdia.github.io/qol/reference/import_export.md),
  [`export_data()`](https://s3rdia.github.io/qol/reference/import_export.md),
  [`export_multi()`](https://s3rdia.github.io/qol/reference/import_export.md):
  Now can import and export csv files with file extension txt.
  (30.03.2026)
- [`round_values()`](https://s3rdia.github.io/qol/reference/round_values.md):
  Now is also able to round in multiples of a provided value.
  (09.04.2026)
- [`combine_into_workbook()`](https://s3rdia.github.io/qol/reference/combine_into_workbook.md):
  Now can handle
  [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md)
  results. (10.04.2026)
- [`excel_output_style()`](https://s3rdia.github.io/qol/reference/excel_output_style.md):
  Now accepts multiple title and footnote colors, sizes and boldings.
  (10.04.2026)
- [`excel_output_style()`](https://s3rdia.github.io/qol/reference/excel_output_style.md):
  New option `header_stat_merging` determines how the statistic symbols
  or labels are merged in the column header. As a new standard the
  labels are now not fully merged but in blocks. (10.04.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md):
  Observation selection now also works as do over loop. (12.04.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  New parameter `pct_block` enables percentage calculation inside the
  respective second to last grouping of the row or column variables.
  (12.04.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  If the result expression of a format starts with an “!”, this
  expression will be used in calculations but will be dropped in the
  result table. This can be used to calculate block percentages based on
  a total expression without showing the total in the result table.
  (12.04.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Variable combinations in rows and columns can now also be passed like
  “state + (age sex education)”, which results in “state + age”,
  “state + sex”, “state + education”, with the addition that the results
  with the same root grouping will be sorted together concerning the row
  header variables. For the column sorting there is a new `order_by`
  option with “blocks” for that purpose. (12.04.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  There are new special `var_labels`, which add additional top column
  headers. When assigning labels to variables that start with “block”,
  e.g. “block1” = “Column Percentages”, “block2” = “Row Percentages”,
  these labels will appear as the top line of the column header.
  (12.04.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  Variable combinations in types can now also be passed like “state +
  (age sex education)”, which results in “state + age”, “state + sex”,
  “state + education”. (15.04.2026)
- [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md),
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  Titles and footnotes can now also link to cells “cell:” and to files
  “file:”. (15.04.2026)
- [`libname()`](https://s3rdia.github.io/qol/reference/libname.md): Can
  now optionally filter file list by provided file extensions.
  (16.04.2026)
- [`set_style_options()`](https://s3rdia.github.io/qol/reference/style_options.md):
  Can now save the currently set global options to a rds file.
  (16.04.2026)
- [`get_style_options()`](https://s3rdia.github.io/qol/reference/style_options.md):
  Can now load a rds file and set the contents as global style options.
  (16.04.2026)

#### Changed functionality

- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  Instead of aborting when no values are passed, the function now
  generates a variable to output unweighted results. (26.03.2026)
- `Unit tests`: Moved unit tests completely from `testthat` to
  `tinytest`. `testthat` repeatedly got in the way with its own
  environment, `tinytest` offers more natural conditions and works
  faster. (31.01.2026)
- [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md):
  Removed macro variable usage. (09.04.2026)
- [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  Now returns a list with table, workbook and meta information, which
  can be used with
  [`combine_into_workbook()`](https://s3rdia.github.io/qol/reference/combine_into_workbook.md).
  (10.04.2026)
- [`build_master()`](https://s3rdia.github.io/qol/reference/build_master.md):
  Now only catches R-script files and ignores files of all other types.
  (16.04.2026)

#### Fixed

- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Some examples had a too long running time. Additionally shortened the
  running time of unit tests by ignoring styling options in the larger
  tables. (11.03.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Fixed percentages based on single formatted variable expressions
  couldn’t be computed with by variables. (11.03.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  The column header wasn’t put together correctly, if only multiple
  group percentages were computed. (11.03.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Excel number stored as text error is now ignored in general even if no
  styling is used. This was especially noticeable when generating tables
  with by variables and the `print_miss` option. (11.03.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Even if no styling is used the tables now all receive the named
  regions. (11.03.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Columns are now sorted correctly, if only row or column percentages
  are computed. (11.03.2026)
- [`dummy_data()`](https://s3rdia.github.io/qol/reference/dummy_data.md):
  Now cuts down observations by random sample instead of just the head,
  so that the cut expressions aren’t lost completely. (11.03.2026)
- [`dummy_data()`](https://s3rdia.github.io/qol/reference/dummy_data.md):
  `balance` variable wasn’t calculated correctly, which is now fixed.
  (12.03.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`combine_into_workbook()`](https://s3rdia.github.io/qol/reference/combine_into_workbook.md):
  The `output` parameter wasn’t stored in the meta information list
  which lead to
  [`combine_into_workbook()`](https://s3rdia.github.io/qol/reference/combine_into_workbook.md)
  not able to access it and always output formatted tables. Now the
  `output` parameter is stored in meta information. (24.03.2026)
- [`build_master()`](https://s3rdia.github.io/qol/reference/build_master.md):
  Now ignores the root folder when building the script, to enable
  automatic rebuilding of the script. (26.03.2026)
- [`import_data()`](https://s3rdia.github.io/qol/reference/import_export.md):
  In the examples the file names to read in weren’t correct. This is
  fixed now. (28.03.2026)
- [`split_by()`](https://s3rdia.github.io/qol/reference/split_by.md):
  Should now work inside custom functions. (29.03.2026)
- [`retain_value()`](https://s3rdia.github.io/qol/reference/retain.md),
  `retain_sum()`: On error now return NA instead of the whole data
  frame. (31.01.2026)
- [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md):
  Wide to long transposition now working again as intended. (09.04.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Without column variables each variable in the column header received a
  “\_” at the end, which is not the case anymore. (10.04.2026)
- [`sort_plus()`](https://s3rdia.github.io/qol/reference/sort_plus.md):
  When formats where used for sorting, the temporary sorting variables
  where always put up front instead of inserted in sequential order.
  This is fixed now. (10.04.2026)
- [`keep()`](https://s3rdia.github.io/qol/reference/keep_dropp.md),
  [`dropp()`](https://s3rdia.github.io/qol/reference/keep_dropp.md): If
  a character pattern is used to keep or drop variables and no variable
  matching the pattern is found, the functions now abort with a warning.
  (12.04.2026)
- [`where.()`](https://s3rdia.github.io/qol/reference/where..md): Now
  aborts with a warning if no observations or variables are left in the
  data frame. (13.04.2026)
- [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  Can now rename variables that have blanks in their name. (13.04.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md),
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  If an invalid format is passed, this now throws a warning instead of
  removing all formats silently. (14.04.2026)

#### Optimization

- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else.()`](https://s3rdia.github.io/qol/reference/if_else.md): With
  the new
  [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md)
  they now perform variable assignments and calculations in a single
  pass instead of per iteration. (23.03.2026)
- [`running_number()`](https://s3rdia.github.io/qol/reference/retain.md):
  Now uses faster `data.table` function. (23.03.2026)
- [`round_values()`](https://s3rdia.github.io/qol/reference/round_values.md):
  Now uses vectorized math to reduce memory allocation. (23.03.2026)
- [`dummy_data()`](https://s3rdia.github.io/qol/reference/dummy_data.md):
  Reduced memory allocation. (25.03.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  When using factor or character variables in `class` parameter, the
  check to preserve “.” is now executed on the unique values first and
  only mapped back to the data frame, if there are any replacements
  needed, instead of running a `gsub` every time over the whole vector.
  (28.03.2026)
- [`import_data()`](https://s3rdia.github.io/qol/reference/import_export.md),
  [`import_multi()`](https://s3rdia.github.io/qol/reference/import_export.md):
  [`import_data()`](https://s3rdia.github.io/qol/reference/import_export.md)
  now also accepts a `openxlsx2` workbook as infile and not only a path
  to a workbook. This enables a massive performance boost for
  [`import_multi()`](https://s3rdia.github.io/qol/reference/import_export.md),
  which now passes a workbook to
  [`import_data()`](https://s3rdia.github.io/qol/reference/import_export.md)
  instead of the file path. (28.03.2026)

#### Additionally

- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  `statistics` parameter is now NULL by default to enable group
  percentages to be computed on their own without sums. (11.03.2026)
- Swapped out a variable in abort
  [`split_by()`](https://s3rdia.github.io/qol/reference/split_by.md)
  because of duplicates test, because the test didn’t throw the expected
  error. This was a very rare error because of bad luck with the
  dummy_data sample. The function works as intended. (23.03.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Upped the dummy_data observations in tests to prevent rare errors.
  (23.03.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Omitted table formatting in some tests to make them run quicker.
  (24.03.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md),
  [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  Added missing global options function in the `see also` section.
  (25.03.2026)
- [`import_multi()`](https://s3rdia.github.io/qol/reference/import_export.md),
  [`export_multi()`](https://s3rdia.github.io/qol/reference/import_export.md):
  Added some messages to show progress. (28.03.2026)
- Added repository to DeepWiki and added badge to README. (29.03.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  Added examples for
  [`combine_into_workbook()`](https://s3rdia.github.io/qol/reference/combine_into_workbook.md).
  (10.04.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  When row header labels are suppressed, the excess slashes are now
  removed. (10.04.2026)
- [`compute.()`](https://s3rdia.github.io/qol/reference/compute..md):
  Now throws a warning, if duplicate variable names are used, but goes
  on computing the valid variables. (15.04.2026)

## qol 1.2.2

CRAN release: 2026-03-10

CRAN release on 10.03.2026

#### New functions

- [`round_values()`](https://s3rdia.github.io/qol/reference/round_values.md):
  Rounds values according to the round half up rule. (20.02.2026)

#### New functionality

- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Added `row_pct` and `col_pct` keywords to `pct_group` parameter. With
  this the function can calculate total percentages for rows and columns
  regardless of the respective other dimension. (21.02.2026)
- [`rename_multi()`](https://s3rdia.github.io/qol/reference/rename_multi.md):
  Variable names can now be passed without quotation marks. (28.02.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Percentages based on single formatted variable expressions can now be
  computed with the `pct_value` parameter. (05.03.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  If the `pct_value` or `pct_group` parameters are used but are not part
  of the statistics parameter, they will be automatically added to
  statistics. (05.03.2026)
- [`dummy_data()`](https://s3rdia.github.io/qol/reference/dummy_data.md):
  Reworked the dummy data generation in mutliple ways:
  - Added new variables: NUTS2, NUTS3, number_of_persons, body_height,
    body_weight, income_class, expenses, balance. (09.03.2026)
  - Now generates up to five years. (09.03.2026)
  - Variables are now sorted by year, state, household_id, person_id.
    (09.03.2026)
  - household_id is now numbered individually within each state.
    (09.03.2026)
  - Weights now adapt to the number of observations so that weighted
    results stay roughly the same. (09.03.2026)
  - Brought variety in most of the variables so that different
    distributions aren’t evenly spread anymore. (09.03.2026)
  - Adding NA values is now optional. (09.03.2026)

#### Changed functionality

- [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md),
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`content_report()`](https://s3rdia.github.io/qol/reference/content_report.md):
  Now uses round half up rule for rounding values. (20.02.2026)

#### Fixed

- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  When there was an NA value in the first table column while the row
  label column was deleted, the NA symbol wasn’t set. This is fixed now.
  (12.02.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  If the custom NA symbol is set to a number, Excels number stored as
  text error is now ignored. (12.02.2026)
- [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md):
  Took out a debug print I forgot in the function. (12.02.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  Fixed formats not matching data when computing percentages, if numeric
  values are stored as character. (18.02.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else.()`](https://s3rdia.github.io/qol/reference/if_else.md): When
  passing a vector to a new variable, the functions don’t error any more
  if there are NA values. (22.02.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  Fixed “.” in a variable expression is now preserved as intended.
  (09.03.2026)
- [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md):
  When by variables were used the first by expression was omitted. This
  is fixed now. (09.03.2026)

#### Optimization

- [`dummy_data()`](https://s3rdia.github.io/qol/reference/dummy_data.md):
  Got rid of the loop for generating multiple years at random. Now the
  dummy data is based on a smaller set of observations, which allows
  faster variable generation. Years are only added as cartesian product
  at the end and values altered per year. This allowed the rework
  mentioned above: More variables and more variety in the same amount of
  time as before. (09.03.2026)

#### New Error Checks

- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Added an error check in case all calculations are done and no value
  variable was computed. (05.03.2026)

#### Additionally

- [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md):
  Fixed two of the examples where `list` was missing in formats
  parameter. (14.02.2026)

## qol 1.2.1

CRAN release: 2026-02-11

CRAN release on 11.02.2026

#### New functions

- [`expand_formats()`](https://s3rdia.github.io/qol/reference/expand_formats.md):
  Generates a data frame which contains all nested combinations of the
  provided format labels. (15.01.2026)
- [`set_print_miss()`](https://s3rdia.github.io/qol/reference/qol_options.md),
  [`get_print_miss()`](https://s3rdia.github.io/qol/reference/qol_options.md):
  Additional global setters and getters. (15.01.2026)
- [`concat()`](https://s3rdia.github.io/qol/reference/concat.md):
  Concatenate multiple variables inside a data frame into a new variable
  with automatic or individual padding. (21.01.2026)
- [`sub_string()`](https://s3rdia.github.io/qol/reference/sub_string.md):
  Can extract text from left, right or middle and is able to look up
  characters as start or end position. (22.01.2026)
- [`remove_blanks()`](https://s3rdia.github.io/qol/reference/remove_blanks.md):
  Removes blanks in the expressions of a character variable.
  (24.01.2026)
- [`macro()`](https://s3rdia.github.io/qol/reference/macro.md),
  [`apply_macro()`](https://s3rdia.github.io/qol/reference/macro.md):
  Resolve objects starting with “&” within a text. Functions which can
  print titles, footnotes, variable or statistic labels make use of
  these functions, so that e.g. a title can be passed as “The current
  year is &year” and will be resolved to “The current year is 2026”.
  (24.01.2026)
- [`where.()`](https://s3rdia.github.io/qol/reference/where..md): A
  quick way to filter a data frame and get a direct view of the result.
  (27.01.2026)
- [`free_memory()`](https://s3rdia.github.io/qol/reference/free_memory.md):
  Provides more flexible ways to remove objects from memory.
  (28.01.2026)
- [`import_multi()`](https://s3rdia.github.io/qol/reference/import_export.md):
  Import multiple csv or xlsx files. The function is also capable of
  importing all sheets from multiple xlsx file. (10.02.2026)
- [`export_multi()`](https://s3rdia.github.io/qol/reference/import_export.md):
  Export multiple csv or xlsx files based on a list of data frames. The
  function is also capable of exporting all data frames to multiple
  sheets in one xlsx file. (10.02.2026)
- [`get_duplicate_var_names()`](https://s3rdia.github.io/qol/reference/duplicates.md):
  Checks for duplicate variable names in a data frame, e.g. AGE, age and
  Age. (11.02.2026)
- [`get_duplicate_var_count()`](https://s3rdia.github.io/qol/reference/duplicates.md):
  Counts the number of duplicated variables in a data frame. If a
  variable appears three times, e.g. AGE, age and Age, the variable
  count will be one. (11.02.2026)

#### New functionality

- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md),
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md):
  The new parameter `print_miss` outputs all possible categories of the
  grouping variables based on the provided formats, even if there are no
  observations for a combination. (15.01.2026)
- [`retain_variables()`](https://s3rdia.github.io/qol/reference/retain.md):
  The “:” can now be used as a placeholder for “starts with” (“text:”),
  “ends with” (“:text”) and “contains” (“:text:”). (15.01.2026)
- [`excel_output_style()`](https://s3rdia.github.io/qol/reference/excel_output_style.md):
  New `subheader` parameters which come into play when setting the
  `by_as_subheaders` to TRUE when using
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md).
  The parameters can also be set as global option. (18.01.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  When using by variables with the new styling option `by_as_subheaders`
  the tables aren’t split among multiple sheets, instead the by variable
  expressions are used as subheaders in one big table. (18.01.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md),
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md):
  `statistics` parameter can now be passed without quotation marks.
  (11.02.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  `pct_group` parameter can now be passed without quotation marks.
  (11.02.2026)

#### Changed functionality

- [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md):
  Until now the function always printed a means and a frequencies table
  as default. Now it only prints a frequencies table as default to get
  the main results as fast as possible on screen. The means table can be
  activated again with the new `means` parameter. (17.01.2026)
- [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md):
  When using multiple by variables with excel `output`, worksheets are
  now ordered in provided variable order instead of alternating.
  (17.01.2026)
- [`mark_case()`](https://s3rdia.github.io/qol/reference/retain.md): Now
  outputs a variable with 1/0 instead of TRUE/FALSE. (18.01.2026)
- [`recode.()`](https://s3rdia.github.io/qol/reference/recode.md):
  Removed `new_var` parameter. Recode now doesn’t return the whole data
  frame anymore, but only the recoded variable as a vector. So instead
  of writing `my_data <- my_data |> recode.("age_group", age = age.)`,
  the syntax is now more natural like this
  `my_data[["age_group"]] <- my_data |> recode.(age = age.)`.
  (21.01.2026)
- [`running_number()`](https://s3rdia.github.io/qol/reference/retain.md),
  [`mark_case()`](https://s3rdia.github.io/qol/reference/retain.md),
  [`retain_value()`](https://s3rdia.github.io/qol/reference/retain.md),
  `retain_sum()`: Removed `var_name` parameter. Functions now don’t
  return the whole data frame anymore, but only the retained variable as
  a vector or list of vectors. So instead of writing
  e.g. `my_data <- my_data |> running_number("running")`, the syntax is
  now more natural like this
  `my_data[["running"]] <- my_data |> running_number()`. (22.01.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  When using pre summarised data, the error handling is now less
  restrict. Instead of aborting if the TYPE variable is missing, it is
  now auto generated. Additionally if statistic extensions are missing
  to the value variable names, the function now doesn’t abort, instead
  extensions are now added according to the provided statistics and a
  warning is thrown. (23.01.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  Numeric values stored as characters are now returned as character,
  while originally numeric variables stay numeric. (24.01.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Instead of aborting when no values are passed, the function now
  generates a variable to output unweighted results. (02.02.2026)

#### Fixed

- [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md):
  Mean tables are now printed when by variables are provided.
  (17.01.2026)
- [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md):
  No empty “total” table is printed when by variables are provided.
  (17.01.2026)
- [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md):
  “total” row is not printed anymore, when variables use multilabels and
  are computed with a by group. (17.01.2026)
- Unit test: Fixed global footnote option unit test.
  [`set_titles()`](https://s3rdia.github.io/qol/reference/qol_options.md)
  was called instead of
  [`set_footnotes()`](https://s3rdia.github.io/qol/reference/qol_options.md).
  (18.01.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  When variable names started with the same base name and variable
  labels should be assigned, it could happen that the label of the
  shortest variable was applied to all variables. Now variable labels
  are always assigned from longest to shortest variable name to prevent
  this. (23.01.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  If a variable name was part of another variable label, it could happen
  that the already set label was altered with the label of the variable
  appearing in the label. This can’t happen anymore. (24.01.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  When a factor variable is used as class variable and a factor level
  has a “.” in it, it is now output as provided instead of the “.” being
  converted to “!!!”. (24.01.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  When a character variable is used as class variable and there is a “.”
  in an expression, the function doesn’t error anymore. (24.01.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  When removing the value variable label with “” from the column header,
  so that the header line is removed, the alternation of the header
  lines won’t mess up anymore. (28.01.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  The function ran into an error when statistic labels where set in the
  variable labels parameter. This is no more possible. (28.01.2026)
- [`build_master()`](https://s3rdia.github.io/qol/reference/build_master.md):
  Added [`library(qol)`](https://github.com/s3rdia/qol) to the top of
  the file. Loading the package is neccessary so that the
  [`libname()`](https://s3rdia.github.io/qol/reference/libname.md)
  functions are able to run. (29.01.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Percentages could have the wrong number of decimal places, if the
  group percentage variable name ended in a specific way and a number.
  (05.02.2026)

#### Optimization

- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  When only statistics based on sums are selected, the function already
  pre summarises the data frame, to apply the formats on a much smaller
  data frame. When using nesting = “all”/“single” the data frame is now
  pre summarised a second time before applying formats, this time only
  using the grouping variables of the combination beeing processed. This
  drastically cuts down memory allocation - especially for larger data
  frames - and speeds up every iteration significantly. In addition to
  this function
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md)
  benefits greatly from this optimization. (16.01.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md):
  When using by variables in excel `output`, the new `print_miss` option
  enables a shortcut in formatting the sheets after the first one. Since
  the option guarantees that all follow up sheets are printed with the
  exact same table width and height, because all categories are printed,
  only the first sheet must be formatted. All other sheets can clone the
  entire style from the first sheet. (17.01.2026)
- [`replace_except()`](https://s3rdia.github.io/qol/reference/replace_except.md):
  Got rid of the nested for loop. This saves time in
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md)
  on larger data frames. (17.01.2026)
- `reorder_combination()`: Reordering is now only done on unique vector
  values instead of a whole larger vector. This saves time in
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md)
  on larger data frames. (17.01.2026)

#### New Error Checks

- [`combine_into_workbook()`](https://s3rdia.github.io/qol/reference/combine_into_workbook.md):
  Added an error check in case a provided object is no
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md)
  result list. (17.01.2026)
- [`discrete_format()`](https://s3rdia.github.io/qol/reference/formats.md),
  [`interval_format()`](https://s3rdia.github.io/qol/reference/formats.md):
  Added an error check in case something other than list elements are
  provided. (29.01.2026)

#### Additionally

- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Removed c() in examples where not necessary. (24.01.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md): Now
  outputs a message on how many observations have been removed and how
  many are left. (27.01.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`combine_into_workbook()`](https://s3rdia.github.io/qol/reference/combine_into_workbook.md):
  Adjusted examples. (02.02.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else_if.()`](https://s3rdia.github.io/qol/reference/if_else.md),
  [`else.()`](https://s3rdia.github.io/qol/reference/if_else.md): If
  used inside a function, these functions should now be able to catch
  the original variable name passed into the parent function.
  (10.02.2026)
- `content_report`: Added duplicate variable count to global
  information. (11.02.2026)

## qol 1.2.0

CRAN release: 2026-01-13

CRAN release on 13.01.2026

#### New functions

- [`vars_between()`](https://s3rdia.github.io/qol/reference/vars_between.md):
  Get variable names between two variables in a data frame. (21.12.2025)
- [`convert_factor()`](https://s3rdia.github.io/qol/reference/convert_variables.md):
  Converts all given variables to factor. (23.12.2025)
- [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md):
  Format driven transposition, which is able to do more than just
  transpose values. (27.12.2025)
- [`sort_plus()`](https://s3rdia.github.io/qol/reference/sort_plus.md):
  Sort data frame observations with some additions. (27.12.2025)
- [`split_by()`](https://s3rdia.github.io/qol/reference/split_by.md):
  Since `split_by_var()` didn’t have any benefit, `split_by_var()` and
  `split_by_condition()` are now fused into one function. Additionally
  to give the new function more power, formats can be used to not only
  split up a data frame by the actual values in the data frame, but also
  into the desired ones passed with a format. Using multilabels it is
  also possible to generate completely new values and therefore data
  frames on the fly. (30.12.2025)
- `set()`: Stack data frames by column names with optional character
  compression. (30.12.2025)
- Error handling functions:
  - [`resolve_intersection()`](https://s3rdia.github.io/qol/reference/error_handling.md):
    Compares if two vectors have intersecting values. (02.01.2026)
  - [`part_of_df()`](https://s3rdia.github.io/qol/reference/error_handling.md):
    Check if variable names are part of a data frame. (02.01.2026)
  - [`remove_doubled_values()`](https://s3rdia.github.io/qol/reference/error_handling.md):
    Remove values from a vector that appear more than once. (02.01.2026)
  - [`check_weight()`](https://s3rdia.github.io/qol/reference/error_handling.md):
    Check whether a suitable weight variable was provided. (02.01.2026)
- [`rename_multi()`](https://s3rdia.github.io/qol/reference/rename_multi.md):
  Rename one or more variables. (02.01.2026)
- [`retain_variables()`](https://s3rdia.github.io/qol/reference/retain.md):
  Order variables to the front or back of a data frame. Can also add
  empty variables. (04.01.2026)
- [`add_variable_range()`](https://s3rdia.github.io/qol/reference/add_variable_range.md):
  Add empty variables to a data frame in the provided range.
  (04.01.2026)
- Global style options:
  - [`set_style_options()`](https://s3rdia.github.io/qol/reference/style_options.md):
    Sets the options from
    [`excel_output_style()`](https://s3rdia.github.io/qol/reference/excel_output_style.md)
    and
    [`number_format_style()`](https://s3rdia.github.io/qol/reference/number_format_style.md)
    to a global environment so that every function which is capable of
    outputting styled Excel workbooks can use them without passing the
    `style` parameter every time individually. (06.01.2026)
  - [`get_style_options()`](https://s3rdia.github.io/qol/reference/style_options.md):
    Print the currently set global options. (06.01.2026)
  - [`reset_style_options()`](https://s3rdia.github.io/qol/reference/style_options.md):
    Set global style options to default values of
    [`excel_output_style()`](https://s3rdia.github.io/qol/reference/excel_output_style.md)
    and
    [`number_format_style()`](https://s3rdia.github.io/qol/reference/number_format_style.md).
    (06.01.2026)
  - [`close_file()`](https://s3rdia.github.io/qol/reference/style_options.md):
    A simple, more readable wrapper for setting file parameter to NULL.
    (07.01.2026)
  - `set_variable_labels()`, `get_variable_labels()`,
    `set_stat_labels()`, `get_stat_labels()`,
    [`set_print()`](https://s3rdia.github.io/qol/reference/qol_options.md),
    [`get_print()`](https://s3rdia.github.io/qol/reference/qol_options.md),
    [`set_monitor()`](https://s3rdia.github.io/qol/reference/qol_options.md),
    [`get_monitor()`](https://s3rdia.github.io/qol/reference/qol_options.md),
    [`set_na.rm()`](https://s3rdia.github.io/qol/reference/qol_options.md),
    [`get_na.rm()`](https://s3rdia.github.io/qol/reference/qol_options.md):
    Additional global setters and getters. (07.01.2026)
  - [`set_output()`](https://s3rdia.github.io/qol/reference/qol_options.md),
    [`get_output()`](https://s3rdia.github.io/qol/reference/qol_options.md):
    Additional global setters and getters. (11.01.2026)
  - [`set_titles()`](https://s3rdia.github.io/qol/reference/qol_options.md),
    [`get_titles()`](https://s3rdia.github.io/qol/reference/qol_options.md),
    [`set_footnotes()`](https://s3rdia.github.io/qol/reference/qol_options.md),
    [`get_footnotes()`](https://s3rdia.github.io/qol/reference/qol_options.md):
    Additional global setters and getters. (11.01.2026)
- [`content_report()`](https://s3rdia.github.io/qol/reference/content_report.md):
  Collects and prints global and per variable information about the
  provided data frame. (08.01.2026)
- [`import_data()`](https://s3rdia.github.io/qol/reference/import_export.md),
  [`export_data()`](https://s3rdia.github.io/qol/reference/import_export.md):
  Lightweight import and export for csv and xlsx files. (10.01.2026)
- [`first_row_as_names()`](https://s3rdia.github.io/qol/reference/first_row_as_names.md):
  Sets the values of the first data frame row as variable names and
  deletes first row. (10.01.2026)
- [`qol_news()`](https://s3rdia.github.io/qol/reference/qol_news.md):
  Opens changelog GitHub Page. (11.01.2026)

#### New functionality

- [`inverse()`](https://s3rdia.github.io/qol/reference/inverse.md): Now
  supports variable names written without quotation marks. (21.12.2025)
- [`keep()`](https://s3rdia.github.io/qol/reference/keep_dropp.md)/[`dropp()`](https://s3rdia.github.io/qol/reference/keep_dropp.md):
  Now support variable ranges, like “state:income”. (21.12.2025)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Removed `pre_summed` parameter. Instead the function now checks on
  it’s own, whether the provided data frame is pre summarised or not.
  (23.12.2025)
- [`dots_to_char()`](https://s3rdia.github.io/qol/reference/convert_arguments.md):
  Renamed from
  [`args_to_char()`](https://s3rdia.github.io/qol/reference/convert_arguments.md)
  and is now able to get the original argument from up the environment
  tree and return it as character vector. (02.01.2026)
- [`args_to_char()`](https://s3rdia.github.io/qol/reference/convert_arguments.md):
  Now converts the contents of a given argument to a character vector.
  (02.01.2026)
- [`excel_output_style()`](https://s3rdia.github.io/qol/reference/excel_output_style.md):
  Parameter `file` is now split up into `save_path` and `file` (meaning
  just the file name + extension). (06.01.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md),
  [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  The `style` parameter is now set to the new global styling options as
  default instead of
  [`excel_output_style()`](https://s3rdia.github.io/qol/reference/excel_output_style.md).
  (06.01.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  The `var_labels` and `stat_labels` parameter is now set to the new
  global options as default. (07.01.2026)
- In general: New global options for `print`, `monitor` and `na.rm` have
  been implemented into the functions capable of using them.
  (07.01.2026)
- [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md): If only
  a single variable name is provided, it is now evaluated as
  !is.na(var_name). (10.01.2026)
- [`retain_value()`](https://s3rdia.github.io/qol/reference/retain.md):
  Reworked iternally, can now also handle character variables.
  (10.01.2026)
- [`excel_output_style()`](https://s3rdia.github.io/qol/reference/excel_output_style.md):
  New parameters `as_heatmap`, `heatmap_low_color`,
  `heatmap_middle_color` and `heatmap_high_color`. These can also be set
  as global options. If `as_heatmap` is TRUE the tables from
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md)
  and
  [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md)
  receive a conditional formatting. (11.01.2026)
- [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md):
  Now has a new parameter `show_total` to control output of row and
  column totals. (11.01.2026)
- [`keep()`](https://s3rdia.github.io/qol/reference/keep_dropp.md)/[`dropp()`](https://s3rdia.github.io/qol/reference/keep_dropp.md):
  The “:” can now be used as a placeholder for “starts with” (“text:”),
  “ends with” (“:text”) and “contains” (“:text:”). (12.01.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Is now able to generate ‘pct_value’ statistic without outputting
  additional ‘sum’ values. (12.01.2026)
- [`build_master()`](https://s3rdia.github.io/qol/reference/build_master.md):
  Now generates a code block which can rebuilt the master file.
  Additionally the folder structure is now generated in code blocks
  which can open the folders and files. Overall gave the master file a
  bit more visual structure. (12.01.2026)

#### Removed

- `split_by_var()` and `split_by_condition()`: See comment under ‘New
  functions’. (30.12.2025)
- `is_numeric()`: There was simply no benefit. (02.01.2026)

#### Fixed

- [`keep()`](https://s3rdia.github.io/qol/reference/keep_dropp.md):
  Variables where always output in provided order. order_vars = FALSE
  (default) will now output variables in order of appearance.
  (21.12.2025)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Now checks if a column combination is also part of the row
  combinations. (22.12.2025)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Fixed row header variables where sorted alphabetically instead of in
  provided order. Bug was introduced in version 1.1.1. (23.12.2025)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Fixed by variables could be sorted in the wrong order. (30.12.2025)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Added missing format for variable ‘state’ in examples. (02.01.2026)
- [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md):
  ‘formats’ parameter was missing a ‘=’ in examples. (02.01.2026)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  Group percentages with nesting = “all” or “single” and na.rm = TRUE
  are now computed as intended. (02.01.2026)
- `handle_cell_styles()`: Set apply_font and font_id in a save way to
  prevent warnings. (04.01.2026, thanks to
  [@JanMarvin](https://github.com/JanMarvin))
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  Removed conversion to numeric values before applying formats, which
  could lead to not matching formats, if a numeric value was
  intentionally stored as character value. (07.01.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  When na.rm was TRUE and many table cells where generated while only
  having few observations, it could happen that some combinations
  weren’t generated and a result mismatch happened. Results are now
  joined instead of cbind together to be safe. (11.01.2026)

#### Optimization

- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  Now uses faster
  [`collapse::na_omit`](https://fastverse.org/collapse/reference/efficient-programming.html)
  for NA removal. (27.12.2025)
- [`dummy_data()`](https://s3rdia.github.io/qol/reference/dummy_data.md):
  Optimized and now just takes half the time to generate data.
  (27.12.2025)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  Swapped in more `collapse` functions. Turned off sorting of
  [`collapse::GRP`](https://fastverse.org/collapse/reference/GRP.html)
  when using the shortcut route. (28.12.2025)
- `apply_formats()`: NA value subsetting is now only done once and not
  twice with interval formats.
  [`data.table::setkey`](https://rdrr.io/pkg/data.table/man/setkey.html)
  is now only called on the format data frame. (28.12.2025)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md):
  When na.rm option is TRUE and only statistics based on sums are
  selected,
  [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md)
  is now able to take the shortcut route. This also gives
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md) a
  huge performance boost when na.rm option is TRUE. (29.12.2025)
- In general: Swapped in more `collapse` functions. (29.12.2025)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  If more than two group percentages have to be computed, any additional
  one gets computed faster, because they are computed on a smaller data
  frame. (29.12.2025)
- In general: Error handling has been generalized in many places to make
  it more robust and get a better overview. (02.01.2026)
- `apply_format()`: Removed redundant data.table transformations.
  (11.01.2026)

#### New Error Checks

- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Added an error check in case a variable combination was provided,
  which is not part of a pre summarised data frame. (23.12.2025)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md)
  and
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Added an error check in case an invalid statistic is provided.
  (29.12.2025)
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md)
  and
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Added an error check in case an invalid type is provided. (02.01.2026)
- [`recode_multi()`](https://s3rdia.github.io/qol/reference/recode.md):
  Added an error check in case an unknown object is provided.
  (02.01.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md),
  [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  Added check if specified save path exists. (08.01.2026)
- [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  Added check for output. (11.01.2026)

#### Additionally

- Restructured some “Small Helpers” into “Renaming” and “Variable
  Selection”. (21.12.2025)
- Adjusted some warning messages. (22.12.2025)
- Added some comments to the heavier functions, to enhance visual code
  structure. (22.12.2025)
- Added
  [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md)
  and
  [`sort_plus()`](https://s3rdia.github.io/qol/reference/sort_plus.md)
  examples to the README. (27.12.2025)
- [`discrete_format()`](https://s3rdia.github.io/qol/reference/formats.md)
  and
  [`interval_format()`](https://s3rdia.github.io/qol/reference/formats.md):
  Labels will now be converted to numeric if they are all numeric.
  (02.01.2026)
- In general: Added more messages to display what functions do.
  (03.01.2026)
- [`retain_value()`](https://s3rdia.github.io/qol/reference/retain.md),
  `retain_sum()`: `value` parameter is now called `values`. (10.01.2026)
- [`mark_case()`](https://s3rdia.github.io/qol/reference/retain.md),
  [`retain_value()`](https://s3rdia.github.io/qol/reference/retain.md),
  `retain_sum()`: Adjusted unit tests to something that actually makes
  sense. (10.01.2026)
- In general: Added some unit tests on file saving and retrieving.
  (10.01.2026)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md),
  [`frequencies()`](https://s3rdia.github.io/qol/reference/frequencies.md),
  [`crosstabs()`](https://s3rdia.github.io/qol/reference/crosstabs.md),
  [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md):
  Updated examples to show how a file is saved via the style element.
  (13.01.2026)

#### GitHub related

- Updated article on further comparison with SAS on import csv and xlsx
  and
  [`content_report()`](https://s3rdia.github.io/qol/reference/content_report.md)
  as well as the new
  [`if.()`](https://s3rdia.github.io/qol/reference/if_else.md) selection
  with only providing a variable name. Also added
  [`transpose_plus()`](https://s3rdia.github.io/qol/reference/transpose_plus.md)
  example and selecting ranges with
  [`keep()`](https://s3rdia.github.io/qol/reference/keep_dropp.md)/[`dropp()`](https://s3rdia.github.io/qol/reference/keep_dropp.md).
  (12.01.2026)

## qol 1.1.1

CRAN release: 2025-12-13

CRAN release on 13.12.2025

#### New functions

- [`multi_join()`](https://s3rdia.github.io/qol/reference/multi_join.md):
  Join two or more data frames together in one operation. (30.11.2025)
- [`libname()`](https://s3rdia.github.io/qol/reference/libname.md):
  Check if path exists and retrieve files. (04.12.2025)

#### Fixed

- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Fixed multi layered column header labels where not applied correct.
  (28.11.2025)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Fixed incorrect column order when using order_by “values” while
  variable names have underscores. (04.12.2025)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Using pre summed data now also works, if variable names carry
  underscores. (04.12.2025)

#### GitHub related

- Added article comparing this package with SAS even further.
  (02.12.2025)

## qol 1.1.0

CRAN release: 2025-11-20

CRAN release on 20.11.2025

#### New functions

- [`build_master()`](https://s3rdia.github.io/qol/reference/build_master.md):
  Reads a given folder structure, which contains scripts, and builds a
  master script as a markdown file. (18.10.2025)
- [`build_rstheme()`](https://s3rdia.github.io/qol/reference/build_rstheme.md):
  Build a complete theme file, which can be used to change the visual
  appearance of RStudio. (23.10.2025)
- [`combine_into_workbook()`](https://s3rdia.github.io/qol/reference/combine_into_workbook.md):
  Combines any number of tables created with
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md)
  into one workbook and styles them according to their meta information.
  (26.10.2025)
- [`replace_except()`](https://s3rdia.github.io/qol/reference/replace_except.md):
  Replaces a provided pattern with another, while protecting exceptions.
  (29.10.2025)
- [`mark_case()`](https://s3rdia.github.io/qol/reference/retain.md):
  Marks first or last cases within a provided group. (31.10.2025)
- [`retain_value()`](https://s3rdia.github.io/qol/reference/retain.md):
  Retains the first value for all cases of the same group. (31.10.2025)
- `retain_sum()`: Retains the summarised values for all cases of the
  same group. (31.10.2025)

#### New functionality

- [`interval_format()`](https://s3rdia.github.io/qol/reference/formats.md):
  Implemented keywords “low”and “high” with which one can define pseudo
  low or high values, if one doesn’t know, what the minimum or maximum
  value of a variable is. (20.10.2025)
- [`discrete_format()`](https://s3rdia.github.io/qol/reference/formats.md):
  Implemented keyword “other” with which one can catch any other value
  not covered by the explicitly specified values. (27.10.2025)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Now returns styling meta information as a third list element. This
  meta information can be used by
  [`combine_into_workbook()`](https://s3rdia.github.io/qol/reference/combine_into_workbook.md).
  (26.10.2025)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Now supports underscores in variable names. (29.10.2025)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Added new column ordering possibilities by “columns” or
  “values_stats”. (03.11.2025)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Can now output tables even though no column variables are specified.
  (05.11.2025)

#### Fixed

- In
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md)
  the header and table row heights as well as the column widths set by
  the style option where 1 row/column to short. (14.10.2025)
- In
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md)
  the row heights didn’t catch the whole table. (14.10.2025)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md)
  ran into an error, if a variable was provided as pct_group, which was
  not part of the row and column variables. (14.10.2025)
- Fixed typos in frequencies examples, where it said “frequency” instead
  of “frequencies”. (18.10.2025)
- In Excel outputs the number stored as text error is now ignored.
  (19.10.2025, thanks to [@JanMarvin](https://github.com/JanMarvin))
- Fixed table length captured with too many rows. (19.10.2025)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Fixed order_by stats not working as intended in some cases.
  (03.11.2025)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Fixed table rows not ordered correctly in some cases. (03.11.2025)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Depending on variable constellation and ordering of the column header
  it could happen, that the header wasn’t merged correct in the Excel
  workbook. This was fixed. (04.11.2025)
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md):
  Doesn’t run into an error, if the table only consists of one value
  column. (05.11.2025)

#### Changed functionality

- In
  [`excel_output_style()`](https://s3rdia.github.io/qol/reference/excel_output_style.md)
  the options `column_widths` and `row_heights` now start at the first
  column/row instead of the beginning of the table. (19.10.2025)
- In
  [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md),
  if summarised values should be merged back, the variables TYPE,
  TYPE_NR and DEPTHS are now not merged back anymore. (31.10.2025)

#### Additionally

- Added missing functions
  [`export_with_style()`](https://s3rdia.github.io/qol/reference/export_with_style.md)
  and
  [`get_excel_range()`](https://s3rdia.github.io/qol/reference/get_excel_range.md)
  to the ?qol overview page. (14.10.2025)
- Added information to the startup message to use ?qol to get an
  overview. (14.10.2025)
- Now using openxlsx2 helper to convert row and column numbers to Excel
  ranges. (19.10.2025, thanks to
  [@JanMarvin](https://github.com/JanMarvin))
- All Excel tables now have named ranges for the table and the values.
  (19.10.2025, thanks to [@JanMarvin](https://github.com/JanMarvin))
- Added an example to the README showing how to save an Excel workbook
  to the filesystem. (19.10.2025)
- Used lintr package for some code cleanup. (20.10.2025, thanks to
  [@JanMarvin](https://github.com/JanMarvin) for the advise)
- Added custom theme section to the README. (23.10.2025)
- Added message, if a format is applied to a factor variable.
  (27.10.2025)
- Excel workbooks will now only be opened in interactive sessions.
  (29.10.2025, thanks to [@JanMarvin](https://github.com/JanMarvin))
- Corrected typos in snippets. (03.11.2025)

#### GitHub related

- Added article comparing this package with SAS. (14.10.2025)
- Changed GitHub Page style. (14.10.2025)
- Added example themes with corresponding code. (23.10.2025)

## qol 1.0.2

CRAN release: 2025-10-14

CRAN release on 14.10.2025

#### DESCRIPTION file

- Fixed brackets in DESCRIPTION so that auto linking works.
- Added another URL.

#### Fixed

- There could be an error in
  [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md),
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md)
  and
  [`args_to_char()`](https://s3rdia.github.io/qol/reference/convert_arguments.md),
  if there where to many variables provided.
- [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md)
  ran into an error, if a value label from a format contained a “.”.
- [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md)
  could lead to wrong results if the pre_summed option was used and a
  variable was part of multiple combinations in the summarised data.

#### Changed functionality

- In
  [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md),
  when types are defined, the total row is now removed if not explicitly
  defined as type.
- In
  [`summarise_plus()`](https://s3rdia.github.io/qol/reference/summarise_plus.md),
  when the nesting option “deepest” is used, the variables TYPE, TYPE_NR
  and DEPTHS are now also generated.

#### Unit tests

- Adjusted tests according to changed functionalities

#### Additionally

- Added openxlsx2 as import in the qol main help file
- Corrected a typo in a warning message in
  [`any_table()`](https://s3rdia.github.io/qol/reference/any_table.md)
  concerning variable order.

## qol 1.0.1

CRAN release: 2025-10-10

CRAN release on 10.10.2025

- Added references to specific SAS functions in the description field of
  the Description file where they are mentioned.
- Removed specific seed in R/dummy_data.R
- Fixed a bug in dummy_data where it could happen that not enough
  observations where generated.

## qol 1.0.0

- Initial CRAN submission.
