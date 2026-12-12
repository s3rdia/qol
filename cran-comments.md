# Resubmission qol 1.3.6
Last CRAN release was on 25.10.2026.

### New functionality

* `combine_into_workbook()`, `create_table_of_contents()`: Are now able to set different colors for the subheader fonts.
* `sub_string()`: New parameters `include_from` and `include_to` control whether the text to find entered in `from` and `to` is included in the substring or not.
* `sub_string()`: New parameter `search_from_end` looks up the text to find entered in `from` and `to` from the end instead of the front to find last occurences.
* `sub_string()`: `from` and `to` now accept numeric vectors to enable individual positions.
* `if.()`, `else_if.()`, `ifelse_multi()`, `where.()`, `do_if()`, `split_by()`: In the SAS like writing style it is now possible to negate conditions with the keyword `not` like `not (age < 18)`.
* `any_table()`, `export_with_style()`: `var_labels` parameter now converts macro variables passed as character for the list names. In `any_table()` additionally for the `stat_labels`.
* `summarise_plus()`, `any_table()`, `transpose_plus()`: Macro variables can now be used as variable names, if specific statistics per variable were passed into the `statistics` parameter.
* `rename_multi()`: Macro variables can now be used in both the old and the new variable names.
* `compute.()`: Macro variables can now be used in the names of newly created variables.
* `multi_join()`: Unquoted variables in the `on` parameter can now refer to parameters of an enclosing custom function.
* `rename_multi()`: New `copy` parameter adds renamed copies of the old variables instead of renaming the originals.
* `discrete_format()`: New `.copy` keyword adds provided values as labels.
* `discrete_format()`, `interval_format()`: New `.total` keyword includes all values of the variable the format is applied to. In `interval_format()` it behaves like `c("low", "high")`, in `discrete_format()` it is resolved to the unique values of the variable when the format is applied.
* `excel_output_style()`: New parameter `heatmap_region` controls whether the `any_table()` heatmap is scaled across the whole table, per statistic block, per column, per row or per block of the first row variable.
* `ifelse_multi()`: The assignments can now also be calculations and not just plain values or variables.
* `load_file()`, `save_file()`: The `keep` and `keep_list` parameters now support the same range writing styles as `keep()` and `dropp()`, e.g. colon ranges (`age:education`) and hyphen pattern ranges (`age1-age3`).
* `mark_case()`: New `sort` parameter uses all provided `by` variables to form the group instead of only the last one.
* `any_table()`: The variable names created via the `compute` parameter can now be used as statistic names in the `statistics` parameter, so the computed variables can be sorted in a specific order, e.g. `statistics = c("myvar_max", "sum", "another_var_pct", "freq")`.

### Changed functionality

* `excel_output_style()`: Reduced all font sizes which were 10 to 9 to.
* `discrete_format()`: The keyword `other` is now called `.other` and is resolved when the format is applied.
* `running_number()`, `mark_case()`, `retain_value()`: These functions no longer reorder the provided data frame. `running_number()` and `mark_case()` generate the groups without creating a sorted copy.
* `multi_join()`: NA values in join key variables are now sorted to the end.

### Fixed

* `any_table()`: The default `pct_group` now ignores the internal pseudo column variable. With an empty `columns` parameter the percentages are computed within the last real variable instead of every row adding up to 100 %.
* `summarise_plus()`, `any_table()`: The note about missing values being dropped for percentile calculations is now only printed once per value variable instead of once per computed statistic and variable combination.
* `retain_stat()`: Should now work within `compute.()` when using multiple `by` variables.
* `any_table()`: Doesn't error anymore when using the keywords `row_pct` and `col_pct` on their own in the `pct_group` parameter.
* `set_labels()`: When entering NULL the function put out an error instead of resetting the labels. This is fixed now.
* `combine_into_workbook()`: When the `print_miss` parameter is used in one of the tables the respective first sheet of this table series is now used to clone the style from instead of the first sheet of the whole workbook.
* `combine_into_workbook()`: Individual table styles are now fully applied to the respective sheets.
* `any_table()`: Formatted variables in the column header now have their expressions displayed in order of the format even if an expression is missing at the time of the table pivoting.
* `export_multi()`: When passing a plain list without storing it into an object first, then now a generic filename is set instead of the function erroring.
* `create_table_of_contents()`: Empty titles caused the table of contents page to have a small column width for the title column. This is fixed now.
* `summarise_plus()`: When a list with specific statistics per variable were passed into the `statistics` parameter, the variable names were always converted into lower case names. This could lead to variable names not found in the data frame, if they are not written in all lower case. Now they are kept as they are passed.
* `discrete_format()`: When the `other` keyword was used, numbers stored as texts were always converted into numeric values. Now they are kept as character, if `as_character` is TRUE.
* `summarise_plus()`, `retain_value()`: There seems to be a rare edge case bug happening when an unknown encoding of a character variable is passed to collapse grouping. Problem is, the bug isn't reproducable reliable. So now there is an utf8 conversion happeinging before grouping to guarantee that there is always a known encodig.
* `any_table()`: In case value variables with a statistics extension are passed then they now don't receive a second extension anymore, which broke the column header.
* `if.()`, `else_if.()`: In a do-over-loop situation the conditions printed in the console displayed the vector names instead of the vector elements. This is fixed now.
* `any_table()`: If variables in not pre summed datasets already had statistic extensions in their variable names, the column order was corrupted. This is fixed now.
* Argument conversion: Unevaluated function parameters are now inspected without forcing promises, preventing promise evaluation warnings.
* `any_table()`: `var_labels` no longer overwrite value expressions when a variable name is identical to a value expression.
* Argument conversion: General call expressions like `vekMerkmale[[i]]` passed to a custom wrapper function inside a loop are now evaluated to their actual values instead of being converted to their tokens.
* `if.()`, `else_if.()`, `else.()`, `where.()`: External variables are now also resolved in enclosing environments, so conditions using variables defined outside the calling frame work inside custom functions.
* `if.()`: Using the `delete` keyword no longer removes observations where the condition evaluates to NA.
* `save_file_multi()`, `load_file_multi()`: `keep_list` now also accepts a vector or a list of vectors stored in an object.
* `macro()`, `apply_macro()`: Macro variables passed through wrapper function arguments are now also resolved inside `compute.()`.
* `recode.()`, `recode_multi()`: Variable names can now be passed through parameters of an enclosing custom function. This also works when `recode.()` is used inside `compute.()`.
* `save_file()`, `load_file()`: Unquoted variable names in the `keep` parameter are now resolved correctly instead of erroring.
* `compute.()`: Variables created in one assignment are now also visible to qol functions used in later assignments of the same call, e.g. `compute.(BMI = ..., BMI_mean = retain_stat(BMI, statistics = "mean"))`. Before, these functions received a stale copy of the data frame and the new variable was reported as missing.
* `summarise_plus()`: When no `values` were provided but a `weight` variable was, only the unweighted frequency was returned. Now weighted and unweighted frequencies are computed.
* `compute.()`: In a do over loop, vectors of length 1 are now treated as fixed values instead of aborting because of unequal lengths.
* `transpose_plus()`: The pivoted columns are now put into the user provided order even if a category is missing in the first preserve group. Before, they were ordered by their first appearance.
* `compute.()`: Notes, warnings and errors from qol functions used inside `compute.()` are now displayed. Before, they were suppressed, so failing calls could look like they ran without an error.
* `summarise_plus()`, `any_table()`, `transpose_plus()`: Variables provided more than once in a `statistics` list are now deduplicated beforehand, so they no longer trigger a "variables are provided more than once" warning.
* `any_table()`: Variables with underscores in their names passed into a `statistics` list are no longer silently dropped.
* `combine_into_workbook()`: Table of contents sheet wasn't selected in older versions of `openxlsx2`. This is fixed now.

### Optimization

* `remove_blanks()`: Blank removal is now only performed on the unique values which are matched back afterwards.
* `concat()`: Now using a lookup table to determine the paddings instead of building them per observation.
* `running_number()`, `mark_case()`, `retain_value()`: Groups are now computed directly with `collapse::GRP()` group ids and `data.table::rowid()` instead of sorting a copy of the data frame. This removes the sorted-copy allocation and speeds up the `sort = TRUE` paths substantially.

### Additionally

* `any_table()`: Added the `block` keywords within `var_labels` to the first example.
* `create_table_of_contents()`: Now sets the table of contents sheet to active, so the intended view is also achieved with openxlsx2 as of v1.31.
* `else.()`: The condition label printed for an assignment now reads "Not handled by previous conditions".
* `README`, `DESCRIPTION`: Removed `DeepWiki` link because it caused false positives in CRAN checks lately.
* `combine_into_workbook()`: The error message for an unknown object now names the corresponding object.


## R CMD check results

0 errors | 0 warnings | 0 note
