#' Create Format Container
#'
#' @name formats
#'
#' @description
#' Create a format container which stores discrete or interval values
#' with corresponding labels that can be applied by using functions capable of
#' using formats.
#'
#' Create a format container independent from any data frame. Define which values
#' should be recoded into which new categories, if the format is applied to
#' a variable in a data frame.
#' It is possible to assign a single value to multiple new categories to create
#' a multilabel.
#' It is recommended to let format names end with a dot to make them stand out.
#'
#' @param ... List all the desired recodings/recoding ranges. Every element containsa text for
#' the new category name and the values/value ranges which should be recoded into this new category.
#' The keyword `.copy` can be used as a category name to keep the passed values unchanged
#' as labels, e.g. `".copy" = 15:34` creates the same rows as
#' `data.frame(value = 15:34, label = as.character(15:34))`.
#'
#' The keyword `.total` can be used as a value to include all unique values of the
#' variable the format is applied to. In `interval_format()` it is a shortcut for
#' `c("low", "high")`. In `discrete_format()` it is resolved when the format is
#' applied, because the values of the variable are only known at that point.
#'
#' The keyword `.other` can be used as a value in `discrete_format()` to catch
#' all values which are not covered by the explicitly specified values. It is
#' resolved when the format is applied.
#' @param include_lower TRUE by default. Whether to include lower bound value in
#' interval formats.
#' @param include_upper FALSE by default. Whether to include upper bound value in
#' interval formats.
#' @param as_character FALSE by default. By default labels which are all numeric
#' are converted to numeric. Set this to TRUE to prevent this, for example to keep
#' values with leading zeros intact, like "00110" instead of 110.
#'
#' @details
#' The concept of having formats as molds or stencils to put the data through, is inspired by
#' 'SAS' formats. In 'SAS' formats are defined with the procedure Proc Formats, which is adapted
#' with [discrete_format()] and [interval_format()]. Here you can define, which values
#' should be transferred into which result categories. This is completely detached from the data
#' your working with.
#'
#' The great thing about this is, that one can not only label and recode values, but one can also
#' define so called multilabels. Meaning, one original value can be transferred into multiple
#' result categories.
#'
#' A cell in a data frame can only hold one distinct value, which is normally a good thing.
#' But let's say you want to convert single ages into age categories. The age "3" for example
#' could go into the category "under 6", but also in "under 12", "under 18" and "total". Normally
#' you would compute additional variables, which hold the different categorizations, or you could also
#' double up the observations for each category. Both ways would just bloat up the data frame and
#' cost additional memory, particularly if you work with big data sets.
#'
#' With these format containers, you just keep a small reference of original values and result
#' categories. Formats and data find their way together only just before computing the results,
#' meaning the original data frame can be passed into a function capable of handling formats (see below),
#' without any data transformation beforehand. You just tell the function which format should
#' be applied to which variable. That's it. The function handles the rest and outputs all the
#' desired categories.
#'
#' This method is very memory efficient, readable and user friendly for creating larger and more
#' complex outputs at the same time.
#'
#' @return
#' Returns a data table which contains the values/value ranges with the corresponding labels
#'
#' @seealso
#' Functions that can handle formats: [summarise_plus()], [frequencies()], [crosstabs()],
#' [any_table()], [recode.()], [recode_multi()], [transpose_plus()], [sort_plus()].
#'
#' @examples
#' age. <- discrete_format(
#'     "Total"          = 0:100,
#'     "under 18"       = 0:17,
#'     "18 to under 25" = 18:24,
#'     "25 to under 55" = 25:54,
#'     "55 to under 65" = 55:64,
#'     "65 and older"   = 65:100)
#'
#' sex. <- discrete_format(
#'     "Total"  = 1:2,
#'     "Male"   = 1,
#'     "Female" = 2)
#'
#' education. <- discrete_format(
#'     "Total"            = c("low", "middle", "high"),
#'     "low education"    = "low",
#'     "middle education" = "middle",
#'     "high education"   = "high")
#'
#' income. <- interval_format(
#'     "Total"              =    0:100000,
#'     "below 500"          =    0:500,
#'     "500 to under 1000"  =  500:1000,
#'     "1000 to under 2000" = 1000:2000,
#'     "2000 and more"      = 2000:100000)
#'
#' state. <- discrete_format(
#'     "Germany"                       = 1:16,
#'     "Schleswig-Holstein"            = 1,
#'     "Hamburg"                       = 2,
#'     "Lower Saxony"                  = 3,
#'     "Bremen"                        = 4,
#'     "North Rhine-Westphalia"        = 5,
#'     "Hesse"                         = 6,
#'     "Rhineland-Palatinate"          = 7,
#'     "Baden-Württemberg"             = 8,
#'     "Bavaria"                       = 9,
#'     "Saarland"                      = 10,
#'     "West"                          = 1:10,
#'     "Berlin"                        = 11,
#'     "Brandenburg"                   = 12,
#'     "Mecklenburg-Western Pomerania" = 13,
#'     "Saxony"                        = 14,
#'     "Saxony-Anhalt"                 = 15,
#'     "Thuringia"                     = 16,
#'     "East"                          = 11:16)
#'
#' # With discrete formats you can specify the keyword ".other" to
#' # catch any other value not covered by the explicitly specified values.
#' age. <- discrete_format(
#'     "under 18"       = 0:17,
#'     "18 to under 25" = 18:24,
#'     "25 to under 55" = ".other")
#'
#' # Use ".copy" to keep values unchanged as labels. The keyword may be used
#' # multiple times to fill gaps between named categories.
#' age. <- discrete_format(
#'     "under 15"       = 0:14,
#'     ".copy"          = 15:34,
#'     "35 to under 55" = 35:54,
#'     ".copy"          = 55:64,
#'     "65 and older"   = 65:99)
#'
#' # Use ".total" to include all values of the variable the format is applied to.
#' # In interval formats it is a shortcut for c("low", "high"). In discrete
#' # formats it is resolved when the format is applied.
#' sex. <- discrete_format(
#'     "Total"  = ".total",
#'     "Male"   = 1,
#'     "Female" = 2)
#'
#' income. <- interval_format(
#'     "Total"     = ".total",
#'     "below 500" = c("low", 500))
#'
#' # With interval formats you can also use the keywords "low" and "high" to
#' # catch everything from the lowest to the highest values, in case one doesn't
#' # know exactly what the lowest and highest values are.
#' income. <- interval_format(
#'     "Total"              = c("low", "high"),
#'     "below 500"          = c("low", 500),
#'     "500 to under 1000"  = 500:1000,
#'     "1000 to under 2000" = 1000:2000,
#'     "2000 and more"      = c(2000, "high"))
#'
#' @rdname formats
#'
#' @keywords internal
NULL


#' @rdname formats
#'
#' @export
discrete_format <- function(...,
                            as_character = FALSE){
    # Measure the time
    print_start_message(suppress = TRUE)

    # Translate ... into separately controllable arguments
    list_of_groupings <- tryCatch({
        # Force evaluation to see if it exists
        list(...)
    }, error = function(e){
        # Evaluation failed
        NULL
    })

    if (is.null(list_of_groupings)){
        print_message("ERROR", c("Formats must be provided in the form [target category] = [original expressions].",
								 "Creating format will be aborted."))
        return(invisible(NULL))
    }

    # Check if any element has a missing name. If that is the case the list wasn't provided
    # in the correct way.
    labels <- names(list_of_groupings)

    if (is.null(labels) || any(is.na(labels) | labels == "")){
        print_message("ERROR", c("Formats must be provided in the form [target category] = [original expressions].",
								 "Creating format will be aborted."))
        return(invisible(NULL))
    }

    # ".copy" entries keep the passed values as their own labels instead of
    # creating a new named category. Since the keyword can be used more than
    # once, all entries are fetched by position instead of by name.
    copy_entries <- tolower(labels) == ".copy"

    unwrap_grouping <- function(index){
        values <- list_of_groupings[[index]]

        # If this entry is not flagged for copying, reuse its existing label as-is
        if (!copy_entries[[index]]){
            label <- labels[[index]]
        }
        else{
            label <- as.character(values)

            # Zero-pad integer-like strings so copied ranges keep a uniform character width
            if (as_character && length(label) > 0 && !any(grepl("[.eE]", label))){
                numeric_label <- suppressWarnings(as.numeric(label))

                # Only pad if every value is a finite whole number
                if (all(is.finite(numeric_label) & (numeric_label %% 1 == 0))){
                    # Use the widest trimmed string as the target padding width
                    width <- max(nchar(trimws(label)))
                    label <- sprintf("%0*d", width, as.integer(numeric_label))
                }
            }
        }

        data.table::data.table(value = values,
                               label = label)
    }

    unwrap_all_groupings <- lapply(seq_along(list_of_groupings), unwrap_grouping)

    # Flatten to long format
    unwrapped_format <- data.table::rbindlist(unwrap_all_groupings, ignore.attr = TRUE)

    # If label column is all numeric then convert it to numeric, if there is no
    # overide set.
    if (!as_character){
        unwrapped_format <- unwrapped_format |> convert_numeric("label")
    }

    print_closing()

    unwrapped_format
}


#' @rdname formats
#'
#' @export
interval_format <- function(...,
                            include_lower = TRUE,
                            include_upper = FALSE,
                            as_character  = FALSE){
    # Measure the time
    print_start_message(suppress = TRUE)

    # Translate ... into separately controllable arguments
    ranges <- tryCatch({
        # Force evaluation to see if it exists
        list(...)
    }, error = function(e){
        # Evaluation failed
        NULL
    })

    if (is.null(ranges)){
        print_message("ERROR", c("Formats must be provided in the form [target category] = [original expressions].",
								 "Creating format will be aborted."))
        return(invisible(NULL))
    }

    # Check if any element has a missing name. If that is the case the list wasn't provided
    # in the correct way.
    labels <- names(ranges)

    if (is.null(labels) || any(is.na(labels) | labels == "")){
        print_message("ERROR", c("Formats must be provided in the form [target category] = [original expressions].",
								 "Creating format will be aborted."))
        return(invisible(NULL))
    }

    # The ".total" keyword is a shortcut for the complete range from "low" to
    # "high". Translate it before computing the bounds below.
    ranges <- lapply(ranges, function(current_range){
        if (is.character(current_range)
            && length(current_range) == 1
            && tolower(current_range) == ".total"){
            return(c("low", "high"))
        }

        current_range
    })

    # Get from - to value as vectors
    from <- sapply(ranges, function(x) min(x, na.rm = TRUE))
    to   <- sapply(ranges, function(x) max(x, na.rm = TRUE))

    # Insert pseudo low and high numbers for keywords
    if (is.character(to)){
        # First check if there are any other words than low and high in the format. If yes, abort.
        if (!any(c("low", "high") %in% tolower(to))){
            print_message("ERROR", "Unknown keyword found. Creating interval format will be aborted.")
            return(invisible(NULL))
        }

        # Low always ends up in "to", because it is a character value and comes alphabetically after high
        if ("low" %in% tolower(to)){
            # Swap the real not "low" value to "to" and insert a pseudo low number in "from".
            # Capture the original "low" positions first, to just replace these and
            # preserve single value entries.
            low_entries              <- to == "low"
            to[tolower(to) == "low"] <- from[tolower(to) == "low"]
            from[low_entries & tolower(from) == tolower(to)] <- -.Machine[["double.xmax"]]

            from <- as.numeric(from)
        }

        # If there is the "high" keyword, at this point it will always be in "to" either the same way as low,
        # just because it is character or because it is swapped here by the low code above.
        if ("high" %in% tolower(to)){
            # Enter a pseudo high number for "to"
            to[tolower(to) == "high"] <- .Machine[["double.xmax"]]

            from <- as.numeric(from)
        }

        to <- as.numeric(to)
    }

    # Get positions where "from" and "to" are equal. This is necessary to capture
    # occasions were a single value and not a range should be included in the format.
    single_value <- from == to

    # Add the smallest piece to "from" in case the lower bound should not be included.
    if (!include_lower){
        from <- shift_bound(from, 1, single_value)
    }
    # Subtract the smallest piece from "to" in case the upper bound should not be included.
    if (!include_upper){
        to <- shift_bound(to, -1, single_value)
    }

    print_closing()

    # Put everything together in a data frame. Set as_character to TRUE to keep labels
    # like "00110" as they are, instead of converting them to 110.
    result <- data.table::data.table(from  = from,
                                     to    = to,
                                     label = labels)

    # If label column is all numeric then convert it to numeric, if there is no
    # overide set.
    if (!as_character){
        result <- result |> convert_numeric("label")
    }

    result
}


#' Shift Bound Of Interval Format
#'
#' @description
#' Shifts the bound of an interval format the slightest bit into one direction.
#'
#' @param bound The bound to shift.
#' @param direction The direction in which the bound should be shifted.
#' @param single_value The value when there is no range provided.
#'
#' @return
#' Returns the shifted bound
#'
#' @noRd
shift_bound <- function(bound, direction, single_value){
    adjustable <- !single_value & is.finite(bound)
    step       <- (abs(bound[adjustable]) + 1) * .Machine[["double.eps"]] * 1000

    bound[adjustable] <- bound[adjustable] + (direction * step)

    bound
}


#' Evaluate Formats
#'
#' @description
#' Get the list of formats with their corresponding data frames.
#'
#' @param formats_list A list containing format names.
#' @param env The environment in which the format expressions should be
#' evaluated. Defaults to the calling environment.
#'
#' @return
#' Returns a list of format data frames.
#'
#' @noRd
evaluate_formats <- function(formats_list, env = parent.frame()){
    if (length(formats_list) == 0){
        return(c())
    }

    # Fetch all the provided formats and get the original data frames and store them into a list
    formats <- lapply(formats_list, function(current_format){
        # Already evaluated format objects are used as they are. This happens
        # e.g. in recode.() where the formats are captured via list(...) and
        # therefore can be a mix of evaluated format objects and strings.
        if (data.table::is.data.table(current_format)){
            return(current_format)
        }

        if (length(current_format) > 1){
            print_message("WARNING", c("Formats not passed correctly. Create format object first and then",
									   "pass it to the function parameter like: list(my_variable = my_format)"),
									   always_print = TRUE)
            return(c())
        }

        # A character string is interpreted as the name of a format object.
        # Macro variables in the string are resolved beforehand.
        if (is.character(current_format)){
            current_format <- as.name(macro(current_format))
        }

        # First evaluate the expression in the environment of the caller. This
        # resolves format objects that are passed through a function parameter
        # (e.g. `format` in a wrapper function) as well as objects located in
        # the global environment.
        value <- tryCatch(eval(current_format, envir = env), error = function(e) NULL)

        # Fall back to a dynamic lookup on the call stack. This is needed if the
        # format object is only reachable through a calling frame.
        if (!data.table::is.data.table(value)){
            dynamic_value <- tryCatch(dynGet(as.character(current_format), ifnotfound = NULL, inherits = FALSE),
                                      error = function(e) NULL)
            if (!is.null(dynamic_value)){
                value <- dynamic_value
            }
        }

        value
    })

    names(formats) <- names(formats_list)

    formats
}


#' Check If Format List Is Provided
#'
#' @description
#' Check if the provided list is a list of data frames.
#'
#' @param formats_list A list containing format data frames.
#'
#' @return
#' Returns TRUE or FALSE.
#'
#' @noRd
is_list_of_dfs <- function(formats_list){
    # This errors if formats_list can't be evaluated because of a missing object.
    # In this case return FALSE so that the function using this check can evaluate to NULL.
    tryCatch({
        (is.list(formats_list)
         && length(formats_list) > 0
         && all(vapply(formats_list, data.table::is.data.table, logical(1))))
    }, error = function(e){
        FALSE
    })

}


#' Resolve The ".total" Keyword In Discrete Formats
#'
#' @description
#' Replaces all ".total" values in discrete formats with the unique non-NA values
#' of the variable the format is applied to.
#'
#' @param data_frame The data frame the formats are applied to.
#' @param formats A list of formats.
#'
#' @return
#' Returns the list of formats with resolved ".total" keywords.
#'
#' @noRd
expand_total_formats <- function(data_frame, formats){
    for (variable in names(formats)){
        format_df <- formats[[variable]]

        # Only discrete formats contain a "value" column and interval formats
        # already resolved ".total" during creation.
        if (!data.table::is.data.table(format_df)
            || !"value" %in% names(format_df)
            || !variable %in% names(data_frame)){
            next
        }

        total_entries <- tolower(as.character(format_df[["value"]])) == ".total"

        if (!any(total_entries)){
            next
        }

        # Look up the unique values of the variable the format is applied to
        variable_values <- collapse::funique(data_frame[[variable]])
        variable_values <- variable_values[!is.na(variable_values)]

        # If the variable has no values, the ".total" rows are dropped
        if (length(variable_values) == 0){
            formats[[variable]] <- format_df[!total_entries]
            next
        }

        # Because ".total" is a character value it turns the whole value column
        # into a character column. Numeric values are restored after assembling
        # the format.
        numeric_values <- is.numeric(variable_values)

        if (numeric_values){
            variable_values <- as.numeric(variable_values)
        }
        else{
            variable_values <- as.character(variable_values)
        }

        # Expand every ".total" row into one row per variable value, while
        # preserving the original order of the format. The label of a ".total"
        # row is repeated along with it.
        rows_per_entry  <- ifelse(total_entries, length(variable_values), 1L)
        row_index       <- rep(seq_len(collapse::fnrow(format_df)), times = rows_per_entry)
        expanded_format <- format_df[row_index, , drop = FALSE]

        # Extract the formatted values for the matched rows. For total rows replace
        # the format placeholder with the corresponding original variable values
        # repeated across each total block.
        new_values             <- as.character(format_df[["value"]])[row_index]
        total_rows             <- which(total_entries[row_index])
        new_values[total_rows] <- rep(as.character(variable_values), times = collapse::fsum(total_entries))

        data.table::set(expanded_format, j = "value", value = new_values)

        if (numeric_values){
            expanded_format <- expanded_format |> convert_numeric("value")
        }

        formats[[variable]] <- expanded_format
    }

    formats
}


#' Expand A List Of Formats To Generate All Possible Combinations
#'
#' @description
#' Generates a data frame which contains all nested combinations of the provided
#' format labels.
#'
#' @param ... A list containing format data frames.
#' @param names Custom variable names for the newly generated data frame.
#'
#' @return
#' Returns a data frames with all format label combinations.
#'
#' @examples
#' # Example formats
#' sex. <- discrete_format(
#'     "Total"  = 1:2,
#'     "Male"   = 1,
#'     "Female" = 2)
#'
#' age. <- discrete_format(
#'     "Total"          = 0:100,
#'     "under 18"       = 0:17,
#'     "18 to under 25" = 18:24,
#'     "25 to under 55" = 25:54,
#'     "55 to under 65" = 55:64,
#'     "65 and older"   = 65:100)
#'
#' # Expand formats
#' expand_df <- expand_formats(sex., age.,
#'                             names = c("sex", "age"))
#'
#' @export
expand_formats <- function(..., names = NULL){
    # Measure the time
    print_start_message()

    # Translate ... into a list if possible
    format_list <- tryCatch({
        # Force evaluation to see if it exists
        formats      <- list(...)
        format_names <- names(formats)

        # If ... is passed as a list instead of single format data frames, it has
        # to be unwrapped first. Otherwise there would be a list inside a list.
        if (length(formats) == 1 && is.list(formats[[1]])){
            if (is.null(format_names) || identical(format_names, "")){
                formats <- formats[[1]]
            }

            # If there is only one format data frame provided there is nothing to expand,
            # so the function just returns the unique values of the label column.
            if (data.table::is.data.table(formats)){
                print_closing()
                return(formats |>
                           keep("label") |>
                           collapse::funique())
            }
        }

        formats
    }, error = function(e){
        # Evaluation failed
        NULL
    })

    if (is.null(format_list)){
        print_message("ERROR", c("Formats must be provided as data frames or as a list of data frames.",
								 "Format expansion will be aborted."))
        return(invisible(NULL))
    }

    # Create a list of format data frames which only contain the "label" column
    format_list <- lapply(format_list, function(format){
            if ("label" %in% names(format)){
                format[["label"]]
            }
            else{
                NULL
            }
        })

    # Abort if there is a missing "label" column in one of the data frames. Normally I could drop this
    # and go on, but if used in other functions this could lead to follow up errors. So abort to be safe.
    if (length(format_list[sapply(format_list, is.null)]) > 0){
        print_message("ERROR", c("A data frame is missing the 'label' column. This function is especially for expanding formats created",
								 "with 'discrete_format' and 'interval_format'. If you want to include another non format data frame, you have",
								 "to name the desired expansion column 'label'. Format expansion will be aborted."))

        return(invisible(NULL))
    }

    # Calculate the final number of elements beforehand, to give a hint whether
    # the output becomes very large.
    final_number_of_rows <- prod(lengths(format_list))

    if (final_number_of_rows > 1000000){
        final_number_of_rows <- format(final_number_of_rows, big.mark = ".", decimal.mark = ",")

        print_message("NOTE", c("expand_formats() is about to calculate a cartesian product which produces [number] rows.",
                                "If you didn't call the function directly you should consider setting the print_miss parameter to FALSE.",
                                "Otherwise this process might take a long time to finish and likely produce lots of empty cells."),
                      number = final_number_of_rows, always_print = TRUE)
    }

    # Generate the cartesian product of all given labels to get all possible
    # combinations of categories.
    expand_df <- do.call(data.table::CJ, c(format_list,
                                           list(unique = TRUE, sorted = FALSE)))

    # Name the columns after the given names
    if (!is.null(names)){
        names(expand_df) <- names
    }

    # Convert to factor so that they are sorted in format order
    var_names <- names(expand_df)
    expand_df <- expand_df |> convert_factor(var_names)

    print_closing()

    expand_df
}
