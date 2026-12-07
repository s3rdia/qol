#' Different Facets of Retain
#'
#' @name retain
#'
#' @description
#' These retain functions all have one thing in common: transferring a value from one case
#' to the next. What they make out of this functionality can be quiet different. Therefor
#' there is a function for each different use case.
#'
#' @param data_frame The data frame in which to compute retained variables.
#' @param by By group in which to compute the retained variable.
#' @param values One or multiple variables of which a value should be retained.
#'
#' @details
#' The functions listed here are based on the 'SAS' function retain. On a very basic level retain
#' can do two things, depending on the position in the 'SAS' code: It can either sort variables
#' column wise or it can - since it works row wise - remember a value from one row to the next.
#' The functions here concentrate on the second part.
#'
#' Remembering a value from a previous observation offers multiple use cases. E.g. always adding
#' +1 to the previous case creates a running number. Or if an observation knows the value of the
#' previous one, it can check whether it is of the same value or another, e.g. to mark first or last
#' cases within a group.
#'
#' In it's simplest form it can remember a value from the first observation and transfer it to all
#' other observations.
#'
#' All of these functions work on the whole data frame as well as on groups, e.g. to transfer
#' a value from the first person in a household to all other persons of the same household.
#'
#' @keywords internal
NULL


#' Compute Running Numbers
#'
#' @description
#' [running_number()] computes running numbers in a data frame. Without specifying
#' a by variable results in the row number. With by variable computes the running
#' number within each group of expressions.
#'
#' @return
#' [running_number()]: Returns a vector containing a running number.
#'
#' @examples
#' # Example data frame
#' my_data <- dummy_data(1000)
#'
#' # Get row numbers
#' my_data[["run_nr"]] <- my_data |> running_number()
#'
#' # Running number per variable expression
#' my_data[["run_nr_by"]] <- my_data |> running_number(by = year)
#'
#' # Running number within a group of variables which need to be sorted beforehand
#' my_data[["run_nr_by_sort"]] <- my_data |>
#'     running_number(by   = c(sex, education, income_class),
#'                    sort = TRUE)
#'
#' # Running number within a group of variables which need to be sorted beforehand
#' my_data[["run_group"]] <- my_data |>
#'     running_number(by       = c(sex, education, income_class),
#'                    sort     = TRUE,
#'                    group_nr = TRUE)
#'
#' @rdname retain
#'
#' @export
running_number <- function(data_frame,
                           by       = NULL,
                           sort     = FALSE,
                           group_nr = FALSE){
    # Measure the time
    print_start_message(suppress = TRUE)

    ###########################################################################
    # Error handling
    ###########################################################################

    # Convert to character vectors
    by <- get_origin_as_char(by, substitute(by))

    # Make sure that the variables provided are part of the data frame.
    by <- data_frame |> part_of_df(by)

    ###########################################################################
    # Retain
    ###########################################################################

    # In case by variables should be sorted
    if (length(by) > 0 && sort){
        data_frame <- data_frame |>
            data.table::setorderv(cols    = by,
                                  order   = 1,
                                  na.last = TRUE)
    }

    # In case of a running number inside a by variable group
    if (length(by) >= 1){
        # Generate a running number where every element of the group has the same
        # number. Meaning the whole group receives a running number.
        variable <- data.table::rleidv(data_frame, by)

        # Generate a running number within the group
        if (!group_nr){
            variable <- sequence(tabulate(variable))
        }
    }
    # In case of no by variable
    else{
        variable <- seq_len(collapse::fnrow(data_frame))
    }

    print_closing()

    variable
}


#' @description
#' [mark_case()] sets a flag for the first or last case within the provided by group.
#'
#' @param first [mark_case()]: If TRUE marks the first case within a group, otherwise
#' the last case.
#' @param sort [mark_case()]: FALSE by default. If TRUE sorts the data frame by the provided by variables
#' before marking the cases. In this case multiple by variables can be provided, which
#' are all used to form the group.
#'
#' @return
#' [mark_case()]: Returns a vector containing a the marking for first or last cases.
#'
#' @examples
#' # Mark first and last cases
#' my_data[["first"]] <- my_data |> mark_case(by = household_id)
#' my_data[["last"]]  <- my_data |> mark_case(by    = household_id,
#'                                            first = FALSE)
#'
#' # When you activate the "sort" parameter you can provide variable vectors.
#' # The data frame is then sorted before cases are marked.
#' my_data[["first_sorted"]] <- my_data |>
#'     mark_case(by   = c(year, state, household_id),
#'               sort = TRUE)
#'
#' @rdname retain
#'
#' @export
mark_case <- function(data_frame,
                      by       = NULL,
                      first    = TRUE,
                      sort     = FALSE){
    # Measure the time
    print_start_message(suppress = TRUE)

    ###########################################################################
    # Error handling
    ###########################################################################

    # Convert to character vectors
    by <- get_origin_as_char(by, substitute(by))

    # Remember whether any by variables were provided at all. Without provided
    # variables mark_case() intentionally marks the first/last case of the whole
    # data frame.
    by_was_provided <- length(by) > 0

    # Make sure that the variables provided are part of the data frame.
    by <- data_frame |> part_of_df(by)

    # If the user specified a vector of by variables, only take the last one, as
    # this is most likely the group in which the first and last cases should be
    # marked. Do this only when sorting is FALSE otherwise all by variables are
    # used to form the group.
    if (length(by) > 1 && !sort){
        print_message("NOTE", c("Cases are marked in current data frame order. Only last variable",
								"'[by]' inside provided <by> vector will be used."), by = by[length(by)])

        by <- by[length(by)]
    }

    ###########################################################################
    # Retain
    ###########################################################################

    # In case by variables should be sorted before marking the cases
    if (length(by) > 0 && sort){
        data_frame <- data_frame |> data.table::setorderv(cols    = by,
                                                          order   = 1,
                                                          na.last = TRUE)
    }

    # In case by variables are specified, mark first/last case per group
    if (length(by) >= 1){
        # Select the grouping variables in a way that works for data frames and
        # data tables alike.
        group_key <- collapse::fselect(data_frame, by)

        # Mark first cases by flagging the first occurrence of each group.
        if (first){
            variable <- !duplicated(group_key)
        }
        # Mark last cases by flagging the last occurrence of each group.
        else{
            variable <- !duplicated(group_key, fromLast = TRUE)
        }
    }
    # In case no by variable is specified, mark first/last case of whole data frame
    else{
        number_of_obersvations <- collapse::fnrow(data_frame)

        # Create vector of all FALSE values with the length of the provided data frame
        variable <- logical(number_of_obersvations)

        if (first){
            variable[1] <- TRUE
        }
        else{
            variable[number_of_obersvations] <- TRUE
        }
    }

    # Output as 1/0 instead of TRUE/FALSE
    variable <- as.integer(variable)

    print_closing()

    variable
}


#' @description
#' [retain_value()] retains the first value for all cases of the same group and saves
#' it into a new variable.
#'
#' @return
#' [retain_value()]: Returns a vector containing a retained value.
#'
#' @param sort [retain_value()]: FALSE by default. If TRUE sorts the data frame by the provided
#' by variables before retaining the values. In this case multiple by variables can be provided,
#' which are all used to form the group.
#'
#' @examples
#' # Retain first value without grouping
#' my_data[["first_weight"]] <- my_data |> retain_value(value = weight)
#'
#' # Retain first value inside a group for multiple variables
#' my_data[, c("household_weight", "household_icome")] <- my_data |>
#'     retain_value(values = c(weight, income),
#'                  by     = c(state, household_id))
#'
#' # Retain first value inside a group which needs to be sorted beforehand
#' my_data[["first_sorted"]] <- my_data |>
#'     retain_value(values = weight,
#'                  by     = c(state, household_id),
#'                  sort   = TRUE)
#'
#' @rdname retain
#'
#' @export
retain_value <- function(data_frame,
                         values,
                         by   = NULL,
                         sort = FALSE){
    # Measure the time
    print_start_message(suppress = TRUE)

    ###########################################################################
    # Error handling
    ###########################################################################

    # Convert to character vectors
    by <- get_origin_as_char(by, substitute(by))

    # Make sure that the variables provided are part of the data frame.
    by <- data_frame |> part_of_df(by)

    # Convert to character vectors
    values <- get_origin_as_char(values, substitute(values))

    # Make sure that the variables provided are part of the data frame.
    values <- data_frame |> part_of_df(values)

    # Abort if no value provided
    if (length(values) <= 1){
        if (length(values) == 0 || values == ""){
            print_message("ERROR", "Must provide <values> to retain. Retain will be aborted.")
            return(invisible(NA))
        }
    }

    values <- unique(values)

    ###########################################################################
    # Retain
    ###########################################################################

    # In case by variables should be sorted
    if (length(by) > 0 && sort){
        data_frame <- data_frame |>
            data.table::setorderv(cols    = by,
                                  order   = 1,
                                  na.last = TRUE)
    }

    # If there are no by variables provided carry a value forward through NA values
    # until a new value is hit, then carry this forward and so on.
    if (is.null(by)){
        # This has to be done variable by variable
        for (i in seq_along(values)){
            value <- values[i]

            data_frame[[value]] <- data_frame[[value]] |> collapse::na_locf()
        }

        # Only keep the newly retained variables
        data_frame <- suppressMessages(data_frame |> keep(values))
    }
    # In case of by variables retain by groups
    else{
        # There seems to be a rare edge case bug happening when an unknown encoding
        # of a character variable is passed to collapse grouping. Problem is, the bug
        # isn't reproducable reliable. So convert to utf8 here to guarantee that there
        # is always a known encodig there.
        data_frame <- data_frame |> convert_to_utf8(by)

        group      <- collapse::GRP(data_frame, by)
        data_frame <- data_frame[values] |> collapse::ffirst(g = group, TRA = "fill")
    }

    print_closing()

    if (length(values) == 1){
        data_frame[[1]]
    }
    else{
        as.list(data_frame)
    }
}


#' @description
#' [retain_stat()] retains the chosen statistic for all cases of the same group and saves
#' it into a new variable.
#'
#' @param statistics Available functions:
#' - "sum"       -> Weighted and unweighted sum
#' - "sum_wgt"   -> Sum of all weights
#' - "freq"      -> Unweighted frequency
#' - "freq_g0"   -> Unweighted frequency of all values greater than zero
#' - "pct_group" -> Weighted and unweighted percentages within the respective group
#' - "pct_total" -> Weighted and unweighted percentages compared to the grand total
#' - "mean"      -> Weighted and unweighted mean
#' - "median"    -> Weighted and unweighted median
#' - "mode"      -> Weighted and unweighted mode
#' - "min"       -> Minimum
#' - "max"       -> Maximum
#' - "sd"        -> Weighted and unweighted standard deviation
#' - "variance"  -> Weighted and unweighted standard variance
#' - "first"     -> First value
#' - "last"      -> Last value
#' - "pn"        -> Weighted and unweighted percentiles (any p1, p2, p3, ... possible)
#' Uses the SAS default way of calculating percentiles, which is Type 2 described in [quantile()].
#' - "missing"   -> Missings generated by the value variables
#'
#' @return
#' [retain_stat()]: Returns a vector containing a retained sum.
#'
#' @examples
#' # Retain sum without grouping
#' my_data[["total_sum"]] <- my_data |> retain_stat(values = weight)
#'
#' # Retain sum inside a group for multiple variables
#' my_data[, c("weight_sum", "income_sum")] <- my_data |>
#'     retain_stat(values = c(weight, income),
#'                 by     = c(year, state, household_id))
#'
#' # Retain different statistics
#' my_data[, c("income_freq", "income_max")] <- my_data |>
#'     retain_stat(values     = income,
#'                 by         = c(year, state, household_id),
#'                 statistics = c("freq", "max"))
#'
#' @rdname retain
#'
#' @export
retain_stat <- function(data_frame,
                        values,
                        by         = NULL,
                        statistics = "sum"){
    # Measure the time
    print_start_message(suppress = TRUE)

    ###########################################################################
    # Error handling
    ###########################################################################

    # Convert to character vectors
    by <- get_origin_as_char(by, substitute(by))

    # Make sure that the variables provided are part of the data frame.
    by <- data_frame |> part_of_df(by)

    # Generate pseudo var if by is NULL
    if (is.null(by) || length(by) == 0){
        data_frame[[".pseudo_by"]] <- 1
        by <- ".pseudo_by"
    }

    # Convert to character vectors
    values <- get_origin_as_char(values, substitute(values))

    # Make sure that the variables provided are part of the data frame.
    values <- data_frame |> part_of_df(values)

    # Abort if no value provided
    if (length(values) <= 1){
        if (length(values) == 0 || values == ""){
            print_message("ERROR", "Must provide a <values> to retain. Retain will be aborted.")
            return(invisible(NA))
        }
    }

    # Abort if non-numeric value provided
    if (!all(collapse::vtypes(data_frame[values]) %in% c("numeric", "integer", "double"))){
        print_message("ERROR", "<Values> must be numeric. Retain will be aborted.")
        return(invisible(NA))
    }

    ###########################################################################
    # Retain
    ###########################################################################

    # In case by variable is specified, compute sum per group
    data_frame <- suppressMessages(data_frame |>
           summarise_plus(class      = by,
                          values     = values,
                          statistics = statistics,
                          nesting    = "deepest",
                          convert    = FALSE,
                          merge_back = TRUE))

    # Compute the cumulative sum for every value within the same group
    if ("cum_sum" %in% tolower(statistics)){
        data_frame <- data_frame |>
            collapse::add_vars(stats::setNames(
                collapse::fcumsum(data_frame[values],
                                  g = collapse::GRP(data_frame, by)),
                paste0(values, "_cum_sum")))
    }

    print_closing()

    if (length(values) == 1 && length(statistics) == 1){
        data_frame[[collapse::fncol(data_frame)]]
    }
    else{
        as.list(data_frame[-(1:(collapse::fncol(data_frame) - (length(values) * length(statistics))))])
    }
}


#' @description
#' [retain_variables()] orders the provided variables to the front or back of the
#' data frame. If a variable is not part of the data frame it will be added with
#' all NA values at the desired position.
#'
#' @param ... [retain_variables()]: Put in single variable names or variable ranges
#' (var_name1:var_name10) which should be ordered to the front or back of the data frame.
#' A range can also be provided as a pattern based range (var_name1-var_name10), which
#' selects all variables share the same pattern in the given range, no matter where
#' they are stored inside the data frame.
#' It is also possible to provide none existent variable names which will then be added
#' to the data frame.
#' @param retain_variables [retain_variables()]: FALSE by default. If TRUE puts the
#' variables at the end of the data frame instead of the beginning.
#'
#' @return
#' [retain_variables()]: Return the data frame with reordered variables.
#'
#' @examples
#' # Retain columns inside data frame, which orders them to the front
#' my_data <- my_data |> retain_variables(age, sex, income)
#'
#' # Retain columns inside data frame, but order them to the end.
#' # Variable ranges can also be used.
#' my_data <- my_data |> retain_variables(age:income, order_last = TRUE)
#'
#' # Retain columns inside data frame and add new variables with all NA values
#' my_data <- my_data |> retain_variables(age, sex, income, status1:status5)
#'
#' # A pattern based range selects by name and not by position, so the variables
#' # do not have to be stored next to each other. If they are not part of the
#' # data frame, they are added.
#' wide_data <- dummy_data(1000, wide = TRUE)
#' wide_data <- wide_data |> retain_variables(age_1)
#' wide_data <- wide_data |> retain_variables(age_1-age_5)
#'
#' # You can also use the colon as a placeholder for any text
#' start1   <- my_data |> retain_variables("s:")   # Variable names start with "s"
#' end1     <- my_data |> retain_variables(":id")  # Variable names end with "id"
#' contain1 <- my_data |> retain_variables(":on:") # Variable names which contain "on"
#'
#' @rdname retain
#'
#' @export
retain_variables <- function(data_frame,
                             ...,
							 order_last = FALSE){
    # Measure the time
    print_start_message(suppress = TRUE)

    # Remove internal qol attributes so they don't leak into the result
    data_frame <- strip_qol_attributes(data_frame)

    # Translate ... into a list if possible
    retain_list <- tryCatch({
        # Force evaluation to see if it exists
        dots_to_char(...)
    }, error = function(e){
        # Evaluation failed
        NULL
    })

    if (is.null(retain_list)){
        print_message("ERROR", "Unknown object found. Retaining will be aborted.")
        return(invisible(data_frame))
    }

    # Check if there are any colons in the selection and deparse variables accordingly
    var_names <- names(data_frame)
    variables <- character(0)

    for (variable in retain_list){
        # Check if the selection is a pattern based range like "age1-age10", which
        # selects by name pattern instead of by position inside the data frame.
        pattern_matches <- data_frame |> deparse_pattern_range(variable)

        if (!is.null(pattern_matches)){
            # If the pattern range does not match anything, the variables are added
            # to the data frame, just like it is done for colon ranges.
            if (length(pattern_matches) == 0){
                data_frame      <- data_frame |> add_variable_range(variable)
                pattern_matches <- data_frame |> deparse_pattern_range(variable)
            }

            variables <- c(variables, pattern_matches)
            next
        }

        if (grepl(":", variable, fixed = TRUE)){
            parts <- strsplit(variable, ":", fixed = TRUE)[[1]]

            # If there is only one part the selection is "text:" and if the first element
            # is empty the selection was either ":text" or ":text:". In these cases a selection
            # of variables inside the data frame happens.
            if (length(parts) == 1 || parts[[1]] == ""){
                variables <- c(variables, data_frame |> deparse_colon(variable))
            }
            # If both variables are not part of the data frame, add the variables as new ones
            else if (!any(c(parts[1], parts[2]) %in% var_names)){
                data_frame <- data_frame |> add_variable_range(variable)
                variables  <- c(variables, data_frame |> vars_between(parts[1], parts[2]))
            }
            # Add variables in range to retain vector
            else{
                variables <- c(variables, data_frame |> vars_between(parts[1], parts[2]))
            }
        }
        # If element is just a single variable
        else{
            # If variable is not part of the data frame add it as empty variable
            if (!variable %in% var_names){
                new_columns <- collapse::qDF(matrix(NA_integer_,
                                                    nrow = collapse::fnrow(data_frame),
                                                    ncol = 1))

                names(new_columns) <- variable

                # Add new empty variables to data frame
                data_frame <- data_frame |> collapse::add_vars(new_columns)
            }

            # Add variables in range to retain vector
            variables <- c(variables, variable)
        }
    }

    # Only keep unique values. It can happen that a colon selection at the end of the
    # provided variable list catches variables another time which already have been
    # added to the variable vector.
    variables <- variables |> collapse::funique()

    # Reorder variables
    if (!order_last){
        ordered_df <- data.table::copy(data_frame) |>
            data.table::setcolorder(variables,
                                    before = 1)
    }
    else{
        ordered_df <- data.table::copy(data_frame) |>
            data.table::setcolorder(variables,
                                    after = collapse::fncol(data_frame))
    }

    print_closing()

    ordered_df
}
