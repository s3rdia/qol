#' Keep and Drop Variables Inside a Data Frame
#'
#' @name keep_dropp
#'
#' @param data_frame A data frame which should be reduced to (keep) or by (drop) the specified variables.
#' @param ... The variable names to keep/drop. NA (or ".") selects all variables whose name is NA.
#' @param order_vars [keep()]: At the end variables are ordered as specified in the command.
#'
#' @return Returns a reduced data table.
#'
#' @examples
#' # Example data frame
#' my_data <- dummy_data(1000)
#'
#' # Call function
#' new_dt1 <- my_data |> keep(year, age, sex)
#' new_dt2 <- my_data |> keep(weight, income, education, sex, order_vars = TRUE)
#' new_dt3 <- my_data |> dropp(year, age, sex)
#'
#' # Also works with characters
#' new_dt4 <- my_data |> keep("year", "age", "sex")
#' new_dt5 <- my_data |> dropp("year", "age", "sex")
#'
#' # Or variable names stored as a character vector
#' var_names <- c("age", "sex", "income", "weight")
#'
#' new_dt6 <- my_data |> keep(var_names)
#' new_dt7 <- my_data |> dropp(var_names)
#'
#' # You can also keep or drop a range of variables
#' new_dt8 <- my_data |> keep(year, state:income)
#' new_dt9 <- my_data |> dropp(year, state:income)
#'
#' # A colon range selects everything between the two variables inside the data
#' # frame. If the variables you are looking for are not stored next to each
#' # other, you can use a hyphen instead. It then selects all variables which
#' # share the same pattern in the given range, no matter where they are stored
#' # inside the data frame.
#' wide_data   <- dummy_data(1000, wide = TRUE)
#' ranged_data <- wide_data |> keep(age1-age5)
#'
#' # You can also use the colon as a placeholder for any text
#' start1 <- my_data |> keep("s:") # Variable names start with "s"
#' start2 <- my_data |> dropp("s:")
#'
#' end1 <- my_data |> keep(":id") # Variable names end with "id"
#' end2 <- my_data |> dropp(":id")
#'
#' contain1 <- my_data |> keep(":on:") # Variable names which contain "on"
#' contain2 <- my_data |> dropp(":on:")
#'
#' # NA (or ".") is a keyword which selects all variables whose name is NA
#' na_data        <- data.frame(a = 1:3, b = 4:6)
#' names(na_data) <- c(NA, "b")
#'
#' new_dt10 <- na_data |> keep(NA)
#' new_dt11 <- na_data |> dropp(NA)
#' new_dt12 <- na_data |> dropp(".")
#'
#' @rdname keep_dropp
#'
#' @keywords internal
NULL


#' @description
#' [keep()] enables you to put in a vector of variable names which then are kept
#' inside the given data frame. All other variables are dropped. Passing NA (or ".")
#' keeps all variables whose name is NA.
#'
#' @rdname keep_dropp
#'
#' @export
keep <- function(data_frame, ..., order_vars = FALSE){
    # Remove internal qol attributes so they don't leak into the result
    data_frame <- strip_qol_attributes(data_frame)

    # Convert to character vectors
    variables_temp <- dots_to_char(...)

    if (length(variables_temp) == 0){
        return(invisible(data_frame))
    }

    # NA (or ".") acts as a keyword to select all variables whose name is NA
    na_keyword     <- is.na(variables_temp) | variables_temp == "."
    variables_temp <- variables_temp[!na_keyword]

    # Positions of all variables with an NA name. They are selected via the NA
    # keyword because they can't be matched by name reliably.
    if (any(na_keyword)){
        na_positions <- which(is.na(names(data_frame)))
    }
    else{
        na_positions <- integer(0)
    }

    # Check if there are any colons in the selection and deparse variables accordingly
    variables <- data_frame |> deparse_colon(variables_temp)

    # Vectors and single variable names can be mixed, which can lead to the same
    # variable being provided multiple times. Only keep the first occurrence.
    variables <- unique(variables)

    if (length(variables) == 0 && length(na_positions) == 0){
        print_message("WARNING", "No variables found with the given pattern. Data frame remains untouched.")
        return(invisible(data_frame))
    }

    # Check if all variables are part of the data frame
    invalid_vars <- variables[!variables %in% names(data_frame)]
    variables    <- variables[variables %in% names(data_frame)]

    if (length(invalid_vars) > 0){
        print_message("WARNING", c("The provided variable to keep '[invalid]' is not part of",
								   "the data frame. This variable will be omitted."), invalid = invalid_vars)
    }

    # Convert to data.table if necessary
    if (!data.table::is.data.table(data_frame)){
        data_frame <- data.table::as.data.table(data_frame)
    }

    # Determine the positions of the variables to keep. NA-named variables are
    # appended at the end, since they can't be matched by name reliably.
    keep_positions <- c(match(variables, names(data_frame)), na_positions)

    # Use data.table function set to keep the desired variables
    data_frame <- data_frame |> collapse::fselect(keep_positions)

    # Order variables
    if (!order_vars){
        data.table::setcolorder(data_frame, order(keep_positions))
    }

    data_frame
}


#' @description
#' [dropp()] enables you to put in a vector of variable names which then are dropped
#' from the given data frame. All other variables are kept. Passing NA (or ".")
#' drops all variables whose name is NA.
#'
#' @rdname keep_dropp
#'
#' @export
dropp <- function(data_frame, ...){
    # Remove internal qol attributes so they don't leak into the result
    data_frame <- strip_qol_attributes(data_frame)

    # Convert to character vectors
    variables_temp <- dots_to_char(...)

    if (length(variables_temp) == 0){
        return(invisible(data_frame))
    }

    # NA (or ".") acts as a keyword to select all variables whose name is NA
    na_keyword     <- is.na(variables_temp) | variables_temp == "."
    variables_temp <- variables_temp[!na_keyword]

    # Positions of all variables with an NA name. They are selected via the NA
    # keyword because they can't be matched by name reliably.
    if (any(na_keyword)){
        na_positions <- which(is.na(names(data_frame)))
    }
    else{
        na_positions <- integer(0)
    }

    # Check if there are any colons in the selection and deparse variables accordingly
    variables <- data_frame |> deparse_colon(variables_temp)

    # Vectors and single variable names can be mixed, which can lead to the same
    # variable being provided multiple times. Only keep the first occurrence.
    variables <- unique(variables)

    if (length(variables) == 0 && length(na_positions) == 0){
        print_message("WARNING", "No variables found with the given pattern. Data frame remains untouched.")
        return(invisible(data_frame))
    }

    # Check if all variables are part of the data frame
    invalid_vars <- variables[!variables %in% names(data_frame)]
    variables    <- variables[variables %in% names(data_frame)]

    if (length(invalid_vars) > 0){
        print_message("WARNING", c("The provided variable to drop '[invalid]' is not part of",
								   "the data frame. This variable will be omitted."),
								   invalid = invalid_vars)

        if (length(variables) == 0 && length(na_positions) == 0){
            return(invisible(data_frame))
        }
    }

    # Convert to data.table if necessary
    if (!data.table::is.data.table(data_frame)){
        data_frame <- data.table::as.data.table(data_frame)
    }

    # Determine the positions of the variables to drop. NA-named variables are
    # added as positions, since they can't be matched by name reliably.
    drop_positions <- c(match(variables, names(data_frame)), na_positions)

    # Use data.table function set to drop the desired variables
    collapse::fselect(data_frame, drop_positions) <- NULL

    data_frame
}

#' Helper For Selecting Variable Ranges
#'
#' @description
#' When using a colon in certain places, variable ranges should be selected, depending
#' on where the colon is placed.
#'
#' @param data_frame The data frame which contains the variable names to be selected.
#' @param variable_vector A vector containing the variable names to be checked.
#'
#' @return
#' A deparsed vector of variable names.
#'
#' @noRd
deparse_colon <- function(data_frame, variable_vector){
    # Allow passing only the variable names as a character vector
    if (is.character(data_frame)){
        data_frame <- stats::setNames(rep(NA_character_, length(data_frame)), data_frame)
    }

    variables <- character(0)

    # Loop through variable vector to decide whether it is a single variable or
    # a variable range with colon should be selected.
    for (variable in variable_vector){
        # Check if the selection is a pattern based range like "age1-age10", which
        # selects by name pattern instead of by position inside the data frame
        pattern_matches <- data_frame |> deparse_pattern_range(variable)

        if (!is.null(pattern_matches)){
            if (length(pattern_matches) == 0){
                print_message("WARNING", c("The pattern range '[variable]' does not match any variable",
                                           "inside the data frame. Selection will be ignored."),
                              variable = variable, always_print = TRUE)
            }

            variables <- c(variables, pattern_matches)
            next
        }

        only_colons <- gsub(":", "", variable)

        # If it's just colons with no text, skip "variable" and put out a warning
        if (nchar(only_colons) == 0){
            print_message("WARNING", "A selection only contained colons. Selection will be ignored.",
                          always_print = TRUE)
            next
        }

        # Count the colons, there may not be more than two, otherwise the function
        # should skip the variable.
        colon_count <- nchar(gsub("[^:]", "", variable))

        # In case of a single variable just add it to the vector
        if (colon_count == 0){
            variables <- c(variables, variable)
        }
        # In case of a variable range
        else if (colon_count == 1){
            # When at the end ("text:"), select all variables which start with the characters
            # coming before the colon. ":" acts as a placeholder for those who come after.
            if (endsWith(variable, ":")){
                search_term <- substring(variable, 1, nchar(variable) - 1)
                matches     <- names(data_frame)[startsWith(names(data_frame), search_term)]

                variables   <- c(variables, matches)
            }
            # When at the start (":text"), select all variables which end with the characters
            # following the colon. ":" acts as a placeholder for everything that comes before.
            else if (startsWith(variable, ":")){
                search_term <- substring(variable, 2)
                matches     <- names(data_frame)[endsWith(names(data_frame), search_term)]

                variables   <- c(variables, matches)
            }
            # If colon is in the middle ("var1:var10"), select a range of varaibles between
            # these two.
            else{
                parts <- strsplit(variable, ":", fixed = TRUE)[[1]]

                # A range needs at least one of its two boundaries inside the data frame.
                # If none is, the selection is ignored.
                if (!any(parts %in% names(data_frame))){
                    print_message("WARNING", c("None of the boundary variables of the range '[variable]'",
                                               "is part of the data frame. Selection will be ignored."),
                                  variable = variable, always_print = TRUE)
                    next
                }

                variables <- c(variables, data_frame |> vars_between(parts[1], parts[2]))
            }
        }
        # In case there are two colons, one at the start and one at the end (":text:"),
        # look for the text inbetween inside the variable names.
        else if (colon_count == 2 && startsWith(variable, ":") && endsWith(variable, ":")){
            search_term <- gsub(":", "", variable)
            matches     <- names(data_frame)[grepl(search_term, names(data_frame), fixed = TRUE)]

            variables   <- c(variables, matches)

        }
        # If there are more than two colons skip variable
        else{
            print_message("WARNING", c("Selection '[variable]' contains more than two colons which is\n",
									   "not allowed. Selection will be ignored."), variable = variable,
									   always_print = TRUE)
        }
    }

    variables
}
