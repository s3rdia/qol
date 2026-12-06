#' If - Else if - Else Statements
#'
#' @description
#' These functions make if statements more readable. Especially if an if block becomes bigger
#' it can be hard to read with multiple nested if_else statements. With these new functions
#' if blocks can be written like in other languages with a clear and simpler structure. In
#' addition not only for one variable can a new value be assigned, but for multiple.
#'
#' @name if_else
#'
#' @param data_frame A data frame on which to apply an if statement.
#' @param condition The condition on which a value should be passed to a variable.
#' @param ... The assignment of what should happen when condition becomes TRUE.
#'
#' @details
#' The loop you can use within these functions is based on the 'SAS' do-over-loop. This
#' type of loop iterates over every vector that appears in the loop in parallel.
#' Means that in the first iteration all the first vector elements are used, in the
#' second iteration all second elements of every vector, and so on. With this loop
#' you don't have the need to construct an outer loop, but can directly pass in
#' different vectors and let the function handle the loop inside.
#'
#' @return Returns a data frame with conditionally computed variables.
#'
#' @seealso
#' [ifelse()] with multiple conditions and 'SAS' writing style: [ifelse_multi()]
#'
#' The following functions can make use of the [do_if()] conditions:
#'
#' Conditions: [if.()], [else_if.()], [else.()]
#'
#' Filter Data Frame: [where.()]
#'
#' Create new Variables: [compute.()]
#'
#' @examples
#' # Example data frame
#' my_data <- dummy_data(1000)
#'
#' # Call function
#' new_df <- my_data |>
#'          if.(age < 18,             age_group = "under 18") |>
#'     else_if.(age >= 18 & age < 65, age_group = "18 to under 65") |>
#'     else.   (                      age_group = "65 and older")
#'
#' # Or with multiple variables
#' new_df <- my_data |>
#'          if.(age < 18,             age_group = "under 18"      , age_num = 1L) |>
#'     else_if.(age >= 18 & age < 65, age_group = "18 to under 65", age_num = 2L) |>
#'     else.   (                      age_group = "65 and older",   age_num = 3L)
#'
#' # NOTE: As in other languages the following if blocks won't produce the same result.
#' #       if.() will overwrite existing values, while else_if.() will not.
#' state_df <- my_data |>
#'          if.(state == 1, state_a = "State 1") |>
#'     else_if.(state < 11, state_a = "West") |>
#'     else.   (            state_a = "East")
#'
#' state_df <- state_df |>
#'       if.(state == 1, state_b = "State 1") |>
#'       if.(state < 11, state_b = "West") |>
#'     else.(            state_b = "East")
#'
#' # Add multiple variables based on single conditions
#' multi_df <- my_data |>
#'          if.(age < 18 & education == "low",                  var1 = 1,
#'                                                              var2 = TRUE,
#'                                                              var3 = "Category 1") |>
#'     else_if.(age >= 18 & education %in% c("middle", "high"), var1 = 2,
#'                                                              var2 = FALSE,
#'                                                              var3 = "Category 2") |>
#'     else.   (                                                var1 = 3,
#'                                                              var2 = FALSE,
#'                                                              var3 = "Category 3")
#'
#' # Use if.() as a do-over-loop. In this kind of loop all vectors will be
#' # advanced one iteration at a time in parallel.
#' money    <- c("income", "expenses", "balance", "probability")
#' new_vars <- c("var1", "var2", "var3", "var4")
#' result   <- c(1, 2, 3, 4)
#'
#' do_over_df <- my_data |>
#'       if.(money > 0, new_vars = result) |>
#'     else.(           new_vars = 0)
#'
#' # It is also possible to select character expressions based on whether they
#' # start/end with or contain a certain text.
#' text_select_df <- my_data |>
#'     if.(income_class == "01.:",  start    = 1) |>
#'     if.(income_class == ":more", end      = 1) |>
#'     if.(education    == ":i:",   contains = 1)
#'
#' # Select observations by condition instead of generating new variable
#' subset_df <- my_data |> if.(sex == 1)
#'
#' # Explicitly delete observations
#' subset_df <- my_data |> if.(sex == 1, delete)
#'
#' # Select all non NA observations by variable
#' subset_df <- my_data |> if.(sex)
#'
#' # All these functions can be used in a do_if() situation and are aware of
#' # overarching conditions.
#' do_if_df <- my_data |>
#'     do_if(state < 11) |>
#'           if.(age < 18, new_var = 1) |>
#'         else.(          new_var = 2) |>
#'     else_do() |>
#'           if.(age < 18, new_var = 3) |>
#'         else.(          new_var = 4) |>
#'     end_do()
#'
#' @rdname if_else
#'
#' @keywords internal
NULL


#' @description
#' Converts a condition call into a single line of text for console messages.
#'
#' @return Returns a character string.
#'
#' @noRd
condition_as_text <- function(condition){
    gsub("\\s+", " ", paste(deparse(condition), collapse = " "))
}


#' @description
#' [if.()] always creates a new variable if the given variable name is not part of the given
#' data frame. If there already is a variable with the given name, the existing values will
#' be overwritten if the condition is TRUE.
#'
#' If no new variable is provided, [if.()] will select observations by the given condition
#' instead.
#'
#' @rdname if_else
#'
#' @export
if. <- function(data_frame, condition, ...){
    # Measure the time
    print_start_message(suppress = TRUE)

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Early evaluations
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    parent_env <- parent.frame()

    # This step is important to make this function work in a nested situation.
    # Normally condition would be the name of what was last passed as a parameter.
    # If "if.()" is used nested inside a function this can basically be any placeholder.
    # So here we go up the ladder to get the original condition as a call.
    condition <- substitute(condition)

    while (is.name(condition) && exists(as.character(condition), parent_env)){
        condition <- eval(substitute(substitute(expression, parent_env), list(expression = condition)))
    }

    # Keep the condition as written by the user. It is only used to inform about
    # the applied condition in the console messages, not for evaluation.
    if (is.character(condition)){
        condition_text <- condition
    }
    else{
        condition_text <- condition_as_text(condition)
    }

    # In a do over loop every element gets its own label, showing the values
    # which were substituted into the condition for that element.
    condition_labels <- condition_text

    # When the condition is passed as character, then parse it to enable all the
    # SAS like writing styles.
    if (is.character(condition)){
       condition <- parse_conditions(condition, na.rm = FALSE)

       # If a name is returned then a single variable name was passed. In this case
       # revert to character to ensure it is processed right down the road.
       if (is.name(condition)){
           condition <- as.character(condition)
       }
       # Otherwise transform into a call
       else{
           condition <- as.call(condition)
       }
    }

    assignments <- as.list(substitute(list(...)))[-1]

    # Check for "delete" keyword
    flag_delete <- FALSE

    if (length(assignments) == 1 && isTRUE(assignments[[1]] == "delete")){
        flag_delete      <- TRUE
        assignments[[1]] <- NULL
    }

    # The condition and the variable assignments are torn apart here, so that
    # only the unique variable and vector names are captured as characters.
    used_variables <- unique(all.vars(condition)) # Get all assigned variables

    # Get the original contents of vectors if there are any and put them in a list.
    # List names are the symbols names from above and the elements hold the actual contents.
    content_list <- mget(used_variables, envir = parent_env, ifnotfound = list(NULL), inherits = TRUE)

    # Remove invalid empty entries. This is the case if a variable is an original
    # variable name and not a vector of variable names.
    content_list <- Filter(is_valid_vector, content_list)

    list_entry_lengths <- lengths(content_list)

    # Variables used in the condition or the calculations must either be part of
    # the data frame or resolve to an object in the calling frame. Otherwise the
    # evaluation would abort. External references are looked up separately, so
    # that the content_list keeps on controlling the branch selection between
    # normal and do over evaluation. Anything which is not a vector is a valid
    # external reference as well.
    variables_used <- unique(c(all.vars(condition),
                               unlist(lapply(assignments, all.vars))))
    external_content <- mget(variables_used, envir = parent_env, ifnotfound = list(NULL), inherits = TRUE)
    external_content <- Filter(function(entry) !is.null(entry), external_content)

    invalid_vars <- variables_used[!variables_used %in% names(data_frame) &
                                   !variables_used %in% names(content_list) &
                                   !variables_used %in% names(external_content)]

    if (length(invalid_vars) > 0){
        print_message("ERROR", c("The provided variable[?s] '[vars]' [?is/are] not part of",
                                 "the data frame. Evaluation will be aborted."), vars = invalid_vars)
        return(invisible(data_frame))
    }

    if (length(attr(data_frame, ".qol_do_if_select")) > 0){
        print_message("NOTE", c("A do_if() condition is active. The following statement is only",
                                "applied to observations that meet the do_if() condition."))
    }

    # If no vector was passed in the condition or the assignments, then evaluate
    # as normal if statement.
    flag_filter    <- FALSE
    condition_list <- list()

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Variable assignment route
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    if (length(assignments) > 0){
        # If a vector was passed in the condition or the assignments, then evaluate
        # the if statement as a do over loop. Meaning for each vector the same elements
        # are used simultaneously one after another.
        list_entry_lengths <- lengths(content_list)

        if (length(list_entry_lengths) > 0 && length(collapse::funique(list_entry_lengths)) != 1){
            print_message("ERROR", c("Passed vectors are of unequal lengths. All vectors must have an",
									 "equal number of elements. Evaluation will be aborted."))
            return(invisible(data_frame))
        }

        #---------------------------------------------------------------------#
        # Normal evaluation
        #---------------------------------------------------------------------#

        if (length(list_entry_lengths) == 0){
            condition <- translate_condition(condition)
            condition <- eval(condition, envir = data_frame, enclos = parent_env)
            condition[is.na(condition)] <- FALSE

            # Check whether there are additional conditions active via do_if
            full_condition <- data_frame |> combined_condition(condition)

            # Add to call list
            condition_list <- list(full_condition)
        }
        #---------------------------------------------------------------------#
        # Do over evaluation
        #---------------------------------------------------------------------#
        else{
            condition_labels <- rep(condition_text, list_entry_lengths[1])

            # Do over loop per element
            for (element in seq_len(list_entry_lengths[1])){
                # Get the respective first elements as symbols in a new list
                replace_list <- lapply(content_list, function(vector){
                    if (is.numeric(vector) || is.logical(vector)){
                        expression <- vector[element]
                    }
                    else{
                        # Check if vector element is part of the data frame to determine
                        # whether it is a variable or a character expression. Convert
                        # it accordingly.
                        expression <- data_frame |> part_of_df(vector[element], check_only = TRUE)

                        if (is.list(expression)){
                            expression <- as.character(vector[element])
                        }
                        else{
                            expression <- as.name(vector[element])
                        }
                    }

                    # Check if there are colons as placeholders. If this is the
                    # case, convert these expressions to character so that they
                    # can be evaluated correctly later on.
                    number_of_colons <- nchar(gsub("[^:]", "", as.character(expression)))

                    if (number_of_colons > 0){
                        as.character(expression)
                    }
                    else{
                        expression
                    }
                })

                # Insert the current variables into the condition
                current_condition           <- do.call(substitute, list(condition, replace_list))
                condition_labels[[element]] <- condition_as_text(current_condition)
                current_condition           <- translate_condition(current_condition)
                condition_list[[element]]   <- eval(substitute(current_condition), envir = data_frame, enclos = parent_env)

                # Check whether there are additional conditions active via do_if and
                # add to call list
                condition_list[[element]] <- data_frame |> combined_condition(condition_list[[element]])
                condition_list[[element]][is.na(condition_list[[element]])] <- FALSE
            }
        }
    }
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Filtering route
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Filter observations, if there are no assignments given
    else{
        flag_filter <- TRUE

        #---------------------------------------------------------------------#
        # Normal evaluation
        #---------------------------------------------------------------------#

        # If no vector was passed in the condition, then evaluate as normal
        if (length(content_list) == 0){
            condition <- translate_condition(condition)

            # If observations should be deleted, reverse condition before evaluation
            if (flag_delete){
                condition <- call("!", call("%in%", condition, TRUE))
            }

            condition <- eval(condition, envir = data_frame, enclos = parent_env)

            # Remember rows to tell the user how many rows have been removed
            rows_before <- data_frame |> collapse::fnrow()

            # Evaluate normal condition
            if (is.logical(condition)){
                # Check whether there are additional conditions active via do_if
                full_condition <- data_frame |> combined_condition(condition)

                data_frame <- data_frame |> collapse::fsubset(full_condition)
            }
            # If a single variable name is given like 'age' this will be evaluated as:
            # !is.na(age). So it is basically a short form like 'If age;' in SAS.
            else{
                # If it is a single character variable it has to be checked first if it is part
                # of the data frame. If not, no subsetting will take place.
                if (is.character(condition) && length(condition) == 1){
                    condition <- data_frame |> part_of_df(condition)

                    if (length(condition) == 0){
                        print_message("ERROR", "No variable for subsetting provided. Data frame remains as is.")
                    }
                    else{
                        # Check whether there are additional conditions active via do_if
                        full_condition <- data_frame |> combined_condition(!is.na(data_frame[[condition]]))

                        data_frame <- data_frame |> collapse::fsubset(full_condition)
                    }
                }
                else if (length(condition) != collapse::fnrow(data_frame)){
                    print_message("ERROR", "Only single variables and conditions allowed. Data frame remains as is.")
                }
                # Evaluate single variable
                else{
                    # Check whether there are additional conditions active via do_if
                    full_condition <- data_frame |> combined_condition(!is.na(condition))

                    data_frame <- data_frame |> collapse::fsubset(full_condition)
                }
            }

            # Output info message
            rows_after <- data_frame |> collapse::fnrow()

            print_step("MAJOR", "[condition]: Removed [removed] observations. Data frame now has [still_there] observations.",
                    condition = condition_text,
                    removed   = format(rows_before - rows_after,
                                       format = "d", decimal.mark = ",", big.mark = ".", scientific = FALSE),
                    still_there = format(rows_after,
                                         format = "d", decimal.mark = ",", big.mark = ".", scientific = FALSE))
        }
        #---------------------------------------------------------------------#
        # Do over evaluation
        #---------------------------------------------------------------------#
        # If a vector was passed in the condition, then evaluate the if statement
        # as a do over loop. Meaning for each vector the same elements are used
        # simultaneously one after another.
        else{
            original_condition <- condition
            condition_labels   <- rep(condition_text, list_entry_lengths[1])

            for (element in seq_len(list_entry_lengths[1])){
                # Get the respective first elements as symbols in a new list
                replace_list <- lapply(content_list, function(vector){
                    if (is.numeric(vector) || is.logical(vector)){
                        expression <- vector[element]
                    }
                    else{
                        # Check if vector element is part of the data frame to determine
                        # whether it is a variable or a character expression. Convert
                        # it accordingly.
                        expression <- data_frame |> part_of_df(vector[element], check_only = TRUE)

                        if (is.list(expression)){
                            expression <- as.character(vector[element])
                        }
                        else{
                            expression <- as.name(vector[element])
                        }
                    }
                })

                # Evaluate complete assignment first without condition
                condition  <- do.call(substitute, list(original_condition, replace_list))
                condition_labels[[element]] <- condition_as_text(condition)

                condition <- translate_condition(condition)
                condition <- eval(condition, envir = data_frame, enclos = parent_env)
                condition[is.na(condition)] <- FALSE

                # Remember rows to tell the user how many rows have been removed
                rows_before <- data_frame |> collapse::fnrow()

                # Evaluate normal condition
                if (is.logical(condition)){
                    # Check whether there are additional conditions active via do_if
                    full_condition <- data_frame |> combined_condition(condition)

                    data_frame <- data_frame |> collapse::fsubset(full_condition)
                }
                # If a single variable name is given like 'age' this will be evaluated as:
                # !is.na(age). So it is basically a short form like 'If age;' in SAS.
                else{
                    # If it is a single character variable it has to be checked first if it is part
                    # of the data frame. If not, no subsetting will take place.
                    if (is.character(condition) && length(condition) == 1){
                        condition <- data_frame |> part_of_df(condition)

                        if (length(condition) == 0){
                            print_message("ERROR", "No variable for subsetting provided. Data frame remains as is.")
                        }
                        else{
                            # Check whether there are additional conditions active via do_if
                            full_condition <- data_frame |> combined_condition(!is.na(data_frame[[condition]]))

                            data_frame <- data_frame |> collapse::fsubset(full_condition)
                        }
                    }
                    else if (length(condition) != collapse::fnrow(data_frame)){
                        print_message("ERROR", "Only single variables and conditions allowed. Data frame remains as is.")
                    }
                    # Evaluate single variable
                    else{
                        # Check whether there are additional conditions active via do_if
                        full_condition <- data_frame |> combined_condition(!is.na(condition))

                        data_frame <- data_frame |> collapse::fsubset(full_condition)
                    }
                }

                # Output info message
                rows_after <- data_frame |> collapse::fnrow()

                print_step("MAJOR", "[condition]: Removed [removed] observations. Data frame now has [still_there] observations.",
                           condition = condition_labels[[element]],
                           removed = format(rows_before - rows_after,
                                            format = "d", decimal.mark = ",", big.mark = ".", scientific = FALSE),
                           still_there = format(rows_after,
                                                format = "d", decimal.mark = ",", big.mark = ".", scientific = FALSE))
            }
        }
    }

    # Evaluate calculations conditionally. Making use of hidden parameters.
    if (!flag_filter){
        data_frame <- data_frame |> compute.(..., .if_condition       = condition_list,
                                                  .if_parent_frame    = parent_env,
                                                  .if_condition_label = condition_labels,
                                                  .if_suppressed      = TRUE)

        # Remember the rows on which this block acted, so that else_if. and else.
        # can tell which rows have already been handled by a preceding condition.
        # This is stored as an attribute so that no extra column leaks into the
        # resulting data frame. In a do over loop each element belongs to its own
        # target variable, so the handled rows are kept as a list with one entry
        # per element instead of a single combined vector.
        handled_rows <- lapply(condition_list, function(x){
            x[is.na(x)] <- FALSE
            x
        })

        if (length(handled_rows) == 0){
            handled_rows <- NULL
        }

        attr(data_frame, ".qol_else_condition") <- handled_rows
    }

    print_closing()

    data_frame
}


#' @description
#' [else_if.()] only acts if there already is a variable with the given name. Used as a
#' standalone function it only fills NA values if condition is TRUE. Used directly after
#' [if.()] or another [else_if.()] it forms an if/else-if chain: the branch then acts on
#' all rows that match its condition and were not handled by a preceding branch, overwriting
#' existing values.
#'
#' @rdname if_else
#'
#' @export
else_if. <- function(data_frame, condition, ...){
    # Measure the time
    print_start_message(suppress = TRUE)

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Early evaluations
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    force(data_frame)

    parent_env  <- parent.frame()

    # This step is important to make this function work in a nested situation.
    # Normally condition would be the name of what was last passed as a parameter.
    # If "if.()" is used nested inside a function this can basically be any placeholder.
    # So here we go up the ladder to get the original condition as a call.
    condition <- substitute(condition)

    while (is.name(condition) && exists(as.character(condition), parent_env)){
        condition <- eval(substitute(substitute(expression, parent_env), list(expression = condition)))
    }

    # Keep the condition as written by the user. It is only used to inform about
    # the applied condition in the console messages, not for evaluation.
    if (is.character(condition)){
        condition_text <- condition
    }
    else{
        condition_text <- condition_as_text(condition)
    }

    # In a do over loop every element gets its own label, showing the values
    # which were substituted into the condition for that element.
    condition_labels <- condition_text

    # When the condition is passed as character, then parse it to enable all the
    # SAS like writing styles.
    if (is.character(condition)){
        condition <- parse_conditions(condition, na.rm = FALSE)

        # If a name is returned then a single variable name was passed. In this case
        # revert to character to ensure it is processed right down the road.
        if (is.name(condition)){
            condition <- as.character(condition)
        }
        # Otherwise transform into a call
        else{
            condition <- as.call(condition)
        }
    }

    assignments <- as.list(substitute(list(...)))[-1]

    # The condition and the variable assignments are torn apart here, so that
    # only the unique variable and vector names are captured as characters.
    used_variables <- unique(c(all.vars(condition), # Get all variables from the condition
                               names(assignments), # Get all variables to which a value should be assigned
                               unlist(lapply(assignments, all.names)))) # Get all assigned variables

    # Get the original contents of vectors if there are any and put them in a list.
    # List names are the symbols names from above and the elements hold the actual contents.
    content_list <- mget(used_variables, envir = parent_env, ifnotfound = list(NULL), inherits = TRUE)

    # Remove invalid empty entries. This is the case if a variable is an original
    # variable name and not a vector of variable names.
    content_list <- Filter(is_valid_vector, content_list)

    # Variables used in the condition or the calculations must either be part of
    # the data frame or resolve to an object in the calling frame. Otherwise the
    # evaluation would abort. This also covers objects which are not vectors.
    invalid_vars <- unique(c(all.vars(condition),
                             unlist(lapply(assignments, all.vars))))
    external_content <- mget(invalid_vars, envir = parent_env, ifnotfound = list(NULL), inherits = TRUE)
    external_content <- Filter(function(entry) !is.null(entry), external_content)

    invalid_vars <- invalid_vars[!invalid_vars %in% names(data_frame) &
                                 !invalid_vars %in% names(content_list) &
                                 !invalid_vars %in% names(external_content)]

    if (length(invalid_vars) > 0){
        print_message("ERROR", c("The provided variable[?s] '[vars]' [?is/are] not part of",
                                 "the data frame. Evaluation will be aborted."), vars = invalid_vars)
        return(invisible(data_frame))
    }

    # If no vector was passed in the condition or the assignments, then evaluate
    # as normal if statement.
    condition_list <- list()
    flag_do_over    <- FALSE

    # Check whether an earlier if.-statement with variable assignments was called
    # by checking for the corresponding attribute within the data frame. If so, this
    # is an else_if block and only rows which were not handled by a previous
    # condition are tocuhed here.
    handled_rows <- attr(data_frame, ".qol_else_condition")
    chain_active <- !is.null(handled_rows)

    if (chain_active){
        handled_rows <- lapply(handled_rows, function(x){
            x[is.na(x)] <- FALSE
            x
        })
    }

    if (!chain_active && length(attr(data_frame, ".qol_do_if_select")) > 0){
        print_message("NOTE", c("A do_if() condition is active. The following statement is only",
                                "applied to observations that meet the do_if() condition."))
    }

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Variable assignment
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    if (length(assignments) > 0){
        for (entry in seq_along(assignments)){
            variable    <- names(assignments)[[entry]]
            calculation <- assignments[[variable]]
            calc_text   <- deparse(calculation)

            # Get used variables especially for this condition in combination mit
            # assigned variables.
            used_variables <- unique(c(all.vars(condition), # Get all variables from the condition
                                       variable, # Get all variables to which a value should be assigned
                                       unlist(lapply(calculation, all.names)))) # Get all assigned variables

            #---------------------------------------------------------------------#
            # Normal evaluation
            #---------------------------------------------------------------------#

            # If no vector was passed in the condition or the assignments, then evaluate
            # as normal.
            if (!any(used_variables %in% names(content_list))){
                condition <- translate_condition(condition)
                condition <- eval(condition, envir = data_frame, enclos = parent_env)
                condition[is.na(condition)] <- FALSE

                # This step is important to make this function work in a nested situation.
                # Normally variable would be the name of what was last passed as a parameter.
                # If "if.()" is used nested inside a function this can basically be any placeholder.
                # So here we go up the ladder to get the original name of the variable.
                original_var <- get_origin_symbol(variable)

                # Variable has to exist in data frame
                if (!original_var %in% names(data_frame)){
                    next
                }

                # Check whether there are additional conditions active via do_if.
                # Inside an else_if chain the branch overwrites the values of all
                # rows which were not already handled by a previous condition.
                if (chain_active){
                    full_condition <- data_frame |> combined_condition(!Reduce("|", handled_rows) & condition)
                }
                else{
                    full_condition <- data_frame |> combined_condition(is.na(data_frame[[original_var]]) & condition)
                }

                # Add to call list
                condition_list <- c(condition_list, list(full_condition))
            }
            #---------------------------------------------------------------------#
            # Do over evaluation
            #---------------------------------------------------------------------#
            # If a vector was passed in the condition or the assignments, then evaluate
            # the if statement as a do over loop. Meaning for each vector the same elements
            # are used simultaneously one after another.
            else{
                list_entry_lengths <- lengths(content_list)

                if (length(collapse::funique(list_entry_lengths)) != 1){
                    print_message("ERROR", c("Passed vectors are of unequal lengths. All vectors must have an",
											 "equal number of elements. Evaluation will be aborted."))
                    return(invisible(data_frame))
                }

                if (length(assignments) == 0){
                    print_message("ERROR", c("When using vectors in conditions, there must be a variable assignment.",
											 "Evaluation will be aborted."))
                    return(invisible(data_frame))
                }

                # Do over loop per element
                for (element in seq_len(list_entry_lengths[1])){
                    # Get the respective first elements as symbols in a new list
                    replace_list <- lapply(content_list, function(vector){
                        if (is.numeric(vector) || is.logical(vector)){
                            expression <- vector[element]
                        }
                        else{
                            # Check if vector element is part of the data frame to determine
                            # whether it is a variable or a character expression. Convert
                            # it accordingly.
                            expression <- data_frame |> part_of_df(vector[element], check_only = TRUE)

                            if (is.list(expression)){
                                expression <- as.character(vector[element])
                            }
                            else{
                                expression <- as.name(vector[element])
                            }
                        }

                        # Check if there are colons as placeholders. If this is the
                        # case, convert these expressions to character so that they
                        # can be evaluated correctly later on.
                        number_of_colons <- nchar(gsub("[^:]", "", as.character(expression)))

                        if (number_of_colons > 0){
                            as.character(expression)
                        }
                        else{
                            expression
                        }
                    })

                    # Get the target variable from the assignment list and look whether
                    # it is a vector or not. If it is a vector, extract the current element
                    # and use its name.
                    target_variable <- names(assignments)[[entry]]

                    if (target_variable %in% names(content_list)){
                        target_variable <- content_list[[target_variable]][element]
                    }

                    # Variable has to exist in data frame
                    if (!target_variable %in% names(data_frame)){
                        next
                    }

                    # Check whether there are additional conditions active via do_if
                    # Insert the current variables into the condition
                    flag_do_over <- TRUE

                    current_condition <- do.call(substitute, list(condition, replace_list))

                    if (length(condition_labels) != list_entry_lengths[1]){
                        condition_labels <- rep(condition_text, list_entry_lengths[1])
                    }

                    condition_labels[[element]] <- condition_as_text(current_condition)
                    current_condition           <- translate_condition(current_condition)
                    condition_list[[element]]   <- eval(substitute(current_condition), envir = data_frame, enclos = parent_env)

                    # Check whether there are additional conditions active via do_if and
                    # add to call list. The handled rows are tracked per element so that
                    # every target variable only excludes the rows handled for itself.
                    if (chain_active){
                        handled_element <- if (element <= length(handled_rows)) handled_rows[[element]] else handled_rows[[1]]

                        condition_list[[element]] <- data_frame |> combined_condition(!handled_element & condition_list[[element]])
                    }
                    else{
                        condition_list[[element]] <- data_frame |> combined_condition(is.na(data_frame[[target_variable]]) & condition_list[[element]])
                    }
                    condition_list[[element]][is.na(condition_list[[element]])] <- FALSE
                }
            }
        }

        if (length(condition_list) > 0){
            # Evaluate calculations conditionally. Making use of hidden parameters.
            data_frame <- data_frame |> compute.(..., .if_condition       = condition_list,
                                                      .if_parent_frame    = parent_env,
                                                      .if_condition_label = condition_labels,
                                                      .if_suppressed      = TRUE)

            # Remember the rows handled by this branch, so that a following
            # else_if. or else. can tell them apart from the ones which still
            # need values.
            if (chain_active){
                if (flag_do_over){
                    base_handled <- lapply(seq_along(condition_list), function(element){
                        if (element <= length(handled_rows)) handled_rows[[element]] else handled_rows[[1]]
                    })

                    for (element in seq_along(condition_list)){
                        update_rows <- condition_list[[element]]
                        update_rows[is.na(update_rows)] <- FALSE

                        handled_rows[[element]] <- base_handled[[element]] | update_rows
                    }

                    attr(data_frame, ".qol_else_condition") <- handled_rows
                }
                else{
                    update_rows <- Reduce("|", condition_list)
                    update_rows[is.na(update_rows)] <- FALSE

                    attr(data_frame, ".qol_else_condition") <- list(Reduce("|", handled_rows) | update_rows)
                }
            }
        }
        # condition_list can be empty in case the variables to assign values to
        # are not already in the data frame.
        else{
            print_message("WARNING", c("No valid target variables found in data frame. For else_if. to work the",
                                       "variables you assign values to must already be present in the data frame.",
                                       "No computation will be executed."))
        }
    }
    else{
        print_message("WARNING", "No assignments found. If you want to filter observations use if.() instead.")
    }

    print_closing()

    data_frame
}


#' @description
#' [else.()] only acts if there already is a variable with the given name. On its own it sets
#' every remaining NA in the given variable to the given value. In a chain after [if.()] or
#' [else_if.()] it overwrites the values of all rows which were not handled by a previous
#' condition.
#'
#' @rdname if_else
#'
#' @export
else. <- function(data_frame, ...){
    # Measure the time
    print_start_message(suppress = TRUE)

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Early evaluations
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    force(data_frame)

    parent_env  <- parent.frame()
    assignments <- as.list(substitute(list(...)))[-1]

    # The condition and the variable assignments are torn apart here, so that
    # only the unique variable and vector names are captured as characters.
    used_variables <- unique(c(names(assignments), # Get all variables to which a value should be assigned
                               unlist(lapply(assignments, all.names)))) # Get all assigned variables

    # Get the original contents of vectors if there are any and put them in a list.
    # List names are the symbols names from above and the elements hold the actual contents.
    content_list <- mget(used_variables, envir = parent_env, ifnotfound = list(NULL), inherits = TRUE)

    # Remove invalid empty entries. This is the case if a variable is an original
    # variable name and not a vector of variable names.
    content_list <- Filter(is_valid_vector, content_list)

    # Variables used in the calculations must either be part of the data frame or
    # resolve to an object in the calling frame. Otherwise the evaluation would
    # abort. This also covers objects which are not vectors.
    invalid_vars <- unique(unlist(lapply(assignments, all.vars)))

    if (length(invalid_vars) > 0){
        external_content <- mget(invalid_vars, envir = parent_env, ifnotfound = list(NULL), inherits = TRUE)
        external_content <- Filter(function(entry) !is.null(entry), external_content)
    }
    else{
        external_content <- list()
    }

    invalid_vars <- invalid_vars[!invalid_vars %in% names(data_frame) &
                                 !invalid_vars %in% names(content_list) &
                                 !invalid_vars %in% names(external_content)]

    if (length(invalid_vars) > 0){
        print_message("ERROR", c("The provided variable[?s] '[vars]' [?is/are] not part of",
                                 "the data frame. No computation will be executed."), vars = invalid_vars)
        return(invisible(data_frame))
    }

    # If no vector was passed in the condition or the assignments, then evaluate
    # as normal if statement.
    condition_list <- list()

    # Check whether an earlier if.-statement with variable assignments was called
    # by checking for the corresponding attribute within the data frame. If so, this
    # is an else if block and only rows which were not handled by a previous
    # condition are tocuhed here.
    handled_rows <- attr(data_frame, ".qol_else_condition")
    chain_active <- !is.null(handled_rows)

    if (chain_active){
        handled_rows <- lapply(handled_rows, function(x){
            x[is.na(x)] <- FALSE
            x
        })
    }

    condition_text <- "Not handled by previous conditions"

    if (!chain_active && length(attr(data_frame, ".qol_do_if_select")) > 0){
        print_message("NOTE", c("A do_if() condition is active. The following statement is only",
                                "applied to observations that meet the do_if() condition."))
    }

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Variable assignment
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    if (length(assignments) > 0){
        for (entry in seq_along(assignments)){
            variable    <- names(assignments)[[entry]]
            calculation <- assignments[[variable]]
            calc_text   <- deparse(calculation)

            # Get used variables especially for this condition in combination mit
            # assigned variables.
            used_variables <- unique(c(variable, # Get all variables to which a value should be assigned
                                       unlist(lapply(calculation, all.names)))) # Get all assigned variables

            #---------------------------------------------------------------------#
            # Normal evaluation
            #---------------------------------------------------------------------#

            # If no vector was passed in the condition or the assignments, then evaluate
            # as normal.
            if (!any(used_variables %in% names(content_list))){
                # This step is important to make this function work in a nested situation.
                # Normally variable would be the name of what was last passed as a parameter.
                # If "if.()" is used nested inside a function this can basically be any placeholder.
                # So here we go up the ladder to get the original name of the variable.
                original_var <- get_origin_symbol(variable)

                # Variable has to exist in data frame
                if (!original_var %in% names(data_frame)){
                    next
                }

                # Check whether there are additional conditions active via do_if.
                # Inside an else chain the branch overwrites the values of all
                # rows which were not already handled by a preceding condition,
                # not only the ones which are still NA.
                if (chain_active){
                    full_condition <- data_frame |> combined_condition(!Reduce("|", handled_rows))
                }
                else{
                    full_condition <- data_frame |> combined_condition(is.na(data_frame[[original_var]]))
                }

                # Add to call list
                condition_list <- c(condition_list, list(full_condition))
            }
            #---------------------------------------------------------------------#
            # Do over evaluation
            #---------------------------------------------------------------------#
            # If a vector was passed in the condition or the assignments, then evaluate
            # the if statement as a do over loop. Meaning for each vector the same elements
            # are used simultaneously one after another.
            else{
                list_entry_lengths <- lengths(content_list)

                if (length(collapse::funique(list_entry_lengths)) != 1){
                    print_message("ERROR", c("Passed vectors are of unequal lengths. All vectors must have an",
											 "equal number of elements. Evaluation will be aborted."))
                    return(invisible(data_frame))
                }

                if (length(assignments) == 0){
                    print_message("ERROR", c("When using vectors in conditions, there must be a variable assignment.",
											 "Evaluation will be aborted."))
                    return(invisible(data_frame))
                }

                # Do over loop per element
                for (element in seq_len(list_entry_lengths[1])){
                    # Get the respective first elements as symbols in a new list
                    replace_list <- lapply(content_list, function(vector){
                        if (is.numeric(vector) || is.logical(vector)){
                            expression <- vector[element]
                        }
                        else{
                            # Check if vector element is part of the data frame to determine
                            # whether it is a variable or a character expression. Convert
                            # it accordingly.
                            expression <- data_frame |> part_of_df(vector[element], check_only = TRUE)

                            if (is.list(expression)){
                                expression <- as.character(vector[element])
                            }
                            else{
                                expression <- as.name(vector[element])
                            }
                        }

                        # Check if there are colons as placeholders. If this is the
                        # case, convert these expressions to character so that they
                        # can be evaluated correctly later on.
                        number_of_colons <- nchar(gsub("[^:]", "", as.character(expression)))

                        if (number_of_colons > 0){
                            as.character(expression)
                        }
                        else{
                            expression
                        }
                    })

                    # Get the target variable from the assignment list and look whether
                    # it is a vector or not. If it is a vector, extract the current element
                    # and use its name.
                    target_variable <- names(assignments)[[entry]]

                    if (target_variable %in% names(content_list)){
                        target_variable <- content_list[[target_variable]][element]
                    }

                    # Variable has to exist in data frame
                    if (!target_variable %in% names(data_frame)){
                        next
                    }

                    # Check whether there are additional conditions active via do_if and
                    # add to call list. The handled rows are tracked per element so that
                    # every target variable only excludes the rows handled for itself.
                    if (chain_active){
                        handled_element <- if (element <= length(handled_rows)) handled_rows[[element]] else handled_rows[[1]]

                        condition_list[[element]] <- data_frame |> combined_condition(!handled_element)
                    }
                    else{
                        condition_list[[element]] <- data_frame |> combined_condition(is.na(data_frame[[target_variable]]))
                    }
                    condition_list[[element]][is.na(condition_list[[element]])] <- FALSE
                }
            }
        }
    }

    if (length(condition_list) > 0){
        # Evaluate calculations conditionally. Making use of hidden parameters.
        data_frame <- data_frame |> compute.(..., .if_condition       = condition_list,
                                                  .if_parent_frame    = parent_env,
                                                  .if_condition_label = condition_text,
                                                  .if_suppressed      = TRUE)
    }
    # condition_list can be empty in case the variables to assign values to
    # are not already in the data frame.
    else{
        print_message("WARNING", c("No valid target variables found in data frame. For else_if. to work the",
                                   "variables you assign values to must already be present in the data frame.",
                                   "No computation will be executed."))
    }

    # The else.() statement terminates the chain. Remove the helper attribute
    # that marks the rows already handled by a preceding condition.
    attr(data_frame, ".qol_else_condition") <- NULL

    print_closing()

    data_frame
}


#' @description
#' [end_if.()] removes the internal helper attribute that tracks which rows
#' have already been handled by an [if.()] block. Use it to explicitly close
#' an if/else-if chain without applying an [else.()] branch.
#'
#' @rdname if_else
#'
#' @export
end_if. <- function(data_frame){
    attr(data_frame, ".qol_else_condition") <- NULL

    data_frame
}


#' Translate Colon In Condition
#'
#' @description
#' Translates colons used as placeholders in a condition. A colon can stand for
#' an expression starting/ending with or containing a letter combination.
#'
#' @param condition The condition on which the data frame should be subsetted.
#'
#' @return
#' Returns a translated condition.
#'
#' @noRd
translate_condition <- function(condition){
    if (is.call(condition)){
        operator <- condition[[1]]

        # Replace doubled logical operators
        if (identical(operator, as.name("&&"))){
            print_message("WARNING", "Replaced '&&' with '&' for vectorized evaluation.")

            condition[[1]] <- as.name("&")
            operator       <- condition[[1]]
        }

        if (identical(operator, as.name("||"))){
            print_message("WARNING", "Replaced '||' with '|' for vectorized evaluation.")

            condition[[1]] <- as.name("|")
            operator       <- condition[[1]]
        }

        # Only check the expression, if its an equality check
        if (identical(operator, as.name("==")) || identical(operator, as.name("!="))){
            variable   <- condition[[2]]
            expression <- condition[[3]]

            if (is.character(expression) && length(expression) == 1){
                flag_translated <- FALSE
                translated_call <- condition

                # Count the colons, there may not be more than two, otherwise the function
                # should skip the expression.
                colon_count <- nchar(gsub("[^:]", "", expression))

                if (colon_count == 1){
                    # When at the end ("text:"), select all variables which start with the characters
                    # coming before the colon. ":" acts as a placeholder for those who come after.
                    if (endsWith(expression, ":")){
                        search_term <- substring(expression, 1, nchar(expression) - 1)

                        translated_call <- call("startsWith", variable, search_term)

                        flag_translated <- TRUE
                    }
                    # When at the start (":text"), select all variables which end with the characters
                    # following the colon. ":" acts as a placeholder for everything that comes before.
                    else if (startsWith(expression, ":")){
                        search_term <- substring(expression, 2)

                        translated_call <- call("endsWith", variable, search_term)

                        flag_translated <- TRUE
                    }
                }
                # In case there are two colons, one at the start and one at the end (":text:"),
                # look for the text inbetween inside the variable expressions
                else if (colon_count == 2){
                    if (startsWith(expression, ":") && endsWith(expression, ":")){
                        search_term <- gsub(":", "", expression)

                        translated_call <- call("grepl", search_term, variable, fixed = TRUE)

                        flag_translated <- TRUE
                    }
                }

                # Return call as is or as NOT depending on the operator
                if (identical(operator, as.name("!=")) && flag_translated){
                    return(call("!", translated_call))
                }
                else{
                    return(translated_call)
                }
            }
        }

        # Tear up the condition into its single expressions and check each expression
        # for a colon. Then put the single translated expressions back into a fully
        # functional condition.
        as.call(lapply(condition, translate_condition))
    }
    # Return condition as is, if it is a logical instead of a call
    else{
        condition
    }
}


#' Translate Colon In Condition
#'
#' @description
#' Translates colons used as placeholders in a condition. A colon can stand for
#' an expression starting/ending with or containing a letter combination.
#'
#' @param condition The condition on which the data frame should be subsetted.
#'
#' @return
#' Returns a translated condition.
#'
#' @noRd
combined_condition <- function(data_frame, condition){
    # Get the stored do_if() conditions. Every active do_if() block contributes
    # one logical vector, which is kept as a hidden attribute of the data frame.
    filter_variables <- attr(data_frame, ".qol_do_if_select")

    # If there are no filter variables return a pseudo always TRUE
    if (length(filter_variables) == 0){
        filter_variables <- TRUE
    }

    # Merge the given condition as well as the active do_if conditions together
    # into one logical vector
    Reduce(`&`, c(list(condition), filter_variables))
}


###############################################################################
# Quick filtering
###############################################################################
#' Filter Data Frame With Direct View
#'
#' @description
#' Filter observations and variables and directly view the result on screen.
#'
#' @param data_frame A data frame on which to apply filters.
#' @param condition The condition on which to filter observations.
#' @param keep The Variables to keep in the result data frame.
#'
#' @return Returns a filtered data frame.
#'
#' @seealso
#' [ifelse()] with multiple conditions and 'SAS' writing style: [ifelse_multi()]
#'
#' The following functions can make use of the [do_if()] conditions:
#'
#' Conditions: [if.()], [else_if.()], [else.()]
#'
#' Filter Data Frame: [where.()]
#'
#' Create new Variables: [compute.()]
#'
#' @examples
#' # Example data frame
#' my_data <- dummy_data(1000)
#'
#' # Get a quick filtered view
#' my_data |> where.(sex == 1 & age < 25,
#'                   c(sex, age, household_id, education))
#'
#' @export
where. <- function(data_frame,
                   condition = NULL,
                   keep      = NULL){
    df_name <- deparse(substitute(data_frame))

    parent_env <- parent.frame()

    # Manage conditional subsetting
    condition <- substitute(condition)

    if (!is.null(condition)){
        # When the condition is passed as character, then parse it to enable all the
        # SAS like writing styles.
        if (is.character(condition)){
            condition <- parse_conditions(condition, na.rm = FALSE)

            # If a name is returned then a single variable name was passed. In this case
            # revert to character to ensure it is processed right down the road.
            if (is.name(condition)){
                condition <- as.character(condition)
            }
            # Otherwise transform into a call
            else{
                condition <- as.call(condition)
            }
        }

        # Variables used in the condition must either be part of the data frame or
        # be provided as external vectors in the calling frame. Otherwise the
        # evaluation would abort.
        used_variables <- unique(all.vars(condition))
        external_content <- Filter(is_valid_vector,
                                   mget(used_variables, envir = parent_env, ifnotfound = list(NULL), inherits = TRUE))
        invalid_vars <- used_variables[!used_variables %in% names(data_frame) &
                                       !used_variables %in% names(external_content)]

        if (length(invalid_vars) > 0){
            print_message("ERROR", c("The provided variable[?s] '[vars]' [?is/are] not part of",
                                     "the data frame. Evaluation will be aborted."), vars = invalid_vars)
            return(invisible(data_frame))
        }

        condition <- translate_condition(condition)
        condition <- eval(condition, envir = data_frame, enclos = parent_env)

        if (length(attr(data_frame, ".qol_do_if_select")) > 0){
            print_message("NOTE", c("A do_if() condition is active. The following statement is only",
                                    "applied to observations that meet the do_if() condition."))
        }

        full_condition <- data_frame |> combined_condition(condition)

        data_frame <- data_frame |> collapse::fsubset(full_condition)
    }

    # Manage keeping variables
    keep <- get_origin_as_char(keep, substitute(keep))

    if (!is.null(keep)){
        data_frame <- data_frame |> keep(keep, order_vars = TRUE)
    }

    # Abort without observations
    if (collapse::fnrow(data_frame) == 0){
        print_message("WARNING", "No observations left in the data frame.")
        return(invisible(data_frame))
    }

    # Abort without variables
    if (collapse::fncol(data_frame) == 0){
        print_message("WARNING", "No variables left in the data frame.")
        return(invisible(data_frame))
    }

    # View data frame in new window
    if (interactive()){
        viewer_result <- tryCatch({
            suppressWarnings(data_frame |> utils::View())
            TRUE
        }, error = function(e){
            FALSE
        })

        # If the viewer results in NULL, this means that the viewer window couldn't
        # be opened. In this case use the fallback option to render in the browser.
        if (!viewer_result){
            build_html_output(data_frame, df_name)
        }
    }

    invisible(data_frame)
}


#' Build Html File For In Browser Data Frame Display
#'
#' @description
#' Constructs a json file from a provided data frame and constructs a html file
#' which is displayed within a browser window.
#'
#' @param data_frame Data frame to be displayed in the browser.
#' @param df_name Data frame name.
#'
#' @return
#' Returns TRUE or FALSE.
#'
#' @noRd
build_html_output <- function(data_frame,df_name){
    if (!check_required_package("yyjsonr")){
        return(invisible(FALSE))
    }

    # Determine column types
    header_color <- vapply(data_frame, function(variable){
        if (is.character(variable)){
            "#D32F2F"
        }
        else if (is.numeric(variable)){
            "#1976D2"
        }
        else{
            "#4CAF50"
        }
    }, character(1))

    # Convert variable names into colored header
    column_names <- names(data_frame)

    # Determine alignment vectorized across all columns
    is_text <- vapply(data_frame, function(column){
                          is.character(column) || is.factor(column)
                      }, logical(1))
    alignments <- ifelse(is_text, "left", "right")

    # Construct a metadata data frame where each row corresponds to one column definition
    header_df <- data.frame(title    = column_names,
                            field    = column_names,
                            hozAlign = alignments,
                            stringsAsFactors = FALSE)

    # Convert header into json format
    header_json <- yyjsonr::write_json_str(header_df, opts = yyjsonr::opts_write_json(dataframe = "rows"))

    # Convert the whole data frame into json format
    data_frame_json <- yyjsonr::write_json_str(data_frame, dataframe = "rows")

    # Setup the header styling with different column colors depending on the data type
    header_css <- vapply(seq_along(header_color), function(i) {
        sprintf('.qol-col[qol-field="%s"] { background-color:%s !important; color:white; }',
                column_names[i],
                header_color[i])
    }, character(1))

    header_css <- paste(header_css, collapse = "\n")

    # Inline the css and js libraries to be able to view bigger data frames in chunks
    tabulator_css <- paste(readLines(system.file("extdata", "qol_table.min.css.txt", package = "qol"),
                                     warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    tabulator_js  <- paste(readLines(system.file("extdata", "qol_table.min.js.txt", package = "qol"),
                                     warn = FALSE, encoding = "UTF-8"), collapse = "\n")

    html_content <- sprintf('<!DOCTYPE html>
                             <html>
                             <head>
                             <meta charset="utf-8">
                             <style>%s</style>
                             <script>%s</script>
                             <style>
                                 body { font-family: Arial, sans-serif; margin: 20px; background-color: #f9f9f9; }
                                 %s
                             </style>
                             </head>
                             <body>
                                 <h2>Viewing data frame: %s</h2>
                                 <div id="data-table"></div>
                                 <script>
                                     const rowData = %s;
                                     const columns = %s;
                                     new qolTable("#data-table", {
                                         data: rowData,
                                         columns: columns,
                                         layout: "fitDataStretch",
                                         height: "80vh",        // fixed height enables virtual scrolling
                                         virtualDomBuffer: 300, // rows kept rendered just outside the viewport
                                         placeholder: "No data"
                                     });
                                 </script>
                             </body>
                             </html>', tabulator_css, tabulator_js, header_css, df_name, data_frame_json, header_json)

    # Save html to temporary file
    temp_file <- file.path(tempdir(), paste0("df_table_", as.integer(Sys.time()), ".html"))
    writeLines(html_content, temp_file, useBytes = TRUE)

    # Open in browser
    utils::browseURL(temp_file)

    # Delete file after it was opened in the browser
    Sys.sleep(0.25)
    unlink(temp_file)

    invisible(TRUE)
}


###############################################################################
# Do if
###############################################################################
#' Lock In A Condition
#'
#' @name do_if
#'
#' @description
#' Locks in a condition and stores it as a hidden attribute of the data frame. This
#' condition can be accessed by [if.()], [else_if.()], [else.()], [where.()] and
#' [compute.()], enabling these functions to work with an overarching condition.
#' This function can also be used to nest multiple overarching conditions.
#'
#' @param data_frame A data frame on which to apply filters.
#' @param condition The condition lock in.
#'
#' @return Returns a data frame with the condition stored as an attribute.
#'
#' @seealso
#' The following functions can make use of the [do_if()] conditions:
#'
#' Conditions: [if.()], [else_if.()], [else.()]
#'
#' Filter Data Frame: [where.()]
#'
#' Create new Variables: [compute.()]
#'
#' @examples
#' # Example data frame
#' my_data <- dummy_data(1000)
#'
#' # Create a simple do-if-block
#' do_if_df <- my_data |>
#'     do_if(state < 11) |>
#'           if.(age < 18, new_var = 1) |>
#'         else.(          new_var = 2) |>
#'     else_do() |>
#'           if.(age < 18, new_var = 3) |>
#'         else.(          new_var = 4) |>
#'     end_do()
#'
#' # do_if() can also be nested
#' do_if_df <- my_data |>
#'     do_if(state < 11) |>
#'         do_if(sex == 1) |>
#'               if.(age < 18, new_var = 1) |>
#'             else.(          new_var = 2) |>
#'         else_do() |>
#'               if.(age < 18, new_var = 3) |>
#'             else.(          new_var = 4) |>
#'         end_do() |>
#'     else_do() |>
#'         do_if(sex == 1) |>
#'               if.(age < 18, new_var = 5) |>
#'             else.(          new_var = 6) |>
#'         else_do() |>
#'               if.(age < 18, new_var = 7) |>
#'             else.(          new_var = 8) |>
#'         end_do() |>
#'     end_do()
#'
#' # NOTE: Close the do-if-blocks with end_do() to remove the stored conditions
#' #       again.
#'
#' @rdname do_if
#'
#' @export
do_if <- function(data_frame, condition){
    parent_env <- parent.frame()

    # When the condition is passed as character, then parse it to enable all the
    # SAS like writing styles.
    condition <- substitute(condition)

    if (is.character(condition)){
        condition <- parse_conditions(condition, na.rm = FALSE)

        # If a name is returned then a single variable name was passed. In this case
        # revert to character to ensure it is processed right down the road.
        if (is.name(condition)){
            condition <- as.character(condition)
        }
        # Otherwise transform into a call
        else{
            condition <- as.call(condition)
        }
    }

    # Evaluate condition to get a logical vector
    condition <- translate_condition(condition)
    condition <- eval(condition, envir = data_frame, enclos = parent_env)

    # Get the active do_if() conditions and stack the new one on top. Every
    # do_if() block adds one logical vector to the attribute.
    filter_variables <- attr(data_frame, ".qol_do_if_select")

    # Add logical condition vector as new filter variable and return
    attr(data_frame, ".qol_do_if_select") <- c(filter_variables, list(condition))

    data_frame
}


#' @description
#' [else_do()]: Checks for existing do_if() conditions and reverses the condition
#' of the last one.
#'
#' @rdname do_if
#'
#' @export
else_do <- function(data_frame){
    # Get existing filter variables
    filter_variables <- attr(data_frame, ".qol_do_if_select")

    if (length(filter_variables) == 0){
        print_message("ERROR", "No active filter variable found. else_do() will be ignored.")
        return(invisible(data_frame))
    }

    # Get last filter variable and get the inverse condition
    last_filter <- length(filter_variables)
    filter_variables[[last_filter]] <- !filter_variables[[last_filter]]

    attr(data_frame, ".qol_do_if_select") <- filter_variables

    data_frame
}


#' @description
#' [end_do()]: Drops the last stored condition.
#'
#' @rdname do_if
#'
#' @export
end_do <- function(data_frame){
    # Get existing filter variables
    filter_variables <- attr(data_frame, ".qol_do_if_select")

    if (length(filter_variables) == 0){
        print_message("ERROR", "No active filter variable found. end_do() will be ignored.")
        return(invisible(data_frame))
    }

    # Get last filter variable and drop it
    filter_variables[[length(filter_variables)]] <- NULL

    if (length(filter_variables) == 0){
        attr(data_frame, ".qol_do_if_select") <- NULL
    }
    else{
        attr(data_frame, ".qol_do_if_select") <- filter_variables
    }

    data_frame
}


#' @description
#' [end_all_do()]: Drops all stored conditions.
#'
#' @rdname do_if
#'
#' @export
end_all_do <- function(data_frame){
    # Get existing filter variables
    filter_variables <- attr(data_frame, ".qol_do_if_select")

    if (length(filter_variables) == 0){
        print_message("ERROR", "No active filter variable found. end_all_do() will be ignored.")
        return(invisible(data_frame))
    }

    # Drop all filter variables
    attr(data_frame, ".qol_do_if_select") <- NULL

    data_frame
}


###############################################################################
# Condition
###############################################################################
#' Do Multiple ifelse At Once
#'
#' @description
#' [ifelse_multi()] handles multiple conditions and value assignments at once by
#' nesting multiple ifelse statements. It is special in the case that it takes the
#' conditions as unevaluated characters to be able to parse them before evaluation.
#' This enables a SAS like writing style of the conditions.
#'
#' @param data_frame A data frame on which to apply multiple ifelse statements.
#' @param ... The conditions as character and the assignments in the form:
#' "condition" = value, "condition" = value, ...
#' @param else. The default value which is applied when no condition results in
#' an assignment.
#' @param do_if Define an overarching condition that will be used on all other conditions.
#' @param na.rm TRUE by default. Sets the default value even though a condition results
#' in NA. If FALSE leaves NA as missing value.
#'
#' @details
#' The function takes in conditions as characters to be able to parse the conditions.
#' The parsing allows to write conditions in a SAS like way. For example the condition
#'
#' "age >= 15 & age < 65" can be written as "15 <= age < 65"
#'
#' Additionally and/or (case insensitive) are recognized keywords which will be translated into &/|.
#'
#' "age >= 15 and age < 65 or sex == 1" becomes "age >= 15 & age < 65 | sex == 1"
#'
#' And [macro()] variables are allowed in any spot, e.g.:
#'
#' YEAR <- 2025\
#' "year == &YEAR" translates to "year == 2025".
#'
#' Single = get translated to ==, the SAS not ^= is translated to !=.
#'
#' In SAS you can write "age in (1 4 7 15 21)" or "age not in (2, 4, 37, 82)" which
#' gets translated into "age %in% (1, 4, 7, 15, 21)" and "!(age %in% (2, 4, 37, 82))".
#'
#' Conditions can also be negated with "not (condition)", which gets translated into
#' "!(condition)", e.g. "not (age >= 15 and age < 65)".
#'
#' When using == or != operators you can check if character expressions start with
#' (text:), end with (:text) or contain a certain text (:text:). These also get
#' translated.
#'
#' @return Returns a vector with a conditionally computed variable.
#'
#' @seealso
#' Conditions: [if.()], [else_if.()], [else.()]
#'
#' Filter Data Frame: [where.()]
#'
#' Create new Variables: [compute.()]
#'
#' Resolve macro variables: [macro()], [apply_macro()]
#'
#' @examples
#' # Example data frame
#' my_data <- dummy_data(100)
#'
#' # Simple ifelse statement
#' my_data[["under18"]]    <- my_data |> ifelse_multi(" age < 18 " = 1,       else. = 0)
#' my_data[["middle_age"]] <- my_data |> ifelse_multi(" 15 <= age < 65 " = 1, else. = 0)
#'
#' my_data[["age_gr"]] <- my_data |>
#'     ifelse_multi(" age < 18 "       = "under 18",
#'                  " 18 <= age < 25 " = "18 to under 25",
#'                  " 25 <= age < 50 " = "25 to under 50",
#'                  " 50 <= age < 65 " = "50 to under 65",
#'                  " 65 <= age      " = "65 and more")
#'
#' # With overarching do_if condition
#' my_data[["age_gr_edu"]] <- my_data |>
#'     ifelse_multi(do_if = " education in ('middle' 'high') ",
#'                      " age < 18 "       = "under 18",
#'                      " 18 <= age < 25 " = "18 to under 25",
#'                      " 25 <= age < 50 " = "25 to under 50",
#'                      " 50 <= age < 65 " = "50 to under 65",
#'                      " 65 <= age      " = "65 and more")
#'
#' # And/or translation
#' my_data[["and"]] <- my_data |> ifelse_multi(" age > 65 and sex = 1 " = 1,
#'                                             " age > 65 and sex = 2 " = 2,
#'                                             else. = 0)
#'
#' my_data[["or"]] <- my_data |> ifelse_multi(" age > 65 or sex = 1 " = 1,
#'                                            " age > 65 or sex = 2 " = 2,
#'                                            else. = 0)
#'
#' # "in" translation
#' my_data[["in"]] <- my_data |> ifelse_multi(" age in (1 10 25 65 90) " = 1, else. = 0)
#'
#' # Colon translation: start/ends with and contains
#' my_data[["start"]]    <- my_data |> ifelse_multi(" education == 'lo:' "  = 1, else. = 0)
#' my_data[["end"]]      <- my_data |> ifelse_multi(" education == ':le' "  = 1, else. = 0)
#' my_data[["contains"]] <- my_data |> ifelse_multi(" education == ':ig:' " = 1, else. = 0)
#'
#' # Macro variables can be integrated in any place
#' variable     <- "age"
#' age_to_check <- 18
#' value_to_set <- "under 18"
#'
#' my_data[["macro"]] <- my_data |>
#'     ifelse_multi(" &variable < &age_to_check " = "&value_to_set",
#'                  else.                         = "other")
#'
#' # NA translation
#' my_data[["NA"]]    <- my_data |> ifelse_multi(" age == .       " = 1, else. = 0)
#' my_data[["notNA"]] <- my_data |> ifelse_multi(" education != . " = 1, else. = 0)
#'
#' # Pass in existing variable values
#' my_data[["income_mix"]] <- my_data |>
#'     ifelse_multi(" age < 50 " = income, else. = expenses)
#'
#' # Assignments can also be calculations
#' my_data[["income_calc"]] <- my_data |>
#'     ifelse_multi(" age < 50 " = income * 2, else. = expenses * 2)
#'
#' @export
ifelse_multi <- function(data_frame,
                         ...,
                         else. = NA,
                         do_if = NULL,
                         na.rm = TRUE){
    # Measure the time
    print_start_message(suppress = TRUE)

    # Remove internal qol attributes so they don't leak into the result
    data_frame <- strip_qol_attributes(data_frame)

    # Keep the calling environment reachable. This makes it possible to use
    # wrapper function arguments and other external objects inside the conditions
    # and the calculations.
    parent_env <- parent.frame()

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Convert conditions
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    # Capture the untouched arguments. substitute() is used so that column names
    # passed as values stay unevaluated. This matters when the function is evaluated
    # from compute.() with the data frame as evaluation environment, where list()
    # would turn the symbols into the actual column vectors too early.
    conditions <- as.list(substitute(list(...)))[-1]

    if (length(conditions) == 0 || !is_named_list(conditions)){
        print_message("ERROR", c("You have to pass conditions and assignments in the form",
                                 "<condition> = <value>, <condition> = <value>, ...",
                                 "Evaluation will be aborted."))
        return(invisible(data_frame))
    }

    # Parse the condition and resolve and/or, SAS like "15 <= age < 65" and macros
    parsed_conditions <- lapply(names(conditions), parse_conditions, na.rm = na.rm)

    # Apply macro variables to result values
    result_values <- conditions
    char_values   <- vapply(conditions, is.character, logical(1))

    if (any(char_values)){
        result_values[char_values] <- lapply(conditions[char_values], function(char_value){
            # Keep missing character values as they are
            if (length(char_value) == 1 && is.na(char_value)){
                return(char_value)
            }

            apply_macro(char_value)
        })
    }

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Convert else.
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    flag_missing_else <- missing(else.)

    # Keep the else. expression unevaluated so that column names stay symbols and
    # calculations can be resolved in the data frame later on.
    else. <- substitute(else.)

    # Resolve macro variables in a literal character else. value
    if (is.character(else.) && !anyNA(else.)){
        else. <- apply_macro(else.)
    }

    # If no else. value is provided and any of the result values is NA, then keep
    # the current values of the variable used in the conditions instead of setting
    # all other values to NA.
    if (flag_missing_else && any(vapply(result_values, function(element){
        identical(element, quote(NA)) ||
        (is.atomic(element) && length(element) == 1 && is.na(element))
    }, logical(1)))){
        condition_variables <- unique(unlist(lapply(parsed_conditions, all.vars)))

        if (length(condition_variables) > 0){
            else. <- as.name(condition_variables[1])
        }
    }

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Convert do_if
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    # If there was an overarching condition specified, parse and inject it into
    # all the other conditions.
    if(!is.null(do_if)){
        parsed_do_if <- parse_conditions(do_if, na.rm = na.rm)

        parsed_conditions <- lapply(parsed_conditions, function(condition){
                call("&", parsed_do_if, condition)
            })
    }

    if (any(sapply(parsed_conditions, is.null))){
        print_message("ERROR", c("The <do_if> condition couldn't be parsed and is NULL."))
        return(invisible(NA))
    }

    # Variables used in the conditions must be part of the data frame. Otherwise
    # the evaluation would abort.
    condition_variables <- unique(unlist(lapply(parsed_conditions, all.vars)))
    invalid_vars <- condition_variables[!condition_variables %in% names(data_frame)]

    if (length(invalid_vars) > 0){
        print_message("ERROR", c("The provided variable[?s] '[vars]' [?is/are] not part of",
                                 "the data frame. Evaluation will be aborted."), vars = invalid_vars)
        return(invisible(NA))
    }

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Evaluate conditions, values and else.
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    # Evaluate everything in the data frame, but keep the calling environment
    # reachable so that wrapper function arguments and other external objects can
    # be used inside the conditions and the calculations.
    eval_enclosure                 <- new.env(parent = parent_env)
    eval_enclosure[["data_frame"]] <- data_frame

    eval_in_data <- function(expression){
        eval(expression, envir = data_frame, enclos = eval_enclosure)
    }

    condition_values <- lapply(parsed_conditions, eval_in_data)
    result_values    <- lapply(result_values,     eval_in_data)
    else_value       <- eval_in_data(else.)

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Harmonize value types
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    # Determine the type of every value after it has been evaluated
    value_types <- vapply(c(result_values, list(else_value)), function(value){
        if (is.numeric(value)){
            return("numeric")
        }

        if (is.logical(value)){
            if (all(is.na(value))){
                return(NA_character_)
            }

            return("logical")
        }

        if (is.character(value)){
            return("character")
        }

        "character"
    }, character(1))

    value_types <- unique(value_types[!is.na(value_types)])

    # If the values are of different types, everything is converted to character.
    # A single character type is normalized as well so that fifelse always gets a
    # plain character vector (e.g. no factors).
    if (length(value_types) > 1){
        print_message("NOTE", "Mixed value types found. Result will be converted to character.")

        result_values <- lapply(result_values, as.character)
        else_value    <- as.character(else_value)
    }
    else if (length(value_types) == 1 && value_types == "character"){
        result_values <- lapply(result_values, as.character)
        else_value    <- as.character(else_value)
    }

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Put together the nested ifelse statement
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    # The single conditions and assignments are nested into multiple fifelse calls
    result <- else_value

    for(i in rev(seq_along(condition_values))){
        result <- data.table::fifelse(condition_values[[i]],
                                      result_values[[i]],
                                      result)
    }

    print_closing()

    result
}


#' Remove Line Breaks From Conditions
#'
#' @description
#' Removes line breaks from a character condition if written across multiple lines.
#' R terminates an expression at a line break, which breaks conditions where the
#' operator starts the next line. Therefore every line break, including the indentation
#' around it, is replaced by a single blank.
#'
#' @param condition A single unevaluated condition as character.
#'
#' @return
#' Returns a translated condition as language object.
#'
#' @noRd
remove_line_breaks <- function(condition){
    # Nothing to do for single line conditions
    if (!grepl("[\r\n]", condition)){
        return(condition)
    }

    # Find all starting positions of single and double quotes in the condition string
    quotes <- gregexpr("[\"']", condition, perl = TRUE)[[1]]
    quotes <- quotes[quotes != -1]

    # Create boundary cut points: start of string, quote positions, and end of string + 1
    positions <- c(1, quotes, nchar(condition) + 1)

    # Slice the condition string into alternating segments (outside vs. inside quotes)
    segments <- substring(condition, positions[-length(positions)], positions[-1] - 1)

    # Determine the indices of segments that lie outside of quotes (odd-numbered segments)
    outside <- seq(1, length(segments), by = 2)

    # Replace all newlines (and surrounding whitespace) with a single space only in unquoted text
    segments[outside] <- gsub("[\t ]*[\r\n]+[\t ]*", " ", segments[outside])

    paste(segments, collapse = "")
}


#' German umlauts and the eszett which are allowed inside identifiers in
#' conditions, in addition to the ASCII characters.
#'
#' The characters are written as unicode escape sequences to keep this source file
#' free of non-ASCII characters.
#'
#' @noRd
umlauts <- "\u00C4\u00D6\u00DC\u00E4\u00F6\u00FC\u00DF"


#' Parses unevaluated character conditions to translate SAS like syntax into
#' R syntax.
#'
#' @param condition A single unevaluated condition as character.
#' @param na.rm Sets the default value even though a condition results in NA.
#' If FALSE leaves NA as missing value.
#'
#' @return
#' Returns a translated condition as language object.
#'
#' @noRd
parse_conditions <- function(condition, na.rm = TRUE){
    # Join multiline conditions into a single line before they are translated.
    condition <- remove_line_breaks(condition)

    # Replace 'and' and 'or' with the actual operators. Also translate the not
    # operator and turn single = into ==.
    condition <- gsub("\\bAND\\b", " & ", condition, ignore.case = TRUE)
    condition <- gsub("\\bOR\\b",  " | ", condition, ignore.case = TRUE)
    condition <- gsub("\\^=", " != ",     condition)
    condition <- gsub("(?<!<|>|=|!)={1}(?!=)", " == ", condition, perl = TRUE)

    # Replace == . and != . with is.na() and !is.na()
    # Identifiers may contain umlauts and eszett
    ident <- sprintf("([A-Za-z_%s][A-Za-z0-9_.%s]*)", umlauts, umlauts)
    condition <- gsub(paste0(ident, "[[:space:]]*==[[:space:]]*\\."), "is.na(\\1)",  condition, perl = TRUE)
    condition <- gsub(paste0(ident, "[[:space:]]*!=[[:space:]]*\\."), "!is.na(\\1)", condition, perl = TRUE)

    # Resolve macro variables
    condition <- macro(condition)

    # Parse the in keyword
    condition <- parse_in(condition)

    # Translate the SAS like NOT operator: not (condition) -> !(condition)
    condition <- gsub("\\bnot\\s*\\(", "!(", condition, ignore.case = TRUE)

    condition <- parse_colon(condition)

    # Look out for SAS like pattern: 15 <= age < 65, meaning:
    # [lower_bound] [operator] [variable_name] [operator] [upper_bound]
    # and transform to:
    # [lower_bound] [operator] [variable_name] & [variable_name] [operator] [upper_bound]
    #
    # The bounds are usually plain values or variable names, but they can also be
    # formulas like "x_median * 150 / 100". A term is either a function call, a
    # bracketed expression or a plain token. Calls and brackets are tried first,
    # otherwise a call like "mean(inc)" would be cut off after "mean".
    inner   <- "(?:[^()]|\\([^()]*\\))*"
    # Identifiers may contain umlauts and eszett
    call    <- sprintf("[A-Za-z0-9_.%s]+\\(%s\\)", umlauts, inner)
    bracket <- sprintf("\\(%s\\)",                   inner)
    token   <- sprintf("[A-Za-z0-9_.%s]+", umlauts)
    term    <- sprintf("(?:%s|%s|%s)", call, bracket, token)

    operand <- sprintf("%s(?:\\s*[-+*/]\\s*%s)*", term, term)

    # The middle term may itself be a formula, e.g. "0 <= Jahr - ZugJahr < 5"
    pattern <- sprintf("(%s)\\s*(<=|<|>=|>)\\s*(%s)\\s*(<=|<|>=|>)\\s*(%s)",
                       operand, operand, operand)

    while(grepl(pattern, condition)){
        condition <- gsub(pattern, "(\\1 \\2 \\3 & \\3 \\4 \\5)", condition, perl = TRUE)
    }

    if (!has_balanced_quotes(condition)){
        print_message("ERROR", "Condition ' [condition] ' has a missing quotation mark. Condition couldn't be parsed.",
                      condition = condition)
        return(NULL)
    }

    # If na.rm is TRUE, then NA values will be translated into the else. value
    if (na.rm){
        condition <- str2lang(condition)

        bquote(!is.na(.(condition)) & .(condition))
    }
    # Otherwise NA stays NA
    else{
        str2lang(condition)
    }
}


#' @description
#' Parses unevaluated character conditions to translate SAS like syntax into
#' R syntax.
#'
#' @noRd
parse_in <- function(condition){
    # This regex tackles patterns like:
    # [variable] in ([value], [value], ... / [value] [value] ...)
    # [variable] not in ([value], [value], ... / [value] [value] ...)
    #
    # The values are matched as quoted strings or as single tokens, so that
    # parentheses (and line breaks) inside quoted values do not terminate the
    # value list early.
    value_group <- '(?:"[^"]*"|\'[^\']*\'|[^()\'"])*'
    in_pattern  <- paste0(sprintf("([A-Za-z_%s][A-Za-z0-9_.%s]*)\\s+", umlauts, umlauts),
                          "(not\\s+)?in\\s*\\((", value_group, ")\\)")

    bracket_pattern <- '"[^"]*"|\'[^\']*\'|[^[:space:],]+'

    # Get the positions of matching patterns and the patterns themselves
    machting_positions <- gregexpr(in_pattern, condition, perl = TRUE, ignore.case = TRUE)
    actual_matches     <- regmatches(condition, machting_positions)[[1]]

    if(length(actual_matches) == 0){
        return(condition)
    }

    # Translate into R syntax. Loop through the condition as long as "in" statements
    # are found to be translated.
    while(grepl(in_pattern, condition, perl = TRUE, ignore.case = TRUE)){
        # Extract first "in" statement
        in_match <- regmatches(condition, regexec(in_pattern, condition, perl = TRUE, ignore.case = TRUE))[[1]]

        # Separate the different parts of the statement
        variable <- in_match[2]
        not_part <- in_match[3]
        values   <- trimws(in_match[4])

        # Convert character of values into a vector of values while preserving
        # blanks in character expressions.
        values <- regmatches(values, gregexpr(bracket_pattern, values, perl = TRUE))[[1]]

        # A lone "." is treated as a placeholder for missing values. Remove it
        # from the list of values and translate the condition to also match NAs.
        flag_missing <- any(trimws(values) == ".")
        values       <- values[trimws(values) != "."]

        # Actual translation into the R %in% statement. The "missing" part is wrapped
        # in parentheses so that the whole "in" statement stays a self-contained
        # unit in case it is combined with other and/or conditions.
        if (flag_missing && length(values) > 0){
            replacement <- sprintf("(%s %%in%% c(%s) | is.na(%s))",
                                   variable, paste(values, collapse = ", "), variable)
        }
        else if (flag_missing){
            replacement <- sprintf("(is.na(%s))", variable)
        }
        else{
            replacement <- sprintf("%s %%in%% c(%s)", variable, paste(values, collapse = ", "))
        }

        # Add negation for "not in"
        if(nzchar(trimws(not_part))){
            replacement <- sprintf("!(%s)", replacement)
        }

        # Replace first occurrence
        condition <- sub(in_pattern, replacement, condition,
                         perl = TRUE, ignore.case = TRUE)
    }

    # Return translated condition
    condition
}


#' @description
#' Translates colons used as placeholders in a condition. A colon can stand for
#' an expression starting/ending with or containing a letter combination.
#'
#' @noRd
parse_colon <- function(condition){
    # Look for variable == "text:" / variable != ":text:" patterns
    pattern <- paste0(sprintf("([A-Za-z_%s][A-Za-z0-9_.%s]*)\\s*(==|!=)\\s*", umlauts, umlauts),
                      "(['\"])",
                      "([^'\"]*:[^'\"]*)\\3")

    # Replace all colon expressions one after another
    while(grepl(pattern, condition, perl = TRUE)){
        # Extract first colon match
        colon_match <- regmatches(condition, regexec(pattern, condition, perl = TRUE))[[1]]

        # Separate the different parts of the statement
        variable   <- colon_match[2]
        operator   <- colon_match[3]
        expression <- colon_match[5]

        # Count colons inside expression
        colon_count <- lengths(regmatches(expression, gregexpr(":", expression, fixed = TRUE)))
        replacement <- colon_match[1]

        if(colon_count == 1){
            # When at the end ("text:"), select all variables which start with the characters
            # coming before the colon. ":" acts as a placeholder for those who come after.
            if(endsWith(expression, ":")){
                search_term <- substring(expression, 1, nchar(expression) - 1)
                replacement <- sprintf('startsWith(%s, "%s")', variable, search_term)
            }
            # When at the start (":text"), select all variables which end with the characters
            # following the colon. ":" acts as a placeholder for everything that comes before.
            else if(startsWith(expression, ":")){
                search_term <- substring(expression, 2)
                replacement <- sprintf('endsWith(%s, "%s")', variable, search_term)
            }
        }
        # In case there are two colons, one at the start and one at the end (":text:"),
        # look for the text inbetween inside the variable expressions
        else if(colon_count == 2){
            if (startsWith(expression, ":") && endsWith(expression, ":")){
                search_term <- gsub(":", "", expression, fixed = TRUE)
                replacement <- sprintf('grepl("%s", %s, fixed = TRUE)', search_term, variable)
            }
        }

        # Negate translated expression if original operator was !=
        if(operator == "!=" && replacement != colon_match[1]){
            replacement <- sprintf("!(%s)", replacement)
        }

        # Replace first occurrence
        condition <- sub(pattern, replacement, condition, perl = TRUE)
    }

    # Return translated condition
    condition
}


#' @description
#' Checks for balanced quotation marks inside the condition string.
#'
#' @noRd
has_balanced_quotes <- function(condition){
    number_of_double <- lengths(regmatches(condition, gregexpr('"', condition, fixed = TRUE)))
    number_of_single <- lengths(regmatches(condition, gregexpr("'", condition, fixed = TRUE)))

    number_of_double %% 2 == 0 && number_of_single %% 2 == 0
}
