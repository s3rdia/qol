#' Compute New Variables
#'
#' @description
#' Compute new variables without having to write the name of the data frame multiple times.
#' It can handle all kinds of operations like simple value assignment or calculations, but also
#' can make use of other functions.
#'
#' In addition it can be used in a conditional [do_if()] block.
#'
#' @param data_frame A data frame in which to compute new variables.
#' @param ... The calculations that should be executed. Macro variables can be
#'            used in the names of the new variables, e.g. "new_&region" = income.
#' @param monitor FALSE by default. If TRUE, outputs two charts to visualize the
#' functions time consumption.
#'
#' @details
#' The loop you can use within [compute.()] is based on the 'SAS' do-over-loop. This
#' type of loop iterates over every vector that appears in the loop in parallel.
#' Means that in the first iteration all the first vector elements are used, in the
#' second iteration all second elements of every vector, and so on. With this loop
#' you don't have the need to construct an outer loop, but can directly pass in
#' different vectors and let the function handle the loop inside.
#'
#' @return Returns a data frame with newly computed variables.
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
#' # Simple assignment
#' assign_df <- my_data |> compute.(new_var1 = 1,
#'                                 new_var2 = "Hello")
#'
#' # Simple calculation
#' sum_df <- my_data |> compute.(new_sum = age + sex)
#'
#' # Using functions
#' mean_df <- my_data |> compute.(new_mean = collapse::fmean(age))
#'
#' # Using qol functions
#' qol_df <- my_data |> compute.(row_sum = row_calculation("sum", state, age, sex))
#'
#' # Use compute.() as a do-over-loop. In this kind of loop all vectors will be
#' # advanced one iteration at a time in parallel.
#' new_vars <- c("var1", "var2", "var3")
#' money    <- c("income", "expenses", "balance")
#' multi    <- c(1, 2, 3)
#'
#' do_over_df <- my_data |> compute.(new_vars = money * multi)
#'
#' # You can also do all at once
#' all_df <- my_data |> compute.(new_var1 = 1,
#'                               new_var2 = "Hello",
#'                               new_sum  = age + sex,
#'                               new_mean = mean(age),
#'                               row_sum  = row_calculation("sum", state, age, sex),
#'                               new_vars = multi * money)
#'
#' # compute.() can be used in a do_if() situation and is aware of overarching
#' # conditions.
#' age_west. <- discrete_format("under 18"     = 0:17,
#'                              "18 and older" = 18:100)
#'
#' age_east. <- discrete_format("under 65"     = 0:64,
#'                              "65 and older" = 65:100)
#'
#' do_if_df <- my_data |>
#'     do_if(state < 11) |>
#'         compute.(region    = "West",
#'                  age_group = recode.(age = age_west.)) |>
#'     else_do() |>
#'         compute.(region    = "East",
#'                  age_group = recode.(age = age_east.)) |>
#'     end_do()
#'
#' # Macro variables can be used within new variable names
#' extension <- "new"
#'
#' macro_df <- my_data |> compute.("income_&extension" = income)
#'
#' @export
compute. <- function(data_frame,
                     ...,
                     monitor = .qol_options[["monitor"]]){
    # Measure the time
    print_start_message()

    #-------------------------------------------------------------------------#
    monitor_df <- NULL |> monitor_start("Get do_if() condition", "do_if()", monitor = monitor)
    #-------------------------------------------------------------------------#
    parent_env  <- parent.frame()
    assignments <- as.list(substitute(list(...)))[-1]

    # In case compute.() is used inside a function and only the passed object
    # is returned as unevaluated symbol, try to get the contents.
    if (length(assignments) == 1 && is.symbol(assignments[[1]])){
        # Evaluate the symbol in the parent environment to get the actual contents
        resolved_list <- tryCatch({
            # Force evaluation to see if it exists
            as.list(eval(assignments[[1]], envir = parent_env))
        }, error = function(e){
            # Evaluation failed
            NULL
        })

        if (!is.null(resolved_list) && is_named_list(resolved_list)){
            # Convert the list elements into standard language expressions
            assignments <- lapply(resolved_list, function(calculation){
                if (is.character(calculation)){
                    str2lang(calculation)
                }
                else{
                    calculation
                }
            })
        }
    }

    # Macro variables written as "&object" can be used in assignment names
    names(assignments) <- apply_macro(names(assignments))

    if (length(assignments) == 0){
        print_message("ERROR", "No assignments. Evaluation will be aborted.")
        return(invisible(data_frame))
    }

    # Check whether compute is used within an if.() statement. If that is the
    # case, then a hidden parameter is passed, carrying the condition. Additionally
    # check, if there are any do_if() conditions active and apply them
    if_condition_list <- NULL
    if_suppressed     <- FALSE
    condition_label   <- NULL

    # Keep the frame of if.()/else_if.()/else.() around, because the hidden
    # parameters below arrive as unevaluated symbols and have to be resolved
    # there, not in the frame of the user code that called the if statement.
    if_env <- parent_env

    if (".if_condition" %in% names(assignments)){
        condition                      <- TRUE
        if_condition_list              <- eval(assignments[[".if_condition"]], envir = parent_env)
        assignments[[".if_condition"]] <- NULL
    }
    else{
        condition <- data_frame |> combined_condition(TRUE)

        if (length(attr(data_frame, ".qol_do_if_select")) > 0){
            print_message("NOTE", c("A do_if() condition is active. The following computation is",
                                    "only applied to observations that meet the do_if() condition."))
        }
    }

    if (".if_parent_frame" %in% names(assignments)){
        parent_env                        <- eval(assignments[[".if_parent_frame"]], envir = parent_env)
        assignments[[".if_parent_frame"]] <- NULL
    }

    # Give evaluations access to variables from the calling environment, which
    # is needed when compute is used inside a wrapper function and the
    # calculation refers to one of the wrapper's arguments. The injected
    # "data_frame" symbol still has to resolve to this data frame.
    eval_enclosure <- new.env(parent = parent_env)
    eval_enclosure[["data_frame"]] <- data_frame

    if (".if_suppressed" %in% names(assignments)){
        assignments[[".if_suppressed"]] <- NULL
        if_suppressed <- TRUE
    }

    if (".if_condition_label" %in% names(assignments)){
        condition_label                      <- eval(assignments[[".if_condition_label"]], envir = if_env)
        assignments[[".if_condition_label"]] <- NULL
    }

    # The condition and the variable assignments are torn apart here, so that
    # only the unique variable and vector names are captured as characters.
    used_variables <- unique(c(names(assignments), # Get all variables to which a value should be assigned
                               unlist(lapply(assignments, all.names)))) # Get all assigned variables

    # Get the original contents of vectors if there are any and put them in a list.
    # List names are the symbols names from above and the elements hold the actual contents.
    content_list <- mget(used_variables, envir = parent_env, ifnotfound = list(NULL))

    # Remove invalid empty entries. This is the case if a variable is an original
    # variable name and not a vector of variable names.
    content_list <- Filter(is_valid_vector, content_list)

    list_entry_lengths <- lengths(content_list)

    # Vectors of length 1 are treated as fixed values within a do over loop. So
    # unequal lengths are only invalid if there is more than one actual vector
    # length. E.g. c(45, 1) is allowed, c(45, 30) is not.
    non_scalar_lengths <- collapse::funique(list_entry_lengths[list_entry_lengths != 1])

    if (length(non_scalar_lengths) > 1){
        print_message("ERROR", c("Passed vectors are of unequal lengths. All vectors must have an",
								 "equal number of elements. Evaluation will be aborted."))
        return(invisible(data_frame))
    }

    # Check for duplicate variable names
    duplicate_vars <- duplicated(names(assignments))

    if (any(duplicate_vars)){
        duplicate_vars <- unique(names(assignments)[duplicate_vars])

        print_message("NOTE", "Duplicate variable name[?s] '{var}' in compute. The last entry will overwrite the others before.",
                      var = duplicate_vars)
    }

    print_step("MAJOR", "Computing stats")

    variable_names <- names(data_frame)
    number_of_rows <- collapse::fnrow(data_frame)

    # Go trough each assignment and collect the translated calls
    for (entry in seq_along(assignments)){
        # Keep the injected data_frame in sync with the variables computed so far,
        # so that qol functions used in later assignments can see newly created
        # variables. Without this the enclosure would keep the initial snapshot.
        eval_enclosure[["data_frame"]] <- data_frame

        variable    <- names(assignments)[[entry]]
        calculation <- assignments[[entry]]
        calc_text   <- gsub("\\s+", " ", paste(deparse(calculation), collapse = " "))

        # Get used variables especially for this condition in combination mit
        # assigned variables.
        used_variables <- unique(c(names(assignments)[[entry]], # Get all variables to which a value should be assigned
                                   unlist(lapply(assignments[[entry]], all.names)))) # Get all assigned variables

        # If no vector was passed then evaluate as normal.
        if (!any(used_variables %in% names(content_list))){
            #-------------------------------------------------------------------------#
            monitor_df <- monitor_df |> monitor_next(paste0(variable, " = ", calc_text), "Non vector", monitor = monitor)
            #-------------------------------------------------------------------------#
            if (is.null(condition_label)){
                print_step("MINOR", "[var] = [calc]", var = variable, calc = calc_text)
            }
            else{
                print_step("MINOR", "[condition]: [var] = [calc]",
                           condition = condition_label, var = variable, calc = calc_text)
            }

            # This step is important to make this function work in a nested situation.
            # Normally variable would be the name of what was last passed as a parameter.
            # If "if.()" is used nested inside a function this can basically be any placeholder.
            # So here we go up the ladder to get the original name of the variable.
            original_var <- get_origin_symbol(variable)

            # Evaluate complete assignment first without condition
            expression <- get_custom_functions(calculation, parent_env)
            value      <- eval(expression, envir = data_frame, enclos = eval_enclosure)

            # If there already is a variable with the given name pick the existing
            # value as fallback. The type of the calculated value always wins.
            flag_var_in_data <- original_var %in% variable_names

            # Values are now conditionally evaluated. Which route is used depends on whether
            # this function is called on its own or via an if statement.
            if (!is.null(if_condition_list)){
                for (i in seq_len(length(if_condition_list))){
                    # Merge the given condition as well as the active do_if conditions together
                    # into one logical vector
                    full_condition <- condition & unlist(if_condition_list[[i]])

                    # When function is called via if statement and variable is in the
                    # data frame, then variable will be created, but fallback value is
                    # not NA, but the values which are already there. This is in case of
                    # else_if.() or else.().
                    if (flag_var_in_data){
                        conditional_value <- data.table::fifelse(full_condition, value,
                                                                 convert_type(data_frame[[original_var]], value))
                    }
                    # When function is called via if statement and variable is not already in the
                    # data frame, then variable will be created.
                    else{
                        if (length(full_condition) == 1){
                            conditional_value <- value
                        }
                        else{
                            conditional_value <- data.table::fifelse(full_condition, value, NA)
                        }
                    }

                    # Only add call, if there are evaluated values. With else_if.() or else.()
                    # it can happen that no values are generated, in case there is no original
                    # variable in the data frame.
                    if (length(conditional_value) > 0){
                        new_call <- stats::setNames(list(conditional_value), variable)

                        # Add to call list
                        data_frame <- collapse::ftransform(data_frame, new_call)
                    }
                }
            }
            # When function is called on its own, variable will be created, ignoring whether
            # it is already in the data frame or not.
            else{
                full_condition <- condition

                if (length(full_condition) == 1){
                    conditional_value <- value
                }
                else{
                    # When function is called with active do_if statement and variable
                    # is in the data frame, then variable will be created, but fallback
                    # value is not NA, but the values which are already there.
                    if (flag_var_in_data){
                        conditional_value <- data.table::fifelse(full_condition, value,
                                                                 convert_type(data_frame[[original_var]], value))
                    }
                    else{
                        conditional_value <- data.table::fifelse(full_condition, value, NA)
                    }
                }

                # Only add call, if there are evaluated values. With else_if.() or else.()
                # it can happen that no values are generated, in case there is no original
                # variable in the data frame.
                if (length(conditional_value) > 0){
                    new_call <- stats::setNames(list(conditional_value), variable)

                    # Add to call list
                    data_frame <- collapse::ftransform(data_frame, new_call)
                }
            }
        }
        # If a vector was passed, then evaluate as a do over loop. Meaning for each
        # vector the same elements are used simultaneously one after another.
        else{
            #-------------------------------------------------------------------------#
            monitor_df <- monitor_df |> monitor_next(paste0(variable, " = ", calc_text), "Vector based", monitor = monitor)
            #-------------------------------------------------------------------------#

            call_list <- list()

            # Do over loop per element. Entries of length 1 are fixed values and
            # are therefore used in every iteration instead of being looped through.
            loop_length <- max(list_entry_lengths)

            for (element in seq_len(loop_length)){
                # Get the respective elements as symbols in a new list. Fixed
                # values (length 1) always keep their only element.
                replace_list <- lapply(content_list, function(vector){
                    if (length(vector) == 1){
                        index <- 1
                    }
                    else{
                        index <- element
                    }

                    if (is.numeric(vector) || is.logical(vector)){
                        expression <- vector[index]
                    }
                    else{
                        element <- vector[index]

                        # Character entries are variable names if they can be resolved.
                        # Otherwise they are plain text, e.g. labels passed via a vector.
                        if (is.na(element) ||
                            (!element %in% names(data_frame) &&
                             !exists(element, envir = eval_enclosure, inherits = TRUE))){
                            expression <- element
                        }
                        else{
                            expression <- as.name(element)
                        }
                    }
                })

                # Get the target variable from the assignment list and look whether
                # it is a vector or not. If it is a vector, extract the current element
                # and use its name. A fixed target name is used in every iteration.
                target_variable <- variable

                if (target_variable %in% names(content_list)){
                    if (length(content_list[[target_variable]]) == 1){
                        target_index <- 1
                    }
                    else{
                        target_index <- element
                    }

                    target_variable <- content_list[[target_variable]][target_index]
                }

                if (is.character(target_variable)){
                    target_variable <- apply_macro(target_variable)
                }

                # Evaluate complete assignment first without condition
                value_var  <- do.call(substitute, list(calculation, replace_list))
                expression <- get_custom_functions(value_var, parent_env)
                value      <- eval(expression, envir = data_frame, enclos = eval_enclosure)

                if (is.null(condition_label)){
                    print_step("MINOR", "[target] = [value]", target = target_variable,
                               value = gsub("\\s+", " ", paste(deparse(value_var), collapse = " ")))
                }
                else{
                    label_index <- min(element, length(condition_label))
                    print_step("MINOR", "[condition]: [target] = [value]",
                               condition = condition_label[[label_index]], target = target_variable,
                               value = gsub("\\s+", " ", paste(deparse(value_var), collapse = " ")))
                }

                # Look up, if single value was passed or vector of values. Only if a
                # vector of values is passed, which has fewer observations than the
                # data frame, it will be processed element wise.
                number_of_values <- length(value)

                if (number_of_values > 1 && number_of_values < number_of_rows){
                    value <- value[element]
                }

                # If there already is a variable with the given name pick the existing
                # value as fallback. The type of the calculated value always wins.
                flag_var_in_data <- target_variable %in% variable_names

                # Values are now conditionally evaluated. Which route is used depends on whether
                # this function is called on its own or via an if statement.
                if (!is.null(if_condition_list)){
                    # In case there is a condition without do over behavior always
                    # take the first element, because there is no other.
                    if (length(if_condition_list) == 1){
                        full_condition <- condition & if_condition_list[[1]]
                    }
                    # Otherwise move along the list
                    else{
                        full_condition <- condition & if_condition_list[[element]]
                    }

                    # When function is called via if statement and variable is in the
                    # data frame, then variable will be created, but fallback value is
                    # not NA, but the values which are already there. This is in case of
                    # else_if.() or else.().
                    if (flag_var_in_data){
                        conditional_value <- data.table::fifelse(full_condition, value,
                                                                 convert_type(data_frame[[target_variable]], value))
                    }
                    # When function is called via if statement and variable is not already in the
                    # data frame, then variable will be created.
                    else{
                        if (length(full_condition) == 1){
                            conditional_value <- value
                        }
                        else{
                            conditional_value <- data.table::fifelse(full_condition, value, NA)
                        }
                    }
                }
                # When function is called on its own, variable will be created, ignoring whether
                # it is already in the data frame or not.
                else{
                    full_condition <- condition

                    if (length(full_condition) == 1){
                        conditional_value <- value
                    }
                    else{
                        # When function is called with active do_if statement and variable
                        # is in the data frame, then variable will be created, but fallback
                        # value is not NA, but the values which are already there.
                        if (flag_var_in_data){
                            conditional_value <- data.table::fifelse(full_condition, value,
                                                                     convert_type(data_frame[[target_variable]], value))
                        }
                        else{
                            conditional_value <- data.table::fifelse(full_condition, value, NA)
                        }
                    }
                }

                new_call <- stats::setNames(list(conditional_value), target_variable)

                # Add to call list
                call_list <- c(call_list, new_call)
            }

            if (length(call_list) > 0){
                # If there are any duplicate names in list, the call_list has to be cleaned
                # up first.
                if (length(call_list) > 1 && any(duplicated(names(call_list)))){
                    # Reverse order of the list, so that the last applyed value
                    # beats the others.
                    call_list <- rev(call_list)

                    # Group up duplicate list names in their own list
                    call_list <- split(call_list, names(call_list))

                    # Lists with duplicate variable names will be merged together, because
                    # it is actually one variable with different expressions. Probably
                    # generated within a do-over-loop. fcoalesce takes the first value
                    # per line which is not NA, so first value beats other values, if there
                    # are any. Since the list was reversed before it is actually the last
                    # assigned value that beats the others.
                    call_list <- lapply(call_list, function(element){
                        if (length(element) > 1) {
                            data.table::fcoalesce(element)
                        }
                        else{
                            element[[1]]
                        }
                    })
                }

                data_frame <- collapse::ftransform(data_frame, call_list)
            }
        }
    }

    #-------------------------------------------------------------------------#
    monitor_df <- monitor_df |> monitor_next("Add variables", "Vector based", monitor = monitor)
    #-------------------------------------------------------------------------#
    print_step("MAJOR", "Add variables to data frame")

    if (if_suppressed){
        print_closing(suppress = TRUE)
    }
    else{
        print_closing()
    }

    #-------------------------------------------------------------------------#
    monitor_df <- monitor_df |> monitor_end(monitor = monitor)
    monitor_df |> monitor_plot(draw_plot = monitor)
    #-------------------------------------------------------------------------#

    data_frame
}


#' Translate Expressions
#'
#' @description
#' Translates expressions like calculations, functions based on vectors and
#' custom functions from this package into the final expression to evaluate.
#' All expressions basically stay the same, just the custom functions from this
#' package get the "data_frame" argument injected.
#'
#' @param expression The expression to be translated.
#' @param env The parent environment in which the expression has to be evaluated.
#'
#' @return
#' Returns a translated expression
#'
#' @noRd
get_custom_functions <- function(expression, env){
    # If the expression is not just a number or text, check what type of call it is
    if (is.call(expression)){
        # Decide whether expression is a function or a simple calculation
        custom_function <- tryCatch({
            # Force evaluation to see if it exists
            eval(expression[[1]], env)
        }, error = function(e){
            # Evaluation failed
            NULL
        })

        # If expression is a function check whether it expects a data frame
        if (is.function(custom_function)){
            function_args <- names(formals(custom_function))

            # Translates all nested function calls first, so that data frame aware
            # functions also get their "data_frame" argument injected when they are
            # used inside of other functions.
            expression <- as.call(c(expression[[1]],
                                    as.list(lapply(as.list(expression)[-1],
                                                   get_custom_functions, env = env))))

            # If the first function argument receives the data frame then the
            # "data_frame" argument has to be added as first argument so that the
            # function can be evaluated correctly. Base masking functions that
            # evaluate expressions in their given data object are
            # excluded, because for them the data frame is already implied.
            if (length(function_args) > 0 && function_args[1] == "data_frame"){

                if (is.symbol(expression[[1]])){
                    function_name <- as.character(expression[[1]])
                }
                else{
                    function_name <- ""
                }

                if (!function_name %in% c("with", "within", "transform")){
                    expression <- as.call(c(expression[[1]], quote(data_frame), as.list(expression[-1])))
                }
            }
        }
    }

    expression
}


#' Convert to the Type of a Template Value
#'
#' @description
#' Converts a vector to the type of a template value. This is used to merge an
#' existing variable with a newly calculated value when their types differ. The
#' type of the newly calculated value always wins.
#'
#' @param vector The vector to convert.
#' @param template The value whose type is used as the target type.
#'
#' @return
#' Returns the converted vector.
#'
#' @noRd
convert_type <- function(vector, template){
    # Nothing to do if both are already of the same type
    if (identical(typeof(vector), typeof(template))){
        return(vector)
    }

    # Both numeric types can be combined directly, so no conversion is needed
    if (is.numeric(vector) && is.numeric(template)){
        return(vector)
    }

    # A value which only consists of NA has no usable type, so the existing
    # type is kept.
    if (all(is.na(template))){
        return(vector)
    }

    converter <- match.fun(paste0("as.", typeof(template)))

    converter(vector)
}
