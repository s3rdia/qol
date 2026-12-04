#' Find A Macro Variable On The Calling Stack
#'
#' @description
#' Searches the captured calling stack for a binding of a macro variable.
#'
#' The frames have to be captured with sys.frames before any tryCatch is entered.
#' tryCatch creates internal frames on its own which resolve to the handler class
#' instead of the user's value.
#'
#' @param var_name The name of the macro variable to look up.
#' @param frames The captured calling stack, usually from sys.frames.
#'
#' @return
#' The value bound to the macro variable or NULL if it could not be found.
#'
#' @noRd
find_macro_variable <- function(var_name, frames){
    # Search from the most recent frame to the oldest one
    for (frame_index in rev(seq_along(frames))){
        frame <- frames[[frame_index]]

        if (!exists(var_name, envir = frame, inherits = FALSE)){
            next
        }

        # A binding can be a promise which fails when forced. In that case keep
        # searching further up the stack.
        value <- tryCatch(get(var_name, envir = frame, inherits = FALSE),
                          error = function(e) NULL)

        if (!is.null(value)){
            return(value)
        }
    }

    # Fall back to the lexical environment of the original caller. This resolves
    # variables from the global environment or from the enclosing environment
    # of a closure.
    if (length(frames) > 0){
        caller <- frames[[length(frames)]]
    }
    else{
        caller <- parent.frame()
    }

    tryCatch(get(var_name, envir = caller, inherits = TRUE), error = function(e) NULL)
}


#' Resolve Macro Variables In A Text
#'
#' @name macro
#'
#' @description
#' Variables written with a leading "&" inside a text will be resolved into the
#' character or numeric expression the corresponding object is holding.
#'
#' @param text A text containing macro variables to resolve.
#'
#' @return
#' [macro()]: Returns a character.
#'
#' @details
#' Macro variables in 'SAS' can be set up with %Let and can act as global accessible
#' variables. This in itself is nothing special to 'R' because basically every object
#' created outside a function is a global variable.
#'
#' To use these global objects within a text one has to use e.g. paste0("The current year is: ", year).
#' With the macro function one can write it like this: macro("The current year is &year").
#'
#' So where is the benefit? If implemented within a function, a parameter like "title" or
#' "footnote" in the tabulation functions, can resolve these variables without the need
#' of another function. You can just pass the character expression "The current year is &year"
#' and the implementation inside the function resolves the macro variable directly in place.
#'
#' @seealso
#' Functions that can make use of macro variables: [any_table()], [frequencies()],
#' [crosstabs()], [export_with_style()], [summarise_plus()], [transpose_plus()],
#' [rename_multi()], [compute.()]
#'
#' Within the tabulation functions titles, footnotes, var_labels and stat_labels
#' can resolve macros. In var_labels and stat_labels macros can be used in both
#' the variable names and the labels. Additionally they can be used in the [any_table()] rows,
#' columns, values, by, pct_group, pct_value, pct_block and box parameter, in
#' the [summarise_plus()] class, values and types parameter and in the
#' [transpose_plus()] values parameter. In the statistics parameter of
#' [any_table()], [summarise_plus()] and [transpose_plus()] macros can be used
#' in the variable names of a statistics list.
#'
#' Macros can also be used inside the formats parameter of all functions that
#' accept it. Both the variable names and the format names can be built with
#' macros, e.g. list("&variable_name" = "&format_name").
#'
#' In [rename_multi()] macros can be used in both the old and the new names,
#' e.g. rename_multi("&old_var" = "&new_var").
#'
#' In [compute.]() macros can be used in the names of the variables to be created,
#' e.g. compute.("income_&region" = income).
#'
#' @examples
#' # Resolving macro variable in single character
#' year <- 2026
#'
#' text <- macro("The current year is &year")
#'
#' # You can also combine multiple macro variables
#' some_variable <- "current"
#' current2026   <- "The current year is"
#'
#' text_combi <- macro("&&some_variable&year &year")
#'
#' @rdname macro
#'
#' @export
macro <- function(text){
    # Capture the calling stack before entering a tryCatch block, because tryCatch
    # creates frames on its own. The last frame is the frame of this function an
    # dis not needed for the lookup.
    frames <- sys.frames()

    if (length(frames) > 0){
        frames <- frames[-length(frames)]
    }

    if (!is.character(text)){
        text <- as.character(text)
    }

    if (length(text) > 1){
        print_message("WARNING", "<Text> may only be of length one. The first Element will be used.")

        text <- text[[1]]
    }

    # Macro variables start with "&" and consist of alphanumeric characters. There can be a "."
    # at the end of a macro variable to symbolize the end of the variable name.
    regex_pattern <- paste0("&[a-zA-Z0-9_", umlauts, "]+(\\.|\\b)")

    # Limit the number of iterations to avoid the case of getting stuck in an endless loop
    for (i in 1:5){
        # Get the starting positions of the macro variables by the pattern above
        macro_vars_position <- gregexpr(regex_pattern, text, perl = TRUE)[[1]]

        # If no matching pattern was found end the loop
        if (length(macro_vars_position) == 1){
            if (macro_vars_position == -1){
                break
            }
        }

        # Get the full macro variable names
        macro_var_names <- regmatches(text, list(macro_vars_position))[[1]]
        var_names       <- gsub("^&|\\.$", "", macro_var_names)

        # Create a map of unique matches of macro variables so that variables that
        # come up multiple times in the same text are only processed once.
        macro_mapping <- unique(data.frame(macro_var = macro_var_names,
                                           var_name  = var_names,
                                           stringsAsFactors = FALSE))

        for (var_number in seq_len(collapse::fnrow(macro_mapping))){
            macro_var <- macro_mapping[var_number, "macro_var"]
            var_name  <- macro_mapping[var_number, "var_name"]

            # Try to get the original value of the macro variable up the environmental ladder
            original_symbol <- find_macro_variable(var_name, frames)

            # If the object was found
            if (!is.null(original_symbol)){
                # Individual error handling
                if (length(original_symbol) > 1){
                    print_message("WARNING", "Macro variable '[macro_var]' may only be of length one. The first Element will be used.", macro_var = macro_var)

                    original_symbol <- original_symbol[[1]]
                }

                if (!is.character(original_symbol)){
                    # Silently convert numerics
                    if (is.numeric(original_symbol)){
                        original_symbol <- as.character(original_symbol)
                    }
                    # All other types will be skipped
                    else{
                        print_message("WARNING", c("Macro variable '[macro_var]' is a complex object. Macro variables may only be character or numeric.",
												   "Resolving will be skipped."), macro_var = macro_var)

                        text <- gsub(macro_var, var_name, text, fixed = TRUE)
                        next
                    }
                }

                # Replace the macro variable with the original content of the found object
                text <- gsub(macro_var, original_symbol, text, fixed = TRUE)
            }
            # If the object wasn't found
            else{
                print_message("WARNING", "Macro variable '[macro_var]' could not be resolved. Object doesn't exist.", macro_var = macro_var)

                text <- gsub(macro_var, var_name, text, fixed = TRUE)
            }
        }
    }

    text
}

#' @name macro
#'
#' @param character_vector A vector containing multiple character expressions in which
#' to resolve macro variables.
#'
#' @return
#' [apply_macro()]: Returns a character vector.
#'
#' @examples
#' # Resolving macro variable in character vector
#' char_vector <- c("The current year is &year",
#'                  "The &some_variable year is &year",
#'                  "&&some_variable&year &year")
#'
#' text_vector <- apply_macro(char_vector)
#'
#' @rdname macro
#'
#' @export
apply_macro <- function(character_vector){
    # Keep NULL and empty vectors untouched, otherwise sapply would turn them
    # into an empty list.
    if (length(character_vector) == 0){
        return(character_vector)
    }

    sapply(character_vector, macro, USE.NAMES = FALSE)
}
