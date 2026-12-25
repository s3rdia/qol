#' Display Frequency Tables of Single Variables
#'
#' @description
#' [frequencies()] produces two kinds of tables for a quick overview of single variables.
#' The first table is for a broader overview and contains mean, sd, min, max, freq and missings.
#' The second table is the actual frequency table which shows the weighted sums, percentages
#' and unweighted frequencies per expression.
#'
#' @param data_frame A data frame in which are the variables to tabulate.
#' @param ... The single variables to create frequency tables for. Just list them
#' separated by commas.
#' @param formats A list in which is specified which formats should be applied to which variables.
#' Macro variables can be used in the variable names and format names.
#' @param by Compute tables stratified by the expressions of the provided variables.
#' @param weight Put in a weight variable to compute weighted results.
#' @param means FALSE by default. If TRUE prints a small summarising table which contains mean, sd,
#' min, max, total freq and missing values.
#' @param full_precision FALSE by default. If TRUE, the rounding of the values according
#' to the number formats in the style parameter is skipped and all values are output with all
#' their decimal places.
#' @param titles Specify one or more table titles. If you want to add hyperlinks you
#' can do so by adding "link:" followed by the hyperlink to the main text. To link to a file
#' use "file:" and pass the full file path afterwards. Linking to another cell works with "cell:".
#' When linking to a cell you can use to following keywords to automatically link to specific
#' parts of the output: first_title, last_title, first_footnote, last_footnote, table_start,
#' table_end, table_header.
#' @param footnotes Specify one or more table footnotes. If you want to add hyperlinks you
#' can do so by adding "link:" followed by the hyperlink to the main text. To link to a file
#' use "file:" and pass the full file path afterwards. Linking to another cell works with "cell:".
#' When linking to a cell you can use to following keywords to automatically link to specific
#' parts of the output: first_title, last_title, first_footnote, last_footnote, table_start,
#' table_end, table_header.
#' @param style A list of options can be passed to control the appearance of 'Excel' outputs.
#' Styles can be created with [excel_output_style()].
#' @param output The following output formats are available: console (default), text,
#' excel, excel_nostyle and no.
#' @param na.rm FALSE by default. If TRUE removes all NA values from the variables.
#' @param print_miss FALSE by default. If TRUE outputs all possible categories of the
#' grouping variables based on the provided formats, even if there are no observations
#' for a combination.
#' @param print TRUE by default. If TRUE prints the output, if FALSE doesn't print anything. Can be used
#' if one only wants to catch the output data frame.
#' @param monitor FALSE by default. If TRUE, outputs two charts to visualize the functions time consumption.
#'
#' @details
#' [frequencies()] is based on the 'SAS' procedure Proc Freq, which provides
#' efficient and readable ways to output frequency tables.
#'
#' To create a frequency table you only need to provide a single variable.
#' Nothing special about this. The real power comes into play, when you output your
#' tables as a fully styled 'Excel' workbook. Setting up a custom, reusable style is
#' as easy as setting up options like: provide a color for the table header, set the
#' font size for the row header, should borders be drawn for the table cells yes/no,
#' and so on.
#'
#' You also can provide multiple single variables to generate multiple, evenly designed
#' tables, all at once. For just a quick overview, rather than fully designed
#' tables, you can also just output the tables in ASCII style format.
#'
#' If a used variable has value labels attached (e.g. through the 'haven' or
#' 'labelled' packages) these labels are used for the tabulation. If a format is
#' applied to a labelled variable the format wins and the labels are ignored.
#' Otherwise the labels are turned into an internal format, so the labelled values
#' are shown.
#'
#' @return
#' Returns a list of two data tables containing the results for the frequency tables.
#'
#' @seealso
#' Creating a custom table style: [excel_output_style()], [modify_output_style()],
#' [number_format_style()], [modify_number_formats()].
#'
#' Global style options: [set_style_options()], [set_labels()].
#'
#' Other global options: [set_titles()], [set_footnotes()], [set_print()], [set_monitor()],
#' [set_na.rm()], [set_print()], [set_print_miss()], [set_output()].
#'
#' Combine Excel workbooks: [combine_into_workbook()].
#'
#' Standalone table of contents: [create_table_of_contents()].
#'
#' Creating formats: [discrete_format()] and [interval_format()].
#'
#' Functions that can handle formats and styles: [crosstabs()], [any_table()].
#'
#' Additional functions that can handle styles: [export_with_style()]
#'
#' Additional functions that can handle formats: [summarise_plus()], [recode.()],
#' [recode_multi()], [transpose_plus()], [sort_plus()]
#'
#' @examples
#' # NOTE: The global option for printing the output is set to FALSE to save time
#' #       on running the examples. When running the examples manually, don't run
#' #       this option here.
#' #       Background color is also removed to make the code run faster.
#' set_print(FALSE)
#' set_style_options(background_color = "")
#'
#' # Example data frame
#' my_data <- dummy_data(1000)
#'
#' # Define titles and footnotes.
#' set_titles("This is title number 1",
#'            "This is title number 2",
#'            "This is title number 3")
#'
#' set_footnotes("This is footnote number 1",
#'               "This is footnote number 2",
#'               "This is footnote number 3")
#'
#' # Output frequencies tables
#' my_data |> frequencies(sex)
#' my_data |> frequencies(age, education,
#'                        weight = weight)
#'
#' # Also works with characters
#' my_data |> frequencies("sex")
#' my_data |> frequencies("age", "education",
#'                        weight = "weight")
#'
#' # Applying
#' sex. <- discrete_format(
#'     "Total"  = 1:2,
#'     "Male"   = 1,
#'     "Female" = 2)
#'
#' my_data |> frequencies(sex, formats = list(sex = sex.))
#'
#' # Split frequencies by expressions of another variable
#' my_data |> frequencies(sex, by = education)
#'
#' # Get a list with two data tables for further usage
#' result_list <- my_data |> frequencies(sex, formats = list(sex = sex.))
#'
#' # Output in text file
#' my_data |> frequencies(sex, output = "text")
#'
#' # Output to Excel
#' my_data |> frequencies(sex, output = "excel")
#'
#' # If you want to add hyperlinksto titles and footnotes you can do so by
#' # adding "link:" followed by the hyperlink to the main text. Linking to another
#' # cell works with "cell:". To link to a file use "file:" and pass the full file
#' # path afterwards. When linking to a cell you can use to following keywords to
#' # automatically link to specific parts of the output: first_title, last_title,
#' # first_footnote, last_footnote, table_start, table_end, table_header.
#' set_titles("This is title number 1",
#'            "This is title number 2 link: https://cran.r-project.org/",
#'            "This is title number 3 cell: W22",
#'            "This is title number 4 file: C:/MyFolder/MyFile.txt")
#'
#' set_footnotes("This is footnote number 1",
#'               "This is footnote number 2 file: C:/MyFolder/MyFile.txt",
#'               "This is footnote number 3 cell: W22",
#'               "This is footnote number 4 link: https://cran.r-project.org/")
#'
#' # Individual styling can also be passed directly
#' my_style <- excel_output_style(header_back_color = "0077B6",
#'                                font              = "Times New Roman")
#'
#' my_data |> frequencies(sex, output = "excel", style = my_style)
#'
#' # To save a table as xlsx file you have to set the path and filename in the
#' # style element
#' # Example files paths
#' table_file <- tempfile(fileext = ".xlsx")
#'
#' # Note: Normally you would directly input the path ("C:/MyPath/") and name ("MyFile.xlsx").
#' #       With the set_style_options you can also set a table style globally.
#' set_style_options(save_path  = dirname(table_file),
#'                   file       = basename(table_file),
#'                   sheet_name = "MyTable")
#'
#' my_data |> frequencies(sex, output = "excel")
#'
#' # Manual cleanup for example
#' unlink(table_file)
#'
#' # Global options are permanently active until the current R session is closed.
#' # There are also functions to reset the values manually.
#' reset_qol_options()
#'
#' @export
frequencies <- function(data_frame,
                        ...,
                        formats        = c(),
                        by             = c(),
                        weight         = NULL,
                        means          = FALSE,
                        full_precision = FALSE,
                        titles         = .qol_options[["titles"]],
                        footnotes      = .qol_options[["footnotes"]],
                        style          = .qol_options[["excel_style"]],
                        output         = .qol_options[["output"]],
                        na.rm          = .qol_options[["na.rm"]],
                        print_miss     = .qol_options[["print_miss"]],
                        print          = .qol_options[["print"]],
                        monitor        = .qol_options[["monitor"]]){
    # Measure the time
    print_start_message()
	print_step("GREY", "Error handling")

    #-------------------------------------------------------------------------#
    monitor_df <- NULL |> monitor_start("Error handling", "Preparation", monitor = monitor)
    #-------------------------------------------------------------------------#

    ###########################################################################
    # Early evaluations
    ###########################################################################

    # Remove internal qol attributes so they don't leak into the result
    data_frame <- strip_qol_attributes(data_frame)

    # First convert data frame to data table
    if (!data.table::is.data.table(data_frame)){
        data_frame <- data.table::as.data.table(data_frame)
    }

    # Evaluate formats early
    if (!is_list_of_dfs(formats)){
        formats_list <- as.list(substitute(formats))[-1]
        formats      <- evaluate_formats(formats_list, env = parent.frame())
    }

    # Resolve macro variables in the variable names of the provided formats
    names(formats) <- apply_macro(names(formats))

    # Remove empty formats and throw a warning. This can happen if there is e.g.
    # a typo in the format.
    for (variable in names(formats)){
        if (is.null(formats[[variable]])){
            formats[[variable]] <- NULL
            print_message("WARNING", "Format for variable '[variable]' does not exist and can't be applied.", variable = variable)
        }
    }

    # Resolve ".total" keywords in discrete formats
    formats <- expand_total_formats(data_frame, formats)

    # Apply macros to save path and file
    if (!is.null(style[["save_path"]])){
        style[["save_path"]] <- macro(style[["save_path"]])
    }

    if (!is.null(style[["file"]])){
        style[["file"]] <- macro(style[["file"]])
    }

    # If full precision is requested, skip all rounding based on the number formats
    if (full_precision){
        decimal_styles <- grep("_decimals$", names(style[["number_formats"]]), value = TRUE)
        style[["number_formats"]][decimal_styles] <- list(NULL)
    }

    ###########################################################################
    # Error handling
    ###########################################################################

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Variables
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    variables <- dots_to_char(...)

    # Make sure that the variables provided are part of the data frame.
    variables <- data_frame |> part_of_df(variables)

    if (length(variables) <= 1){
        if (length(variables) == 0 || variables == ""){
            print_message("ERROR", "No valid <variables> provided. Frequencies will be aborted.")
            return(invisible(NULL))
        }
    }

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # By variables
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    by <- get_origin_as_char(by, substitute(by))

    # Make sure that the variables provided are part of the data frame.
    by <- data_frame |> part_of_df(by)

    by <- resolve_intersection(by, variables)

    # Use value labels attached to the used variables. If a format is applied to
    # a labelled variable the format wins, otherwise the labels are turned into
    # an internal format.
    label_result <- handle_value_labels(data_frame, c(variables, by), formats)
    data_frame   <- label_result[["data_frame"]]
    formats      <- label_result[["formats"]]

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Weight
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    weight     <- get_origin_as_char(weight, substitute(weight))
    data_frame <- data_frame |> check_weight(weight)
    weight_var <- ".temp_weight"

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Output
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    # The "no" output forces print = FALSE and skips all Excel and HTML styling
    if (tolower(output) == "no"){
        print <- FALSE
    }

    # Check for invalid output option
    if (!tolower(output) %in% c("console", "text", "excel", "excel_nostyle", "no")){
        print_message("WARNING", "<Output> format '[output]' not available. Using 'console' instead.", output = output)

        output <- "console"
    }
    else{
        output <- tolower(output)
    }

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Resolve macros
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    titles    <- apply_macro(titles)
    footnotes <- apply_macro(footnotes)

    ###########################################################################
    # Frequency starts
    ###########################################################################

    #-------------------------------------------------------------------------#
    monitor_df <- monitor_df |> monitor_next("Mean summary", "Summary", monitor = monitor)
    #-------------------------------------------------------------------------#
    print_step("MAJOR", "Computing stats.")

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Summarise mean table according to provided variables
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    if (print_miss && means){
        print_message("NOTE", "Wenn <print_miss> is TRUE, there will be no mean tables. <Means> is set to FALSE.")

        means <- FALSE
    }

    if (means){
        # For mean tabulation only numeric variables are allowed. So here all character
        # variables are excluded temporarily.
        vars_mean <- variables

        for (variable in vars_mean){
            if (is.character(data_frame[[variable]])){
                vars_mean <- vars_mean[vars_mean != variable]
            }
        }

        # In case no by variables are specified
        if (length(by) == 0){
            # Compute stats for mean summary
            mean_tab <- suppressMessages(data_frame |>
                 summarise_plus(values     = vars_mean,
                                statistics = c("mean", "sd", "min", "max", "freq", "missing"),
                                weight     = weight_var,
                                notes      = FALSE,
                                convert    = FALSE,
                                na.rm      = na.rm) |>
                     drop_type_vars())
        }
        # In case by variables are specified
        else{
            mean_tab <- suppressMessages(data_frame |>
                 summarise_plus(class      = by,
                                values     = vars_mean,
                                statistics = c("mean", "sd", "min", "max", "freq", "missing"),
                                formats    = formats,
                                weight     = weight_var,
                                nesting    = "all",
                                types      = by,
                                notes      = FALSE,
                                convert    = FALSE,
                                na.rm      = na.rm))

            if (!is.null(mean_tab)){
                mean_tab <- mean_tab |>
                    fuse_variables("by_vars", by) |>
                    collapse::fsubset(DEPTH > 0)
            }
        }

        # Put results for each variable below each other instead of beside
        mean_columns <- c("mean", "sd", "min", "max", "freq", "miss")
        all_rows     <- list()

        for (variable in vars_mean){
            # Extract all stats for a single variable and give them uniform names
            var_columns <- grep(variable, names(mean_tab), value = TRUE)
            var_row <- suppressMessages(mean_tab |> keep("TYPE", "by_vars", var_columns))

            if (length(by) == 0){
                names(var_row) <- mean_columns
            }
            else{
                names(var_row) <- c("TYPE", "by_vars", mean_columns)
            }

            # Put variable name in front and put formatted row below the other ones
            # if there are any.
            var_row              <- cbind(variable, var_row)
            all_rows[[variable]] <- var_row
        }

        mean_tab <- data.table::rbindlist(all_rows, use.names = TRUE, fill = TRUE, ignore.attr = TRUE)
    }
    else{
        mean_tab      <- c()
        mean_columns  <- c()
    }

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Summarise results for a frequency output per variable
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    #-------------------------------------------------------------------------#
    monitor_df <- monitor_df |> monitor_next("Freq summary", "Summary", monitor = monitor)
    #-------------------------------------------------------------------------#

    data_frame[["var"]] <- 1

    # In case no by variables are specified
    if (length(by) == 0){
        freq_tab <- suppressMessages(data_frame |>
             summarise_plus(class      = variables,
                            values     = "var",
                            statistics = c("sum", "pct_group", "freq"),
                            formats    = formats,
                            weight     = weight_var,
                            nesting    = "single",
                            notes      = FALSE,
                            convert    = FALSE,
                            na.rm      = na.rm,
                            print_miss = print_miss))
    }
    # In case by variables are specified
    else{
        group_vars   <- c(by, variables)
        combinations <- as.vector(outer(by, variables, paste, sep = "+"))
        combinations <- c("total", combinations)

        freq_tab <- suppressMessages(data_frame |>
             summarise_plus(class      = group_vars,
                            values     = "var",
                            statistics = c("sum", "pct_group", "freq"),
                            formats    = formats,
                            weight     = weight_var,
                            nesting    = "all",
                            types      = combinations,
                            notes      = FALSE,
                            convert    = FALSE,
                            na.rm      = na.rm,
                            print_miss = print_miss)) |>
             fuse_variables("fused_vars", variables) |>
             fuse_variables("by_vars", by)

        freq_tab[1, "by_vars"] <- "total"
        freq_tab[["BY"]]       <- sub("\\+.*", "", freq_tab[["TYPE"]])
        freq_tab[["TYPE"]]     <- sub(".*\\+", "", freq_tab[["TYPE"]])
    }

    if (is.null(freq_tab)){
        print_message("ERROR", "Frequencies could not be computed.")
        return(invisible(NULL))
    }

    # When using interval formats without weight, var_sum comes out as double
    # which results in the output being printed as if a weight was applied.
    # To counter act this just set var_sum equal to var_freq in this case.
    if (length(collapse::funique(data_frame[[weight_var]])) == 1){
        freq_tab[["var_sum"]] <- freq_tab[["var_freq"]]
    }

    # Grab all information, which is necessary to format the workbook. This list will be
    # returned at the end and can be grabbed by the workbook combine function.
    meta <- mget(c("mean_tab", "mean_columns", "variables", "formats",
                   "by", "titles", "footnotes", "style", "output",
                   "na.rm", "print_miss", "means"))

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Prepare table format for output
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    print_step("MAJOR", "Formatting tables.")

    if (output %in% c("console", "text")){
        #---------------------------------------------------------------------#
        monitor_df <- monitor_df |> monitor_next("Format tables", "Format tables", monitor = monitor)
        #---------------------------------------------------------------------#

        wb <- NULL

        # In case no by variables are provided
        if (length(by) == 0){
            complete_mean  <- format_mean_text(mean_tab, vars_mean, mean_columns, means,
                                               full_precision)
            complete_freq  <- format_freq_text(freq_tab, variables, formats,
                                               by, titles, footnotes, style,
                                               full_precision)

            complete_table <- c(complete_mean, complete_freq)
        }
        # In case there are  by variables are provided
        else{
            complete_table <- format_by_text(mean_tab, freq_tab, variables, mean_columns,
                                             formats, by, titles, footnotes, na.rm, means,
                                             style, full_precision)
        }
    }
    else if (output == "excel" || output == "excel_nostyle"){
        style_list <- openxlsx2::wb_workbook() |>
            prepare_styles(list("title" = titles, "footnote" = footnotes), style, by)

        wb    <- style_list[[1]]
        style <- style_list[[2]]

        meta[["style"]] <- style

        monitor_df <- monitor_df |> monitor_end(monitor = monitor)

        # In case no by variables are provided
        if (length(by) == 0){
            wb_list <- format_mean_excel(mean_tab, mean_columns, style, output, means, wb = wb,
                                         monitor_df = monitor_df, monitor = monitor)
            wb_list <- format_freq_excel(wb_list[[1]], freq_tab, variables, formats,
                                         by, titles, footnotes, style, output, monitor_df = wb_list[[2]], monitor = monitor)

            wb         <- wb_list[[1]]
            monitor_df <- wb_list[[2]]
        }
        # In case there are  by variables are provided
        else{
            wb_list <- format_by_excel(mean_tab, freq_tab, variables, mean_columns,
                                       formats, by, titles, footnotes, style, output,
                                       na.rm, print_miss, wb, monitor_df, means, monitor = monitor)

            wb         <- wb_list[[1]]
            monitor_df <- wb_list[[2]]
        }
    }
    else if (output == "no"){
        wb <- NULL
    }

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Output formatted table into different formats
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    if (print){
        #---------------------------------------------------------------------#
        monitor_df <- monitor_df |> monitor_next("Output tables", "Output tables", monitor = monitor)
        #---------------------------------------------------------------------#

        if (output %in% c("console")){
            print_closing()
            cat(paste(complete_table, collapse = "\n"), "\n\n")
        }
        # Open in text editor
        else if (output == "text"){
            temp_file <- tempfile(fileext = ".txt")
            writeLines(complete_table, temp_file)

            if (interactive()){
                file.show(temp_file)
            }

            print_closing()
        }
        else if (output == "excel" || output == "excel_nostyle"){
            # Check if only save path or file name is specified. If only one is specified
            # print a note. Otherwise the file would not be saved and opened without a
            # hint to why the file wasn't saved.
            if (is.null(style[["save_path"]]) + is.null(style[["file"]]) == 1){
                if (is.null(style[["save_path"]])){
                    print_message("NOTE", c("No save path specified. Both save path and file name with extension",
                                            "need to be specified in the global options or style parameter for",
                                            "the file to be saved. File won't be saved."))
                }
                else{
                    print_message("NOTE", c("No file name specified. Both save path and file name with extension",
                                            "need to be specified in the global options or style parameter for",
                                            "the file to be saved. File won't be saved."))
                }
            }

            # If no save path or file provided just open workbook
            if (is.null(style[["save_path"]]) || is.null(style[["file"]])){
                if (interactive()){
                    wb$open()
                }
            }
            else{
                # If save path doesn't exist, just open workbook
                if (!file.exists(style[["save_path"]])){
                    print_message("WARNING", "Path does not exist: ", style[["save_path"]])

                    if (interactive()){
                        wb$open()
                    }
                }
                # Save file
                else{
                    extension <- tolower(tools::file_ext(style[["file"]]))

                    # CSV export is based on the actual data frame
                    if (extension == "csv"){
                        freq_tab |> data.table::fwrite(file = paste0(style[["save_path"]], "/", style[["file"]]),
                                                       sep  = ";",
                                                       dec  = ",")
                    }
                    # While XLSX export is based on the workbook
                    else if (extension == "xlsx"){
                        wb$save(file = paste0(style[["save_path"]], "/", style[["file"]]), overwrite = TRUE)
                    }
                    # If there is no extension or a wrong one, auto correct it
                    else{
                        wb$save(file = paste0(style[["save_path"]], "/", basename(style[["file"]]), ".xlsx"), overwrite = TRUE)
                    }
                }
            }

            print_closing()
        }
    }
    else{
        print_closing()
    }

    monitor_df <- monitor_df |> monitor_end(monitor = monitor)
    monitor_df |> monitor_plot(draw_plot = monitor)

    invisible(structure(list("mean"     = mean_tab,
                             "freq"     = freq_tab,
                             "workbook" = wb,
                             "meta"     = meta), class = "qol_freq"))
}

###############################################################################
# Format numbers with decimal points as thousands
###############################################################################
#' Enhance Readability for Large Numbers
#'
#' @description
#' Format numbers with big marks to make them more readable in the text output.
#' Also set up number of decimals.
#'
#' @param number The number to format.
#' @param width Width provided by the largest number in the table column to format
#' all numbers i a column at an even width.
#' @param stat Stat that determines the numbers formatting.
#' @param decimals Number of decimals.
#'
#' @return
#' Returns a formatted number.
#'
#' @noRd
format_number <- function(number,
                          width,
                          stat,
                          decimals = 1){
    number <- unlist(number)

    # If no decimals are provided, output all values with full precision
    if (is.null(decimals)){
        output_format <- format(number,
                                format       = "f",
                                decimal.mark = ",",
                                big.mark     = ".",
                                scientific   = FALSE,
                                digits       = 15)
    }
    else{
        # Format numbers to make them more readable
        if (stat %in% c("freq", "miss", "var_freq", "var_cum_freq")){
            output_format <- format(number,
                                    format       = "d",
                                    decimal.mark = ",",
                                    big.mark     = ".",
                                    scientific   = FALSE,
                                    nsmall       = 0)
        }
        else if (stat %in% c("min", "max")){
            output_format <- format(round_values(number, decimals),
                                    format       = "d",
                                    decimal.mark = ",",
                                    big.mark     = ".",
                                    scientific   = FALSE)
        }
        # Any other stat with decimal numbers
        else{
            output_format <- format(round_values(number, decimals),
                                    format       = "f",
                                    decimal.mark = ",",
                                    big.mark     = ".",
                                    scientific   = FALSE,
                                    nsmall       = decimals)
        }
    }

    # Remove NA
    output_format <- sub("NA", "", output_format)

    # Output new format
    format(output_format,
           width   = width,
           justify = "right")
}

###############################################################################
# Get maximum column width for equal formatting
###############################################################################
#' Get Maximum Column Width
#'
#' @description
#' Get maximum column width based on the largest text or number written in the column.
#'
#' @param data_frame The data frame which contains the columns to measure.
#' @param columns_to_format The actual columns from the data frame to be measured for
#' their widest texts or numbers.
#' @param decimals Number of decimals for numbers.
#'
#' @return
#' Returns a vector of column widths.
#'
#' @noRd
get_column_width <- function(data_frame,
                             columns_to_format,
                             decimals = 1){
    all_widths <- c()

    # Get the maximum column width by looking up which is the largest number
    # individually in each column.
    for (column in columns_to_format){
        max_width <- collapse::vlengths(column)

        if (column %in% c("freq", "miss", "var_freq", "var_cum_freq")){
            max_width <- max(max_width,
                             collapse::vlengths(format(data_frame[[column]],
                                                      format     = "d",
                                                      big.mark   = ",",
                                                      scientific = FALSE,
                                                      nsmall     = 0)))
        }
        # Any other stat with decimal numbers
        else{
            # If no decimals are provided, output all values with full precision
            if (is.null(decimals)){
                max_width <- max(max_width,
                                 collapse::vlengths(format(data_frame[[column]],
                                                          format     = "f",
                                                          big.mark   = ",",
                                                          scientific = FALSE,
                                                          digits     = 15)))
            }
            else{
                max_width <- max(max_width,
                                 collapse::vlengths(format(round_values(data_frame[[column]], decimals),
                                                          format     = "f",
                                                          big.mark   = ",",
                                                          scientific = FALSE,
                                                          nsmall     = decimals)))
            }
        }

        all_widths <- c(all_widths, max_width)
    }

    all_widths
}

###############################################################################
# Format mean table for console output
###############################################################################
#' Format Mean Table Output (Text Based)
#'
#' @description
#' Format a short summarising table for all numeric variables.
#'
#' @param mean_tab The data frame which contains the information for this summarising
#' table.
#' @param variables The variables that should appear in the table.
#' @param mean_columns The column names from the data frames that should appear
#' in the table.
#' @param means FALSE by default. If TRUE prints a small summarising table which contains mean, sd,
#' min, max, total freq and missing values.
#'
#' @return
#' Returns a character vector with all formatted rows for the table.
#'
#' @noRd
format_mean_text <- function(mean_tab,
                             variables,
                             mean_columns,
                             means,
                             full_precision = FALSE){
    if (is.null(mean_tab) || !means || collapse::fnrow(mean_tab) == 0){
        return(c())
    }

    if ("TYPE" %in% names(mean_tab)){
        mean_tab <- mean_tab |>
            dropp("TYPE", "by_vars")
    }

    # Get the maximum width of the provided variable names to determine the width
    # of the first column.
    first_column_width <- max(collapse::vlengths("variable"),
                              collapse::vlengths(mean_tab[["variable"]]))

    # Set header row formatting. Loop through all header columns and give
    # each column the optimal width.
    column_widths  <- get_column_width(mean_tab, mean_columns,
                                       decimals = if (full_precision) NULL else 1)
    header_columns <- c()

    for (i in seq_len(length(mean_columns))){
        header_columns <- c(header_columns,
                            format(mean_columns[i],
                                   width   = column_widths[i],
                                   justify = "right"))
    }

    # Put together the first two rows of the table as complete table header
    header_row <- paste0(format("variable",
                                width   = first_column_width,
                                justify = "left"), "  |   ",
                         paste(header_columns, collapse = "   "))

    complete_header <- c(header_row,
                         strrep("-", collapse::vlengths(header_row)))

    # Format table column by column. Basically concatenate first column text and
    # corresponding values together while keeping the individual maximum column
    # width in mind.
    first_column <- paste0(format(mean_tab[["variable"]],
                                  width   = first_column_width,
                                  justify = "left"), "  |   ")

    # Loop through stat columns and format each number in a readable way
    formatted_cols <- vector("list", length(mean_columns))

    for (column in seq_len(length(mean_columns))){
        formatted_cols[[column]] <- format_number(mean_tab[column + 1],
                                                  width = column_widths[column],
                                                  stat  = names(mean_tab[column + 1]),
                                                  decimals = if (full_precision) NULL else 1)
    }

    # Convert list to matrix
    formatted_matrix <- do.call(cbind, formatted_cols)

    # Convert matrix to single formatted rows
    all_rows <- paste0(first_column,
                       apply(formatted_matrix, 1, paste, collapse = "   "))

    # Output formatted result
    c("", complete_header, all_rows)
}

###############################################################################
# Format mean table for excel output
###############################################################################
#' Format Mean Table Output (Excel Based)
#'
#' @description
#' Format a short summarising table for all numeric variables.
#'
#' @param mean_tab The data frame which contains the information for this summarising
#' table.
#' @param mean_columns The column names from the data frames that should appear
#' in the table.
#' @param style A list containing the styling elements.
#' @param output Determines whether to style the output or to just quickly paste
#' the data.
#' @param means FALSE by default. If TRUE prints a small summarising table which contains mean, sd,
#' min, max, total freq and missing values.
#' @param wb An already created workbook to add more sheets to.
#' @param index Index of the current variable expression. Used for computation with
#' by variables.
#' @param monitor_df Data frame which stores the monitoring values.
#'
#' @return
#' Returns a list containing a formatted Excel workbook as well as the monitoring
#' data frame.
#'
#' @noRd
format_mean_excel <- function(mean_tab,
                              mean_columns,
                              style = excel_output_style(),
                              output,
                              means,
                              wb    = NULL,
                              index = NULL,
                              monitor_df,
                              monitor = TRUE){
    #-------------------------------------------------------------------------#
    monitor_df <- monitor_df |> monitor_start("Excel prepare (mean)", "Format mean", monitor = monitor)
    #-------------------------------------------------------------------------#

    if (is.null(mean_tab) || !means || collapse::fnrow(mean_tab) == 0){
        monitor_df <- monitor_df |> monitor_end(monitor = monitor)

        return(list(wb, monitor_df))
    }

    if (is.null(index)){ print_step("MINOR", "Mean table") }

    # Drop TYPE if present
    if ("TYPE" %in% names(mean_tab)){
        mean_tab <- mean_tab |> dropp("TYPE", "by_vars")
    }

    # Round values according to style options
    mean_tab <- mean_tab |>
        collapse::fmutate(mean = round_values(mean, style[["number_formats"]][["mean_decimals"]]),
                          sd   = round_values(sd,   style[["number_formats"]][["sd_decimals"]]),
                          min  = round_values(min,  style[["number_formats"]][["min_decimals"]]),
                          max  = round_values(max,  style[["number_formats"]][["max_decimals"]]))

    # Build header row
    header     <- c("variable", mean_columns)
    table_data <- rbind(header, as.matrix(mean_tab[, c("variable", mean_columns)]))

    # Get table ranges
    mean_ranges <- get_mean_tab_ranges(mean_tab, style)

    # If function is called with by variables the sheet names have to be differentiated
    if (!is.null(index)){
        wb$add_worksheet(paste0("means", index),
                         grid_lines = style[["grid_lines"]])
    }
    # If function is called without by variables
    else{
        wb$add_worksheet("means", grid_lines = style[["grid_lines"]])
    }

    # Add table data and format according to style options
    #-------------------------------------------------------------------------#
    monitor_df <- monitor_df |> monitor_next("Excel data (mean)", "Format mean", monitor = monitor)
    #-------------------------------------------------------------------------#

    wb$add_data(x          = mean_tab,
                start_col  = style[["start_column"]],
                start_row  = style[["start_row"]],
                na.strings = style[["na_symbol"]])

    # Only do the formatting when user specified it. With the excel_nostyle
    # option this whole part gets omitted to get a very quick unformatted
    # excel output.
    if (output == "excel"){
        #---------------------------------------------------------------------#
        monitor_df <- monitor_df |> monitor_next("Excel widths/heights (mean)", "Format mean", monitor = monitor)
        #---------------------------------------------------------------------#

        column_width <- style[["column_widths"]]
        row_heights  <- style[["row_heights"]]

        # Adjust table dimensions before the background color is, because they are
        # faster when the sheet does not yet span the full range used for background
        # fill.
        if (length(column_width) == 1 && length(row_heights) == 1){
            if (column_width != "auto" || row_heights != "auto"){
                wb <- wb |> handle_col_row_dimensions(mean_ranges,
                                                      collapse::fncol(mean_tab) + (style[["start_column"]] - 1),
                                                      collapse::fnrow(mean_tab) + (style[["start_row"]] - 1),
                                                      style)
            }
        }
        # If both widths and heights should be determined automatically.
        else{
            wb <- wb |> handle_col_row_dimensions(mean_ranges,
                                                  style[["start_column"]],
                                                  collapse::fnrow(mean_tab) + (style[["start_row"]] - 1),
                                                  style)
        }

        # If autofit columns is selected, set a manual size after the first table
        # column which is sufficient in most cases. The integrated autofit often
        # gives to narrow columns.
        if (length(column_width) == 1){
            if (column_width == "auto"){
                start_col <- style[["start_column"]] + 1

                wb$set_col_widths(cols   = start_col:mean_ranges[["table.end"]],
                                  widths = 10)
            }
        }

        # Fill all cells with background color
        if (style[["background_color"]] != ""){
            #-----------------------------------------------------------------#
            monitor_df <- monitor_df |> monitor_next("Excel background", "Format", monitor = monitor)
            #-----------------------------------------------------------------#

            wb$add_fill(color = openxlsx2::wb_color(style[["background_color"]]))
            wb$set_cell_style_across(cols = "A:XFD", style = wb$get_cell_style(dims = "A1"))
        }

        #---------------------------------------------------------------------#
        monitor_df <- monitor_df |> monitor_next("Excel cell styles (mean)", "Format mean", monitor = monitor)
        #---------------------------------------------------------------------#
        wb <- wb |> handle_cell_styles(mean_ranges, style)

        # Set up inner table number formats
        col_index <- 1

        for (type in c("mean", "sd", "min", "max", "freq", "missing")){
            wb$add_cell_style(dims                = mean_ranges[[paste0("mean_col_ranges", col_index)]],
                              apply_number_format = TRUE,
                              num_fmt_id          = wb$styles_mgr$get_numfmt_id(paste0(type, "_numfmt")))

            col_index <- col_index + 1
        }

        # Add named regions to be able to target certain areas of the workbook more easily
        wb$add_named_region(dims = mean_ranges[["whole_tab_range"]], name = "table", local_sheet = TRUE)
        wb$add_named_region(dims = mean_ranges[["table_range"]],     name = "data",  local_sheet = TRUE)
    }

    # Return workbook
    monitor_df <- monitor_df |> monitor_end(monitor = monitor)

    list(wb, monitor_df)
}

###############################################################################
# Format freq table for console output
###############################################################################
#' Format Frequency Table Output (Text Based)
#'
#' @description
#' Format a frequency table for each variable which shows the counts, sums and
#' percentages per variable expression.
#'
#' @param freq_tab The data frame which contains the information for this frequency
#' table.
#' @param variables The variables that should appear in the table.
#' @param formats A list in which is specified which formats should be applied to
#' which variable.
#' @param by Separate the frequency output by the expressions of the provided variables.
#' @param titles Character vector of titles to display above the table.
#' @param footnotes Character vector of footnotes to display under the table.
#'
#' @return
#' Returns a character vector with all formatted rows for the tables.
#'
#' @noRd
format_freq_text <- function(freq_tab,
                             variables,
                             formats,
                             by,
                             titles,
                             footnotes,
                             style,
                             full_precision = FALSE){
    complete_tabs <- list()

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Generate a separate frequency table for each variable
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    for (variable in variables){
        #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
        # Prepare header
        #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

        # Compute additional stats
        var_tab <- compute_cumulative(freq_tab, variable, formats)

        # If no weight variable was applied
        if (identical(var_tab[["var_sum"]], var_tab[["var_freq"]])){
            freq_columns <- c("var_freq", "pct_group", "var_cum_freq",
                              "var_cum_pct")

            freq_top_columns    <- c("    ", "       ", "cumulative", "cumulative")
            freq_bottom_columns <- c("freq", "percent",       "freq",    "percent")
        }
        # If weight variable was applied
        else{
            freq_columns <- c("var_sum", "pct_group", "var_cum_sum",
                              "var_cum_pct", "var_freq", "var_cum_freq")

            freq_top_columns    <- c("   ", "       ", "cumulative", "cumulative", "    ", "cumulative")
            freq_bottom_columns <- c("sum", "percent",        "sum",    "percent", "freq",       "freq")
        }

        var_tab <- var_tab |>
            data.table::setcolorder(c("fused_vars", freq_columns))

        # Get the maximum width of the provided variable names to determine the width
        # of the first column.
        first_column_width <- max(collapse::vlengths(variable), collapse::vlengths("total"))

        first_column_width <- max(first_column_width,
                                  collapse::vlengths(collapse::na_omit(var_tab[["fused_vars"]])))

        # Set header row formatting. Loop through all header columns and give
        # each column the optimal width.
        column_widths         <- get_column_width(var_tab, freq_columns,
                                                  decimals = if (full_precision) NULL else 3)
        header_top_columns    <- c()
        header_bottom_columns <- c()

        var_tab <- var_tab |> collapse::frename("pct_group" = "var_pct_group")

        for (i in seq_len(length(freq_bottom_columns))){
            header_top_columns <- c(header_top_columns,
                                    format(freq_top_columns[i],
                                           width   = column_widths[i],
                                           justify = "right"))

            header_bottom_columns <- c(header_bottom_columns,
                                       format(freq_bottom_columns[i],
                                              width   = column_widths[i],
                                              justify = "right"))
        }

        # Put together the first two rows of the table as complete table header
        header_top_row <- paste0(format("",
                                        width   = first_column_width,
                                        justify = "left"), "  |  ",
                                 paste(header_top_columns,    collapse = "  "), "\n")

        header_row <- paste0(header_top_row,
                             format(variable,
                                    width   = first_column_width,
                                    justify = "left"), "  |  ",
                             paste(header_bottom_columns, collapse = "  "))

        complete_header <- c(header_row,
                             strrep("-", collapse::vlengths(header_top_row)))

        #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
        # Format table column by column. Basically concatenate first column text and
        # corresponding values together while keeping the individual maximum column
        # width in mind.
        #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

        first_column <- paste0(format(var_tab[["fused_vars"]],
                                      width   = first_column_width,
                                      justify = "left"), "  |  ")

        # Loop through stat columns and format each number in a readable way
        formatted_cols <- vector("list", length(freq_columns))

        for (column in seq_len(length(freq_columns))){
            # Weighted sums
            if (column %in% c(1, 3)){
                formatted_cols[[column]] <- format_number(var_tab[column + 1],
                                                          width    = column_widths[column],
                                                          stat     = names(var_tab[column + 1]),
                                                          decimals = style[["number_formats"]][["sum_decimals"]])
            }
            # Percentages and Unweighted freq
            else{
                formatted_cols[[column]] <- format_number(var_tab[column + 1],
                                                          width = column_widths[column],
                                                          stat  = names(var_tab[column + 1]),
                                                          decimals = if (full_precision) NULL else 1)
            }
        }

        #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
        # Put everything together
        #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

        # Convert list to matrix
        formatted_matrix <- do.call(cbind, formatted_cols)

        # Convert matrix to single formatted rows
        all_rows <- paste0(first_column,
                           apply(formatted_matrix, 1, paste, collapse = "  "))

        # If no multilabel formats are applied separate total row at the bottom from the rest
        if (!is_multilabel(formats, variable)){
            rows <- length(all_rows)

            all_rows <- c(all_rows[1:(rows - 1)],
                          strrep("-", collapse::vlengths(header_top_row)),
                          all_rows[rows])
        }
        # If multilabel formats are applied remove total row
        else{
            all_rows <- all_rows[-length(all_rows)]

            # Only do this step with no by variables here otherwise the separate
            # by function down below will handle this message, so that it appears only
            # once and not for each loop.
            if (length(by) == 0){
                print_message("NOTE", c("The format for variable '[variable]' is a multilabel.",
										"In this case cumulative results aren't computed properly."),
										variable = variable, always_print = TRUE)
            }
        }

        # Insert titles and footnotes
        complete_table <- c(complete_header, all_rows)

        if (length(titles) > 0){
            complete_table <- c(titles, "", complete_table)
        }
        if (length(footnotes) > 0){
            complete_table <- c(complete_table, "____________", footnotes)
        }

        # Output formatted result
        complete_tabs <- c(complete_tabs, "\n", complete_table, "\n")

    }

    # Output formatted result
    complete_tabs
}


#' Compute Cumulative Variables
#'
#' @description
#' Compute separate cumulative variables for frequencies, weighted sums and
#' percentages.
#'
#' @param freq_tab The data frame which contains the information for this frequency
#' table.
#' @param variabls The currently computed variable.
#' @param formats A list in which is specified which formats should be applied to
#' which variable.
#'
#' @return
#' Returns a data frame with added cumulative variables.
#'
#' @noRd
compute_cumulative <- function(freq_tab,
                               variable,
                               formats){
    # Sort total to bottom if no by variables are specified
    if (!"BY" %in% names(freq_tab)){
        # Reduce data frame to the necessary rows
        var_tab <- freq_tab |> collapse::fsubset(TYPE %in% c("total", variable))

        var_tab <- var_tab |> data.table::setorder(-"DEPTH")
    }
    # Compute new total if by variables are specified because otherwise the grand total would be
    # used for every single expression.
    else{
        total_temp <- freq_tab |>
            collapse::fsubset(TYPE %in% variable) |>
            collapse::fsummarise(across(c("var_sum", "var_pct_group", "var_freq"), collapse::fsum))

        var_tab <- data.table::rbindlist(list(freq_tab, total_temp), use.names = TRUE, fill = TRUE, ignore.attr = TRUE)
        var_tab <- var_tab |>
            collapse::fsubset(TYPE %in% c(variable, NA))
    }

    var_tab[["fused_vars"]][collapse::fnrow(var_tab)] <- "total"

    var_tab[["var_cum_sum"]]  <- collapse::fcumsum(var_tab[["var_sum"]])
    var_tab[["var_cum_pct"]]  <- collapse::fcumsum(var_tab[["var_pct_group"]])
    var_tab[["var_cum_freq"]] <- collapse::fcumsum(var_tab[["var_freq"]])

    # Erase total cumulative values
    var_tab[["var_cum_sum"]][collapse::fnrow(var_tab)]  <- NA
    var_tab[["var_cum_pct"]][collapse::fnrow(var_tab)]  <- NA
    var_tab[["var_cum_freq"]][collapse::fnrow(var_tab)] <- NA

    # Order columns in order of freq table
    var_tab |> collapse::frename("var_pct_group" = "pct_group")
}

###############################################################################
# Format freq table for excel output
###############################################################################
#' Format Frequency Table Output (Excel Based)
#'
#' @description
#' Format a frequency table for each variable which shows the counts, sums and
#' percentages per variable expression.
#'
#' @param wb An already created workbook to add more sheets to.
#' @param freq_tab The data frame which contains the information for this frequency
#' table.
#' @param variables The variables that should appear in the table.
#' @param formats A list in which is specified which formats should be applied to
#' which variable.
#' @param by Separate the frequency output by the expressions of the provided variables.
#' @param titles Character vector of titles to display above the table.
#' @param footnotes Character vector of footnotes to display under the table.
#' @param style A list containing the styling elements.
#' @param output Determines whether to style the output or to just quickly paste
#' the data.
#' @param by_info Text which contains the information which variable with which
#' expression is computed at the moment.Used for computation with by variables.
#' @param index Index of the current variable expression. Used for computation with
#' by variables.
#' @param monitor_df Data frame which stores the monitoring values.
#'
#' @return
#' Returns a list containing a formatted Excel workbook as well as the monitoring
#' data frame.
#'
#' @noRd
format_freq_excel <- function(wb,
                              freq_tab,
                              variables,
                              formats,
                              by,
                              titles,
                              footnotes,
                              style,
                              output,
                              by_info = NULL,
                              index   = NULL,
                              monitor_df,
                              monitor = TRUE){
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Generate a separate frequency table for each variable
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    for (variable in variables){
        #---------------------------------------------------------------------#
        monitor_df <- monitor_df |> monitor_start("Excel prepare (freq)", "Format freq", monitor = monitor)
        #---------------------------------------------------------------------#
        if (is.null(by_info)){ print_step("MINOR", "[variable]: Build header", variable = variable) }

        # Compute additional stats
        var_tab <- compute_cumulative(freq_tab, variable, formats)

        # Round values according to style options
        var_tab <- var_tab |>
            collapse::fmutate(var_sum     = round_values(var_sum,     style[["number_formats"]][["sum_decimals"]]),
                              var_cum_sum = round_values(var_cum_sum, style[["number_formats"]][["sum_decimals"]]),
                              pct_group   = round_values(pct_group,   style[["number_formats"]][["pct_decimals"]]),
                              var_cum_pct = round_values(var_cum_pct, style[["number_formats"]][["pct_decimals"]]))

        # If no weight variable was applied
        if (identical(var_tab[["var_sum"]], var_tab[["var_freq"]])){
            freq_columns <- c("var_freq", "pct_group", "var_cum_freq",
                              "var_cum_pct")

            freq_col_labels <- c("freq", "percent", "cumulative freq", "cumulative percent")

            by_info_col <- style[["start_column"]] + 6
        }
        # If weight variable was applied
        else{
            freq_columns <- c("var_sum", "pct_group", "var_cum_sum",
                              "var_cum_pct", "var_freq", "var_cum_freq")

            freq_col_labels <- c("sum", "percent", "cumulative sum",
                                 "cumulative percent", "freq", "cumulative freq")

            by_info_col <- style[["start_column"]] + 8
        }

        # If multilabel, remove automatically computed total observation.
        # Only do this step with no by variables here otherwise the separate
        # by function down below will handle this message, so that it appears only
        # once and not for each loop.
        var_is_multilabel <- FALSE

        if (is_multilabel(formats, variable)){
            var_is_multilabel <- TRUE

            if (length(by) == 0){
                print_message("NOTE", c("The format for variable '[variable]' is a multilabel.",
										"In this case cumulative results aren't computed properly."),
										variable = variable, always_print = TRUE)
            }

            var_tab <- var_tab |> collapse::fsubset(TYPE != "total")
        }

        var_tab <- var_tab |>
            keep("fused_vars", freq_columns, order_vars = TRUE)

        names(var_tab) <- c(variable, freq_col_labels)

        # Get table ranges
        freq_ranges <- get_freq_tab_ranges(var_tab, titles, footnotes, style)

        # If function is called with by variables the sheet names have to be differentiated
        # and by info has to be written besides the table.
        if (!is.null(by_info)){
            wb$add_worksheet(paste0(variable, index),
                                    grid_lines = style[["grid_lines"]])
            wb$add_data(x         = by_info,
                        start_col = by_info_col,
                        start_row = style[["start_row"]])
        }
        else{
            wb$add_worksheet(variable, grid_lines = style[["grid_lines"]])
        }

        #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
        # Apply style
        #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

        #---------------------------------------------------------------------#
        monitor_df <- monitor_df |> monitor_next("Excel titles/footnotes (freq)", "Format freq", monitor = monitor)
        #---------------------------------------------------------------------#
        if (is.null(by_info)){ print_step("MINOR", "[variable]: Format titles and footnotes", variable = variable) }

        # Format titles and footnotes if there are any
        wb <- wb |>
            format_titles_foot_excel(titles, footnotes, freq_ranges, style, output)

        # Add table data and format according to style options
        if (is.null(by_info)){ print_step("MINOR", "[variable]: Insert data", variable = variable) }

        monitor_df <- monitor_df |> monitor_next("Excel data (freq)", "Format freq", monitor = monitor)

        wb$add_data(x          = var_tab,
                    start_col  = style[["start_column"]],
                    start_row  = freq_ranges[["header.row"]],
                    na.strings = style[["na_symbol"]])

        # Only do the formatting when user specified it. With the excel_nostyle
        # option this whole part gets omitted to get a very quick unformatted
        # excel output.
        if (output == "excel"){
            #-----------------------------------------------------------------#
            monitor_df <- monitor_df |> monitor_next("Excel widths/heights (freq)", "Format freq", monitor = monitor)
            #-----------------------------------------------------------------#
            if (is.null(by_info)){ print_step("MINOR", "[variable]: Adjust row heights and column widths", variable = variable) }

            # Adjust table dimensions before the background color is, because they are
            # faster when the sheet does not yet span the full range used for background
            # fill.
            wb <- wb |> handle_col_row_dimensions(freq_ranges,
                                                  collapse::fncol(var_tab) + (style[["start_column"]] - 1),
                                                  collapse::fnrow(var_tab) + (style[["start_row"]] - 1),
                                                  style) |>
                handle_auto_dimensions(freq_ranges, style) |>
                handle_header_table_dim(freq_ranges, style)

            # Fill all cells with background color
            if (style[["background_color"]] != ""){
                #-----------------------------------------------------------------#
                monitor_df <- monitor_df |> monitor_next("Excel background", "Format", monitor = monitor)
                #-----------------------------------------------------------------#
                if (is.null(by_info)){ print_step("MINOR", "[variable]: Fill background", variable = variable) }

                wb$add_fill(color = openxlsx2::wb_color(style[["background_color"]]))
                wb$set_cell_style_across(cols = "A:XFD", style = wb$get_cell_style(dims = "A1"))

                # Titles and footnotes need to get an extra fill
                if (length(titles) > 0){
                    wb$add_fill(dims = freq_ranges[["title_range"]],    color = openxlsx2::wb_color(style[["background_color"]]))
                }
                if (length(footnotes) > 0){
                    wb$add_fill(dims = freq_ranges[["footnote_range"]], color = openxlsx2::wb_color(style[["background_color"]]))
                }
            }

            #-----------------------------------------------------------------#
            monitor_df <- monitor_df |> monitor_next("Excel cell styles (freq)", "Format freq", monitor = monitor)
            #-----------------------------------------------------------------#
            if (is.null(by_info)){ print_step("MINOR", "[variable]: Add cell styles", variable = variable) }

            wb <- wb |> handle_cell_styles(freq_ranges, style)

            # Set up inner table number formats
            col_index <- 1
            col_types <- c("sum", "pct", "sum", "pct", "freq", "freq")

            if (!"sum" %in% names(var_tab)){
                col_types <- c("freq", "pct", "freq", "pct")
            }

            for (type in col_types){
                wb$add_cell_style(dims                = freq_ranges[[paste0("freq_col_ranges", col_index)]],
                                  apply_number_format = TRUE,
                                  num_fmt_id          = wb$styles_mgr$get_numfmt_id(paste0(type, "_numfmt")))

                col_index <- col_index + 1
            }

            # First exclude the total value, if present, otherwise heat map won't
            # work, because total will always be the highest value.
            if (style[["as_heatmap"]] || !is.null(style[["conditional_formatting"]])){
                if (!var_is_multilabel){
                    old_number <- max(2, as.numeric(sub(".*(\\d+)$", "\\1", freq_ranges[["freq_col_ranges1"]])))
                    new_range  <- sub(paste0(old_number, "$"), old_number - 1, freq_ranges[["freq_col_ranges1"]])
                }
                else{
                    new_range <- freq_ranges[["freq_col_ranges1"]]
                }

                # Apply user defined conditional formatting on the same range as the heatmap
                if (!is.null(style[["conditional_formatting"]])){
                    #-------------------------------------------------------------#
                    monitor_df <- monitor_df |> monitor_next("Excel conditional formatting", "Format", monitor = monitor)
                    #-------------------------------------------------------------#
                    if (is.null(by_info)){ print_step("MINOR", "[variable]: Add conditional formatting", variable = variable) }

                    wb <- apply_conditional_formatting(wb, new_range, style)
                }

                # Draw inner table cells as heat map with conditional formatting
                if (style[["as_heatmap"]]){
                    #-------------------------------------------------------------#
                    monitor_df <- monitor_df |> monitor_next("Excel format heatmap", "Format", monitor = monitor)
                    #-------------------------------------------------------------#
                    if (is.null(by_info)){ print_step("MINOR", "[variable]: Add heatmap", variable = variable) }

                    wb$add_conditional_formatting(dims  = new_range,
                                                  style = c(style[["heatmap_low_color"]],
                                                            style[["heatmap_middle_color"]],
                                                            style[["heatmap_high_color"]]),
                                                  type  = "colorScale")
                }
            }
        }

        # Ignore the "number stored as text" error within Excel
        wb$add_ignore_error(dims = freq_ranges[["cat_col_range"]], number_stored_as_text = TRUE)

        # Add named regions to be able to target certain areas of the workbook more easily
        wb$add_named_region(dims = freq_ranges[["whole_tab_range"]], name = "table",        local_sheet = TRUE)
        wb$add_named_region(dims = freq_ranges[["table_range"]],     name = "data",         local_sheet = TRUE)
        wb$add_named_region(dims = freq_ranges[["header_range"]],    name = "table_header", local_sheet = TRUE)
        wb$add_named_region(dims = freq_ranges[["cat_col_range"]],   name = "row_headers",  local_sheet = TRUE)

        if (length(titles) > 0){
            wb$add_named_region(dims = freq_ranges[["title_range"]], name = "titles", local_sheet = TRUE)
            wb$add_named_region(dims = unlist(strsplit(freq_ranges[["title_range"]], ":"))[1], name = "main_title", local_sheet = TRUE)
        }

        if (length(footnotes) > 0){
            wb$add_named_region(dims = freq_ranges[["footnote_range"]], name = "footnotes", local_sheet = TRUE)
        }
    }

    monitor_df <- monitor_df |> monitor_end(monitor = monitor)

    # Return workbook
    list(wb, monitor_df)
}

###############################################################################
# Format grouped by tables for console output
###############################################################################
#' Format Frequency Table Output with by Variables (Text Based)
#'
#' @description
#' Format a frequency table for each variable which shows the counts, sums and
#' percentages per variable expression.
#'
#' @param mean_tab The data frame which contains the information for this summarising
#' table.
#' @param freq_tab The data frame which contains the information for this frequency
#' table.
#' @param variables The variables that should appear in the table.
#' @param mean_columns The column names from the data frames that should appear
#' in the table.
#' @param formats A list in which is specified which formats should be applied to
#' which variable.
#' @param by Separate the output by the expressions of the provided variables.
#' @param titles Character vector of titles to display above the table.
#' @param footnotes Character vector of footnotes to display under the table.
#' @param na.rm If TRUE removes all NA values from the tabulation.
#' @param means FALSE by default. If TRUE prints a small summarising table which contains mean, sd,
#' min, max, total freq and missing values.
#'
#' @return
#' Returns a character vector with all formatted rows for the tables.
#'
#' @noRd
format_by_text <- function(mean_tab,
                           freq_tab,
                           variables,
                           mean_columns,
                           formats,
                           by,
                           titles,
                           footnotes,
                           na.rm,
                           means,
                           style,
                           full_precision = FALSE){
    # Print message if multilabels are applied
    for (variable in variables){
        if (is_multilabel(formats, variable)){
            print_message("NOTE", c("The format for variable '[variable]' is a multilabel.",
									"In this case cumulative results aren't computed properly."),
									variable = variable, always_print = TRUE)
        }
    }

    complete_tabs <- list()

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Loop through all by variables
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    for (by_var in by){
        # Select by variables one by one
        if (means){
            mean_by <- mean_tab |>
                collapse::fsubset(mean_tab[["by_vars"]] == by_var)
        }
        else{
            mean_temp <- mean_tab
        }

        freq_by <- freq_tab |>
            collapse::fsubset(freq_tab[["BY"]] == by_var)

        # Extract unique values
        if (anyNA(freq_by[["by_vars"]])){
            values <- c(collapse::funique(collapse::na_omit(freq_by[["by_vars"]])), NA)
        }
        else{
            values <- collapse::funique(freq_by[["by_vars"]])
        }

        #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
        # Loop through all unique values to generate tables per expression
        #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

        for (value in values){
            # In case NAs are removed
            if (is.na(value) && na.rm){
                next
            }

            # Put additional header together with the information which by variable
            # and which value is currently filtered.
            header <- paste0("| ", by_var, " = ", value, " |")

            complete_header <- c("\n", strrep("-", collapse::vlengths(header)),
                                 header,
                                 strrep("-", collapse::vlengths(header)))

            # Filter table by current by variable and value
            if (!is.na(value)){
                if (means){
                    mean_temp <- mean_by |>
                        collapse::fsubset(mean_by[["TYPE"]] == value)
                }

                freq_temp <- freq_by |>
                    collapse::fsubset(freq_by[["by_vars"]] == "total" | freq_by[["by_vars"]] == value)
            }
            else{
                if (means){
                    mean_temp <- mean_by |>
                        collapse::fsubset(is.na(mean_by[["TYPE"]]))
                }

                freq_temp <- freq_by |>
                    collapse::fsubset(freq_by[["by_vars"]] == "total" | is.na(freq_by[["by_vars"]]))
            }

            # Generate mean table as normal but base is filtered data frame
            current_mean <- format_mean_text(mean_temp,
                                             variables,
                                             mean_columns,
                                             means,
                                             full_precision)

            # Replace by info in the titles
            if (length(titles) > 0){
                titles_temp <- gsub("\\[by_var\\]", ifelse(is.na(value), style[["na_symbol"]], value), titles)
            }
            # Or use by info as title, if there are no titles
            else{
                titles_temp <- titles
            }

            # Replace by info in the footnotes
            if (length(footnotes) > 0){
                footnotes_temp <- gsub("\\[by_var\\]", ifelse(is.na(value), style[["na_symbol"]], value), footnotes)
            }
            # Otherwise just leave footnotes empty
            else{
                footnotes_temp <- footnotes
            }

            # Generate frequency tables as normal but base is filtered data frame
            current_freq <- format_freq_text(freq_temp,
                                             variables,
                                             formats,
                                             by,
                                             titles_temp,
                                             footnotes_temp,
                                             style,
                                             full_precision)

            # Output formatted result
            complete_tabs <- c(complete_tabs, complete_header, current_mean, current_freq)
        }
    }

    # Output formatted result
    complete_tabs
}

###############################################################################
# Format grouped by tables for excel output
###############################################################################
#' Format Frequency Table Output with by Variables (Excel Based)
#'
#' @description
#' Format a frequency table for each variable which shows the counts, sums and
#' percentages per variable expression.
#'
#' @param mean_tab The data frame which contains the information for this summarising
#' table.
#' @param freq_tab The data frame which contains the information for this frequency
#' table.
#' @param variables The variables that should appear in the table.
#' @param mean_columns The column names from the data frames that should appear
#' in the table.
#' @param formats A list in which is specified which formats should be applied to
#' which variable.
#' @param by Separate the output by the expressions of the provided variables.
#' @param titles Character vector of titles to display above the table.
#' @param footnotes Character vector of footnotes to display under the table.
#' @param style A list containing the styling elements.
#' @param output Determines whether to style the output or to just quickly paste
#' the data.
#' @param na.rm If TRUE removes all NA values from the tabulation.
#' @param print_miss FALSE by default. If TRUE outputs all possible categories of the
#' grouping variables based on the provided formats, even if there are no observations
#' for a combination.
#' @param wb An already created workbook to add more sheets to.
#' @param monitor_df Data frame which stores the monitoring values.
#' @param means FALSE by default. If TRUE prints a small summarising table which contains mean, sd,
#' min, max, total freq and missing values.
#'
#' @return
#' Returns a list containing a formatted Excel workbook as well as the monitoring
#' data frame.
#'
#' @noRd
format_by_excel <- function(mean_tab,
                            freq_tab,
                            variables,
                            mean_columns,
                            formats,
                            by,
                            titles,
                            footnotes,
                            style,
                            output,
                            na.rm,
                            print_miss,
                            wb,
                            monitor_df,
                            means,
                            monitor = TRUE){
    #-------------------------------------------------------------------------#
    monitor_df <- monitor_df |> monitor_start("Excel prepare (by)", "Format by", monitor = monitor)
    #-------------------------------------------------------------------------#

    # Print message if multilabels are applied
    for (variable in variables){
        if (is_multilabel(formats, variable)){
            print_message("NOTE", c("The format for variable '[variable]' is a multilabel.",
									"In this case cumulative results aren't computed properly."),
									variable = variable, always_print = TRUE)
        }
    }

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Loop through all by variables
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    index <- 1

    for (by_var in by){
        #---------------------------------------------------------------------#
        monitor_df <- monitor_df |> monitor_next(paste0("Excel prepare (", by_var, ")"), "Format by", monitor = monitor)
        #---------------------------------------------------------------------#

        # Absolute sheet indices of the first value's frequency sheets in the
        # current by series. The workbook can already contain sheets from other
        # tables (e.g. in combine_into_workbook), so the style must be cloned
        # within the series and not from the first sheet of the whole workbook.
        first_series_sheets <- NULL

        # Select by variables one by one
        if (means){
            mean_by <- mean_tab |>
                collapse::fsubset(mean_tab[["by_vars"]] == by_var)
        }
        else{
            mean_temp <- mean_tab
        }

        freq_by <- freq_tab |>
            collapse::fsubset(freq_tab[["BY"]] == by_var)

        # Extract unique values
        if (anyNA(freq_by[["by_vars"]])){
            values <- c(collapse::funique(collapse::na_omit(freq_by[["by_vars"]])), NA)
        }
        else{
            values <- collapse::funique(freq_by[["by_vars"]])
        }

        #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
        # Loop through all unique values to generate tables per expression
        #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

        for (value in values){
            # In case NAs are removed
            if (is.na(value) && na.rm){
                next
            }

            print_step("MINOR", "[by] = [value]", by = by, value = value)

            # Put additional by info together with the information which by variable
            # and which value is currently filtered.
            by_info <- paste0(by_var, " = ", value)

            # Filter table by current by variable and value
            if (!is.na(value)){
                if (means){
                    #---------------------------------------------------------#
                    monitor_df <- monitor_df |> monitor_next(paste0("Excel mean (", by_var, "_", value, ")"), "Format by", monitor = monitor)
                    #---------------------------------------------------------#

                    mean_temp <- mean_by |>
                        collapse::fsubset(mean_by[["TYPE"]] == value)
                }

                freq_temp <- freq_by |>
                    collapse::fsubset(freq_by[["by_vars"]] == "total" | freq_by[["by_vars"]] == value)
            }
            else{
                if (means){
                    mean_temp <- mean_by |>
                        collapse::fsubset(is.na(mean_by[["TYPE"]]))
                }

                freq_temp <- freq_by |>
                    collapse::fsubset(freq_by[["by_vars"]] == "total" | is.na(freq_by[["by_vars"]]))
            }

            # Generate mean table as normal but base is filtered data frame
            if (!is.null(mean_temp) && means && collapse::fnrow(mean_temp) > 0){
                wb_list <- format_mean_excel(mean_temp,
                                             mean_columns,
                                             style,
                                             output,
                                             means,
                                             wb,
                                             index,
                                             NULL, monitor = monitor)

                wb_list[[1]]$add_data(x         = by_info,
                                      start_col = style[["start_column"]] + 8,
                                      start_row = style[["start_row"]])
            }
            else{
                wb_list      <- list()
                wb_list[[1]] <- wb
            }

            #-----------------------------------------------------------------#
            monitor_df <- monitor_df |> monitor_next(paste0("Excel freq (", by_var, "_", value, ")"), "Format by", monitor = monitor)
            #-----------------------------------------------------------------#

            # Replace by info in the titles
            if (length(titles) > 0){
                titles_temp <- gsub("\\[by_var\\]", ifelse(is.na(value), style[["na_symbol"]], value), titles)
            }
            # Or use by info as title, if there are no titles
            else{
                titles_temp <- titles
            }

            # Replace by info in the footnotes
            if (length(footnotes) > 0){
                footnotes_temp <- gsub("\\[by_var\\]", ifelse(is.na(value), style[["na_symbol"]], value), footnotes)
            }
            # Otherwise just leave footnotes empty
            else{
                footnotes_temp <- footnotes
            }

            # The print_miss option enables a shortcut in formatting the sheets after
            # the first one. Since it guarantees that all follow up sheets are printed
            # with the exact same table width and height, because all categories are
            # printed, only the first sheet must be formatted. All other sheets can
            # clone the entire style from the first sheet.
            if (is.null(first_series_sheets) || !print_miss){
                # Generate frequency tables as normal but base is filtered data frame
                wb_list <- format_freq_excel(wb_list[[1]],
                                             freq_temp,
                                             variables,
                                             formats,
                                             by,
                                             titles_temp,
                                             footnotes_temp,
                                             style,
                                             output,
                                             by_info,
                                             index,
                                             NULL, monitor = monitor)

                # Remember the frequency sheets of the first value in this series
                n_sheets <- length(wb_list[[1]]$get_sheet_names())

                first_series_sheets <- (n_sheets - length(variables) + 1):n_sheets
            }
            # Clone style for follow up iterations
            else{
                # Generate tables with no style but base is filtered data frame
                wb_list <- format_freq_excel(wb_list[[1]],
                                             freq_temp,
                                             variables,
                                             formats,
                                             by,
                                             titles_temp,
                                             footnotes_temp,
                                             style,
                                             "excel_nostyle",
                                             by_info,
                                             index,
                                             NULL, monitor = monitor)

                # Clone the style from the corresponding sheets of the first value
                # in the current by series.
                n_sheets <- length(wb_list[[1]]$get_sheet_names())

                for (sheet_index in seq_along(variables)){
                    wb_list[[1]]$clone_sheet_style(
                        from = first_series_sheets[sheet_index],
                        to   = n_sheets - length(variables) + sheet_index)
                }
            }

            index <- index + 1

            wb <- wb_list[[1]]
        }
    }

    #-----------------------------------------------------------------#
    monitor_df <- monitor_df |> monitor_next("Order sheets", "Format by", monitor = monitor)
    #-----------------------------------------------------------------#

    # Generate a data frame consisting of the sheet names and their indexes
    sort_sheets_df <- data.table::data.table(names = wb$get_sheet_names(),
                                             order = openxlsx2::wb_get_order(wb))

    # Give every variable its index in provided order
    for (variable_number in seq_along(variables)){
        matches <- startsWith(sort_sheets_df[["names"]], variables[variable_number])

        sort_sheets_df[["var_order"]][matches] <- variable_number
    }

    # Sort by provided index to have the sheets per variable together instead of alternating
    sort_sheets_df |> data.table::setorderv("var_order")
    wb$set_order(sort_sheets_df[["order"]])

    monitor_df <- monitor_df |> monitor_end(monitor = monitor)

    # Return workbook
    list(wb, monitor_df)
}
