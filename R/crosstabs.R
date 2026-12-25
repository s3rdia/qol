#' Display Cross Table of Two Variables
#'
#' @description
#' [crosstabs()] produces a cross table of two variables. Statistics can be
#' weighted sums, unweighted frequencies or different percentages.
#'
#' @param data_frame A data frame in which are the variables to tabulate.
#' @param rows The variable that appears in the table rows.
#' @param columns The variable that appears in the table columns.
#' @param show_total TRUE by default. Whether to print row and column totals or not.
#' @param statistics The user requested statistics.Available functions:
#' - "sum"        -> Weighted and unweighted sum
#' - "freq"       -> Unweighted frequency
#' - "pct_row"    -> Weighted and unweighted row percentages
#' - "pct_column" -> Weighted and unweighted column percentages
#' - "pct_total"  -> Weighted and unweighted percentages compared to the grand total
#' @param formats A list in which is specified which formats should be applied to which variables.
#' Macro variables can be used in the variable names and format names.
#' @param by Compute tables stratified by the expressions of the provided variables.
#' @param weight Put in a weight variable to compute weighted results.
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
#' [crosstabs()] is based on the 'SAS' procedure Proc Freq, which provides
#' efficient and readable ways to perform cross tabulations.
#'
#' To create a cross table you only need to provide a variable for the rows and columns.
#' Nothing special about this. The real power comes into play, when you output your
#' tables as a fully styled 'Excel' workbook. Setting up a custom, reusable style is
#' as easy as setting up options like: provide a color for the table header, set the
#' font size for the row header, should borders be drawn for the table cells yes/no,
#' and so on.
#'
#' You can not only output sums and frequencies, but also different percentages, all
#' set up in separate, evenly designed tables. For just a quick overview, rather than
#' fully designed tables, you can also just output the tables in ASCII style format.
#'
#' If a used variable has value labels attached (e.g. through the 'haven' or
#' 'labelled' packages) these labels are used for the tabulation. If a format is
#' applied to a labelled variable the format wins and the labels are ignored.
#' Otherwise the labels are turned into an internal format, so the labelled values
#' are shown.
#'
#' @return
#' Returns a data tables containing the results for the cross table.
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
#' Functions that can handle formats and styles: [frequencies()], [any_table()].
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
#' # Output cross tables
#' my_data |> crosstabs(state, sex)
#' my_data |> crosstabs(state, sex,
#'                      weight = "weight")
#'
#' # Also works with characters
#' my_data |> crosstabs("state", "sex")
#' my_data |> crosstabs("state", "sex",
#'                      weight = "weight")
#'
#' # Applying formats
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
#' my_data |> crosstabs(age, sex,
#'                      formats = list(age = age., sex = sex.))
#'
#' # Split cross table by expressions of another variable
#' my_data |> crosstabs(state, sex, by = education)
#'
#' # Compute different stats
#' my_data |> crosstabs(state, sex,
#'                      statistics = c("sum", "freq", "pct_row", "pct_column", "pct_total"))
#'
#' # Get a list with two data tables for further usage
#' result_list <- my_data |> crosstabs(age, sex,
#'                                     formats = list(age = age., sex = sex.))
#'
#' # Output in text file
#' my_data |> crosstabs(state, sex, output = "text")
#'
#' # Output to Excel
#' my_data |> crosstabs(state, sex, output = "excel")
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
#' my_data |> crosstabs(age, sex, output = "excel", style = my_style,
#'                      formats = list(age = age., sex = sex.))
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
#' my_data |> crosstabs(state, sex, output = "excel")
#'
#' # Manual cleanup for example
#' unlink(table_file)
#'
#' # Global options are permanently active until the current R session is closed.
#' # There are also functions to reset the values manually.
#' reset_qol_options()
#'
#' @export
crosstabs <- function(data_frame,
                      rows,
                      columns,
                      show_total     = TRUE,
                      statistics     = "sum",
                      formats        = c(),
                      by             = c(),
                      weight         = NULL,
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
    # Row variables
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    rows <- get_origin_as_char(rows, substitute(rows))

    # Make sure that the variables provided are part of the data frame.
    rows <- data_frame |> part_of_df(rows)

    if (length(rows) <= 1){
        if (length(rows) == 0 || rows == ""){
            print_message("ERROR", "No valid <rows> variable provided. Crosstabs will be aborted.")
            return(invisible(NULL))
        }
    }

    if (length(rows) > 1){
        rows <- rows[[1]]
        print_message("WARNING", "Only one variable for <rows> allowed. First variable will be used.")
    }

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Column variables
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    columns <- get_origin_as_char(columns, substitute(columns))

    # Make sure that the variables provided are part of the data frame.
    columns <- data_frame |> part_of_df(columns)

    # Make sure there is no column variable that is also a row variable.
    columns <- resolve_intersection(columns, rows, check_only = TRUE)

    if (is.list(columns)){
        print_message("ERROR", c("The provided <columns> variable '[columns]' is also part of",
								 "the <rows> variables. Crosstabs will be aborted."), columns = columns[[1]])
        return(invisible(NULL))
    }

    if (length(columns) <= 1){
        if (length(columns) == 0 || columns == ""){
            print_message("ERROR", "No valid <columns> variable provided. Crosstabs will be aborted.")
            return(invisible(NULL))
        }
    }

    if (length(columns) > 1){
        columns <- columns[[1]]
        print_message("WARNING", "Only one variable for <columns> allowed. First variable will be used.")
    }

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # By variables
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    by <- get_origin_as_char(by, substitute(by))

    # Make sure that the variables provided are part of the data frame.
    by <- data_frame |> part_of_df(by)

    # Make sure there is no class variable that is also a value variable.
    variables <- c(rows, columns)
    by        <- resolve_intersection(by, variables)

    # Use value labels attached to the used variables. If a format is applied to
    # a labelled variable the format wins, otherwise the labels are turned into
    # an internal format.
    label_result <- handle_value_labels(data_frame, c(rows, columns, by), formats)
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
    # Statistics
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    statistics <- get_origin_as_char(statistics, substitute(statistics))
    statistics <- tolower(statistics)

    # Get the intersection of the requested statistics to make sure
    # only valid actions are passed down
    statistics <- statistics[collapse::funique(statistics) %in%
                             c("sum", "freq", "pct_row", "pct_column", "pct_total")]

    # If no valid statistics selected, default to sum
    if (length(statistics) == 0){
        statistics <- "sum"
    }

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Resolve macros
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    titles    <- apply_macro(titles)
    footnotes <- apply_macro(footnotes)

    ###########################################################################
    # Cross tabulation starts
    ###########################################################################

    #-------------------------------------------------------------------------#
    monitor_df <- monitor_df |> monitor_next("Summary", "Summary", monitor = monitor)
    #-------------------------------------------------------------------------#
    print_step("MAJOR", "Computing stats.")

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Summarise data according to provided variables
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    # Summarise results for a crosstabs output
    data_frame[["var"]] <- 1

    # Put together vector of grouping variables
    group_vars <- c(by, rows, columns)

    # In case no by variables are specified
    if (length(by) == 0){
        cross_tab <- suppressMessages(data_frame |>
             summarise_plus(class      = group_vars,
                            values     = "var",
                            statistics = c("sum", "pct_group", "pct_total", "freq"),
                            formats    = formats,
                            weight     = weight_var,
                            nesting    = "deepest",
                            notes      = FALSE,
                            na.rm      = na.rm,
                            convert    = FALSE,
                            print_miss = print_miss)) |>
            drop_type_vars() |>
            collapse::frename(var_pct_group = var_pct_row)

        # Get the expressions of the column variable to use them later as column names
        column_names <- collapse::funique(as.character(cross_tab[[columns]]))

        # Add unique ids to column variables so that the pivoted variable names receive
        # running numbers instead of the values or labels.
        run_nr_df        <- data.table::data.table(column_names)
        names(run_nr_df) <- columns
        run_nr_df[["run_nr"]] <- suppressMessages(run_nr_df |> running_number())

        cross_tab <- cross_tab |>
            collapse::join(run_nr_df,
                           on      = columns,
                           how     = "left",
                           verbose = FALSE,
						   overid  = 2)

        # Pivot to wider format, which basically is the final format to print the data
        cross_tab <- cross_tab |>
            collapse::pivot(ids    = rows,
                            names  = "run_nr",
                            values = c("var_sum", "var_pct_row", "var_pct_total", "var_freq"),
                            how    = "wider")
    }
    # In case by variables are specified
    else{
        combinations <- as.vector(outer(by, paste0(rows, "+", columns), paste, sep = "+"))

        cross_tab <- suppressMessages(data_frame |>
            summarise_plus(class      = group_vars,
                           values     = "var",
                           statistics = c("sum", "pct_group", "pct_total", "freq"),
                           formats    = formats,
                           weight     = weight_var,
                           nesting    = "all",
                           types      = combinations,
                           notes      = FALSE,
                           na.rm      = na.rm,
                           convert    = FALSE,
                           print_miss = print_miss)) |>
            collapse::frename(var_pct_group = var_pct_row) |>
            fuse_variables("by_vars", by)

        cross_tab[["BY"]] <- sub("\\+.*", "", cross_tab[["TYPE"]])

        # Get the expressions of the column variable to use them later as column names
        column_names <- unique(as.character(cross_tab[[columns]]))

        # Add unique ids to column variables so that the pivoted variable names receive
        # running numbers instead of the values or labels.
        run_nr_df        <- data.table::data.table(column_names)
        names(run_nr_df) <- columns
        run_nr_df[["run_nr"]] <- suppressMessages(run_nr_df |> running_number())

        cross_tab <- cross_tab |>
            collapse::join(run_nr_df,
                           on      = columns,
                           how     = "left",
                           verbose = FALSE,
						   overid  = 2)

        # Pivot to wider format, which basically is the final format to print the data
        cross_tab <- cross_tab |>
            collapse::pivot(ids    = c("BY", "by_vars", rows),
                            names  = "run_nr",
                            values = c("var_sum", "var_pct_row", "var_pct_total", "var_freq"),
                            how    = "wider")
    }

    if (is.null(cross_tab)){
        print_message("ERROR", "Crosstab could not be computed.")
        return(invisible(NULL))
    }

    # Grab all information, which is necessary to format the workbook. This list will be
    # returned at the end and can be grabbed by the workbook combine function.
    meta <- mget(c("rows", "columns", "column_names", "statistics", "formats",
                   "by", "titles", "footnotes", "style", "output",
                   "show_total", "na.rm", "print_miss"))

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
            complete_table  <- format_cross_text(cross_tab, rows, columns, column_names,
                                                 statistics, formats, by, titles, footnotes, show_total,
                                                 full_precision)
        }
        # In case there are  by variables are provided
        else{
            complete_table <- format_cross_by_text(cross_tab, rows, columns, column_names,
                                                   statistics, formats, by, titles, footnotes, na.rm, show_total,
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
            wb_list <- format_cross_excel(wb, cross_tab, rows, columns, column_names,
                                          statistics, formats, by, titles, footnotes, style, output, show_total,
                                          monitor_df = monitor_df, monitor = monitor)

            wb         <- wb_list[[1]]
            monitor_df <- wb_list[[2]]
        }
        # In case there are  by variables are provided
        else{
            wb_list <- format_cross_by_excel(cross_tab, rows, columns, column_names,
                                             statistics, formats, by, titles, footnotes,
                                             style, output, show_total, na.rm, print_miss, wb, monitor_df, monitor = monitor)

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
                    print_message("WARNING", "Path does not exist: [style]", style = style[["save_path"]])

                    if (interactive()){
                        wb$open()
                    }
                }
                # Save file
                else{
                    extension <- tolower(tools::file_ext(style[["file"]]))

                    # CSV export is based on the actual data frame
                    if (extension == "csv"){
                        cross_tab |> data.table::fwrite(file = paste0(style[["save_path"]], "/", style[["file"]]),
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

    #-------------------------------------------------------------------------#
    monitor_df <- monitor_df |> monitor_end(monitor = monitor)
    monitor_df |> monitor_plot(draw_plot = monitor)
    #-------------------------------------------------------------------------#

    invisible(structure(list("table"    = cross_tab,
                             "workbook" = wb,
                             "meta"     = meta), class = "qol_cross"))
}

###############################################################################
# Format cross table for console output
###############################################################################
#' Format Cross Table Output (Text Based)
#'
#' @description
#' Format a cross table with the provided row and column variables. Statistics
#' can be weighted sums, unweighted frequencies or different percentages.
#'
#' @param cross_tab The data frame which contains the information for this cross
#' table.
#' @param rows The variable that appears in the table rows.
#' @param columns The variable that appears in the table columns.
#' @param column_names The real column names that appear in the table.
#' @param statistics The user requested statistics.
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
format_cross_text <- function(cross_tab,
                              rows,
                              columns,
                              column_names,
                              statistics,
                              formats,
                              by,
                              titles,
                              footnotes,
                              show_total,
                              full_precision = FALSE){
    complete_tabs <- list()

    # Set equal number of maximum column width
    sum_tab          <- setup_print_table(cross_tab, rows, "sum")
    longest_value    <- collapse::vlengths(format(sum_tab[collapse::fnrow(sum_tab), "total"], scientific = FALSE))
    max_column_width <- max(8, longest_value + 7)

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Compute individual cross tables for each operation
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    for (stat in statistics){
        #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
        # Prepare header
        #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

        # Setup cross table for formatting
        var_tab <- setup_print_table(cross_tab, rows, stat)

        # Get the maximum width of the provided variable names to determine the width
        # of the first column.
        first_column_width <- collapse::vlengths(paste0(rows, " / ", columns))

        first_column_width <- max(first_column_width,
                                  collapse::vlengths(collapse::na_omit(as.character(var_tab[[rows]]))))

        # In case of multilabels don't add total column
        if(is_multilabel(formats, columns) || !show_total){
            multi_header   <- wrap_header(column_names, max_column_width)

            var_tab        <- var_tab |> dropp("total")
            formatted_cols <- vector("list", length(column_names))
        }
        # Use the max column width to evenly spread the columns.
        # Wrap the column headers according to this width.
        else{
            multi_header   <- wrap_header(c(column_names, "total"), max_column_width)

            formatted_cols <- vector("list", length(c(column_names, "total")))
        }

        # Format the first column and connect it with the rest of the header
        first_column <- c(paste0(format(paste0(rows, " / ", columns),
                                        width   = first_column_width,
                                        justify = "left"), " |"),
                          rep(paste0(format("",
                                            width   = first_column_width,
                                            justify = "left"), " |"),
                              collapse::fnrow(multi_header) - 1))
        multi_header <- cbind(first_column, multi_header)

        # Visually separate total column if there is one
        total_col <- FALSE

        if (trimws(multi_header[1, collapse::fncol(multi_header)]) == "total"){
            total_col <- TRUE

            multi_header[1, collapse::fncol(multi_header)] <-
                paste0(" | ", multi_header[1, collapse::fncol(multi_header)])
        }

        # Convert header matrix into character vector with single lines
        complete_header <- apply(multi_header, 1, paste, collapse = " ")
        complete_header <- c(complete_header, strrep("-", collapse::vlengths(complete_header[1])))

        # If row multilabel, remove automatically computed total observation
        if (is_multilabel(formats, rows) || !show_total){
            var_tab <- var_tab |>
                collapse::fsubset(var_tab[[rows]] != "total")

            if (stat == "pct_row"){
                if (length(by) == 0){
                    print_message("NOTE", c("The format for variable '[rows]' is a multilabel.",
											"In this case row percentages aren't computed properly."), rows = rows,
											always_print = TRUE)
                }
            }
        }

        #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
        # Format table column by column. Basically concatenate first column text and
        # corresponding values together while keeping the individual maximum column
        # width in mind.
        #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

        first_column <- paste0(format(var_tab[[rows]],
                                      width   = first_column_width,
                                      justify = "left"), " | ")

        # Loop through columns and format each number in a readable way
        for (column in seq_len(length(formatted_cols))){
            # Percentages and Unweighted freq
            if (stat %in% c("pct_row", "pct_column", "pct_total")){
                formatted_cols[[column]] <- format_number(var_tab[column + 1],
                                                          width = max_column_width,
                                                          stat  = names(var_tab[column + 1]),
                                                          decimals = if (full_precision) NULL else 1)
            }
            # Unweighted frequencies
            else if (stat %in% c("freq") ||
                     identical(as.numeric(cross_tab[["var_sum_1"]]),
                               as.numeric(cross_tab[["var_freq_1"]]))){
                formatted_cols[[column]] <- format_number(var_tab[column + 1],
                                                          width    = max_column_width,
                                                          stat     = names(var_tab[column + 1]),
                                                          decimals = if (full_precision) NULL else 0)
            }
            # Weighted sums
            else if (stat %in% c("sum")){
                formatted_cols[[column]] <- format_number(var_tab[column + 1],
                                                          width    = max_column_width,
                                                          stat     = names(var_tab[column + 1]),
                                                          decimals = if (full_precision) NULL else 3)
            }

            # Visually separate total column if there is one
            if (column == length(formatted_cols) && total_col){
                formatted_cols[[column]] <- paste0(" | ", formatted_cols[[column]])
            }
        }

        #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
        # Put everything together
        #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

        # Convert list to matrix
        formatted_matrix <- do.call(cbind, formatted_cols)

        # Convert matrix to single formatted rows
        all_rows <- paste0(first_column,
                           apply(formatted_matrix, 1, paste, collapse = " "))

        # If no multilabel formats are applied separate total row at the bottom from the rest
        if (!is_multilabel(formats, rows) && show_total){
            rows_temp <- length(all_rows)

            all_rows <- c(all_rows[1:(rows_temp - 1)],
                          strrep("-", collapse::vlengths(complete_header[1])),
                          all_rows[rows_temp])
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


#' Wrap Text Based Table Header
#'
#' @description
#' The width for each column gets a maximum value. After that maximum value the
#' header wraps to the next line to ensure the table doesn't gets too wide.
#'
#' @param cross_tab The data frame which contains the information for this cross
#' table.
#' @param rows The variables that appear in the table rows.
#' @param stat The currently computed stat.
#'
#' @return
#' Returns a data table trimmed down to the necessary variables and observations.
#'
#' @noRd
wrap_header <- function(column_names, width = 10){
    # Split each column name into single letters
    letter_list <- strsplit(column_names, "")

    wrapped <- lapply(letter_list, function(word){
        # How many chunks are needed for this label
        n_chunks <- ceiling(length(word) / (width - 1))

        # Extract substrings of max 'width' characters
        parts <- character(n_chunks)

        for (i in seq_len(n_chunks)){
            start    <- (i - 1) * (width - 1) + 1
            end      <- min(i * (width - 1), length(word))
            parts[i] <- paste(word[start:end], collapse = "")
        }

        format(parts, width = width, justify = "right")
    })

    # Find the maximum number of lines across all labels
    max_lines <- max(sapply(wrapped, length))

    # Pad shorter labels with empty strings so they all align
    wrapped_padded <- lapply(wrapped, function(parts){
        c(parts, rep(format("", width = width, justify = "right"), max_lines - length(parts)))
    })

    # Return as a matrix: rows = lines, cols = labels
    do.call(cbind, wrapped_padded)
}


#' Trim Cross Table to the Needed Parts
#'
#' @description
#' Cross tables are computed by stats. Here the stats get reduced the the current
#' stat in the loop. Column percentages get newly computed because they aren't
#' computed beforehand.
#'
#' @param cross_tab The data frame which contains the information for this cross
#' table.
#' @param rows The variables that appear in the table rows.
#' @param stat The currently computed stat.
#'
#' @return
#' Returns a data table trimmed down to the necessary variables and observations.
#'
#' @noRd
setup_print_table <- function(cross_tab, rows, stat){
    # Compute column percentages
    if (stat == "pct_column"){
        var_tab <- cross_tab |>
            collapse::get_vars(c(rows, "sum"), regex = TRUE)

        # Compute column percentages and rename variables
        for (column in names(var_tab[-1])){
            new_var <- sub("sum", "pct_column", column)
            var_tab[[new_var]] <- var_tab[[column]] * 100 / collapse::fsum(var_tab[[column]])
        }

        # Get only the needed variables for this iteration
        var_tab <- var_tab |>
            collapse::get_vars(c(rows, stat), regex = TRUE)
    }
    else{
        # Get only the needed variables for this iteration
        var_tab <- cross_tab |>
            collapse::get_vars(c(rows, stat), regex = TRUE)
    }

    # Compute row and column sums
    var_tab[["total"]]    <- rowSums(var_tab[, -1], na.rm = TRUE)

    column_totals         <- var_tab[1, ]
    column_totals[[rows]] <- "total"
    column_totals[-1]     <- colSums(var_tab[, -1], na.rm = TRUE)
    var_tab               <- rbind(var_tab, column_totals)

    # Set unneeded totals to NA
    if (stat == "pct_column"){
        var_tab[["total"]] <- NA
    }
    else if (stat == "pct_row"){
        var_tab[collapse::fnrow(var_tab), -1] <- NA
    }

    var_tab
}

###############################################################################
# Format cross table for excel output
###############################################################################
#' Format Cross Table Output (Excel Based)
#'
#' @description
#' Format a cross table with the provided row and column variables. Statistics
#' can be weighted sums, unweighted frequencies or different percentages.
#'
#' @param wb An already created workbook to add more sheets to.
#' @param cross_tab The data frame which contains the information for this cross
#' table.
#' @param rows The variable that appears in the table rows.
#' @param columns The variable that appears in the table columns.
#' @param column_names The real column names that appear in the table.
#' @param statistics The user requested statistics.
#' @param formats A list in which is specified which formats should be applied to
#' which variable.
#' @param by Separate the cross table output by the expressions of the provided variables.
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
format_cross_excel <- function(wb,
                               cross_tab,
                               rows,
                               columns,
                               column_names,
                               statistics,
                               formats,
                               by,
                               titles,
                               footnotes,
                               style,
                               output,
                               show_total,
                               by_info = NULL,
                               index   = NULL,
                               monitor_df,
                               monitor = TRUE){
    #-------------------------------------------------------------------------#
    monitor_df <- monitor_df |> monitor_start("Excel prepare", "Format", monitor = monitor)
    #-------------------------------------------------------------------------#

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Compute individual cross tables for each operation
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    for (stat in statistics){
        #---------------------------------------------------------------------#
        monitor_df <- monitor_df |> monitor_next("Excel prepare", "Format", monitor = monitor)
        #---------------------------------------------------------------------#
        if (is.null(by_info)){ print_step("MINOR", "[stat]: Build header", stat = stat) }

        # Setup cross table for formatting
        var_tab <- setup_print_table(cross_tab, rows, stat)

        # Round values according to style options
        if (stat %in% c("sum", "freq")){
            var_tab <- var_tab |>
                collapse::fmutate(across(is.numeric, round_values,
                                         digits = style[["number_formats"]][["sum_decimals"]]))
        }
        else{
            var_tab <- var_tab |>
                collapse::fmutate(across(is.numeric, round_values,
                                         digits = style[["number_formats"]][["pct_decimals"]]))
        }

        # If row multilabel, remove automatically computed total observation
        if (is_multilabel(formats, rows) || !show_total){
            var_tab <- var_tab |>
                collapse::fsubset(var_tab[[rows]] != "total")

            if (stat == "pct_row"){
                if (length(by) == 0){
                    print_message("NOTE", c("The format for variable '[rows]' is a multilabel.",
											"In this case row percentages aren't computed properly."), rows = rows,
											always_print = TRUE)
                }
            }
        }

        column_names[is.na(column_names)] <- style[["na_symbol"]]

        # If column multilabel, remove automatically computed total column.
        # Set the real column names according to number of columns.
        if (is_multilabel(formats, columns) || !show_total){
            var_tab <- var_tab |> dropp("total")

            names(var_tab) <- c(paste0(rows, " / ", columns), column_names)
        }
        else{
            names(var_tab) <- c(paste0(rows, " / ", columns), column_names, "total")
        }

        # Get table ranges
        cross_ranges <- get_table_ranges(var_tab, titles, footnotes, style)

        # If function is called with by variables the sheet names have to be differentiated
        # and by info has to be written besides the table.
        if (!is.null(by_info)){
            by_info_col <- style[["start_column"]] + length(var_tab) + 1

            wb$add_worksheet(paste0(stat, index),
                             grid_lines = style[["grid_lines"]])
            wb$add_data(x         = by_info,
                        start_col = by_info_col,
                        start_row = style[["start_row"]])
        }
        else{
            wb$add_worksheet(stat, grid_lines = style[["grid_lines"]])
        }

        #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
        # Apply style
        #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

        #---------------------------------------------------------------------#
        monitor_df <- monitor_df |> monitor_next("Excel titles/footnotes", "Format", monitor = monitor)
        #---------------------------------------------------------------------#
        if (is.null(by_info)){ print_step("MINOR", "[stat]: Format titles and footnotes", stat = stat) }

        # Format titles and footnotes if there are any
        wb <- wb |>
            format_titles_foot_excel(titles, footnotes, cross_ranges, style, output)

        #---------------------------------------------------------------------#
        monitor_df <- monitor_df |> monitor_next("Excel data", "Format", monitor = monitor)
        #---------------------------------------------------------------------#
        if (is.null(by_info)){ print_step("MINOR", "[stat]: Insert data", stat = stat) }

        # Add table data and format according to style options
        wb$add_data(x          = var_tab,
                    start_col  = style[["start_column"]],
                    start_row  = cross_ranges[["header.row"]],
                    na.strings = style[["na_symbol"]])

        # Only do the formatting when user specified it. With the excel_nostyle
        # option this whole part gets omitted to get a very quick unformatted
        # excel output.
        if (output == "excel"){
            #-----------------------------------------------------------------#
            monitor_df <- monitor_df |> monitor_next("Excel widths/heights", "Format", monitor = monitor)
            #-----------------------------------------------------------------#
            if (is.null(by_info)){ print_step("MINOR", "[stat]: Adjust row heights and column widths", stat = stat) }

            # Adjust table dimensions before the background color is, because they are
            # faster when the sheet does not yet span the full range used for background
            # fill.
            wb <- wb |> handle_col_row_dimensions(cross_ranges,
                                                  collapse::fncol(var_tab) + (style[["start_column"]] - 1),
                                                  collapse::fnrow(var_tab) + (style[["start_row"]] - 1),
                                                  style) |>
                handle_auto_dimensions(cross_ranges, style) |>
                handle_header_table_dim(cross_ranges, style)

            # Fill all cells with background color
            if (style[["background_color"]] != ""){
                #-----------------------------------------------------------------#
                monitor_df <- monitor_df |> monitor_next("Excel background", "Format", monitor = monitor)
                #-----------------------------------------------------------------#
                if (is.null(by_info)){ print_step("MINOR", "[stat]: Fill background", stat = stat) }

                wb$add_fill(color = openxlsx2::wb_color(style[["background_color"]]))
                wb$set_cell_style_across(cols = "A:XFD", style = wb$get_cell_style(dims = "A1"))

                # Titles and footnotes need to get an extra fill
                if (length(titles) > 0){
                    wb$add_fill(dims = cross_ranges[["title_range"]],    color = openxlsx2::wb_color(style[["background_color"]]))
                }
                if (length(footnotes) > 0){
                    wb$add_fill(dims = cross_ranges[["footnote_range"]], color = openxlsx2::wb_color(style[["background_color"]]))
                }
            }

            #-----------------------------------------------------------------#
            monitor_df <- monitor_df |> monitor_next("Excel cell styles", "Format", monitor = monitor)
            #-----------------------------------------------------------------#
            if (is.null(by_info)){ print_step("MINOR", "[stat]: Add cell styles", stat = stat) }

            wb <- wb |> handle_cell_styles(cross_ranges, style)

            if (stat == "sum" || stat== "freq"){
                wb$add_cell_style(dims                = cross_ranges[["table_range"]],
                                  apply_number_format = TRUE,
                                  num_fmt_id          = wb$styles_mgr$get_numfmt_id(paste0(stat, "_numfmt")))
            }
            else{
                wb$add_cell_style(dims                = cross_ranges[["table_range"]],
                                  apply_number_format = TRUE,
                                  num_fmt_id          = wb$styles_mgr$get_numfmt_id("pct_numfmt"))
            }

            # Apply user defined conditional formatting on the same range as the heatmap
            if (!is.null(style[["conditional_formatting"]])){
                #-----------------------------------------------------------------#
                monitor_df <- monitor_df |> monitor_next("Excel conditional formatting", "Format", monitor = monitor)
                #-----------------------------------------------------------------#
                if (is.null(by_info)){ print_step("MINOR", "[stat]: Add conditional formatting", stat = stat) }

                wb <- apply_conditional_formatting(wb, cross_ranges[["table_range"]], style)
            }

            # Draw inner table cells as heat map with conditional formatting
            if (style[["as_heatmap"]]){
                #-----------------------------------------------------------------#
                monitor_df <- monitor_df |> monitor_next("Excel format heatmap", "Format", monitor = monitor)
                #-----------------------------------------------------------------#
                if (is.null(by_info)){ print_step("MINOR", "[stat]: Add heatmap", stat = stat) }

                wb$add_conditional_formatting(dims  = cross_ranges[["table_range"]],
                                              style = c(style[["heatmap_low_color"]],
                                                        style[["heatmap_middle_color"]],
                                                        style[["heatmap_high_color"]]),
                                              type  = "colorScale")
            }
        }

        # Ignore the "number stored as text" error within Excel
        wb$add_ignore_error(dims = cross_ranges[["header_range"]],  number_stored_as_text = TRUE)
        wb$add_ignore_error(dims = cross_ranges[["cat_col_range"]], number_stored_as_text = TRUE)

        # Add named regions to be able to target certain areas of the workbook more easily
        wb$add_named_region(dims = cross_ranges[["whole_tab_range"]], name = "table",        local_sheet = TRUE)
        wb$add_named_region(dims = cross_ranges[["table_range"]],     name = "data",         local_sheet = TRUE)
        wb$add_named_region(dims = cross_ranges[["header_range"]],    name = "table_header", local_sheet = TRUE)
        wb$add_named_region(dims = cross_ranges[["cat_col_range"]],   name = "row_headers",  local_sheet = TRUE)

        if (length(titles) > 0){
            wb$add_named_region(dims = cross_ranges[["title_range"]], name = "titles", local_sheet = TRUE)
            wb$add_named_region(dims = unlist(strsplit(cross_ranges[["title_range"]], ":"))[1], name = "main_title", local_sheet = TRUE)
        }

        if (length(footnotes) > 0){
            wb$add_named_region(dims = cross_ranges[["footnote_range"]], name = "footnotes", local_sheet = TRUE)
        }
    }

    monitor_df <- monitor_df |> monitor_end(monitor = monitor)

    # Return workbook
    list(wb, monitor_df)
}

###############################################################################
# Format grouped by tables for console output
###############################################################################
#' Format Cross Table Output with by Variables (Text Based)
#'
#' @description
#' Format a cross table with the provided row and column variables. Statistics
#' can be weighted sums, unweighted frequencies or different percentages.
#'
#' @param cross_tab The data frame which contains the information for this cross
#' table.
#' @param rows The variable that appears in the table rows.
#' @param columns The variable that appears in the table columns.
#' @param column_names The real column names that appear in the table.
#' @param statistics The user requested statistics.
#' @param formats A list in which is specified which formats should be applied to
#' which variable.
#' @param by Separate the output by the expressions of the provided variables.
#' @param titles Character vector of titles to display above the table.
#' @param footnotes Character vector of footnotes to display under the table.
#' @param na.rm If TRUE removes all NA values from the tabulation.
#' @param show_total Whether to display automatic totals or not.
#' @param style A list containing the styling elements.
#'
#' @return
#' Returns a character vector with all formatted rows for the tables.
#'
#' @noRd
format_cross_by_text <- function(cross_tab,
                                 rows,
                                 columns,
                                 column_names,
                                 statistics,
                                 formats,
                                 by,
                                 titles,
                                 footnotes,
                                 na.rm,
                                 show_total,
                                 style,
                                 full_precision = FALSE){
    # Print message if multilabels are applied
    if (is_multilabel(formats, rows)){
        if ("pct_row" %in% statistics){
            print_message("NOTE", c("The format for variable '[rows]' is a multilabel.",
									"In this case row percentages aren't computed properly."), rows = rows,
									always_print = TRUE)
        }
    }

    complete_tabs <- list()

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Loop through all by variables
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    for (by_var in by){
        # Select by variables one by one
        cross_by <- cross_tab |>
            collapse::fsubset(cross_tab[["BY"]] == by_var)

        # Extract unique values
        if (anyNA(cross_by[["by_vars"]])){
            values <- c(collapse::funique(collapse::na_omit(cross_by[["by_vars"]])), NA)
        }
        else{
            values <- collapse::funique(cross_by[["by_vars"]])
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
                cross_temp <- cross_by |>
                    collapse::fsubset(cross_by[["by_vars"]] == value)
            }
            else{
                cross_temp <- cross_by |>
                    collapse::fsubset(is.na(cross_by[["by_vars"]]))
            }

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
            current_cross <- format_cross_text(cross_temp,
                                               rows,
                                               columns,
                                               column_names,
                                               statistics,
                                               formats,
                                               by,
                                               titles_temp,
                                               footnotes_temp,
                                               show_total,
                                               full_precision)

            # Output formatted result
            complete_tabs <- c(complete_tabs, complete_header, current_cross)
        }
    }

    # Output formatted result
    complete_tabs
}

###############################################################################
# Format grouped by tables for excel output
###############################################################################
#' Format Cross Table Output with by Variables (Excel Based)
#'
#' @description
#' Format a cross table with the provided row and column variables. Statistics
#' can be weighted sums, unweighted frequencies or different percentages.
#'
#' @param cross_tab The data frame which contains the information for this cross
#' table.
#' @param rows The variable that appears in the table rows.
#' @param columns The variable that appears in the table columns.
#' @param column_names The real column names that appear in the table.
#' @param statistics The user requested statistics.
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
#'
#' @return
#' Returns a list containing a formatted Excel workbook as well as the monitoring
#' data frame.
#'
#' @noRd
format_cross_by_excel <- function(cross_tab,
                                  rows,
                                  columns,
                                  column_names,
                                  statistics,
                                  formats,
                                  by,
                                  titles,
                                  footnotes,
                                  style,
                                  output,
                                  show_total,
                                  na.rm,
                                  print_miss,
                                  wb,
                                  monitor_df,
                                  monitor = TRUE){
    #-------------------------------------------------------------------------#
    monitor_df <- monitor_df |> monitor_start("Excel prepare (by)", "Format by", monitor = monitor)
    #-------------------------------------------------------------------------#

    # Print message if multilabels are applied
    if (is_multilabel(formats, rows)){
        if ("pct_row" %in% statistics){
            print_message("NOTE", c("The format for variable '[rows]' is a multilabel.",
									"In this case row percentages aren't computed properly."), rows = rows,
									always_print = TRUE)
        }
    }

    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
    # Loop through all by variables
    #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

    index <- 1

    monitor_df <- monitor_df |> monitor_end(monitor = monitor)

    for (by_var in by){
        #---------------------------------------------------------------------#
        monitor_df <- monitor_df |> monitor_start(paste0("Excel prepare (", by_var, ")"), "Format by", monitor = monitor)
        #---------------------------------------------------------------------#

        # Absolute sheet index of the first sheet in the current by series. The
        # workbook can already contain sheets from other tables (e.g. in
        # combine_into_workbook), so the style must be cloned within the series
        # and not from the first sheet of the whole workbook.
        first_series_sheet <- NULL

        # Select by variables one by one
        cross_by <- cross_tab |>
            collapse::fsubset(cross_tab[["BY"]] == by_var)

        # Extract unique values
        if (anyNA(cross_by[["by_vars"]])){
            values <- c(collapse::funique(collapse::na_omit(cross_by[["by_vars"]])), NA)
        }
        else{
            values <- collapse::funique(cross_by[["by_vars"]])
        }

        monitor_df <- monitor_df |> monitor_end(monitor = monitor)

        #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
        # Loop through all unique values to generate tables per expression
        #++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

        for (value in values){
            # In case NAs are removed
            if (is.na(value) && na.rm){
                next
            }

            #-----------------------------------------------------------------#
            monitor_df <- monitor_df |> monitor_start(paste0("Excel (", by_var, "_", value, ")"), "Format by", monitor = monitor)
            #-----------------------------------------------------------------#
            print_step("MINOR", "[by] = [value]", by = by, value = value)

            # Put additional by info together with the information which by variable
            # and which value is currently filtered.
            by_info <- paste0(by_var, " = ", value)

            # Filter table by current by variable and value
            if (!is.na(value)){
                cross_temp <- cross_by |>
                    collapse::fsubset(cross_by[["by_vars"]] == value)
            }
            else{
                cross_temp <- cross_by |>
                    collapse::fsubset(is.na(cross_by[["by_vars"]]))
            }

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
            if (is.null(first_series_sheet) || !print_miss){
                # Generate frequency tables as normal but base is filtered data frame
                wb_list <- format_cross_excel(wb,
                                              cross_temp,
                                              rows,
                                              columns,
                                              column_names,
                                              statistics,
                                              formats,
                                              by,
                                              titles_temp,
                                              footnotes_temp,
                                              style,
                                              output,
                                              show_total,
                                              by_info,
                                              index,
                                              NULL, monitor = monitor)

                # Remember the first sheet of this by series for cloning
                first_series_sheet <- length(wb_list[[1]]$get_sheet_names())
            }
            # Clone style for follow up iterations
            else{
                # Generate tables with no style but base is filtered data frame
                wb_list <- format_cross_excel(wb,
                                              cross_temp,
                                              rows,
                                              columns,
                                              column_names,
                                              statistics,
                                              formats,
                                              by,
                                              titles_temp,
                                              footnotes_temp,
                                              style,
                                              "excel_nostyle",
                                              show_total,
                                              by_info,
                                              index,
                                              NULL, monitor = monitor)

                # Clone entire style from the first sheet of the current by series
                current_sheet <- length(wb_list[[1]]$get_sheet_names())

                wb_list[[1]]$clone_sheet_style(from = first_series_sheet, to = current_sheet)
            }

            index <- index + 1

            wb <- wb_list[[1]]

            monitor_df <- monitor_df |> monitor_end(monitor = monitor)
        }

        monitor_df <- monitor_df |> monitor_end(monitor = monitor)
    }

    # Return workbook
    list(wb, monitor_df)
}
