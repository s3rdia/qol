###############################################################################
# Conversion
###############################################################################

#' Converts Numbers into 'Excel' Ranges
#'
#' @description
#' Converts a column number into the according letter to form a cell reference
#' like it is used in 'Excel' (e.g "A1"). Also can compute a range from cell to
#' cell (e.g. "A1:BY22").
#'
#' @param row Single row number.
#' @param column Single column number.
#' @param from_row Range start row.
#' @param from_column Range start column.
#' @param to_row Range end row.
#' @param to_column Range end column.
#'
#' @return
#' Returns a character with an 'Excel' range.
#'
#' @examples
#' single_cell <- get_excel_range(row = 1, column = 6)
#' range       <- get_excel_range(from_row = 1, from_column = 6,
#'                                  to_row = 5,   to_column = 35)
#'
#' @export
get_excel_range <- function(row      = NULL, column      = NULL,
                            from_row = NULL, from_column = NULL,
                            to_row   = NULL, to_column   = NULL){

    # Get single cell
    if (!is.null(row) && !is.null(column)){
        if (row <= 0 || column <= 0){
            print_message("ERROR", "Row and column must be greater than 0.")
            return(NULL)
        }

        return(openxlsx2::wb_dims(rows = row, cols = column))
    }

    # Else get cell range
    if (!is.null(from_row) && !is.null(from_column) &&
        !is.null(to_row) && !is.null(to_column)){
            if (from_column <= 0 || from_row <= 0 || to_row <= 0 || to_column <= 0){
                # No error message here because any_table runs into this regularly if
                # e.g. there are no titles set.
                return(NULL)
            }

        return(openxlsx2::wb_dims(rows = seq.int(from_row, to_row),
                                  cols = seq.int(from_column, to_column)))
    }

    NULL
}

###############################################################################
# Getting table parts for any_table
###############################################################################
#' Get Different Table Parts as Excel Ranges
#'
#' @description
#' Identifies the different table parts (like titles, header, inner table cells)
#' and returns their Ranges in Excel format to be used by openxlsx2.
#'
#' @param table The data frame which holds the table information.
#' @param multi_header The multi layered column header produced by any_table.
#' @param titles Titles if there are any.
#' @param footnotes Footnotes if there are any.
#' @param style A list of style elements to format the table.
#'
#' @return
#' Returns a list with table ranges.
#'
#' @noRd
get_any_table_ranges <- function(table,
                                 multi_header,
                                 stats_row,
                                 titles     = NULL,
                                 footnotes  = NULL,
                                 style      = excel_output_style()){
    # If titles are provided put them in the starting row
    if (!is.null(titles) && length(titles) > 0){
        title.row     <- style[["start_row"]]
        title.column  <- style[["start_column"]]
        title.length  <- length(titles)

        header.row    <- title.row + length(titles) + 1
        header.column <- title.column
    }
    # If no titles are provided the table headers are in the starting row
    else{
        title.row     <- 0
        title.column  <- 0
        title.length  <- 0

        header.row    <- style[["start_row"]]
        header.column <- style[["start_column"]]
    }

    # Get the basic starting cells, as well as table dimensions
    header.width  <- collapse::fncol(multi_header)
    header.length <- collapse::fnrow(multi_header)

    table.row     <- header.row + header.length
    table.length  <- collapse::fnrow(table)
    table.width   <- collapse::fncol(table)
    table.end     <- header.column + table.width - 1
    cat_col.width <- collapse::fncol(table) - collapse::fncol(multi_header)

    footnote.row <- table.row + table.length + 1

    if (!is.null(footnotes) && length(footnotes) > 0){
        footnote.length <- length(footnotes)
    }
    else{
        footnote.length <- 0
    }

    # Individually compute cell ranges in Excel format
    title_range <- get_excel_range(from_row  = title.row, from_column = title.column,
                                   to_row    = title.row + (title.length - 1),
                                   to_column = title.column)

    whole_tab_range <- get_excel_range(from_row  = header.row, from_column = header.column,
                                       to_row    = table.row     + table.length - 1,
                                       to_column = header.column + (cat_col.width - 1) + header.width)

    header_range <- get_excel_range(from_row  = header.row, from_column = header.column,
                                    to_row    = header.row    + (header.length - 1),
                                    to_column = header.column + (cat_col.width - 1) + header.width)

    box_range <- get_excel_range(from_row  = header.row, from_column = header.column,
                                 to_row    = header.row    + (header.length - 1),
                                 to_column = header.column + (cat_col.width - 1))

    cat_col_range <- get_excel_range(from_row  = table.row, from_column = header.column,
                                     to_row    = table.row     + (table.length - 1),
                                     to_column = header.column + (cat_col.width - 1))

    table_range <- get_excel_range(from_row    = table.row,
                                   from_column = header.column + cat_col.width,
                                   to_row      = table.row     + (table.length - 1),
                                   to_column   = header.column + (cat_col.width - 1) + header.width)

    footnote_range <- get_excel_range(from_row    = footnote.row,
                                      from_column = header.column,
                                      to_row      = footnote.row  + (footnote.length - 1),
                                      to_column   = header.column)

    # Get subheader ranges, if present
    if ("subheaders" %in% names(style)){
        subheader_range     <- list()
        pre_subheader_range <- list()
        subheader_rows      <- style[["subheader_rows"]][style[["subheader_rows"]] != 0]

        # Loop through all subheader rows and extract excel ranges
        for(row in seq_along(subheader_rows)){
            current_row <- subheader_rows[[row]]

            subheader_range[[row]] <- get_excel_range(from_row    = table.row + (current_row - 1),
                                                      from_column = header.column + cat_col.width,
                                                      to_row      = table.row + (current_row - 1),
                                                      to_column   = header.column + (cat_col.width - 1) + header.width)

            pre_subheader_range[[row]] <- get_excel_range(from_row    = table.row + (current_row - 1),
                                                          from_column = header.column,
                                                          to_row      = table.row + (current_row - 1),
                                                          to_column   = header.column + (cat_col.width - 1))
        }
    }

    # Output ranges for further use
    all    <- as.list(environment())
    ranges <- names(formals(sys.function()))

    all[setdiff(names(all), ranges)]
}


#' Get All The Table Ranges of Any Table as Excel Ranges
#'
#' @description
#' Identifies the different table ranges and returns them as ranges in Excel format
#' to be used by 'openxlsx2'.
#'
#' @param any_tab The data frame for any table.
#' @param multi_header The multi layered column header produced by any_table.
#' @param col_header_dimensions A list containing the column variable names and the
#' column header dimensions.
#' @param row_header_dimensions A list containing the row variable names and the
#' row header dimensions.
#' @param titles Titles if there are any.
#' @param footnotes Footnotes if there are any.
#' @param style A list of style elements to format the table.
#'
#' @return
#' Returns a list with table ranges.
#'
#' @noRd
get_any_tab_ranges <- function(any_tab,
                               multi_header,
                               stats_row,
                               titles     = NULL,
                               footnotes  = NULL,
                               style      = excel_output_style()){
    # Get basic table ranges
    table_ranges <- get_any_table_ranges(any_tab, multi_header, stats_row,
                                         titles, footnotes, style)

    # Get specific parts of the table
    any_col_ranges <- list()

    chunks        <- rle(stats_row)
    chunk_lengths <- chunks[["lengths"]]

    col_start <- table_ranges[["header.column"]] + table_ranges[["cat_col.width"]]

    # Get the more detailed blocks
    if (style[["header_stat_merging"]] == "block"){
        start_var <- (collapse::fncol(any_tab) - collapse::fncol(multi_header)) + 1

        # Get the root variable names to count the number of group elements
        root_names <- sub("^([^_]+_[^_]+)_.*$", "\\1", names(any_tab)[start_var:collapse::fncol(any_tab)])

        any_col_ranges[["block_lengths"]] <- rle(root_names)[["lengths"]]

        # Get the statistic symbols or texts to print
        any_col_ranges[["block_values"]] <- c()
        current_column <- 0

        for (block_length in any_col_ranges[["block_lengths"]]){
            current_column <- current_column + block_length

            any_col_ranges[["block_values"]] <- c(any_col_ranges[["block_values"]],
                                                  multi_header[collapse::fnrow(multi_header), current_column])
        }
    }

    # Get the ranges to draw the statistic block borders at. This is needed to draw
    # a vertical line on the left side of every block.
    if (style[["block_borders"]] && style[["block_border_color"]] != ""){
        if (!"block_lengths" %in% names(any_col_ranges)){
            start_var <- (collapse::fncol(any_tab) - collapse::fncol(multi_header)) + 1

            # Get the root variable names to count the number of group elements
            root_names <- sub("^([^_]+_[^_]+)_.*$", "\\1", names(any_tab)[start_var:collapse::fncol(any_tab)])

            block_lengths <- rle(root_names)[["lengths"]]
        }
        else{
            block_lengths <- any_col_ranges[["block_lengths"]]
        }

        # The border is drawn on the first column of every block and spans the
        # rows of the table body.
        any_col_ranges[["block_border_ranges"]] <- c()
        current_column <- col_start

        for (block_length in block_lengths){
            block_range <- get_excel_range(from_row    = table_ranges[["table.row"]],
                                           from_column = current_column,
                                           to_row      = table_ranges[["table.row"]] +
                                                        (table_ranges[["table.length"]] - 1),
                                           to_column   = current_column)

            if (!is.null(block_range)){
                any_col_ranges[["block_border_ranges"]] <- c(any_col_ranges[["block_border_ranges"]],
                                                             block_range)
            }

            current_column <- current_column + block_length
        }
    }

    # Get the wider blocks per statistic
    for (i in seq_along(chunk_lengths)){
        from_col <- col_start + sum(chunk_lengths[seq_len(i - 1)])
        to_col   <- col_start + sum(chunk_lengths[seq_len(i)])

        range_name <- paste0("any_col_ranges", i)

        any_col_ranges[[range_name]] <-
                get_excel_range(from_row    = table_ranges[["table.row"]],
                                from_column = from_col,
                                to_row      = table_ranges[["table.row"]] +
                                             (table_ranges[["table.length"]] - 1),
                                to_column   = to_col - 1)
    }

    # Output ranges for further use
    c(table_ranges, any_col_ranges)
}


#' Get The Ranges For Heatmap Regions
#'
#' @description
#' Splits the numeric table body into the ranges requested with the
#' heatmap_region style option. Every returned range receives its own color
#' scale in Excel.
#'
#' @param any_ranges The table ranges produced by get_any_tab_ranges.
#' @param any_tab The data frame for any table.
#' @param style A list containing the styling elements.
#'
#' @return
#' Returns a character vector of Excel ranges.
#'
#' @noRd
get_heatmap_region_ranges <- function(any_ranges, any_tab, style){
    valid_regions <- c("table", "column_block", "column", "row", "row_block")
    region        <- tolower(as.character(style[["heatmap_region"]])[1])

    if (is.na(region) || !region %in% valid_regions){
        region <- "table"
    }

    table_range  <- any_ranges[["table_range"]]
    table_length <- any_ranges[["table.length"]]
    table_width  <- any_ranges[["table.width"]]
    cat_width    <- any_ranges[["cat_col.width"]]

    # The whole table body is used as is
    if (region == "table" || length(table_range) == 0 ||
        is.null(table_length) || is.null(table_width) || is.null(cat_width) ||
        table_length == 0 || table_width <= cat_width){
        return(table_range)
    }

    # Get the bounds of the numeric table body
    from_row <- any_ranges[["table.row"]]
    to_row   <- from_row + table_length - 1
    from_col <- any_ranges[["header.column"]] + cat_width
    to_col   <- from_col + table_width - cat_width - 1

    # Subheader rows mark by-variable group breaks and are not part of the
    # actual table body, so they never receive a heatmap scale.
    subheader_rows <- as.integer(style[["subheader_rows"]])
    subheader_rows <- subheader_rows[subheader_rows >= 1 & subheader_rows <= table_length]

    # Collect the row and column bounds for every range. The actual Excel
    # ranges are created afterwards in one mapply call.
    bounds <- switch(region,
                     # Heatmap per single table column
                     "column" = {
                         columns <- seq.int(from_col, to_col)

                         list(r1 = from_row, c1 = columns, r2 = to_row, c2 = columns)
                     },
                     # Heatmap per single table row, skipping subheader rows
                     "row" = {
                         rows <- from_row + setdiff(seq_len(table_length), subheader_rows) - 1

                         list(r1 = rows, c1 = from_col, r2 = rows, c2 = to_col)
                     },
                     # Heatmap per statistic block
                     "column_block" = {
                         block_lengths <- any_ranges[["block_lengths"]]

                         if (is.null(block_lengths)){
                             data_names    <- names(any_tab)[seq.int(cat_width + 1, collapse::fncol(any_tab))]
                             root_names    <- sub("^([^_]+_[^_]+)_.*$", "\\1", data_names)
                             block_lengths <- rle(root_names)[["lengths"]]
                         }

                         c1 <- from_col + c(0, cumsum(block_lengths)[-length(block_lengths)])

                         list(r1 = from_row, c1 = c1, r2 = to_row, c2 = c1 + block_lengths - 1)
                     },
                     # Heatmap per block of the first row header variable
                     "row_block" = {
                         header_cols <- seq_len(min(cat_width, collapse::fncol(any_tab)))
                         header_cols <- header_cols[!names(any_tab)[header_cols] %in% c("row.label", "BY", "by_vars")]

                         if (length(header_cols) == 0){
                             return(table_range)
                         }

                         first_header <- as.character(any_tab[[header_cols[1]]])

                         if (length(first_header) == 0){
                             return(table_range)
                         }

                         breaks <- which(first_header[-1] != first_header[-length(first_header)]) + 1
                         starts <- sort(unique(c(1, breaks, subheader_rows, subheader_rows + 1)))
                         starts <- starts[starts >= 1 & starts <= table_length]
                         ends   <- c(starts[-1] - 1, table_length)

                         # Drop single-row segments that consist solely of a subheader row
                         keep <- !(starts == ends & starts %in% subheader_rows)

                         list(r1 = from_row + starts[keep] - 1,
                              c1 = from_col,
                              r2 = from_row + ends[keep] - 1,
                              c2 = to_col)
                     })

    # Turn all bounds into Excel ranges in one go
    as.character(unname(mapply(get_excel_range,
                               from_row    = bounds[["r1"]],
                               from_column = bounds[["c1"]],
                               to_row      = bounds[["r2"]],
                               to_column   = bounds[["c2"]],
                               SIMPLIFY    = TRUE)))
}


#' Apply Conditional Formatting Rules To Excel Ranges
#'
#' @description
#' Applies the color rules from the "conditional_formatting" style option to the
#' given Excel ranges.
#'
#' @param wb The workbook to modify.
#' @param cell_ranges One or more Excel ranges.
#' @param style A list containing the styling elements.
#'
#' @return
#' Returns the modified workbook.
#'
#' @noRd
apply_conditional_formatting <- function(wb, cell_ranges, style){
    # Named list: names are hex colors, elements are the rules for that color
    color_rules <- style[["conditional_formatting"]]
    cell_ranges <- as.character(cell_ranges)
    cell_ranges <- cell_ranges[!is.na(cell_ranges) & nzchar(cell_ranges)]

    if (is.null(color_rules) || length(color_rules) == 0 || length(cell_ranges) == 0){
        return(wb)
    }

    # Excel formulas compare text only if it is wrapped in quotes
    quote_formula_value <- function(values){
        values    <- as.character(values)
        is_number <- !is.na(suppressWarnings(as.numeric(values))) |
                     toupper(values) %in% c("TRUE", "FALSE")

        ifelse(is_number, values, paste0('"', values, '"'))
    }

    # Every range receives every color rule
    for (cell_range in cell_ranges){
        # Top left cell of the range. Every relative formula refers to it.
        top_left_cell <- strsplit(cell_range, ":")[[1]][1]

        for (color_index in seq_along(color_rules)){
            hex_color   <- names(color_rules)[color_index]
            match_rules <- color_rules[[color_index]]

            # Skip empty or missing rules
            if (is.null(match_rules) || anyNA(match_rules)){
                next
            }

            # Differential fill style for this color, registered once per workbook
            dxf_style_name <- paste0("qol_cf_", tolower(hex_color))

            if (is.null(wb$styles_mgr$dxf) || !dxf_style_name %in% wb$styles_mgr$dxf$name){
                wb$add_dxfs_style(name    = dxf_style_name,
                                  bg_fill = openxlsx2::wb_color(hex = hex_color))
            }

            # Bounds like "between:3,5" -> native between rule with two numeric bounds
            if (is.character(match_rules) && length(match_rules) == 1){
                bounds <- regmatches(match_rules, regexec("^between:\\s*(-?[0-9.]+)\\s*,\\s*(-?[0-9.]+)$",
                                                          match_rules))[[1]]
            }
            else{
                bounds <- character()
            }

            cf_spec <- NULL

            if (length(bounds) == 3){
                cf_spec <- list(type = "between", rule = as.numeric(bounds[2:3]))
            }

            # Comparison like "<=4" becomes an expression anchored to the top left cell
            else if (is.character(match_rules) && length(match_rules) == 1 &&
                     grepl("^(>=|<=|!=|==|>|<|=)", match_rules)){
                operator  <- regmatches(match_rules, regexpr("^(>=|<=|!=|==|>|<|=)", match_rules))
                comparand <- sub("^(>=|<=|!=|==|>|<|=)", "", match_rules)

                cf_spec <- list(type = "expression",
                                rule = paste0(top_left_cell, operator, quote_formula_value(comparand)))
            }
            # Exact matches: a single value or a vector of values, e.g. 3 or c(1, 3, 5)
            else{
                conditions <- paste0(top_left_cell, "=", quote_formula_value(match_rules))

                cf_spec <- list(type = "expression",
                                rule = if (length(conditions) == 1){
                                    conditions
                                }
                                else{
                                    paste0("OR(", paste(conditions, collapse = ","), ")")
                                })
            }

            wb$add_conditional_formatting(dims  = cell_range,
                                          rule  = cf_spec[["rule"]],
                                          style = dxf_style_name,
                                          type  = cf_spec[["type"]])
        }
    }

    wb
}


###############################################################################
# Header merging
###############################################################################
#' Merge Column Header Labels With The Same Name
#'
#' @description
#' If columns have the same name or if there are empty header cells, merge them
#' together to enhance the visual appeal of the table header.
#'
#' @param wb The currently processed workbook.
#' @param column_header The multi layered column header.
#' @param ranges Table ranges.
#'
#' @return
#' Returns a workbook with merged column headers.
#'
#' @noRd
handle_col_header_merge <- function(wb, column_header, ranges, style){
    # Get all values in order of appearance with their respective lengths
    row_values <- lapply(seq_len(collapse::fnrow(column_header)), function(row){
        rle(as.character(column_header[row, ]))
    })

    # Merges the statistic labels block wise. E.g. if multiple percentages are side
    # by side, then the individual percentage blocks get merged, so that one can still
    # tell them apart.
    if (style[["header_stat_merging"]] == "block"){
        row <- length(row_values)
        row_values[[row]] <- list(lengths = ranges[["block_lengths"]],
                                  values  = ranges[["block_values"]])
    }
    # No merging, every statistic is written over every column. This is identical
    # behavior in comparison to SAS.
    else if (style[["header_stat_merging"]] == "none"){
        row <- length(row_values)
        row_values[[row]] <- list(lengths = rep(1, collapse::fncol(column_header)),
                                  values  = as.character(column_header[row, ]))
    }

    # Define offsets in Excel table
    row_offset <- ranges[["header.row"]] - 1
    col_offset <- ranges[["header.column"]] + (ranges[["cat_col.width"]] - 1)

    # Loop through all rows
    number_of_rows <- length(row_values)
    merge_dims     <- character()

    for (row in seq_along(row_values)){
        current_row <- row_values[[row]]
        start_col <- 1

        # Loop through all column chunks
        for (i in seq_along(current_row[["values"]])){
            value <- current_row[["values"]][i]
            space <- current_row[["lengths"]][i]

            # If no empty value and there is an actual need for merging because more
            # than one column has the same value
            if (value != ""){
                from_row <- row
                from_col <- start_col
                to_row   <- row
                to_col   <- start_col + (space - 1)

                # Expand down if upcoming rows are empty in the same part
                if (row < number_of_rows){
                    for (next_row in (row + 1):length(row_values)){
                        slice <- as.character(column_header[next_row, from_col:to_col])

                        # If upcoming row in the same part is empty, expand cell merging
                        # further down
                        if (all(slice == "")){
                            to_row <- next_row
                        }
                        # If row part is not empty exit loop. No further expand of
                        # cell merging.
                        else{
                            break
                        }
                    }
                }

                # Merge cells
                if (from_row == to_row && from_col == to_col){
                    start_col <- start_col + space
                    next
                }

                # Collect all the dims that need to be merged in a vector
                merge_dims <- c(merge_dims, get_excel_range(from_row    = row_offset + from_row,
                                                            from_column = col_offset + from_col,
                                                            to_row      = row_offset + to_row,
                                                            to_column   = col_offset + to_col))
            }

            start_col <- start_col + max(1, space)
        }
    }

    # Merge all dims in one go
    wb$merge_cells(dims = merge_dims)

    wb
}


#' Merge Row Header Labels With The Same Name
#'
#' @description
#' If rows have the same name or if there are empty header cells, merge them
#' together to enhance the visual appeal of the table header.
#'
#' @param wb The currently processed workbook.
#' @param row_header The multi layered row header.
#' @param ranges Table ranges.
#'
#' @return
#' Returns a workbook with merged column headers.
#'
#' @noRd
handle_row_header_merge <- function(wb, row_header, ranges){
    # Make sure row_header is treated as a matrix, even though there can be only one column
    if (is.null(dim(row_header))){
        dim(row_header) <- c(length(row_header), 1)
    }

    # Get all values in order of appearance with their respective lengths (per column)
    col_values <- lapply(seq_len(collapse::fncol(row_header)), function(column){
        rle(as.character(row_header[, column]))
    })

    # Define offsets in Excel table
    row_offset <- ranges[["table.row"]] - 1
    col_offset <- ranges[["header.column"]] - 1

    # Loop through all columns
    number_of_columns <- length(col_values)
    merge_dims <- character()

    for (column in seq_along(col_values)){
        current_col <- col_values[[column]]
        start_row   <- 1

        # Loop through all row chunks
        for (i in seq_along(current_col[["values"]])){
            value <- current_col[["values"]][i]
            space <- current_col[["lengths"]][i]

            # If no empty value and there is an actual need for merging because more
            # than one column has the same value
            if (value != ""){
                from_col <- column
                from_row <- start_row
                to_col   <- column
                to_row   <- start_row + (space - 1)

                # Expand right if upcoming columns are empty in the same block
                if (column < number_of_columns){
                    for (next_column in seq.int(column + 1, number_of_columns)){
                        slice <- as.character(row_header[from_row:to_row, next_column])

                        # If upcoming column in the same part is empty, expand cell merging
                        # further right
                        if (all(slice == "")){
                            to_col <- next_column
                        }
                        # If column part is not empty exit loop. No further expand of
                        # cell merging.
                        else{
                            break
                        }
                    }
                }

                # Merge cells
                if (from_row == to_row && from_col == to_col){
                    start_row <- start_row + space
                    next
                }

                # Collect all the dims that need to be merged in a vector
                merge_dims <- c(merge_dims, get_excel_range(from_row    = row_offset + from_row,
                                                            from_column = col_offset + from_col,
                                                            to_row      = row_offset + to_row,
                                                            to_column   = col_offset + to_col))
            }

            start_row <- start_row + space
        }
    }

    # Merge all dims in one go
    wb$merge_cells(dims = merge_dims)

    wb
}


###############################################################################
# Get ranges for export with style
###############################################################################
#' Get Data Frame Ranges
#'
#' @description
#' Identifies the different table ranges of a data frame and returns them as ranges
#' in Excel format to be used by 'openxlsx2'.
#'
#' @param data_frame The data frame to get the ranges from.
#' @param titles Titles if there are any.
#' @param footnotes Footnotes if there are any.
#' @param style A list of style elements to format the table.
#'
#' @return
#' Returns a list with table ranges.
#'
#' @noRd
get_df_ranges <- function(data_frame,
                          titles     = NULL,
                          footnotes  = NULL,
                          style      = excel_output_style()){
    # Get basic table ranges
    table_ranges <- get_table_ranges(data_frame, titles, footnotes, style,
                                     cat_col.width = 0)

    # Get specific parts of mean table
    df_col_ranges <- list()
    df_col_types  <- list()

    col_start <- table_ranges[["header.column"]] - 1

    extensions <- c("sum", "pct", "group", "total", "value", "freq",
                    "g0", "mean", "median", "mode", "min", "max", "first",
                    "last", "wgt", "p", "sd", "variance", "missing")

    format_index <- 1

    for (i in seq_len(collapse::fncol(data_frame))){
        # If a variable doesn't have a statistics extension, it is likely not
        # a variable that needs a number format.
        var_end <- sub("p[0-9]+$", "p", utils::tail(strsplit(names(data_frame)[[i]], "_")[[1]], 1))

        if (!var_end %in% extensions){
            next
        }

        # Add number format
        col_to_format <- col_start + i

        range_name <- paste0("df_col_ranges", format_index)
        type_name  <- paste0("df_col_types", format_index)

        df_col_ranges[[range_name]] <-
            get_excel_range(from_row    = table_ranges[["table.row"]],
                            from_column = col_to_format,
                            to_row      = table_ranges[["table.row"]] + (table_ranges[["table.length"]] - 1),
                            to_column   = col_to_format)

        df_col_types[[type_name]] <- var_end

        format_index <- format_index + 1
    }

    table_ranges[["num_format.length"]] <- format_index - 1

    # Output ranges for further use
    c(table_ranges, df_col_ranges, df_col_types)
}


###############################################################################
# Getting table parts
###############################################################################
#' Get Different Table Parts as Excel Ranges
#'
#' @description
#' Identifies the different table parts (like titles, header, inner table cells)
#' and returns their Ranges in Excel format to be used by openxlsx2.
#'
#' @param table The data frame which holds the table information.
#' @param titles Titles if there are any.
#' @param footnotes Footnotes if there are any.
#' @param style A list of style elements to format the table.
#' @param cat_col.width The number of category (row header) columns. Defaults to 1
#' for tables produced by [frequencies()], [crosstabs()] or [any_table()]. Set to 0 when
#' exporting via [export_with_style()].
#'
#' @return
#' Returns a list with table ranges.
#'
#' @noRd
get_table_ranges <- function(table,
                             titles        = NULL,
                             footnotes     = NULL,
                             style         = excel_output_style(),
                             cat_col.width = 1){
    # If titles are provided put them in the starting row
    if (!is.null(titles) && length(titles) > 0){
        title.row     <- style[["start_row"]]
        title.column  <- style[["start_column"]]
        title.length  <- length(titles)

        header.row    <- title.row + length(titles) + 1
        header.column <- title.column
    }
    # If no titles are provided the table headers are in the starting row
    else{
        title.row     <- 0
        title.column  <- 0
        title.length  <- 0

        header.row    <- style[["start_row"]]
        header.column <- style[["start_column"]]
    }

    # Get the basic starting cells, as well as table dimensions
    header.width  <- collapse::fncol(table) - 1

    table.row     <- header.row + 1
    table.length  <- collapse::fnrow(table)
    table.width   <- collapse::fncol(table)
    table.end     <- header.column + table.width - 1

    footnote.row <- table.row + table.length + 1

    if (!is.null(footnotes) && length(footnotes) > 0){
        footnote.length <- length(footnotes)
    }
    else{
        footnote.length <- 0
    }

    # Individually compute cell ranges in Excel format
    title_range <- get_excel_range(from_row  = title.row, from_column = title.column,
                                   to_row    = title.row + (title.length - 1),
                                   to_column = title.column)

    whole_tab_range <- get_excel_range(from_row  = header.row, from_column = header.column,
                                       to_row    = header.row    + table.length,
                                       to_column = header.column + header.width)

    header_range <- get_excel_range(from_row  = header.row, from_column = header.column,
                                    to_row    = header.row,
                                    to_column = header.column + header.width)

    box_range <- get_excel_range(from_row  = header.row, from_column = header.column,
                                 to_row    = header.row,
                                 to_column = header.column)

    if (cat_col.width > 0){
        cat_col_range <- get_excel_range(from_row  = table.row, from_column = header.column,
                                         to_row    = header.row    + table.length,
                                         to_column = header.column + cat_col.width - 1)
    }
    else{
        cat_col_range <- NULL
    }

    table_range <- get_excel_range(from_row    = table.row,
                                   from_column = header.column + cat_col.width,
                                   to_row      = header.row    + table.length,
                                   to_column   = header.column + header.width)

    footnote_range <- get_excel_range(from_row    = footnote.row,
                                      from_column = header.column,
                                      to_row      = footnote.row  + (footnote.length - 1),
                                      to_column   = header.column)

    # Output ranges for further use
    all    <- as.list(environment())
    ranges <- names(formals(sys.function()))

    ranges_out <- all[setdiff(names(all), ranges)]

    ranges_out[["cat_col.width"]] <- cat_col.width

    ranges_out
}


#' Get Columns of Mean Table as Excel Ranges
#'
#' @description
#' Identifies the different table columns and returns their ranges in Excel format
#' to be used by 'openxlsx2'.
#'
#' @param mean_tab The data frame for the mean table produced by frequencies.
#' @param style A list of style elements to format the table.
#'
#' @return
#' Returns a list with table ranges.
#'
#' @noRd
get_mean_tab_ranges <- function(mean_tab,
                                style = excel_output_style()){
    # Get basic table ranges
    table_ranges <- get_table_ranges(mean_tab, style = style)

    # Get specific parts of mean table
    mean_col_ranges <- c()

    for (column in 1:6){
        mean_col_ranges <- c(mean_col_ranges,
                             get_excel_range(from_row    = table_ranges[["header.row"]] + 1,
                                             from_column = table_ranges[["header.column"]] + column,
                                             to_row      = table_ranges[["header.row"]] + table_ranges[["table.length"]],
                                             to_column   = table_ranges[["header.column"]] + column))
    }

    # Output ranges for further use
    c(table_ranges,
      mean_col_ranges = mean_col_ranges)
}


#' Get Columns of Freq Table as Excel Ranges
#'
#' @description
#' Identifies the different table columns and returns their ranges in Excel format
#' to be used by 'openxlsx2'.
#'
#' @param freq_tab The data frame for the freq table produced by frequencies.
#' @param titles Titles if there are any.
#' @param footnotes Footnotes if there are any.
#' @param style A list of style elements to format the table.
#'
#' @return
#' Returns a list with table ranges.
#'
#' @noRd
get_freq_tab_ranges <- function(freq_tab,
                                titles     = NULL,
                                footnotes  = NULL,
                                style      = excel_output_style()){
    # Get basic table ranges
    table_ranges <- get_table_ranges(freq_tab, titles, footnotes, style)

    # Get specific parts of mean table
    freq_col_ranges <- c()

    for (column in 1:6){
        freq_col_ranges <- c(freq_col_ranges,
                             get_excel_range(from_row    = table_ranges[["header.row"]] + 1,
                                             from_column = table_ranges[["header.column"]] + column,
                                             to_row      = table_ranges[["header.row"]] + table_ranges[["table.length"]],
                                             to_column   = table_ranges[["header.column"]] + column))
    }

    # Output ranges for further use
    c(table_ranges,
      freq_col_ranges = freq_col_ranges)
}

###############################################################################
# Format titles and footnotes if there are any
###############################################################################
#' Format Titles and Footnotes
#'
#' @description
#' Format titles and footnotes if there are any.
#'
#' @param wb The workbook to modify.
#' @param ranges Table ranges to format.
#' @param style A list of style elements to format the table.
#'
#' @return
#' Returns a further formatted workbook.
#'
#' @noRd
format_titles_foot_excel <- function(wb, titles, footnotes, ranges, style, output){
    # If not a styled export just print titles and footnotes as they are
    if (!output %in% c("excel", "excel_html")){
        if (length(titles) > 0){
            wb$add_data(x         = titles,
                        start_col = style[["start_column"]],
                        start_row = style[["start_row"]])
        }

        if (length(footnotes) > 0){
            wb$add_data(x         = footnotes,
                        start_col = style[["start_column"]],
                        start_row = ranges[["footnote.row"]])
        }

        return(wb)
    }

    # Otherwise apply styling
    pattern       <- "(link|cell|file):"

    title_footnote_list <- list("title" = titles, "footnote" = footnotes)

    for (type in names(title_footnote_list)){
        type_texts <- title_footnote_list[[type]]

        if (length(type_texts) == 0){
            next
        }

        links_present <- any(grepl(pattern, type_texts))

        # Apply cell styles
        full_range <- openxlsx2::dims_to_rowcol(ranges[[paste0(type, "_range")]])

        for (i in seq_along(type_texts)){
            # Get current title range
            current_row    <- as.integer(full_range[["row"]][i])
            specific_range <- openxlsx2::wb_dims(current_row,
                                                 style[["start_column"]]:ranges[["table.end"]])

            # Add general styling and merge
            wb$add_cell_style(dims       = specific_range,
                              horizontal = style[[paste0(type, "_alignment")]][i],
                              vertical   = "center",
                              wrap_text  = "1",
                              apply_font = TRUE,
                              font_id    = wb$styles_mgr$get_font_id(paste0(type, i, "_font")))

            wb$merge_cells(dims = specific_range)

            # Insert links, if present, otherwise skip this part, because the actual
            # titles are inserted afterwards in one go.
            if (!links_present){
                next
            }

            text <- type_texts[i]

            current_pos  <- openxlsx2::wb_dims(rows = current_row,
                                               cols = ranges[["header.column"]])

            # Without links just insert plain text
            if (!grepl(pattern, text)){
                wb$add_data(x = text, dims = current_pos)

                next
            }

            # If there is a hyperlink in the text, identify which of the patterns
            # was found.
            matched_pattern <- regexec(pattern, text)
            found_pattern   <- regmatches(text, matched_pattern)[[1]][2]

            # Get the link and the range
            current_link <- trimws(sub(paste0(".*", pattern), "", text))

            # Remove link from the text
            text <- sub(paste0(pattern, ".*"), "", text)

            # Add hyperlink
            if (found_pattern == "link"){
                formula <- openxlsx2::create_hyperlink(text = text, file = current_link)

                wb$add_formula(x = formula, dims = current_pos)
            }
            # Add link to cell
            else if (found_pattern == "cell"){
                # If a special keyword for the cell link was used, find the actual
                # cell to link to and replace the keyword with the cell.
                if (grepl("_title|_footnote|table_", current_link)){
                    # Remove sheet name, if present
                    keyword <- sub("^.*!", "", current_link)

                    # Map keywords to their corresponding range list names
                    target_range <- sub("first_|last_", "", keyword)
                    target_range <- sub("table_start|table_end", "table", target_range)
                    target_range <- sub("table_header", "header", target_range)
                    target_key   <- paste0(target_range, "_range")

                    # Determine which index to get from the Excel range and get
                    # the cell to link to and replace keyword with actual cell
                    if (keyword != "table_end"){
                        range_index <- ifelse(grepl("last", keyword), 2, 1)
                        target_cell <- unlist(strsplit(ranges[[target_key]], ":"))[range_index]
                    }
                    # table_end needs a special treatment so it links to the first
                    # table column instead of the last.
                    else{
                        target_cell <- gsub("^([A-Za-z]+)[0-9]+:[A-Za-z]+([0-9]+)$", "\\1\\2", ranges[[target_key]])
                    }

                    # Update link
                    current_link <- sub(keyword, target_cell, current_link)
                }

                formula <- paste0('=HYPERLINK(\"#', current_link, '\", "', text, '")')

                wb$add_formula(x = formula, dims = current_pos)
            }
            # Add file link
            else if (found_pattern == "file"){
                formula <- paste0('=HYPERLINK("[', current_link, ']", "', text, '")')

                wb$add_formula(x = formula, dims = current_pos)
            }

            # Apply hyperlink style
            wb$add_cell_style(dims       = current_pos,
                              horizontal = style[[paste0(type, "_alignment")]][i],
                              vertical   = "center",
                              wrap_text  = "1",
                              apply_font = TRUE,
                              font_id    = wb$styles_mgr$get_font_id(paste0(type, i, "_link_font")))
        }

        # Shortcut: if no links found, just add all texts at once
        if (!links_present){
            wb$add_data(x         = type_texts,
                        start_row = ranges[[paste0(type, ".row")]],
                        start_col = ranges[["header.column"]])
        }

        # Set row heights for texts if specified
        text_heights <- style[[paste0(type, "_heights")]]

        if (!is.null(text_heights)){
            number_of_rows <- length(type_texts)
            start_row      <- ranges[[paste0(type, ".row")]]
            end_row        <- start_row + number_of_rows - 1
            text_heights   <- fill_or_trim(text_heights, number_of_rows)

            wb$set_row_heights(rows    = start_row:end_row,
                               heights = text_heights)
        }
    }

    # Set border above footnotes, if present
    if (length(footnotes) > 0){
        specific_range <- openxlsx2::wb_dims(as.integer(full_range[["row"]][1]),
                                             ranges[["header.column"]])

        wb$add_border(dims = specific_range,
                      left_border = NULL, right_border = NULL, bottom_border = NULL)
    }

    wb
}

###############################################################################
# Handle style elements
###############################################################################
#' Handle Cell Styles
#'
#' @description
#' Apply cell styles to a range with all style elements in one go.
#'
#' @param wb The workbook to modify.
#' @param ranges Table ranges to format.
#' @param style A list of style elements to format the table.
#'
#' @return
#' Returns a further formatted workbook.
#'
#' @noRd
handle_cell_styles <- function(wb,
                               ranges,
                               style = excel_output_style()){
    # Apply individual styles for each table part
    for (type in c("header", "box", "cat_col", "table", "subheader")){

        # Skip table parts which have no range
        if (is.null(ranges[[paste0(type, "_range")]])){
            next
        }

        apply_font <- NULL
        font_id    <- NULL
        if (paste0(type, "_font") %in% wb$styles_mgr$font$name){
            apply_font <- TRUE
            font_id    <- wb$styles_mgr$get_font_id(paste0(type, "_font"))
        }

        apply_border <- NULL
        border_id    <- NULL
        if (paste0(type, "_borders") %in% wb$styles_mgr$border$name){
            apply_border <- TRUE
            border_id    <- wb$styles_mgr$get_border_id(paste0(type, "_borders"))
        }

        apply_fill <- NULL
        fill_id    <- NULL
        if (paste0(type, "_fill") %in% wb$styles_mgr$fill$name){
            apply_fill <- TRUE
            fill_id    <- wb$styles_mgr$get_fill_id(paste0(type, "_fill"))
        }

        # Subheader ranges are stored inside a list which has to be looped over
        if (type == "subheader"){
            for (sub_range in seq_along(ranges[["subheader_range"]])){
                wb$add_cell_style(dims         = ranges[["subheader_range"]][[sub_range]],
                                  horizontal   = style[[paste0(type, "_alignment")]],
                                  vertical     = "center",
                                  wrap_text    = style[[paste0(type, "_wrap")]],
                                  indent       = style[[paste0(type, "_indent")]],
                                  apply_font   = apply_font,
                                  font_id      = font_id,
                                  apply_border = apply_border,
                                  border_id    = border_id,
                                  apply_fill   = apply_fill,
                                  fill_id      = fill_id)
            }
        }
        # All other ranges are stored as single entries
        else{
            wb$add_cell_style(dims         = ranges[[paste0(type, "_range")]],
                              horizontal   = style[[paste0(type, "_alignment")]],
                              vertical     = "center",
                              wrap_text    = style[[paste0(type, "_wrap")]],
                              indent       = style[[paste0(type, "_indent")]],
                              apply_font   = apply_font,
                              font_id      = font_id,
                              apply_border = apply_border,
                              border_id    = border_id,
                              apply_fill   = apply_fill,
                              fill_id      = fill_id)

            # Draw the block borders on top of the already styled table cells. Every
            # other style element is taken from the table as well, only the border
            # switches to the block border style.
            if (type == "table" && "block_borders" %in% wb$styles_mgr$border$name){
                block_border_id <- wb$styles_mgr$get_border_id(paste0("block", "_borders"))

                for (block_range in ranges[["block_border_ranges"]]){
                    wb$add_cell_style(dims         = block_range,
                                      horizontal   = style[[paste0(type, "_alignment")]],
                                      vertical     = "center",
                                      wrap_text    = style[[paste0(type, "_wrap")]],
                                      indent       = style[[paste0(type, "_indent")]],
                                      apply_font   = apply_font,
                                      font_id      = font_id,
                                      apply_border = TRUE,
                                      border_id    = block_border_id,
                                      apply_fill   = apply_fill,
                                      fill_id      = fill_id)
                }
            }
        }
    }

    wb
}


#' Set Up Different Fill Styles
#'
#' @description
#' Pass fill styles for the different parts of the table into the style manager
#' to apply them more efficiently later.
#'
#' @param wb The workbook to modify.
#' @param style A list of style elements to format the table.
#'
#' @return
#' Returns a workbook with added style elements.
#'
#' @noRd
handle_fill_styles <- function(wb, style = excel_output_style()){
    # Add individual fill styles for each table part
    for (type in c("header", "subheader", "box", "cat_col", "table")){
        # With color fill
        if (style[[paste0(type, "_back_color")]] != ""){
            wb$styles_mgr$add(
                openxlsx2::create_fill(pattern_type = "solid",
                                       fg_color     = openxlsx2::wb_color(style[[paste0(type, "_back_color")]])),
                paste0(type, "_fill"))
        }
        # With transparent background
        else{
            wb$styles_mgr$add(
                openxlsx2::create_fill(pattern_type = "",
                                       fg_color     = NULL),
                paste0(type, "_fill"))
        }
    }

    wb
}


#' Set Up Different Font Styles
#'
#' @description
#' Pass font styles for the different parts of the table into the style manager
#' to apply them more efficiently later.
#'
#' @param wb The workbook to modify.
#' @param texts A list of the actual titles and footnotes.
#' @param style A list of style elements to format the table.
#'
#' @return
#' Returns a workbook with added style elements.
#'
#' @noRd
handle_font_styles <- function(wb,
                               texts = list("title" = c(), "footnote" = c()),
                               style = excel_output_style()){
    # Add individual font styles for each table part
    for (type in c("title", "footnote", "header", "subheader", "box", "cat_col", "table")){
        if (type %in% c("title", "footnote")){
            # Look up title font colors
            for (i in seq_along(texts[[type]])){
                # Normal style
                wb$styles_mgr$add(
                    openxlsx2::create_font(name  = style[["font"]],
                                           sz    = style[[paste0(type, "_font_size")]][i],
                                           color = openxlsx2::wb_color(hex = style[[paste0(type, "_font_color")]][i]),
                                           b     = style[[paste0(type, "_font_bold")]][i]),
                    paste0(type, i, "_font"))

                # Hyperlink style
                wb$styles_mgr$add(
                    openxlsx2::create_font(name  = style[["font"]],
                                           sz    = style[[paste0(type, "_font_size")]][i],
                                           color = openxlsx2::wb_color(hex = "0000FF"),
                                           u     = "single"),
                    paste0(type, i, "_link_font"))
            }
        }
        else{
            wb$styles_mgr$add(
                openxlsx2::create_font(name  = style[["font"]],
                                       sz    = style[[paste0(type, "_font_size")]],
                                       color = openxlsx2::wb_color(hex = style[[paste0(type, "_font_color")]]),
                                       b     = style[[paste0(type, "_font_bold")]]),
                paste0(type, "_font"))
        }
    }

    wb
}


#' Set Up Different Border Styles
#'
#' @description
#' Pass border styles for the different parts of the table into the style manager
#' to apply them more efficiently later.
#'
#' @param wb The workbook to modify.
#' @param style A list of style elements to format the table.
#'
#' @return
#' Returns a workbook with added style elements.
#'
#' @noRd
handle_border_styles <- function(wb, style = excel_output_style()){
    if (style[["header_borders"]]){
        wb$styles_mgr$add(
            openxlsx2::create_border(
                      bottom = "thin",
                      top    = "thin",
                      left   = "thin",
                      bottom_color = openxlsx2::wb_color(hex = style[["header_border_color"]]),
                      top_color    = openxlsx2::wb_color(hex = style[["header_border_color"]]),
                      left_color   = openxlsx2::wb_color(hex = style[["header_border_color"]])),
            "header_borders")
    }
    if (style[["subheader_borders"]]){
        wb$styles_mgr$add(
            openxlsx2::create_border(
                bottom = "thin",
                top    = "thin",
                bottom_color = openxlsx2::wb_color(hex = style[["subheader_border_color"]]),
                top_color    = openxlsx2::wb_color(hex = style[["subheader_border_color"]])),
            "subheader_borders")
    }
    if (style[["box_borders"]]){
        wb$styles_mgr$add(
            openxlsx2::create_border(
                      bottom = "thin",
                      top    = "thin",
                      right  = "thin",
                      bottom_color = openxlsx2::wb_color(hex = style[["box_border_color"]]),
                      top_color    = openxlsx2::wb_color(hex = style[["box_border_color"]]),
                      right_color  = openxlsx2::wb_color(hex = style[["box_border_color"]])),
            "box_borders")
    }
    if (style[["cat_col_borders"]]){
        wb$styles_mgr$add(
            openxlsx2::create_border(
                      top   = "thin",
                      right = "thin",
                      top_color   = openxlsx2::wb_color(hex = style[["cat_col_border_color"]]),
                      right_color = openxlsx2::wb_color(hex = style[["cat_col_border_color"]])),
            "cat_col_borders")
    }
    if (style[["table_borders"]]){
        wb$styles_mgr$add(
            openxlsx2::create_border(
                      top  = "thin",
                      left = "thin",
                      top_color  = openxlsx2::wb_color(hex = style[["table_border_color"]]),
                      left_color = openxlsx2::wb_color(hex = style[["table_border_color"]])),
            "table_borders")
    }
    if (style[["block_borders"]]){
        wb$styles_mgr$add(
            openxlsx2::create_border(
                      left = "thin",
                      left_color = openxlsx2::wb_color(hex = style[["block_border_color"]])),
            "block_borders")
    }

    wb$styles_mgr$add(
        openxlsx2::create_border(
            top  = "thin",
            top_color  = openxlsx2::wb_color(hex = style[["table_border_color"]])),
        "footnote_borders")

    wb
}

#' Set Up Different Number Format Styles
#'
#' @description
#' Pass number format styles for the different statistics into the style manager
#' to apply them more efficiently later.
#'
#' @param wb The workbook to modify.
#' @param style A list of style elements to format the table.
#'
#' @return
#' Returns a workbook with added style elements.
#'
#' @noRd
handle_number_styles <- function(wb, style = excel_output_style()){
    # Add individual font styles for each table part
    index <- 900

    for (type in c("pct", "freq", "freq.g0", "sum", "sum.wgt", "mean", "median",
                   "mode", "min", "max", "sd", "variance", "first", "last", "p",
                   "missing")){
        wb$styles_mgr$add(
            openxlsx2::create_numfmt(numFmtId   = index,
                                     formatCode = style[["number_formats"]][[paste0(type, "_excel")]]),
            paste0(type, "_numfmt"))

        index <- index + 1
    }

    wb
}


#' Reset Style Names in the Style Manager
#'
#' @description
#' Removes previously registered style names from the workbook's style manager
#' so that they can be registered again with new style definitions. This is
#' required when multiple tables are styled one after another in the same
#' workbook (e.g. in combine_into_workbook).
#'
#' @param wb The workbook to modify.
#' @param style_names Character vector of style names to remove.
#'
#' @return
#' Returns the workbook with removed style name entries.
#'
#' @noRd
reset_style_names <- function(wb, style_names){
    style_mgr <- wb$styles_mgr

    for (type in c("fill", "font", "border", "numfmt")){
        styles <- style_mgr[[type]]

        if (is.null(styles) || collapse::fnrow(styles) == 0){
            next
        }

        style_mgr[[type]] <- styles[!styles[["name"]] %in% style_names, , drop = FALSE]
    }

    wb
}


#' Set Up Styles
#'
#' @description
#' Set up all styles in the style manager to apply them more efficiently later.
#'
#' @param wb The workbook to modify.
#' @param style A list of style elements to format the table.
#'
#' @return
#' Returns a workbook with added style elements.
#'
#' @noRd
prepare_styles <- function(wb,
                           texts = list("title" = c(), "footnote" = c()),
                           style = excel_output_style(),
                           by    = NULL){

    # Adjust title and footnote vector sizes according to how many lines of text
    # there are.
    for (type in c("title", "footnote")){
        # Add by info below the texts. This is important since when using by
        # variables, then at this time they are not present here and therefore
        # no style would be prepared. The by info is only created later on.
        if (!is.null(by) && length(by) > 0){
            if (length(texts[[type]]) > 0){
                texts[[type]] <- c(texts[[type]], "", "placeholder")
            }
            # Add placeholder when no titles are present but by variable was set
            else{
                texts[[type]] <- "placeholder"
            }
        }

        type_length <- length(texts[[type]])

        if (type_length > 0){
            style[[paste0(type, "_font_color")]] <- fill_or_trim(style[[paste0(type, "_font_color")]], type_length)
            style[[paste0(type, "_font_size")]]  <- fill_or_trim(style[[paste0(type, "_font_size")]],  type_length)
            style[[paste0(type, "_font_bold")]]  <- fill_or_trim(style[[paste0(type, "_font_bold")]],  type_length)
            style[[paste0(type, "_alignment")]]  <- fill_or_trim(style[[paste0(type, "_alignment")]],  type_length)
        }
    }

    # Reset all style names that are registered below. Without this, when multiple
    # tables are styled in the same workbook (e.g. in combine_into_workbook), the
    # style names would resolve to the first registered styles and later tables
    # would keep the colors of the first table.
    title_count    <- length(texts[["title"]])
    footnote_count <- length(texts[["footnote"]])

    style_names <- c(
        paste0(c("header", "subheader", "box", "cat_col", "table"), "_fill"),
        paste0(c("header", "subheader", "box", "cat_col", "table"), "_font"),
        c("header_borders", "subheader_borders", "box_borders", "cat_col_borders",
          "table_borders", "block_borders", "footnote_borders"),
        paste0(c("pct", "freq", "freq.g0", "sum", "sum.wgt", "mean", "median",
                 "mode", "min", "max", "sd", "variance", "first", "last", "p",
                 "missing"), "_numfmt"),
        paste0("title",    seq_len(title_count),    "_font"),
        paste0("title",    seq_len(title_count),    "_link_font"),
        paste0("footnote", seq_len(footnote_count), "_font"),
        paste0("footnote", seq_len(footnote_count), "_link_font"))

    wb <- wb |> reset_style_names(style_names)

    # Return workbook and adjusted style options
    list(wb |>
            handle_fill_styles(style) |>
            handle_font_styles(texts, style) |>
            handle_border_styles(style) |>
            handle_number_styles(style),
         style)
}

###############################################################################
# Handle cell dimensions
###############################################################################
#' Handle Column Widths and Row Heights
#'
#' @description
#' Handle column width and row heights depending on specified options.
#'
#' @param wb The workbook to modify.
#' @param ranges Table ranges to format.
#' @param number_of_columns The number of columns that should be formatted.
#' @param number_of_rows The number of rows that should be formatted.
#' @param style A list of style elements to format the table.
#'
#' @return
#' Returns a further formatted workbook.
#'
#' @noRd
handle_col_row_dimensions <- function(wb,
                                      ranges,
                                      number_of_columns,
                                      number_of_rows,
                                      style = .qol_options[["excel_style"]]){
    column_widths <- style[["column_widths"]]
    start_column  <- 1
    end_column    <- style[["start_column"]] + (number_of_columns - 1)

    # If specific column widths are specified
    if (length(column_widths) > 1){
        column_widths <- fill_or_trim(column_widths,
                                      end_column)
    }
    # If only one column width is specified
    else if (column_widths != "auto"){
        column_widths <- fill_or_trim(column_widths,
                                      end_column)
    }
    # On auto format only row header columns. On large workbooks this
    # is very slow so only make sure the text in front are readable. Plain data
    # frames have no row header columns, so all columns are sized instead.
    else{
        start_column <- ranges[["header.column"]]

        if (ranges[["cat_col.width"]] > 0){
            end_column <- ranges[["header.column"]] + (ranges[["cat_col.width"]] - 1)
        }
    }

    row_heights <- style[["row_heights"]]
    start_row   <- 1
    end_row     <- number_of_rows - 1

    # If specific column widths are specified
    if (length(row_heights) > 1){
        row_heights <- fill_or_trim(row_heights,
                                    end_row)
    }
    # If only one row height is specified
    else if (row_heights != "auto"){
        row_heights <- fill_or_trim(row_heights,
                                    end_row)
    }
    else{
        row_heights <- NULL
    }

    wb$set_col_widths(cols   = start_column:end_column,
                      widths = column_widths)
    wb$set_row_heights(rows    = start_row:end_row,
                       heights = row_heights)

    wb
}


#' Handle Automatic Dimensions
#'
#' @description
#' Handle column width and row heights if they should be automatically adjusted.
#'
#' @param wb The workbook to modify.
#' @param ranges Table ranges to format.
#' @param style A list of style elements to format the table.
#'
#' @return
#' Returns a further formatted workbook.
#'
#' @noRd
handle_auto_dimensions <- function(wb,
                                   ranges,
                                   style = .qol_options[["excel_style"]]){
    # If autofit columns is selected, set a manual size after the first table
    # column which is sufficient in most cases. The integrated autofit often
    # gives to narrow columns.
    column_width <- style[["column_widths"]]

    if (length(column_width) == 1){
        if (column_width == "auto"){
            start_col <- style[["start_column"]] + 1

            wb$set_col_widths(cols   = start_col:ranges[["table.end"]],
                              widths = 10)
        }
    }

    # If autofit heights is selected, set a manual size for the table header,
    # since this is the only row to safely say that it has multi row text.
    # There is no good solution to handle the other row. One could only make
    # a vague guess because the actual space each individual font takes at different
    # sizes is unclear. For now the user has to handle multi row texts manually.
    row_heights <- style[["row_heights"]]

    if (length(row_heights) == 1){
        if (row_heights == "auto"){
            wb$set_row_heights(rows    = ranges[["header.row"]],
                               heights = 30)
        }
    }

    wb
}


#' Handle Automatic Dimensions For Any_Table
#'
#' @description
#' Handle column width and row heights if they should be automatically adjusted in
#' an any_table.
#'
#' @param wb The workbook to modify.
#' @param ranges Table ranges to format.
#' @param style A list of style elements to format the table.
#'
#' @return
#' Returns a further formatted workbook.
#'
#' @noRd
handle_any_auto_dimensions <- function(wb,
                                       ranges,
                                       style = .qol_options[["excel_style"]]){
    # If autofit columns is selected, set a manual size after the table row header
    # columns which is sufficient in most cases. The integrated autofit often
    # gives to narrow columns.
    column_width <- style[["column_widths"]]

    if (length(column_width) == 1){
        if (column_width == "auto"){
            start_col <- style[["start_column"]] + ranges[["cat_col.width"]]

            wb$set_col_widths(cols   = start_col:ranges[["table.end"]],
                              widths = 9)
        }
    }

    wb
}


#' Handle Header and Table Heights
#'
#' @description
#' Handle header and table row heights if they should be adjusted individually.
#'
#' @param wb The workbook to modify.
#' @param ranges Table ranges to format.
#' @param style A list of style elements to format the table.
#'
#' @return
#' Returns a further formatted workbook.
#'
#' @noRd
handle_header_table_dim <- function(wb,
                                    ranges,
                                    style = .qol_options[["excel_style"]]){
    # Set row heights for header if specified
    header_heights <- style[["header_heights"]]

    if (!is.null(header_heights)){
        number_of_rows <- max(ranges[["header.length"]], 1)
        start_row      <- ranges[["header.row"]]
        end_row        <- start_row + max((number_of_rows - 1), 0)

        header_heights <- fill_or_trim(header_heights,
                                       number_of_rows)

        wb$set_row_heights(rows    = start_row:end_row,
                           heights = header_heights)
    }

    # Set row heights for table if specified
    table_heights <- style[["table_heights"]]

    if (!is.null(table_heights)){
        number_of_rows <- ranges[["table.length"]]
        start_row      <- ranges[["table.row"]]
        end_row        <- start_row + (number_of_rows - 1)

        table_heights <- fill_or_trim(table_heights,
                                      number_of_rows)

        wb$set_row_heights(rows    = start_row:end_row,
                           heights = table_heights)
    }

    wb
}


#' Adjust Format Vector to Needed Length
#'
#' @description
#' Either fill up or trim down the provided format vector to the needed number
#' of columns/rows which have to be formatted.
#'
#' @param format_vector Format vector to be adjusted.
#' @param number_to_format Needed length to be adjusted.
#'
#' @return
#' Returns an adjusted format vector.
#'
#' @noRd
fill_or_trim <- function(format_vector,
                         number_to_format){
    # If length of provided vector is lesser than there are places to format
    if (length(format_vector) < number_to_format){
        # Repeat the last vector element until the number to format is reached
        format_vector <- c(format_vector,
                           rep(utils::tail(format_vector, 1),
                               number_to_format - length(format_vector)))
    }
    # If length of provided vector is equal or greater than there are places to format
    else{
        # Cut elements down to number of places to format
        format_vector <- utils::head(format_vector, number_to_format)
    }

    format_vector
}


#' Split Up 'Excel' Ranges
#'
#' @description
#' Split up a range into individual column ranges.
#'
#' @param range Range to be split up.
#'
#' @return
#' Returns vector of column ranges.
#'
#' @noRd
split_up_ranges <- function(range){
    # Extract the row numbers from range
    rows <- unlist(regmatches(range, gregexpr("[0-9]+", range)))

    start_row <- rows[1]
    end_row   <- rows[2]

    # Extract the column letters from range
    columns <- unlist(regmatches(range, gregexpr("[A-Z]+", range)))

    # Build a sequence of letters for the provided range
    column_numbers  <- openxlsx2::col2int(paste(columns[1], columns[2], sep = ":"))
    column_sequence <- openxlsx2::int2col(column_numbers)

    # Combine everything back together to individual columns
    paste0(column_sequence, start_row, ":", column_sequence, end_row)
}

###############################################################################
# Style options
###############################################################################
#' Style for 'Excel' Table Outputs
#'
#' @description
#' Set different options which define the visual output of 'Excel' tables produced
#' by [frequencies()], [crosstabs()] and [any_table()].
#'
#' @param save_path If NULL, opens the output as temporary file. Otherwise specify an output path.
#' @param file If NULL, opens the output as temporary file. Otherwise specify a filename with extension.
#' @param sheet_name Name of the sheet inside the workbook to which the output shall be written.
#' If multiple outputs are produced in one go, the sheet name additionally receives a running number.
#' @param font Set the font to be used for the entire output.
#' @param column_widths Specify whether column widths should be set automatically and individually or
#' if a numeric vector is passed each column width can be specified manually. If a table has more
#' columns than column widths are provided, the last given column width will be repeated until the
#' end of the table.
#' @param row_heights Specify whether row heights should be set automatically and individually or
#' if a numeric vector is passed each row height can be specified manually. If a table has more
#' rows than row heights are provided, the last given row height will be repeated until the
#' end of the table.
#' @param title_heights Set individual row heights for the titles only.
#' @param header_heights Set individual row heights for the table header only.
#' @param subheader_heights Set individual row heights for the table subheader only.
#' @param table_heights Set individual row heights for the table body only.
#' @param footnote_heights Set individual row heights for the footnotes only.
#' @param start_row The row in which the table starts.
#' @param start_column The column in which the table starts.
#' @param freeze_col_header Whether to freeze the column header so that it is always visible
#' while scrolling down the document.
#' @param freeze_row_header Whether to freeze the row header so that it is always visible
#' while scrolling sideways in the document.
#' @param filters Whether to set filters in the column header, when exporting a data frame.
#' @param grid_lines Whether to show grid lines or not.
#' @param by_as_subheaders Whether to format by variables as subheaders in one table instead
#' of single tables on multiple sheets.
#' @param background_color Background cell color for any cell which isn't covered by the other
#' background color options. Use "" for no color.
#' @param header_back_color Background cell color of the table header.
#' @param header_font_color Font color of the table header.
#' @param header_font_size Font size of the table header.
#' @param header_font_bold Whether to print the table header in bold letters.
#' @param header_alignment Set the text alignment of the table header.
#' @param header_stat_merging Set how far the statistics row is merged. Allowed are "all",
#' "block" (default), "none".
#' @param header_wrap Whether to wrap the texts in the table header.
#' @param header_indent Indentation level of the table header.
#' @param header_borders Whether to draw borders around the table header cells.
#' @param header_border_color Borders colors of the table header cells.
#' @param subheader_back_color Background cell color of the table subheader.
#' @param subheader_font_color Font color of the table subheader.
#' @param subheader_font_size Font size of the table subheader.
#' @param subheader_font_bold Whether to print the table subheader in bold letters.
#' @param subheader_alignment Set the text alignment of the table subheader.
#' @param subheader_wrap Whether to wrap the texts in the table subheader.
#' @param subheader_indent Indentation level of the table subheader.
#' @param subheader_borders Whether to draw borders around the table subheader cells.
#' @param subheader_border_color Borders colors of the table subheader cells.
#' @param cat_col_back_color Background cell color of the category columns inside the table.
#' @param cat_col_font_color Font color of the category columns inside the table.
#' @param cat_col_font_size Font size of the category columns inside the table.
#' @param cat_col_font_bold Whether to print the category columns inside the table in bold letters.
#' @param cat_col_alignment Set the text alignment of the category columns inside the table.
#' @param cat_col_wrap Whether to wrap the texts in the category columns inside the table.
#' @param cat_col_indent Indentation level of the category columns inside the table.
#' @param cat_col_borders Whether to draw borders around the category columns inside the table.
#' @param cat_col_border_color Borders colors of the category columns inside the table.
#' @param table_back_color Background color of the inner table cells.
#' @param table_font_color Font color of the inner table cells.
#' @param table_font_size Font size of the inner table cells.
#' @param table_font_bold Whether to print the inner table cells in bold numbers
#' @param table_alignment Set the text alignment of the inner table cells.
#' @param table_indent Indentation level of the inner table cells.
#' @param table_borders Whether to draw borders around the inner table cells.
#' @param table_border_color Borders colors of the inner table cells.
#' @param block_borders Whether to draw a vertical line on the side of each statistic block.
#' @param block_border_color Border color of the statistic block borders.
#' @param as_heatmap Whether to lay a conditional formatting over the values.
#' @param heatmap_region The region in which the heatmap values are scaled independently.
#' One of "table" (the whole table body), "column_block" (each value variable and
#' statistic block), "column" (each table column), "row" (each table row) or
#' "row_block" (each block of the first row variable).
#' @param heatmap_low_color The color for lower values in the conditional formatting.
#' @param heatmap_middle_color The color for middle values in the conditional formatting.
#' @param heatmap_high_color The color for high values in the conditional formatting.
#' @param conditional_formatting NULL by default. Pass a named list where the names
#' are 6 character hex color codes without "#" and the elements are the rules which
#' cells should receive that background color. Rules can be single values, vectors of
#' values, comparisons like "<=3" or bounds like "between:3,5".
#' The rules are applied to the same regions as the heatmap. See the
#' "Conditional formatting" section below for examples.
#' @param box_back_color Background color of the left box in table header.
#' @param box_font_color Font color of the left box in table header.
#' @param box_font_size Font size of the left box in table header.
#' @param box_font_bold Whether to print the left box in table header in bold letters.
#' @param box_alignment Set the text alignment of the left box in table header.
#' @param box_wrap Whether to wrap the texts in the left box in table header.
#' @param box_indent Indentation level of the left box in table header.
#' @param box_borders Whether to draw borders around the left box in table header.
#' @param box_border_color Borders colors of the left box in table header.
#' @param number_formats Put in a list of number formats which should be assigned to
#' the different stats. Number formats can be created with [number_format_style()].
#' @param title_font_color Font color of the titles.
#' @param title_font_size Font size of the tables titles.
#' @param title_font_bold Whether to print the tables titles in bold letters.
#' @param title_alignment Set the text alignment of the titles.
#' @param footnote_font_color Font color of the footnotes
#' @param footnote_font_size Font size of the tables footnotes
#' @param footnote_font_bold Whether to print the tables footnotes in bold letters.
#' @param footnote_alignment Set the text alignment of the footnotes.
#' @param na_symbol Define the symbol that should be used for NA values.
#' @param toc_background_color Table of contents background cell color for any cell
#' which isn't covered by the inner background color. Use "" for no color.
#' @param toc_inner_back_color Table of contents inner background color. Use "" for no color.
#' @param toc_border_color Table of contents color for all borders.
#' @param toc_header_font_color Table of contents font color of the main header.
#' @param toc_header_font_size Table of contents font size of the main header.
#' @param toc_header_font_bold Whether to print the table of contents main header
#' in bold letters.
#' @param toc_header_alignment Set the text alignment of the table of contents main header.
#' @param toc_subheader_font_color Table of contents font color of the subheader.
#' Input a single color to apply to all subheaders, or a vector of colors to apply
#' a different color to each subheader.
#' @param toc_subheader_font_size Table of contents font size of the subheader.
#' @param toc_subheader_font_bold Whether to print the table of contents
#' @param toc_subheader_alignment Set the text alignment of the table of contents
#' @param toc_other_font_color Table of contents font color of all other texts.
#' @param toc_other_font_size Table of contents font size of all other texts.
#' @param toc_other_font_bold Whether to print the table of contents
#' @param toc_other_alignment Set the text alignment of all other table of contents texts.
#' @param toc_link_alignment Set the text alignment of the table of contents shet links.
#'
#' @details
#' [excel_output_style()] is based on the Output Delivery System (ODS) in 'SAS',
#' which provides efficient and readable ways to set up different table styles.
#'
#' With the output style you have full control over the table design. There is no
#' need to think about calculating the right place to input a background color or a
#' border of a certain type and how to do this in a loop for multiple cells. Just
#' input colors, borders, font styles, etc. for the different table parts and everything
#' else is handled by the functions capable of using styles.
#'
#' The concept basically is: design over complex calculations.
#'
#' @section Conditional formatting:
#' With `conditional_formatting` you can color individual values or groups of
#' values inside the table body. Pass a named list whose names are 6 character
#' hex color codes without "#". The rules apply to the same regions as the
#' heatmap (`heatmap_region`), and they take precedence over a heatmap color
#' scale when both are active.
#'
#' Supported rules:
#' * A single number or text: colors cells equal to that value (e.g. `3` or `"yes"`).
#' * A vector of numbers or texts: colors all of these values (e.g. `c(1, 3, 5)`
#'   or `c("yes", "maybe")`).
#' * A comparison rule: `"<=3"`, `">=10"`, `"<5"`, `">2"`, `"=yes"`, `"!=no"`.
#' * Values between two bounds: `"between:3,5"`.
#'
#' ```r
#' excel_style <- excel_output_style(
#'     conditional_formatting = list(
#'         "FF0000" = "<=3",               # color values <= 3 red
#'         "FFFF00" = 5,                   # color the value 5 yellow
#'         "00FF00" = "between:4,6",       # color values between 4 and 6 green
#'         "0000FF" = c(1, 8, 10),         # color these values blue
#'         "FF00FF" = c("yes", "maybe")    # color these texts magenta
#'     )
#' )
#' ```
#'
#' @return
#' Returns a list of named style options.
#'
#' @seealso
#' Creating a custom table style: [modify_output_style()],
#' [number_format_style()], [modify_number_formats()].
#'
#' Global style options: [set_style_options()], [set_labels()].
#'
#' Functions that can handle styles: [frequencies()], [crosstabs()], [any_table()],
#' [export_with_style()]
#'
#' @examples
#' # For default values
#' excel_style <- excel_output_style()
#'
#' # Set specific options, the rest will be set to default values
#' excel_style <- excel_output_style(font       = "Calibri",
#'                                   sheet_name = "My_Output")
#'
#' # For cells with no background color pass an empty string
#' excel_style <- excel_output_style(table_back_color = "")
#'
#' @export
excel_output_style <- function(save_path                = NULL,
                               file                     = NULL,
                               sheet_name               = "Table",
                               font                     = "Arial",
                               column_widths            = "auto",
                               row_heights              = "auto",
                               title_heights            = NULL,
                               header_heights           = NULL,
                               subheader_heights        = NULL,
                               table_heights            = NULL,
                               footnote_heights         = NULL,
                               start_row                = 2,
                               start_column             = 2,
                               freeze_col_header        = FALSE,
                               freeze_row_header        = FALSE,
                               filters                  = TRUE,
                               grid_lines               = TRUE,
                               by_as_subheaders         = FALSE,
                               background_color         = "FFFFFF",
                               header_back_color        = "FFFFFF",
                               header_font_color        = "000000",
                               header_font_size         = 9,
                               header_font_bold         = TRUE,
                               header_alignment         = "center",
                               header_stat_merging      = "block",
                               header_wrap              = "1",
                               header_indent            = 0,
                               header_borders           = TRUE,
                               header_border_color      = "000000",
                               subheader_back_color     = "FFFFFF",
                               subheader_font_color     = "000000",
                               subheader_font_size      = 9,
                               subheader_font_bold      = TRUE,
                               subheader_alignment      = "center",
                               subheader_wrap           = "1",
                               subheader_indent         = 0,
                               subheader_borders        = TRUE,
                               subheader_border_color   = "000000",
                               cat_col_back_color       = "FFFFFF",
                               cat_col_font_color       = "000000",
                               cat_col_font_size        = 9,
                               cat_col_font_bold        = FALSE,
                               cat_col_alignment        = "left",
                               cat_col_wrap             = "1",
                               cat_col_indent           = 1,
                               cat_col_borders          = TRUE,
                               cat_col_border_color     = "000000",
                               table_back_color         = "FFFFFF",
                               table_font_color         = "000000",
                               table_font_size          = 9,
                               table_font_bold          = FALSE,
                               table_alignment          = "right",
                               table_indent             = 1,
                               table_borders            = FALSE,
                               table_border_color       = "000000",
                               block_borders            = FALSE,
                               block_border_color       = "000000",
                               as_heatmap               = FALSE,
                               heatmap_region           = "table",
                               heatmap_low_color        = "F8696B",
                               heatmap_middle_color     = "FFFFFF",
                               heatmap_high_color       = "63BE7B",
                               conditional_formatting   = NULL,
                               box_back_color           = "FFFFFF",
                               box_font_color           = "000000",
                               box_font_size            = 9,
                               box_font_bold            = TRUE,
                               box_alignment            = "center",
                               box_wrap                 = "1",
                               box_indent               = 0,
                               box_borders              = TRUE,
                               box_border_color         = "000000",
                               number_formats           = number_format_style(),
                               title_font_color         = "000000",
                               title_font_size          = 9,
                               title_font_bold          = TRUE,
                               title_alignment          = "left",
                               footnote_font_color      = "000000",
                               footnote_font_size       = 8,
                               footnote_font_bold       = FALSE,
                               footnote_alignment       = "left",
                               na_symbol                = ".",
                               toc_background_color     = "FFFFFF",
                               toc_inner_back_color     = "FFFFFF",
                               toc_border_color         = "000000",
                               toc_header_font_color    = "000000",
                               toc_header_font_size     = 9,
                               toc_header_font_bold     = TRUE,
                               toc_header_alignment     = "left",
                               toc_subheader_font_color = "000000",
                               toc_subheader_font_size  = 9,
                               toc_subheader_font_bold  = TRUE,
                               toc_subheader_alignment  = "left",
                               toc_other_font_color     = "000000",
                               toc_other_font_size      = 9,
                               toc_other_font_bold      = FALSE,
                               toc_other_alignment      = "left",
                               toc_link_alignment       = "left"){

    as.list(environment())
}


#' Modify Style for 'Excel' Table Outputs
#'
#' @description
#' Modify a previously created style with [excel_output_style()].
#'
#' @param style_to_modify A pre created style where only certain elements should be
#' modified while the rest is kept as is.
#' @param ... Pass in names and corresponding new values for existing style elements.
#'
#' @details
#' [modify_output_style()] is based on the Output Delivery System (ODS) in 'SAS',
#' which provides efficient and readable ways to set up different table styles.
#'
#' With the output style you have full control over the table design. There is no
#' need to think about calculating the right place to input a background color or a
#' border of a certain type and how to do this in a loop for multiple cells. Just
#' input colors, borders, font styles, etc. for the different table parts and everything
#' else is handled by the functions capable of using styles.
#'
#' The concept basically is: design over complex calculations.
#'
#' @return
#' Returns a modified list of named style options.
#'
#' @seealso
#' Creating a custom table style: [excel_output_style()],
#' [number_format_style()], [modify_number_formats()].
#'
#' Global style options: [set_style_options()], [set_labels()].
#'
#' Functions that can handle styles: [frequencies()], [crosstabs()], [any_table()],
#' [export_with_style()]
#'
#' @examples
#' # For default values
#' excel_style <- excel_output_style()
#'
#' # Set specific options, the rest will be kept as is
#' excel_style <- excel_style |> modify_output_style(sheet_name      = "Sheet",
#'                                                   title_font_bold = FALSE)
#'
#' # For cells with no background color pass an empty string
#' excel_style <- excel_style |> modify_output_style(table_back_color = "")
#'
#' @export
modify_output_style <- function(style_to_modify, ...){
    style_elements <- list(...)

    # Loop through all elements to modify and if exists then set new value
    for (element in seq_along(style_elements)){
        name <- names(style_elements)[element]

        if (!name %in% names(style_to_modify)){
            print_message("WARNING", "Style element '[name]' is invalid and will be omitted.", name = name)
            next
        }

        style_to_modify[[name]] <- style_elements[[element]]
    }

    style_to_modify
}


###############################################################################
# Number formats for any_table
###############################################################################
#' Number Formats
#'
#' @description
#' Set individual number formats for the different statistics in tables produced
#' with [any_table()] and [export_with_style()].
#'
#' @param pct_excel Number format for percentage applied in Excel workbook.
#' @param freq_excel Number format for frequency applied in Excel workbook.
#' @param freq.g0_excel Number format for frequency greater zero applied in Excel workbook.
#' @param sum_excel Number format for sum applied in Excel workbook.
#' @param sum.wgt_excel Number format for sum of weights applied in Excel workbook.
#' @param mean_excel Number format for mean applied in Excel workbook.
#' @param median_excel Number format for median applied in Excel workbook.
#' @param mode_excel Number format for mode applied in Excel workbook.
#' @param min_excel Number format for min applied in Excel workbook.
#' @param max_excel Number format for max applied in Excel workbook.
#' @param sd_excel Number format for sd applied in Excel workbook.
#' @param variance_excel Number format for variance applied in Excel workbook.
#' @param first_excel Number format for first applied in Excel workbook.
#' @param last_excel Number format for last applied in Excel workbook.
#' @param missing_excel Number format for missing applied in Excel workbook.
#' @param p_excel Number format for percentile applied in Excel workbook.
#' @param pct_decimals Number of decimals for percentage.
#' @param freq_decimals Number of decimals for frequency.
#' @param freq.g0_decimals Number of decimals for frequency greater zero.
#' @param sum_decimals Number of decimals for sum.
#' @param sum.wgt_decimals Number of decimals for sum of weights.
#' @param mean_decimals Number of decimals for mean.
#' @param median_decimals Number of decimals for median.
#' @param mode_decimals Number of decimals for mode.
#' @param min_decimals Number of decimals for min.
#' @param max_decimals Number of decimals for max.
#' @param sd_decimals Number of decimals for sd.
#' @param variance_decimals Number of decimals for variance.
#' @param first_decimals Number of decimals for first.
#' @param last_decimals Number of decimals for last.
#' @param missing_decimals Number of decimals for missing.
#' @param p_decimals Number of decimals for percentile.
#'
#' @details
#' [number_format_style()] is based on 'SAS' number formats and the Output Delivery
#' System (ODS), which provides efficient and readable ways to set up different table
#' styles.
#'
#' With the number format style you have full control over formatting numbers according
#' to the different statistics. There is no need to think about calculating the right
#' place to input the number formats and how to do this in a loop for multiple cells.
#' Just input the different number formats and decimals for the different statistics
#' and everything else is handled by the functions capable of using number styles.
#'
#' The concept basically is: design over complex calculations.
#'
#' @return
#' Returns a list of named number format options.
#'
#' @seealso
#' Creating a custom table style: [excel_output_style()], [modify_output_style()],
#' [modify_number_formats()].
#'
#' Global style options: [set_style_options()], [set_labels()].
#'
#' Functions that can handle styles: [frequencies()], [crosstabs()], [any_table()],
#' [export_with_style()]
#'
#' @examples
#' # For default values
#' format_list <- number_format_style()
#'
#' # Set specific options, the rest will be set to default values
#' format_list <- number_format_style(pct_excel    = "0.00000000",
#'                                    pct_decimals = 8)
#'
#' # IMPORTANT: Don't forget to add individual formats to an excel style, otherwise
#' # they won't come into affect.
#' excel_style <- excel_output_style(number_formats = format_list)
#'
#' @export
number_format_style <- function(pct_excel         = "0.0",
                                freq_excel        = "#,###,##0",
                                freq.g0_excel     = "#,###,##0",
                                sum_excel         = "#,###,##0",
                                sum.wgt_excel     = "#,###,##0",
                                mean_excel        = "#,###,##0",
                                median_excel      = "#,###,##0",
                                mode_excel        = "#,###,##0",
                                min_excel         = "#,###,##0",
                                max_excel         = "#,###,##0",
                                sd_excel          = "#,###,##0.000",
                                variance_excel    = "#,###,##0.000",
                                first_excel       = "#,###,##0",
                                last_excel        = "#,###,##0",
                                p_excel           = "#,###,##0",
                                missing_excel     = "#,###,##0",
                                pct_decimals      = 1,
                                freq_decimals     = 0,
                                freq.g0_decimals  = 0,
                                sum_decimals      = 3,
                                sum.wgt_decimals  = 3,
                                mean_decimals     = 2,
                                median_decimals   = 2,
                                mode_decimals     = 2,
                                min_decimals      = 2,
                                max_decimals      = 2,
                                sd_decimals       = 3,
                                variance_decimals = 3,
                                first_decimals    = 0,
                                last_decimals     = 0,
                                p_decimals        = 2,
                                missing_decimals  = 0){

    as.list(environment())
}


#' Modify Number Formats Used by [any_table()]
#'
#' @description
#' Modify previously created number formats with [number_format_style()].
#'
#' @param formats_to_modify Pre created number formats where only certain elements
#' should be modified while the rest is kept as is.
#' @param ... Pass in names and corresponding new values for existing number formats.
#'
#' @details
#' [modify_number_formats()] is based on 'SAS' number formats and the Output Delivery
#' System (ODS), which provides efficient and readable ways to set up different table
#' styles.
#'
#' With the number format style you have full control over formatting numbers according
#' to the different statistics. There is no need to think about calculating the right
#' place to input the number formats and how to do this in a loop for multiple cells.
#' Just input the different number formats and decimals for the different statistics
#' and everything else is handled by the functions capable of using number styles.
#'
#' The concept basically is: design over complex calculations.
#'
#' @return
#' Returns a modified list of number format options.
#'
#' @seealso
#' Creating a custom table style: [excel_output_style()], [modify_output_style()],
#' [number_format_style()].
#'
#' Global style options: [set_style_options()], [set_labels()].
#'
#' Functions that can handle styles: [frequencies()], [crosstabs()], [any_table()],
#' [export_with_style()].
#'
#' @examples
#' # For default values
#' format_list <- number_format_style(pct_excel    = "0.00000000",
#'                                    pct_decimals = 8)
#'
#' # Set specific options, the rest will be kept as is
#' format_list <- format_list |> modify_number_formats(sum_excel = "#,###,##0.000")
#'
#' # IMPORTANT: Don't forget to add individual formats to an excel style, otherwise
#' # they won't come into affect.
#' excel_style <- excel_output_style(number_formats = format_list)
#'
#' @export
modify_number_formats <- function(formats_to_modify, ...){
    format_elements <- list(...)

    # Loop through all elements to modify and if exists then set new value
    for (element in seq_along(format_elements)){
        name <- names(format_elements)[element]

        if (!name %in% names(formats_to_modify)){
            print_message("WARNING", "Number format '[name]' is invalid and will be omitted.", name = name)
            next
        }

        formats_to_modify[[name]] <- format_elements[[element]]
    }

    formats_to_modify
}


#' Create Table Of Contents For 'Excel' Workbooks
#'
#' @description
#' Creates a table of contents sheet with custom style based on the provided 'Excel'
#' workbook.
#'
#' @param wb Workbook which receives the table of contents sheet.
#' @param style A list of options can be passed to control the appearance of the
#' table of contents. Styles can be created with [excel_output_style()].
#' @param toc_header The main header.
#' @param toc_sheet_name The table of contents sheet name.
#' @param titles Input a vector of custom titles displayed along the sheet names.
#' @param subheaders A list of custom subheaders. The entry names are the actual
#' subheaders to be displayed, while the values are the sheet names at which the
#' subheaders start.
#' @param subheader_colors Subheader background colors. These colors will also be used
#' to color the tabs, if the option is activated.
#' @param subheader_underline FALSE by default. If TRUE underlines the subheaders.
#' @param colored_tabs FALSE by default. If TRUE colors the tabs according to the
#' subheader colors.
#' @param print TRUE by default. If TRUE prints the output, if FALSE doesn't print
#' anything. Can be used if one only wants to catch the combined workbook.
#'
#' @return
#' Returns a modified 'Excel' workbook with table of contents sheet.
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
#' Creating formats: [discrete_format()] and [interval_format()].
#'
#' Functions that can handle formats and styles: [frequencies()], [crosstabs()].
#'
#' Additional functions that can handle styles: [export_with_style()]
#'
#' Additional functions that can handle formats: [summarise_plus()], [recode.()],
#' [recode_multi()], [transpose_plus()], [sort_plus()]
#'
#' @examples
#' # Example data frame
#' my_data <- dummy_data(10)
#'
#' # First we create a workbook to play around with
#' # print = FALSE and output = "excel_nostyle".
#' # This skips the styling and output part, so that the function runs faster.
#' set_print(FALSE)
#' set_output("excel_nostyle")
#'
#' set_style_options(sheet_name = "sheet1")
#' tab1 <- my_data |> export_with_style()
#'
#' set_style_options(sheet_name = "sheet2")
#' tab2 <- my_data |> export_with_style()
#'
#' set_style_options(sheet_name = "sheet3")
#' tab3 <- my_data |> export_with_style()
#'
#' set_style_options(sheet_name = "sheet4")
#' tab4 <- my_data |> export_with_style()
#'
#' set_style_options(sheet_name = "sheet5")
#' tab5 <- my_data |> export_with_style()
#'
#' set_style_options(sheet_name = "sheet6")
#' tab6 <- my_data |> export_with_style()
#'
#' wb <- combine_into_workbook(tab1, tab2, tab3, tab4, tab5, tab6)
#'
#' # Now add a custom styled table of contents sheet
#' create_table_of_contents(wb,
#'                          toc_header     = "My Custom Header",
#'                          toc_sheet_name = "TOC",
#'                          titles         = c("A title for sheet number 1",
#'                                             "A second title, this one goes to number two",
#'                                             "And a third one",
#'                                             "By the way: If you don't input titles here",
#'                                             "The title column will be empty. See below."),
#'                          subheaders      = list("This is a subheadline" = "sheet1",
#'                                                 "Another one"           = "sheet3",
#'                                                 "And another one"       = "sheet5"),
#'                          subheader_underline = TRUE,
#'                          colored_tabs        = TRUE,
#'                          style               = excel_output_style(toc_header_font_size = 20,
#'                                                                   toc_other_font_size = 14))
#'
#' # To save a table as xlsx file you have to set the path and filename in the
#' # style element
#' # Example files paths
#' workbook_file <- tempfile(fileext = ".xlsx")
#'
#' set_style_options(save_path = dirname(workbook_file),
#'                   file      = basename(workbook_file))
#'
#' create_table_of_contents(wb)
#'
#' # Manual cleanup for example
#' unlink(workbook_file)
#'
#' # Reset the global options afterwards
#' set_print(TRUE)
#' set_output("excel")
#'
#' @export
create_table_of_contents <- function(wb,
                                     style               = .qol_options[["excel_style"]],
                                     toc_header          = "Table of Contents",
                                     toc_sheet_name      = "Contents",
                                     titles              = c(),
                                     subheaders          = list(),
                                     subheader_colors    = c(),
                                     subheader_underline = FALSE,
                                     colored_tabs        = FALSE,
                                     print               = .qol_options[["print"]]){
    print_start_message()

    wb <- wb$clone(deep = TRUE)

    if (colored_tabs && length(subheader_colors) == 0){
        subheader_colors <- "9BC2E6"
    }

    # If a subheader is identical to a sheet name (meaning in the list was input
    # "A" = "A"), then the TOC data frame contruction fails. To prevent this a
    # blank is put at the end of identical subheaders. Is invisible and does the trick.
    for (i in seq_along(subheaders)) {
        name   <- names(subheaders)[i]
        inhalt <- subheaders[[i]]

        if (!is.null(name) && identical(name, inhalt)){
            names(subheaders)[i] <- paste0(name, " ")
        }
    }

    ###########################################################################
    # Preparations
    ###########################################################################

    print_step("MAJOR", "Prepare contents")

    sheet_names     <- unname(wb$get_sheet_names())
    toc_sheet_shift <- 4

    subheader_colors <- fill_or_trim(subheader_colors, length(subheaders))

    # Get the main titles from the single sheets
    if (length(titles) == 0){
        titles <- sapply(sheet_names, function(sheet){
            tryCatch({
                title <- openxlsx2::wb_to_df(file         = wb,
                                             sheet        = sheet,
                                             named_region = "main_title",
                                             col_names    = FALSE)

                # Return text if cell exists, otherwise NA
                if (collapse::fnrow(title) > 0){
                    as.character(title)
                }
                else{
                    ""
                }
            }, error = function(e) {
                ""
            })
        }, USE.NAMES = FALSE)
    }
    else if (length(titles) < length(sheet_names)){
        titles <- c(titles, "")
        titles <- fill_or_trim(titles, length(sheet_names))
    }
    else if (length(titles) > length(sheet_names)){
        print_message("NOTE", "More titles provided then there are sheets to be named.")

        titles <- fill_or_trim(titles, length(sheet_names))
    }

    # Put sheet names and titles together in a data frame. It will be used to
    # merge the titles back to the sheet names after inserting the subheaders.
    toc <- data.table::as.data.table(list(sheet_names,
                                     titles))

    # Inject subheaders into sheet name vector
    flag_subheaders <- length(subheaders) > 0

    if (flag_subheaders){
        subheaders_names <- names(subheaders)
        subheaders       <- lapply(subheaders, function(sheets){ sheets[1] })
        subheaders       <- stats::setNames(subheaders_names, subheaders)
        subheaders_names <- names(subheaders)

        invalid_sheets   <- subheaders_names[!subheaders_names %in% sheet_names]

        if (length(invalid_sheets) > 0){
            print_message("ERROR", c("The following sheet name[?s] provided in the subheaders is invalid: [sheets]",
                                     "Table of contents can't be created."), sheets = invalid_sheets, always_print = TRUE)
            return(invisible(wb))
        }

        toc_sheet_shift <- toc_sheet_shift - 1

        # Convert list into a named vector
        injected_subheaders <- data.table::as.data.table(unlist(lapply(sheet_names, function(sheet){
                                                if (sheet %in% subheaders_names){
                                                    c("", subheaders[[sheet]], sheet)
                                                }
                                                else{
                                                    sheet
                                                }
                                            }), use.names = FALSE))

        # Join titles for the single sheets
        toc <- collapse::join(injected_subheaders, toc, on = "V1", verbose = FALSE)

        # Get a list for the subheaders with corresponding
        sheet_colors      <- c()
        subheader_count   <- 0
        current_subheader <- "!!!!!!!!"

        for (row in seq_len(collapse::fnrow(injected_subheaders))){
            text <- injected_subheaders[row, 1]

            if (text == ""){
                next
            }

            if (current_subheader != text && text %in% subheaders){
                subheader_count <- subheader_count + 1
                next
            }

            sheet_colors <- c(sheet_colors, subheader_colors[subheader_count])
        }
    }

    # Get sheet and subheader row positions in the workbook for the formatting
    sheet_index     <- which(!is.na(toc[["V2"]])) + toc_sheet_shift
    subheader_index <- NA

    if (flag_subheaders){
        subheader_index <- which(!is.na(toc[["V1"]]) & toc[["V1"]] != "" & is.na(toc[["V2"]])) + toc_sheet_shift

        # Add the overall table of contents header
        toc <- rbind(data.table::as.data.table(list(toc_header, NA)), toc)
    }
    else{
        # Add the overall table of contents header with an additional empty row
        toc <- rbind(data.table::as.data.table(list(list(toc_header, ""),
                                                    list(NA, NA))), toc)
    }

    ###########################################################################
    # Prepare font styles
    ###########################################################################

    wb$styles_mgr$add(
        openxlsx2::create_font(name  = style[["font"]],
                               sz    = style[["toc_header_font_size"]],
                               color = openxlsx2::wb_color(hex = style[["toc_header_font_color"]]),
                               b     = style[["toc_header_font_bold"]]),
        "toc_header_font")

    wb$styles_mgr$add(
        openxlsx2::create_font(name  = style[["font"]],
                               sz    = style[["toc_subheader_font_size"]],
                               color = openxlsx2::wb_color(hex = style[["toc_subheader_font_color"]][1]),
                               b     = style[["toc_subheader_font_bold"]]),
        "toc_subheader_font")

    # In case subheader font colors are passed as a vector
    toc_subheader_font_colors <- style[["toc_subheader_font_color"]]

    if (length(toc_subheader_font_colors) > 1){
        toc_subheader_font_colors <- fill_or_trim(toc_subheader_font_colors, length(subheaders))

        for (i in seq_along(toc_subheader_font_colors)){
            wb$styles_mgr$add(
                openxlsx2::create_font(name  = style[["font"]],
                                       sz    = style[["toc_subheader_font_size"]],
                                       color = openxlsx2::wb_color(hex = toc_subheader_font_colors[i]),
                                       b     = style[["toc_subheader_font_bold"]]),
                paste0("toc_subheader_color", i, "_font"))
        }
    }

    wb$styles_mgr$add(
        openxlsx2::create_font(name  = style[["font"]],
                               sz    = style[["toc_other_font_size"]],
                               color = openxlsx2::wb_color(hex = style[["toc_other_font_color"]]),
                               b     = style[["toc_other_font_bold"]]),
        "toc_other_font")

    wb$styles_mgr$add(
        openxlsx2::create_font(name  = style[["font"]],
                               sz    = style[["toc_other_font_size"]],
                               color = openxlsx2::wb_color(hex = "0000FF"),
                               u     = "single"),
        "toc_link_font")

    ###########################################################################
    # Construct worksheet
    ###########################################################################

    print_step("MAJOR", "Format contents")
    print_step("MINOR", "Add data")

    wb$add_worksheet(toc_sheet_name)

    # Add all the texts to the workbook
    wb$add_data(x          = toc,
                start_col  = 3,
                start_row  = 3,
                col_names  = FALSE,
                na.strings = NULL)

    # Fill all cells with background color
    if (style[["toc_background_color"]] != ""){
        print_step("MINOR", "Fill background")

        wb$add_fill(color = openxlsx2::wb_color(style[["toc_background_color"]]))
        wb$set_cell_style_across(cols = "A:XFD", style = wb$get_cell_style(dims = "A1"))
    }

    # Draw borders all around the table of contents
    if (style[["toc_border_color"]] != ""){
        print_step("MINOR", "Draw borders")

        toc_border_color <- style[["toc_border_color"]]
        inner_toc_area   <- paste0("B2:E", collapse::fnrow(toc) + 3)

        wb$add_border(dims         = inner_toc_area,
                      bottom_color = openxlsx2::wb_color(hex = toc_border_color),
                      left_color   = openxlsx2::wb_color(hex = toc_border_color),
                      right_color  = openxlsx2::wb_color(hex = toc_border_color),
                      top_color    = openxlsx2::wb_color(hex = toc_border_color))
    }

    # Fill inner contents box with table color
    if (style[["toc_inner_back_color"]] != ""){
        print_step("MINOR", "Fill inner background")

        wb$add_fill(dims = inner_toc_area, color = openxlsx2::wb_color(style[["toc_inner_back_color"]]))
    }

    print_step("MINOR", "Apply custom styling")

    # Add cell style to main header
    wb$add_cell_style(dims       = "C3",
                      horizontal = style[["toc_header_alignment"]],
                      vertical   = "center",
                      apply_font = TRUE,
                      font_id    = wb$styles_mgr$get_font_id("toc_header_font"))

    # Add cell style to the sheet names and titles
    for (i in seq_along(sheet_names)){
        row   <- sheet_index[i]
        sheet <- sheet_names[i]

        wb$add_formula(x    = paste0('=HYPERLINK("#', sheet, '!A1", "', sheet, '")'),
                       dims = paste0("C", row))

        wb$add_cell_style(dims       = paste0("C", row),
                          horizontal = style[["toc_link_alignment"]],
                          vertical   = "center",
                          apply_font = TRUE,
                          font_id    = wb$styles_mgr$get_font_id("toc_link_font"))

        wb$add_cell_style(dims       = paste0("D", row),
                          horizontal = style[["toc_other_alignment"]],
                          vertical   = "center",
                          wrap_text  = "1",
                          apply_font = TRUE,
                          font_id    = wb$styles_mgr$get_font_id("toc_other_font"))
    }

    # Add subheader styling
    if (flag_subheaders){
        print_step("MINOR", "Style subheaders")

        for (i in seq_along(subheader_index)){
            row      <- subheader_index[i]
            sub_dims <- sprintf("C%d:D%d", row, row)

            # Apply font style.
            font_id <- wb$styles_mgr$get_font_id("toc_subheader_font")

            if (length(toc_subheader_font_colors) > 1){
                font_id <- wb$styles_mgr$get_font_id(paste0("toc_subheader_color", i, "_font"))
            }

            wb$add_cell_style(dims       = paste0("C", row),
                              horizontal = style[["toc_subheader_alignment"]],
                              vertical   = "center",
                              apply_font = TRUE,
                              font_id    = font_id)

            # Color subheaders, if colors where specified
            if (length(subheader_colors) > 0){
                wb$add_fill(dims  = sub_dims,
                            color = openxlsx2::wb_color(hex = subheader_colors[i]))
            }

            # Add borders, if specified
            if (subheader_underline){
                if (style[["toc_border_color"]] == ""){
                    toc_border_color <- "000000"
                }

                wb$add_border(dims         = sub_dims,
                              bottom_color = openxlsx2::wb_color(hex = toc_border_color),
                              left_border  = NULL, right_border = NULL, top_border = NULL)
            }

        }
    }

    # Merge headers
    print_step("MINOR", "Merge cells")

    row_indices   <- c(3, subheader_index)
    header_ranges <- sprintf("C%d:D%d", row_indices, row_indices)

    wb$merge_cells(dims = header_ranges)
    wb$unmerge_cells(dims = header_ranges)

    # Set column width
    print_step("MINOR", "Set column width")

    base_font   <- wb$get_base_font()

    sheet_width <- get_optimal_width(sheet_names, style[["toc_other_font_size"]],
                                     font_family = style[["font"]], base_font = base_font)
    title_width <- get_optimal_width(titles,      style[["toc_other_font_size"]],
                                     font_family = style[["font"]], base_font = base_font)

    wb$set_col_widths(sheet  = toc_sheet_name,
                      cols   = c(1, 2, 3, 4, 5),
                      widths = c(2, 2, sheet_width, title_width, 2))

    # Order table of contents sheet to the front
    wb$set_selected(sheet = toc_sheet_name)
    wb$set_order(c(toc_sheet_name, sheet_names))

    # Set the table of contents sheet as the active sheet. The active tab is a
    # zero-based index into the displayed sheet order. Since the table of contents
    # was moved to the front, it is at the first position (0). Using
    # set_active_sheet() here would use the physical sheet index instead, which
    # after reordering points to the last sheet and makes it the visible one.
    wb$set_bookview(active_tab = 0)

    # Color the sheets according to subheader colors
    if (colored_tabs && length(subheader_colors) > 0){
        print_step("MINOR", "Color tabs")

        for (i in seq_along(sheet_names)){
            sheet <- sheet_names[i]

            wb$set_page_setup(sheet = sheet, tab_color = openxlsx2::wb_color(sheet_colors[i]))
        }
    }

    # Output formatted table into different formats
    if (print){
        print_step("MAJOR", "Exporting Excel Workbook")

        # Apply macros to save path and file
        if (!is.null(style[["save_path"]])){
            style[["save_path"]] <- macro(style[["save_path"]])
        }

        if (!is.null(style[["file"]])){
            style[["file"]] <- macro(style[["file"]])
        }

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
                wb$save(file = paste0(style[["save_path"]], "/", style[["file"]]), overwrite = TRUE)
            }
        }
    }

    print_closing()

    invisible(wb)
}

#'
#' @description
#' Get the optimal cell width to display a text in one cell without text wrapping.
#'
#' The width is computed from the maximum digit width (mdw) of the applied font
#' taken from the openxlsx2 font width table. This accounts for font family and
#' font size, so the column is wide enough to display the longest text on one line.
#'
#' @param texts A vector of texts.
#' @param font_size The font size that will be applied to the texts.
#' @param font_family The font family that will be applied to the texts.
#' @param base_font The base font of the workbook.
#'
#' @return
#' Returns a numeric value or "auto".
#'
#' @noRd
get_optimal_width <- function(texts, font_size, font_family = "Arial",
                              base_font = NULL){
    if (length(texts) == 0){
        return("auto")
    }

    # Maximum digit width of the applied font
    mdw_cell <- fontwidth_mdw(font_family, font_size)
    mdw_base <- fontwidth_mdw(base_font[["name"]][["val"]], as.numeric(base_font[["size"]][["val"]]))

    # Uppercase letters are wider than lowercase ones, so a single length-based
    # estimate either underfits all-caps text (causing wrapping) or overpads
    # mixed-case text. Scale the width by the share of uppercase characters and
    # add a safety margin on top.
    get_text_width <- function(text){
        # Empty or missing titles must not produce NaN. Give them a minimal width
        if (is.na(text) || !nzchar(text)){
            return(7)
        }

        chars      <- strsplit(text, "")[[1]]
        caps_share <- sum(grepl("[A-Z]", chars)) / length(chars)
        factor     <- (0.85 + 0.35 * caps_share) * 1.05

        max(7, ceiling(max(7, nchar(text)) * mdw_cell / mdw_base * factor))
    }

    max(vapply(texts, get_text_width, numeric(1)))
}


#' Get Optimal Cell Width
#'
#' @description
#' Look up the maximum digit width (in pixels at 96 dpi) of a font from the
#' openxlsx2 font width table.
#'
#' @param font_family The font family.
#' @param font_size The font size.
#'
#' @return
#' An integer with the maximum digit width of the font.
#'
#' @noRd
fontwidth_mdw <- function(font_family, font_size){
    font_width_table <- data.table::fread(file = system.file("extdata", "fontwidth/FontWidth.csv", package = "openxlsx2"))

    if (!any(font_family %in% font_width_table[["FontFamilyName"]])){
        font_family <- "Aptos Narrow"
    }

    # Round up so that fractional font sizes never underestimate the width.
    # Clamp to the table range (sizes 2 to 25).
    font_size <- max(2, min(25, ceiling(font_size)))

    selection <- font_width_table[["FontFamilyName"]] == font_family &
                 font_width_table[["FontSize"]]       == font_size

    mdw <- font_width_table[["Width"]][selection]

    if (length(mdw) == 0){
        return(7)
    }

    mdw
}
