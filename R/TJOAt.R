################################################################################
# File handling
################################################################################
#' @description
#' Converts the finished column of a progress file to logical.
#'
#' @return Returns the updated progress file.
#'
#' @noRd
normalize_progress <- function(progress){
    # The workbook stores the finished column as text
    progress[["finished"]] <- as.logical(progress[["finished"]])

    progress
}


#' @description
#' Reads the version number of a progress file. The version number is stored in
#' the xp column of the version row.
#'
#' @return Returns the version number as character or NA.
#'
#' @noRd
progress_version <- function(progress){
    version <- progress[["xp"]][progress[["id"]] == "1mDbX9vN"]
    version <- version[!is.na(version)]

    as.character(version[1])
}


#' @description
#' Adapts the saved progress file to the structure of the progress file shipped
#' with the package. The package file defines all contents: new codes are added,
#' removed codes are dropped, changed texts, xp rewards and other values are
#' taken over. Only the completion state of the user's tasks is kept. The
#' accumulated level and xp of the user are kept as well.
#'
#' @return Returns a list holding the updated progress file and whether it was changed.
#'
#' @noRd
sync_progress <- function(progress, progress_qol){
    progress     <- as.data.frame(progress)
    progress_qol <- as.data.frame(progress_qol)

    original <- progress

    # Start from the package file. This adds new codes, drops removed codes,
    # takes over changed texts and xp rewards and also adds or drops columns.
    synced <- progress_qol

    # Match the saved tasks by id. The completion state is kept, even if the
    # text of a task changed or the task got a different xp reward.
    matched        <- match(synced[["id"]], original[["id"]])
    saved_finished <- original[["finished"]][matched]
    keep_finished  <- !is.na(matched)

    synced[["finished"]][keep_finished] <- saved_finished[keep_finished] %in% TRUE

    # The xp column holds both the xp reward of a task and the current level and
    # xp of the user. Task rewards come from the package file, while the
    # accumulated user state is kept. The version row comes from the package file.
    saved_xp     <- original[["xp"]][matched]
    user_rows    <- !is.na(synced[["type"]]) & synced[["type"]] == "user"
    keep_user_xp <- user_rows & !is.na(saved_xp) & !synced[["id"]] %in% "1mDbX9vN"

    synced[["xp"]][keep_user_xp] <- saved_xp[keep_user_xp]

    list(progress = synced,
         changed  = !isTRUE(all.equal(original, synced, check.attributes = FALSE)))
}


#' Initialise Progress File
#'
#' @description
#' Check whether progress file exists in the persistent user path. If not create it.
#'
#' @return Returns path to progress file.
#'
#' @noRd
tutorial_init <- function(){
    # Create persistent save path
    save_dir <- tools::R_user_dir("qol", which = "data")
    dir.create(save_dir, recursive = TRUE, showWarnings = FALSE)

    save_file <- file.path(save_dir, "qol_progress.fst")

    # If there is no save file yet, start a new progress file from the package file
    if (!file.exists(save_file)){
        progress <- suppressMessages(import_data(system.file("extdata", "qol_progress.xlsx", package = "qol")))
        fst::write_fst(normalize_progress(progress), save_file)
    }

    save_file
}


#' @description
#' Load the saved progress file from persistent path.
#'
#' @return Returns progress file.
#'
#' @noRd
load_progress <- function(){
    progress_file <- tutorial_init()

    progress     <- normalize_progress(fst::read.fst(progress_file))
    progress_qol <- normalize_progress(suppressMessages(import_data(system.file("extdata", "qol_progress.xlsx", package = "qol"))))

    # If the progress file already has the version of the package file, there is
    # nothing to sync.
    if (identical(progress_version(progress), progress_version(progress_qol))){
        return(progress)
    }

    synced <- sync_progress(progress, progress_qol)

    # Persist structural changes right away so the saved file uses the new format
    if (synced[["changed"]]){
        save_progress(synced[["progress"]])
    }

    synced$progress
}


#' @description
#' Save progress file to persistent path.
#'
#' @return Returns progress file.
#'
#' @noRd
save_progress <- function(progress){
    progress_file <- tutorial_init()
    fst::write_fst(as.data.frame(progress), progress_file)
}


#' The Jack Of All tRades Progression
#'
#' @name TJOAT
#'
#' @description
#' The Jack Of All tRades offers to track ones progress. A persistent progress
#' file is saved to the users directory and is accesses when tasks are finished.
#'
#' [reset_progress()]: Resets the saved progress file after a security question.
#'
#' @return [reset_progress()]: Returns NULL.
#'
#' @examples
#' # Progress isn't deleted automatically, you have to answer the security question
#' # first to actually delete your progress.
#' # reset_progress()
#'
#' @rdname TJOAT
#'
#' @export
reset_progress <- function(){
    save_file <- file.path(tools::R_user_dir("qol", which = "data"), "qol_progress.fst")

    # If save file exists, delete it and start new progress file
    if (file.exists(save_file)){
        # Define user choices
        options <- c("Delete progress", "Cancel")

        # Show menu which asks the user for an input
        user_choice <- utils::menu(options, title = "Are you sure that you want to reset all your progress?")

        # If the user chooses to delete the progress, then do so and save a fresh
        # progress file.
        if (user_choice == 1){
            print_message("NOTE", "Progress has been deleted. You start from scratch now.")
            file.remove(save_file)
            load_progress()
        }
        # Otherwise just show a message that progress hasn't been deleted
        else{
            print_message("NOTE", "Phew, that was a close one. Your progress stays as is.")
        }
    }

    invisible(NULL)
}

################################################################################
# XP handling
################################################################################
#' @description
#' Calculates the experience points needed to reach the next level. Every new
#' level adds one more XP to the threshold: level 1 needs 10 XP, level 2 needs
#' 11 XP, level 3 needs 12 XP and so on.
#'
#' @param level The level for which the needed XP are calculated.
#'
#' @return Returns the needed experience points.
#'
#' @noRd
xp_for_level <- function(level){
    level <- suppressWarnings(as.integer(level))
    level[is.na(level) | level < 0L] <- 0L

    10L + level
}


#' @description
#' Reads the reward links stored on the second sheet of the progress file.
#'
#' @return Returns a data frame with levels and reward links.
#'
#' @noRd
load_rewards <- function(){
    rewards <- suppressMessages(import_data(system.file("extdata", "qol_progress.xlsx", package = "qol"),
                                            sheet = "Tab2", var_names = FALSE))

    names(rewards) <- c("level", "link")
    rewards[["level"]] <- as.integer(rewards[["level"]])
    rewards[["link"]]  <- as.character(rewards[["link"]])

    rewards
}


#' @description
#' Prints the reward link which belongs to the newly reached level.
#'
#' @return Returns the printed link invisibly.
#'
#' @noRd
print_level_reward <- function(level){
    rewards <- load_rewards()
    link    <- rewards[rewards[["level"]] == level, "link"]
    link    <- link[!is.na(link)]

    if (length(link) > 0){
        link_lines <- unlist(strsplit(link, "\n", fixed = TRUE))
        link_lines <- paste0("[b][#63C2C9 ", link_lines, "][/b]")

        print_message("NOTE", c("[b][#C93F3F Reward unlocked!][/b]", link_lines))
    }

    invisible(link)
}


#' @description
#' Gets the currently saved experience points.
#'
#' @return Returns an integer.
#'
#' @noRd
get_current_xp <- function(progress_df){
    as.integer(progress_df[progress_df[["id"]] == "bX9vN1mD", "xp"])
}


#' @description
#' Gets the currently saved level. Levels start at zero.
#'
#' @return Returns an integer.
#'
#' @noRd
get_current_level <- function(progress_df){
    level <- suppressWarnings(as.integer(progress_df[progress_df[["id"]] == "yQ2pL8wB", "xp"]))
    level <- level[!is.na(level)]

    if (length(level) == 0){
        return(0L)
    }

    as.integer(max(level[1], 0L))
}


#' @description
#' Adds experience points to the current amount.
#'
#' @return Returns an updated progress file.
#'
#' @noRd
add_xp <- function(progress_df, amount){
    progress_df[progress_df[["id"]] == "bX9vN1mD", "xp"] <- get_current_xp(progress_df) + amount

    progress_df
}


#' @description
#' Handles the level ups on certain experience thresholds.
#'
#' @return Returns an updated progress file.
#'
#' @noRd
level_up <- function(progress_df){
    # Get current level and xp from progrss data frame
    current_level <- get_current_level(progress_df)
    current_xp    <- get_current_xp(progress_df)

    # If the currently held xp are higher than the threshold for the current
    # level, then gain a level and remove the threshold xp from the current xp,
    # to start the new level with the excess xp.
    needed_xp <- xp_for_level(current_level)

    if (current_xp >= needed_xp){
        new_level <- current_level + 1

        progress_df[progress_df[["id"]] == "yQ2pL8wB", "xp"] <- new_level
        progress_df[progress_df[["id"]] == "bX9vN1mD", "xp"] <- current_xp - needed_xp

        print_message("NOTE", "[b][#32CD32 LEVEL UP!][/b] You are now a Jack of [b][#63C2C9 level {level}][/b]. Keep up the good work.",
                      level = new_level)

        # Unlock the reward link assigned to the new level
        print_level_reward(new_level)
    }

    show_level_up_bar(progress_df)

    progress_df
}


#' @description
#' Displays the current experience on a progress bar to show, how much is left
#' until the next level.
#'
#' @return Returns the symbols as characters for the progress bar.
#'
#' @noRd
show_level_up_bar <- function(progress_df){
    # Get current level and xp from progrss data frame
    current_level <- get_current_level(progress_df)
    current_xp    <- get_current_xp(progress_df)

    needed_xp <- xp_for_level(current_level)

    # One bar equals 2%, so the percentage by half is used to generate the bars.
    # The rest of the space is filled with blanks.
    space_filled <- strrep("|", floor((current_xp * 100 / needed_xp) / 2))
    space_left   <- strrep(" ", 50 - min(nchar(space_filled), 50))

    # Put all parts of the bar together and print
    bar <- paste0("[b]Level [#32CD32 ", current_level, "][/b] [b][ ",
                  space_filled, space_left, " ] [#63C2C9 ",
                  current_xp, " / ", needed_xp, "][/b]")

    print_headline(bar)
    cat("\n")

    bar
}

################################################################################
# Task completion handling
################################################################################
#' @description
#' [complete_task()]: Enter a code from The Jack Of All tRades to update the users
#' progress.
#'
#' @param completed_id A progress code for a finished task.
#' @param ... Is used internally to pass on progress files when called recursive.
#'
#' @return [complete_task()]: Returns an updated progress file or NULL.
#'
#' @examples
#' # Complete a task
#' # complete_task("12345678")
#'
#' @rdname TJOAT
#'
#' @export
complete_task <- function(completed_id, ...){
    progress_df <- as.data.frame(list(...))

    return_df <- TRUE

    progress_cols <- c("id", "chapter_id", "chapter", "sub_chapter_id", "name_id",
                       "name", "type", "xp", "finished")

    if (collapse::fnrow(progress_df) == 0 || !all(progress_cols %in% names(progress_df))){
        progress_df <- load_progress()
        return_df   <- FALSE
    }

    # Abort in case user tries to input a wrong task id
    if (!completed_id %in% progress_df[["id"]]){
        print_message("ERROR", "Trying to guess codes to gain free XP? It is not that simple. ;-)")
        return(invisible(NULL))
    }

    # Get all the information stored in the progress data regarding the current task
    current_task <- c(progress_df[progress_df[["id"]] == completed_id, ])

    # If task is finished for the first time, gain xp
    if (!current_task[["finished"]]){
        print_headline("[b]TASK COMPLETE[/b]")

        print_message("NOTE", "[b]Congratulations![/b] You have just completed the [b][#63C2C9 {task_type}][/b] [b][#32CD32 {task}][/b] and gained [b][#C93F3F {xp} XP][/b].",
                      task_type = current_task[["type"]],
                      task      = current_task[["name"]],
                      xp        = current_task[["xp"]])

        # Reveal the clue stored for this task, if there is one
        clue <- current_task[["message"]]

        if (!is.null(clue) && !is.na(clue) && nzchar(trimws(clue))){
            print_message("NOTE", c("[b][#C93F3F Clue:][/b]", clue))
        }

        # Set task to be finished
        progress_df[progress_df[["id"]] == completed_id, "finished"] <- TRUE

        # Add xp and display level up status
        progress_df <- add_xp(progress_df, current_task[["xp"]])
        progress_df <- level_up(progress_df)

        # Check if a chapter has been completed with completing the task. The
        # Funktion is triggered when the last task of a chapter has been finished
        # and triggers the corresponding task for the chapter to be finished.
        progress_df <- check_for_finished_chapter(progress_df)

        # Check if an achievement condition is met
        progress_df <- check_for_finished_achievements(progress_df)

        # Check whether all tasks are finished
        progress_df <- check_for_overall_finish(progress_df)

        # Save progress to persistent user file
        save_progress(progress_df)
    }
    # Otherwise if task was already finished, just display a message
    else{
        print_headline("[b]TASK ALREADY COMPLETED[/b]")

        print_message("NOTE", c("You have [b]already completed[/b] the [b][#63C2C9 {task_type}][/b] [b][#32CD32 {task}][/b]. Nothing more to gain here.",
                                "To get an overview of which tasks still need to be finished, run: [b][#63C2C9 show_progress()][/b]."),
                      task_type = current_task[["type"]],
                      task      = current_task[["name"]],
                      xp        = current_task[["xp"]])
    }

    # Don't return the data frame here, otherwise the completion codes are visible
    if (return_df){
        invisible(progress_df)
    }
    else{
        invisible(NULL)
    }
}


#' @description
#' If enough tasks within a chapter are finished, set the whole chapter as finished,
#' because there isn't a special code for the whole chapter.
#'
#' @return Returns an updated progress file.
#'
#' @noRd
check_for_finished_chapter <- function(progress_df){
    # Generate variables to check whether all tasks in a chapter are finished
    progress_df <- suppressMessages(progress_df |>
                       summarise_plus(class      = "chapter_id",
                                      values     = "finished",
                                      statistics = c("sum", "freq"),
                                      merge_back = TRUE,
                                      notes      = FALSE))

    # Extrakt the finished chapter, if there is one. A chapter is finished, when
    # all tasks, except the overall chapter one, is marked as finished.
    chapter_finished <- progress_df |>
        collapse::fsubset(finished_sum == finished_freq - 1 & finished_sum > 0 & !finished)

    progress_df <- progress_df |> dropp("finished_sum", "finished_freq")

    # If there is any finished chapter, complete the corresponding task
    if (collapse::fnrow(chapter_finished) > 0){
        progress_df <- complete_task(chapter_finished[["id"]], progress_df)
    }

    progress_df
}


#' @description
#' Check whether any of the achievement goals has been reached and mark as finished.
#'
#' @return Returns an updated progress file.
#'
#' @noRd
check_for_finished_achievements <- function(progress_df){
    # Only rows which define an achievement are checked
    type_values  <- as.character(progress_df[["achievement_type"]])
    type_values[is.na(type_values)] <- ""
    achievement_rows <- which(nzchar(trimws(type_values)))

    if (length(achievement_rows) == 0){
        return(progress_df)
    }

    task_types <- unique(trimws(type_values[achievement_rows]))

    # Count finished and total tasks for each type used by the achievements.
    # Challenge tasks are stored as "challenge 1", "challenge 2" and so on and
    # are treated as one group.
    counts <- list()

    for (task_type in task_types){
        if (tolower(task_type) == "challenge"){
            type_mask <- grepl("challenge", progress_df[["type"]], ignore.case = TRUE)
        }
        else{
            type_mask <- !is.na(progress_df[["type"]]) &
                         tolower(trimws(progress_df[["type"]])) == tolower(task_type)
        }

        type_mask[is.na(type_mask)] <- FALSE

        counts[[task_type]] <- c(finished = sum(type_mask & progress_df[["finished"]] %in% TRUE),
                                 total    = sum(type_mask))
    }

    for (row in achievement_rows){
        achievement <- progress_df[row, ]

        if (achievement[["finished"]] %in% TRUE){
            next
        }

        task_type <- trimws(as.character(achievement[["achievement_type"]]))

        if (!task_type %in% names(counts)){
            next
        }

        threshold <- suppressWarnings(as.numeric(achievement[["achievement_threshold"]]))

        # A missing threshold means "all tasks of this type"
        if (is.na(threshold)){
            reached <- counts[[task_type]][["finished"]] >= counts[[task_type]][["total"]]
        }
        else{
            reached <- counts[[task_type]][["finished"]] >= threshold
        }

        if (reached){
            progress_df <- complete_task(achievement[["id"]], progress_df)
        }
    }

    progress_df
}


#' @description
#' Check whether all tasks are finished. If so, play the finishing animation and
#' set the overall task to finished.
#'
#' @return Returns an updated progress file.
#'
#' @noRd
check_for_overall_finish <- function(progress_df){
    # Generate variables to check whether all tasks in a chapter are finished
    finshed_df         <- progress_df |> collapse::fsubset(chapter_id != 99)
    all_tasks_finished <- collapse::fsum(finshed_df[["finished"]]) == collapse::fnrow(finshed_df) - 1

    # If there is any finished chapter, complete the corresponding task
    if (all_tasks_finished){
        progress_df <- complete_task(progress_df[1, "id"], progress_df)
        thunder_struck()
    }

    progress_df
}


#' @description
#' Keeps the entries which are shown as tasks in the progress overviews.
#'
#' @return Returns the filtered progress file.
#'
#' @noRd
task_progress <- function(progress_df){
    type <- progress_df[["type"]]

    keep <- !is.na(type) & type != "user" &
            (type %in% c("lesson", "exercise", "achievement", "ultimate",
                          "treasure", "jester", "red") |
             grepl("^challenge", type))

    progress_df[keep, , drop = FALSE]
}


#' @description
#' Prints the clues and rewards which belong to the current progress.
#'
#' @return Returns the printed lines invisibly.
#'
#' @noRd
print_progress_extras <- function(progress_full_df){
    # Reveal clues for finished tasks which carry a message
    clue_mask  <- !is.na(progress_full_df[["message"]]) &
                  nzchar(trimws(progress_full_df[["message"]])) &
                  progress_full_df[["finished"]] %in% TRUE
    clue_lines <- character(0)

    if (any(clue_mask)){
        clue_df    <- progress_full_df[clue_mask, ]
        clue_lines <- paste0("[b][#C93F3F ", clue_df[["name"]], ":][/b] ", clue_df[["message"]])

        print_headline("Clues")
        print_message("NEUTRAL", clue_lines)
    }

    # Permanently show every reward unlocked up to the current level
    current_level <- get_current_level(progress_full_df)
    rewards       <- load_rewards()
    reward_df     <- rewards[rewards[["level"]] <= current_level, ]

    reward_lines <- character(0)

    if (collapse::fnrow(reward_df) > 0){
        reward_lines <- paste0("[b][#63C2C9 Level ", reward_df[["level"]], ":][/b] ", reward_df[["link"]])
    }

    if (length(reward_lines) > 0){
        print_headline("Rewards")
        print_message("NEUTRAL", reward_lines)
    }

    invisible(c(clue_lines, reward_lines))
}


#' @description
#' Calculates the percentage of finished progress entries per chapter.
#'
#' @return Returns a data frame with chapter ids, chapter names and completion percentages.
#'
#' @noRd
chapter_completion <- function(progress_df){
    chapter_stats <- suppressMessages(
        progress_df |>
        summarise_plus(class      = c("chapter_id", "chapter"),
                       values     = "finished",
                       statistics = c("sum", "freq"),
                       notes      = FALSE)
    )

    chapter_stats <- as.data.frame(chapter_stats)

    percentages <- 100 * chapter_stats[["finished_sum"]] / chapter_stats[["finished_freq"]]
    percentages[!is.finite(percentages)] <- 0

    # Round half up instead of R's round-to-even behaviour
    chapter_stats[["completion"]] <- floor(percentages + 0.5)
    chapter_stats[, c("chapter_id", "chapter", "completion"), drop = FALSE]
}


#' @description
#' [show_progress()]: Prints a list of all tasks to the console indicating which
#' of them are finished or still open.
#'
#' @return [show_progress()]: Returns the console output as character.
#'
#' @examples
#' # Show the current progress
#' # show_progress()
#'
#' @rdname TJOAT
#'
#' @export
show_progress <- function(){
    # Only keep certain types of entries in the progress
    progress_full_df <- load_progress()
    progress_df      <- task_progress(progress_full_df)

    # Show headline with level progress first
    finished_tasks <- collapse::fsum(progress_df[["finished"]])

    print_headline("You are [b][#32CD32 A Jack Of][/b] [b][#63C2C9 {finished}][/b] [b][#32CD32 tRades][/b]", finished = finished_tasks)
    show_level_up_bar(progress_full_df)

    output        <- character(0)
    chapter_keys  <- unique(progress_df[!is.na(progress_df[["chapter"]]),
                                        c("chapter_id", "chapter"), drop = FALSE])
    chapter_stats <- chapter_completion(progress_df)

    # The very first entry is the overall "A Jack of All Trades" chapter. Its
    # single ultimate task is only finished at the very end, so its own chapter
    # completion would always be 0%. Instead show how many of all tasks are
    # finished. Round half up like chapter_completion().
    total_tasks        <- collapse::fnrow(progress_df)
    if (total_tasks > 0){
        overall_percentage <- floor(100 * finished_tasks / total_tasks + 0.5)
    }
    else{
        overall_percentage <- 0L
    }

    for (i in seq_len(nrow(chapter_keys))){
        chapter_id <- chapter_keys[["chapter_id"]][i]
        chapter    <- chapter_keys[["chapter"]][i]

        chapter_df <- progress_df[!is.na(progress_df[["chapter"]]) &
                                  progress_df[["chapter"]] == chapter &
                                  progress_df[["chapter_id"]] == chapter_id, , drop = FALSE]

        stats_row  <- which(chapter_stats[["chapter_id"]] == chapter_id &
                            chapter_stats[["chapter"]] == chapter)
        if (i == 1){
            percentage <- overall_percentage
        }
        else if (length(stats_row) > 0){
            percentage <- chapter_stats[["completion"]][stats_row[1]]
        }
        else{
            percentage <- 0L
        }

        chapter_headline <- paste0(chapter, " (", percentage, "%)")

        print_headline(chapter_headline)

        # Set up checkboxes which indicate which tasks have been completed or not
        lines   <- data.table::fifelse(chapter_df[["finished"]], "[b]{#32CD32 [ X ]", "[   ]")

        # Only lessons, exercises and challenges show their type in brackets
        show_type <- chapter_df[["type"]] %in% c("lesson", "exercise") |
                     grepl("^challenge", chapter_df[["type"]])
        show_type[is.na(show_type)] <- FALSE

        # Setup the closing brackets which indicate the task type. Other tasks
        # still need the closing bracket for the colored checkbox.
        endings <- data.table::fifelse(!show_type,
                                       data.table::fifelse(chapter_df[["finished"]], "}", ""),
                                       data.table::fifelse(chapter_df[["finished"]],
                                                           paste0("( ", chapter_df[["type"]], " )}"),
                                                           data.table::fifelse(chapter_df[["type"]] == "lesson",
                                                                               paste0("( [b][#32CD32 ", chapter_df[["type"]], "][/b] )"),
                                                                               data.table::fifelse(chapter_df[["type"]] == "exercise",
                                                                                                   paste0("( [b][#63C2C9 ", chapter_df[["type"]], "][/b] )"),
                                                                                                   paste0("( [b][#C93F3F ", chapter_df[["type"]], "][/b] )")))))

        # Put together the output and print to console
        chapter_lines <- trimws(paste(lines, chapter_df[["name"]], endings))

        print_message("NEUTRAL", chapter_lines)

        output <- c(output, chapter_headline, chapter_lines)
    }

    extras <- print_progress_extras(progress_full_df)

    # Print extra when all tasks are finished
    if (progress_df[1, "finished"]){
        ending <- readLines(system.file("extdata", "qol_tjoat.txt", package = "qol"))

        print_message("NEUTRAL", ending)
    }

    cat("\n")

    invisible(c(output, extras))
}


#' @description
#' This function prints a small animation, immitating a thunder crashing down.
#'
#' @return Returns a character vector.
#'
#' @noRd
thunder_struck <- function(){
    # Set up base animation parameters
    lines_to_print      <- 350
    delay_between_lines <- 0.015
    max_print_spread    <- 35
    noise_pool          <- c(".", "'", "`", ",", "*", "@", "%", " ")
    nois_probs          <- c(0.1, 0.1, 0.1, 0.05, 0.05, 0.05, 0.05, 0.5)

    # Set up starting position to be in the middle
    starting_position <- floor(max_print_spread / 2)

    for (i in seq_len(lines_to_print)){
        # Choose a random direction
        direction <- sample(c(-1, 0, 1), size = 1)

        # Calculate new position and make sure it stays inside the given bounds
        new_position <- starting_position + direction

        if (new_position < 1){
            new_position <- 2
            direction    <- 1
        }
        else if (new_position > max_print_spread){
            new_position <- max_print_spread - 1
            direction    <- -1
        }

        # Choose the symbol per direction for drawing the line
        line_symbol <- switch(as.character(direction),
                              "-1" = "/",
                              "0"  = "l",
                              "1"  = "\\")

        # Set up a random color for current line
        random_color <- grDevices::rgb(stats::runif(1), stats::runif(1), stats::runif(1))

        # Generate padding spaces
        if (starting_position > 2){
            # 5% chance per line to add noise symbols instead of clean spaces
            if (stats::runif(1) < 0.2){
                # Pick a pool of background storm symbols (dots, rain, sparks)
                spaces_vector <- sample(noise_pool, size = starting_position, replace = TRUE, prob = nois_probs)
                spaces_left   <- paste0("[b][", random_color, " ", paste(spaces_vector, collapse = ""), "][/b]")
            }
            else{
                # Normal behavior: pure spaces
                spaces_left <- strrep(" ", starting_position)
            }

            if (starting_position < max_print_spread - 2){
                # 5% chance per line to add noise symbols instead of clean spaces
                if (stats::runif(1) < 0.2){
                    # Pick a pool of background storm symbols (dots, rain, sparks)
                    spaces_vector <- sample(noise_pool, size = max_print_spread - starting_position, replace = TRUE, prob = nois_probs)
                    spaces_right  <- paste0("[b][", random_color, " ", paste(spaces_vector, collapse = ""), "][/b]")
                }
                else{
                    # Normal behavior: pure spaces
                    spaces_right <- strrep(" ", starting_position)
                }
            }
        }
        else{
            spaces_left  <- ""
            spaces_right <- ""
        }

        # Print symbol in a random color

        print_message("NEUTRAL", paste0(spaces_left,
                                        "[b][", random_color, " ", line_symbol, "][/b]",
                                        spaces_right))

        # Wait a short moment to make the printing look like an animation
        Sys.sleep(delay_between_lines)

        # Set up starting position for the next symbol
        starting_position <- new_position
    }

    # Load animation ending and print to console
    ending <- readLines(system.file("extdata", "qol_tjoat.txt", package = "qol"))

    for (i in seq_len(length(ending))){
        print_message("NEUTRAL", ending[i])

        # Wait a short moment to make the printing look like an animation
        Sys.sleep(delay_between_lines)
    }

    # Print finish note
    print_message("NOTE", "[b]CONGRATULATIONS![/b] You really are [b][#32CD32 A Jack Of All tRades][/b] now.")

    invisible(ending)
}
