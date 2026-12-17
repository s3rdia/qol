set_no_print(TRUE)

###############################################################################
# Suppressing some functions messages because they only output the information
# on how much time they took.
###############################################################################

dummy_df1 <- dummy_data(100)
dummy_df2 <- dummy_data(100)
dummy_df3 <- dummy_data(100)
df_list   <- list("file1" = dummy_data(10),
                  "file2" = dummy_data(10),
                  "file3" = dummy_data(10))

external_path <- system.file("extdata",  package = "qol")


# Stack data frames
new_df1 <- stack_data(dummy_df1, dummy_df2, dummy_df3)
new_df2 <- stack_data(dummy_df1, dummy_df2, dummy_df3, compress = "factor")

expect_equal(collapse::fnrow(new_df1), 300, info = "Stack data fames")
expect_equal(collapse::fnrow(new_df2), 300, info = "Stack data fames")
expect_equal(class(new_df1[["education"]]), "character", info = "Stack data fames")
expect_equal(class(new_df2[["education"]]), "factor", info = "Stack data fames")


# Stack data frames with id column
new_df <- stack_data(dummy_df1, dummy_df2, dummy_df3, id = TRUE)

expect_equal(max(new_df[["ID"]]), 3, info = "Stack data fames with id column")


# Stack mix of data frames and list of data frames
new_df <- stack_data(dummy_df1, df_list, dummy_df2, id = TRUE)

expect_equal(collapse::fnrow(new_df), 230, info = "Stack mix of data frames and list of data frames")
expect_true(all(c("dummy_df1", "dummy_df2", "file1", "file2", "file3") %in% collapse::funique(new_df[["ID"]])),
                info = "Stack mix of data frames and list of data frames")


# Retrieve path with libname
my_path <- libname(external_path)

expect_message(print_stack_as_messages("MAJOR"), "Path successfully assigned: ", info = "Retrieve path with libname")
expect_equal(my_path, external_path, info = "Retrieve path with libname")


# Retrieve files from path with libname
my_path <- libname(external_path, get_files = TRUE)

expect_true(all(c("qol_example_data_csv.csv",  "qol_example_data_fst.fst", "qol_example_data_rds.rds",
                  "qol_example_data_txt.txt", "qol_example_data_xlsx.xlsx", "qol_nuts.csv",
                  "qol_tinytest_results.fst", "qol_table.min.css.txt", "qol_table.min.js.txt") %in% names(my_path)),
             info = "Retrieve files from path with libname")


# Retrieve files with specific extensions from path with libname
my_path <- libname(external_path, get_files = TRUE, extensions = c("txt", "xlsx"))

expect_true(all(c("qol_example_data_txt.txt", "qol_example_data_xlsx.xlsx", "qol_table.min.css.txt", "qol_table.min.js.txt")
            %in% names(my_path)), info = "Retrieve files with specific extensions from path with libname")

###############################################################################
# Loading
###############################################################################

# Example fst and rds files exist
fst_file <- system.file("extdata", "qol_example_data_fst.fst", package = "qol")
rds_file <- system.file("extdata", "qol_example_data_rds.rds", package = "qol")

expect_true(file.exists(fst_file), info = "Example fst and rds files exist")
expect_true(file.exists(rds_file), info = "Example fst and rds files exist")


# Loading files with keep doesn't reorder them
fst_file <- system.file("extdata", "qol_example_data_fst.fst", package = "qol")
rds_file <- system.file("extdata", "qol_example_data_rds.rds", package = "qol")

fst_keep <- load_file(dirname(fst_file), basename(fst_file), keep = c(Sex, aGe, STATE))
rds_keep <- load_file(dirname(rds_file), basename(rds_file), keep = c(Sex, aGe, STATE))

expect_equal(names(fst_keep), c("Sex", "aGe", "STATE"), info = "Loading files with keep renames variables and reorders them")
expect_equal(names(rds_keep), c("Sex", "aGe", "STATE"), info = "Loading files with keep renames variables and reorders them")


# Loading files with keep_var_order keeps variables in order
fst_file <- system.file("extdata", "qol_example_data_fst.fst", package = "qol")
rds_file <- system.file("extdata", "qol_example_data_rds.rds", package = "qol")

fst_keep <- load_file(dirname(fst_file), basename(fst_file), keep = c(Sex, aGe, STATE), keep_var_order = TRUE)
rds_keep <- load_file(dirname(rds_file), basename(rds_file), keep = c(Sex, aGe, STATE), keep_var_order = TRUE)

expect_equal(names(fst_keep), c("STATE", "aGe", "Sex"), info = "Loading files with keep_var_order keeps variables in order")
expect_equal(names(rds_keep), c("STATE", "aGe", "Sex"), info = "Loading files with keep_var_order keeps variables in order")


# Loading file with keep works for unquoted bare symbol
example_fst <- system.file("extdata", "qol_example_data_fst.fst", package = "qol")

load_keep <- load_file(dirname(example_fst), basename(example_fst), keep = age)

expect_equal(names(load_keep), "age", info = "Loading file with keep works for unquoted bare symbol")


# Loading files with named list renames variables
fst_file <- system.file("extdata", "qol_example_data_fst.fst", package = "qol")

fst_keep <- load_file(dirname(fst_file), basename(fst_file), keep = c(Sex = var1, aGe = var2, STATE = var3))

expect_equal(names(fst_keep), c("var1", "var2", "var3"), info = "Loading files with named list renames variables")

fst_keep <- load_file(dirname(fst_file), basename(fst_file), keep = c(Sex = var1, aGe = age, STATE = var3))

expect_equal(names(fst_keep), c("var1", "age", "var3"), info = "Loading files with named list renames variables")


# Loading files with keep supports colon ranges
fst_file <- system.file("extdata", "qol_example_data_fst.fst", package = "qol")
rds_file <- system.file("extdata", "qol_example_data_rds.rds", package = "qol")

fst_keep <- load_file(dirname(fst_file), basename(fst_file), keep = c(year, age:education))
rds_keep <- load_file(dirname(rds_file), basename(rds_file), keep = c(year, age:education))

expect_equal(names(fst_keep), c("year", "age", "sex", "education"), info = "Loading files with keep supports colon ranges")
expect_equal(names(rds_keep), c("year", "age", "sex", "education"), info = "Loading files with keep supports colon ranges")


# Loading files with keep supports colon placeholders
fst_keep <- load_file(dirname(fst_file), basename(fst_file), keep = "NUTS:")

expect_equal(names(fst_keep), c("NUTS2", "NUTS3"), info = "Loading files with keep supports colon placeholders")


# Loading files with keep supports hyphen pattern ranges
range_df  <- data.frame(a1 = 1:3, a2 = 4:6, b = 7:9, a3 = 10:12)
range_fst <- tempfile(fileext = ".fst")
range_rds <- tempfile(fileext = ".rds")
on.exit(unlink(c(range_fst, range_rds)), add = TRUE)

range_df |> save_file(dirname(range_fst), basename(range_fst))
range_df |> save_file(dirname(range_rds), basename(range_rds))

fst_keep <- load_file(dirname(range_fst), basename(range_fst), keep = a1-a3)
rds_keep <- load_file(dirname(range_rds), basename(range_rds), keep = a1-a3)

expect_equal(names(fst_keep), c("a1", "a2", "a3"), info = "Loading files with keep supports hyphen pattern ranges")
expect_equal(names(rds_keep), c("a1", "a2", "a3"), info = "Loading files with keep supports hyphen pattern ranges")


# Loading files with subset
fst_file <- system.file("extdata", "qol_example_data_fst.fst", package = "qol")
rds_file <- system.file("extdata", "qol_example_data_rds.rds", package = "qol")

fst_keep <- load_file(dirname(fst_file), basename(fst_file), where = first_person == 1)
rds_keep <- load_file(dirname(rds_file), basename(rds_file), where = first_person == 1)

expect_equal(collapse::funique(fst_keep[["first_person"]]), 1, info = "Loading files with subset")
expect_equal(collapse::funique(rds_keep[["first_person"]]), 1, info = "Loading files with subset")


# Loading files with subset works on original and renamed variables
fst_file <- system.file("extdata", "qol_example_data_fst.fst", package = "qol")
rds_file <- system.file("extdata", "qol_example_data_rds.rds", package = "qol")

fst_keep <- load_file(dirname(fst_file), basename(fst_file), keep = c(Sex = var1, aGe = var2), where = Sex  == 1)
rds_keep <- load_file(dirname(rds_file), basename(rds_file), keep = c(Sex = var1, aGe = var2), where = var1 == 1)

expect_equal(collapse::funique(fst_keep[["var1"]]), 1, info = "Loading files with subset works on original and renamed variables")
expect_equal(collapse::funique(rds_keep[["var1"]]), 1, info = "Loading files with subset works on original and renamed variables")


# Loading files with subset can handle SAS style conditions
fst_file <- system.file("extdata", "qol_example_data_fst.fst", package = "qol")

fst_keep <- load_file(dirname(fst_file), basename(fst_file), where = "15 <= age < 65 and sex == 2")

expect_equal(collapse::funique(fst_keep[["sex"]]), 2, info = "Loading files with subset can handle SAS style conditions")
expect_false(any(00:14  %in% fst_keep[["age"]]), info = "Loading files with subset can handle SAS style conditions")
expect_false(any(65:100 %in% fst_keep[["age"]]), info = "Loading files with subset can handle SAS style conditions")


# Loading files by reference returns an fst_table
fst_file <- system.file("extdata", "qol_example_data_fst.fst", package = "qol")

fst_ref <- load_file(dirname(fst_file), basename(fst_file), by_reference = TRUE)

expect_true(inherits(fst_ref, "fst_table"), info = "Loading files by reference returns an fst_table")


# Loading multiple files and stack them
fst_file <- system.file("extdata", "qol_example_data_fst.fst", package = "qol")
rds_file <- system.file("extdata", "qol_example_data_rds.rds", package = "qol")

fst_df <- load_file(dirname(fst_file), basename(fst_file))
rds_df <- load_file(dirname(rds_file), basename(rds_file))
all_df <- load_file_multi(c(fst_file, rds_file))

expect_equal(names(fst_df), names(all_df), info = "Loading multiple files and stack them")
expect_equal(collapse::fnrow(fst_df) + collapse::fnrow(rds_df),
             collapse::fnrow(all_df), info = "Loading multiple files and stack them")


# Loading multiple files and return as list
fst_file <- system.file("extdata", "qol_example_data_fst.fst", package = "qol")
rds_file <- system.file("extdata", "qol_example_data_rds.rds", package = "qol")

fst_df <- load_file(dirname(fst_file), basename(fst_file))
rds_df <- load_file(dirname(rds_file), basename(rds_file))
all_df <- load_file_multi(c(fst_file, rds_file), stack_files = FALSE)

expect_equal(names(fst_df), names(all_df[[1]]), info = "Loading multiple files and return as list")
expect_equal(fst_df, all_df[[1]], info = "Loading multiple files and return as list")
expect_equal(rds_df, all_df[[2]], info = "Loading multiple files and return as list")


# Loading multiple files with keep and stack them
fst_file <- system.file("extdata", "qol_example_data_fst.fst", package = "qol")
rds_file <- system.file("extdata", "qol_example_data_rds.rds", package = "qol")

fst_df <- load_file(dirname(fst_file), basename(fst_file), keep = c("sex", "age"))
rds_df <- load_file(dirname(rds_file), basename(rds_file), keep = c("income", "state"))
all_df <- load_file_multi(c(fst_file, rds_file), keep_list = list(c("sex", "age"), c("income", "state")))

expect_equal(names(all_df), c("sex", "age", "income", "state"), info = "Loading multiple files with keep and stack them")
expect_equal(collapse::fnrow(fst_df) + collapse::fnrow(rds_df),
             collapse::fnrow(all_df), info = "Loading multiple files with keep and stack them")


# Loading multiple files with keep and return as list
fst_file <- system.file("extdata", "qol_example_data_fst.fst", package = "qol")
rds_file <- system.file("extdata", "qol_example_data_rds.rds", package = "qol")

fst_df <- load_file(dirname(fst_file), basename(fst_file), keep = c("sex", "age"))
rds_df <- load_file(dirname(rds_file), basename(rds_file), keep = c("income", "state"))
all_df <- load_file_multi(c(fst_file, rds_file),
                          keep_list   = list(c("sex", "age"), c("income", "state")),
                          stack_files = FALSE)

expect_equal(names(fst_df), names(all_df[[1]]), info = "Loading multiple files with keep and return as list")
expect_equal(fst_df, all_df[[1]], info = "Loading multiple files with keep and return as list")
expect_equal(rds_df, all_df[[2]], info = "Loading multiple files with keep and return as list")


# Loading multiple files with an object passed into keep
keep_list   <- list(c("sex", "age"), c("income", "state"))
keep_vector <- c("sex", "age")

all_df <- load_file_multi(c(fst_file, rds_file),
                          keep_list   = keep_list,
                          stack_files = FALSE)

expect_equal(names(all_df[[1]]), c("sex", "age"), info = "Loading multiple files with an object passed into keep")
expect_equal(names(all_df[[2]]), c("income", "state"), info = "Loading multiple files with an object passed into keep")

all_df <- load_file_multi(fst_file,
                          keep_list   = keep_vector,
                          stack_files = FALSE)

expect_equal(names(all_df[[1]]), c("sex", "age"), info = "Loading multiple files with an object passed into keep")


# Loading multiple files and rename variables
fst_file <- system.file("extdata", "qol_example_data_fst.fst", package = "qol")
rds_file <- system.file("extdata", "qol_example_data_rds.rds", package = "qol")

all_df <- load_file_multi(c(fst_file, rds_file),
                          keep_list   = list(c("sex"    = var1, "age"   = var2),
                                             c("income" = var3, "state" = var4)),
                          stack_files = FALSE)

expect_equal(names(all_df[[1]]), c("var1", "var2"), info = "Loading multiple files and rename variables")
expect_equal(names(all_df[[2]]), c("var3", "var4"), info = "Loading multiple files and rename variables")


# Loading multiple files in reverse order
fst_file <- system.file("extdata", "qol_example_data_fst.fst", package = "qol")
rds_file <- system.file("extdata", "qol_example_data_rds.rds", package = "qol")

all_df     <- load_file_multi(c(fst_file, rds_file), stack_files = FALSE)
reverse_df <- load_file_multi(c(fst_file, rds_file), stack_files = FALSE, reverse = TRUE)

expect_equal(names(all_df), c(basename(fst_file), basename(rds_file)), info = "Loading multiple files in reverse order")
expect_equal(names(reverse_df), c(basename(rds_file), basename(fst_file)), info = "Loading multiple files in reverse order")
expect_equal(all_df[[1]], reverse_df[[2]], info = "Loading multiple files in reverse order")
expect_equal(all_df[[2]], reverse_df[[1]], info = "Loading multiple files in reverse order")


# Loading multiple files in reverse order assigns the keep list to the right files
reverse_keep <- load_file_multi(c(fst_file, rds_file),
                                keep_list   = list(c("sex", "age"), c("income", "state")),
                                stack_files = FALSE,
                                reverse     = TRUE)

expect_equal(names(reverse_keep[[1]]), c("income", "state"),
             info = "Loading multiple files in reverse order assigns the keep list to the right files")
expect_equal(names(reverse_keep[[2]]), c("sex", "age"),
             info = "Loading multiple files in reverse order assigns the keep list to the right files")

###############################################################################
# Saving
###############################################################################

# Saving file works correctly
fst_file <- tempfile(fileext = ".fst")
rds_file <- tempfile(fileext = ".rds")
on.exit(unlink(c(fst_file, rds_file)), add = TRUE)

dummy_df1 |> save_file(dirname(fst_file), basename(fst_file))
dummy_df1 |> save_file(dirname(rds_file), basename(rds_file))

expect_true(file.exists(fst_file), info = "Saving file works correctly")
expect_true(file.exists(rds_file), info = "Saving file works correctly")

fst_df <- load_file(dirname(fst_file), basename(fst_file))
rds_df <- load_file(dirname(rds_file), basename(rds_file))

expect_equal(dummy_df1, fst_df, info = "Saving file works correctly")
expect_equal(dummy_df1, rds_df, info = "Saving file works correctly")


# Saving file with keep works correctly
fst_file <- tempfile(fileext = ".fst")
rds_file <- tempfile(fileext = ".rds")
on.exit(unlink(c(fst_file, rds_file)), add = TRUE)

dummy_df1 |> save_file(dirname(fst_file), basename(fst_file), keep = c(sex, age, state))
dummy_df1 |> save_file(dirname(rds_file), basename(rds_file), keep = c(sex, age, state))

expect_true(file.exists(fst_file), info = "Saving file with keep works correctly")
expect_true(file.exists(rds_file), info = "Saving file with keep works correctly")

fst_df <- load_file(dirname(fst_file), basename(fst_file))
rds_df <- load_file(dirname(rds_file), basename(rds_file))

expect_equal(names(fst_df), c("sex", "age", "state"), info = "Saving file with keep works correctly")
expect_equal(names(rds_df), c("sex", "age", "state"), info = "Saving file with keep works correctly")


# Saving file with keep works for unquoted bare symbol
fst_file <- tempfile(fileext = ".fst")
rds_file <- tempfile(fileext = ".rds")
on.exit(unlink(c(fst_file, rds_file)), add = TRUE)

dummy_df1 |> save_file(dirname(fst_file), basename(fst_file), keep = sex)
dummy_df1 |> save_file(dirname(rds_file), basename(rds_file), keep = sex)

fst_df <- load_file(dirname(fst_file), basename(fst_file))
rds_df <- load_file(dirname(rds_file), basename(rds_file))

expect_equal(names(fst_df), "sex", info = "Saving file with keep works for unquoted bare symbol")
expect_equal(names(rds_df), "sex", info = "Saving file with keep works for unquoted bare symbol")


# Saving files with named list renames variables
fst_file <- tempfile(fileext = ".fst")
rds_file <- tempfile(fileext = ".rds")
on.exit(unlink(c(fst_file, rds_file)), add = TRUE)

dummy_df1 |> save_file(dirname(fst_file), basename(fst_file), keep = c(sex = var1, age = var2, state = var3))
dummy_df1 |> save_file(dirname(rds_file), basename(rds_file), keep = c(sex = var1, age = var2, state = var3))

fst_df <- load_file(dirname(fst_file), basename(fst_file))
rds_df <- load_file(dirname(rds_file), basename(rds_file))

expect_equal(names(fst_df), c("var1", "var2", "var3"), info = "Saving files with named list renames variables")
expect_equal(names(rds_df), c("var1", "var2", "var3"), info = "Saving files with named list renames variables")


# Saving files with keep supports colon ranges
fst_file <- tempfile(fileext = ".fst")
rds_file <- tempfile(fileext = ".rds")
on.exit(unlink(c(fst_file, rds_file)), add = TRUE)

dummy_df1 |> save_file(dirname(fst_file), basename(fst_file), keep = c(year, age:education))
dummy_df1 |> save_file(dirname(rds_file), basename(rds_file), keep = c(year, age:education))

fst_df <- load_file(dirname(fst_file), basename(fst_file))
rds_df <- load_file(dirname(rds_file), basename(rds_file))

expect_equal(names(fst_df), c("year", "age", "sex", "education"), info = "Saving files with keep supports colon ranges")
expect_equal(names(rds_df), c("year", "age", "sex", "education"), info = "Saving files with keep supports colon ranges")


# Saving files with keep supports hyphen pattern ranges
range_df <- data.frame(a1 = 1:3, a2 = 4:6, b = 7:9, a3 = 10:12)

fst_file <- tempfile(fileext = ".fst")
rds_file <- tempfile(fileext = ".rds")
on.exit(unlink(c(fst_file, rds_file)), add = TRUE)

range_df |> save_file(dirname(fst_file), basename(fst_file), keep = a1-a3)
range_df |> save_file(dirname(rds_file), basename(rds_file), keep = a1-a3)

fst_df <- load_file(dirname(fst_file), basename(fst_file))
rds_df <- load_file(dirname(rds_file), basename(rds_file))

expect_equal(names(fst_df), c("a1", "a2", "a3"), info = "Saving files with keep supports hyphen pattern ranges")
expect_equal(names(rds_df), c("a1", "a2", "a3"), info = "Saving files with keep supports hyphen pattern ranges")


# Saving file with subset works correctly
fst_file <- tempfile(fileext = ".fst")
rds_file <- tempfile(fileext = ".rds")
on.exit(unlink(c(fst_file, rds_file)), add = TRUE)

dummy_df1 |> save_file(dirname(fst_file), basename(fst_file), where = first_person == 1)
dummy_df1 |> save_file(dirname(rds_file), basename(rds_file), where = first_person == 1)

expect_true(file.exists(fst_file), info = "Saving file with subset works correctly")
expect_true(file.exists(rds_file), info = "Saving file with subset works correctly")

fst_df <- load_file(dirname(fst_file), basename(fst_file))
rds_df <- load_file(dirname(rds_file), basename(rds_file))

expect_equal(collapse::funique(fst_df[["first_person"]]), 1, info = "Saving file with subset works correctly")
expect_equal(collapse::funique(rds_df[["first_person"]]), 1, info = "Saving file with subset works correctly")


# Saving files with subset works on original and renamed variables
fst_file <- tempfile(fileext = ".fst")
rds_file <- tempfile(fileext = ".rds")
on.exit(unlink(c(fst_file, rds_file)), add = TRUE)

dummy_df1 |> save_file(dirname(fst_file), basename(fst_file), keep = c(sex = var1, age = var2), where = sex  == 1)
dummy_df1 |> save_file(dirname(rds_file), basename(rds_file), keep = c(sex = var1, age = var2), where = var1 == 1)

fst_df <- load_file(dirname(fst_file), basename(fst_file))
rds_df <- load_file(dirname(rds_file), basename(rds_file))

expect_equal(collapse::funique(fst_df[["var1"]]), 1, info = "Saving files with subset works on original and renamed variables")
expect_equal(collapse::funique(rds_df[["var1"]]), 1, info = "Saving files with subset works on original and renamed variables")


# Loading files with subset can handle SAS style conditions
fst_file <- tempfile(fileext = ".fst")
on.exit(unlink(fst_file), add = TRUE)

dummy_df1 |> save_file(dirname(fst_file), basename(fst_file), where = "15 <= age < 65 and sex == 2")

fst_df <- load_file(dirname(fst_file), basename(fst_file))

expect_equal(collapse::funique(fst_df[["sex"]]), 2, info = "Saving files with subset can handle SAS style conditions")
expect_false(any(00:14  %in% fst_df[["age"]]), info = "Saving files with subset can handle SAS style conditions")
expect_false(any(65:100 %in% fst_df[["age"]]), info = "Saving files with subset can handle SAS style conditions")


# Saving multiple files
fst_file <- tempfile(fileext = ".fst")
rds_file <- tempfile(fileext = ".rds")
on.exit(unlink(c(fst_file, rds_file)), add = TRUE)

save_file_multi(data_frame_list = list(dummy_df1, dummy_df2),
                file_list       = c(fst_file, rds_file))

expect_true(file.exists(fst_file), info = "Saving multiple files")
expect_true(file.exists(rds_file), info = "Saving multiple files")


# Saving multiple files with keep
fst_file <- tempfile(fileext = ".fst")
rds_file <- tempfile(fileext = ".rds")
on.exit(unlink(c(fst_file, rds_file)), add = TRUE)

save_file_multi(data_frame_list = list(dummy_df1, dummy_df2),
                file_list       = c(fst_file, rds_file),
                keep_list       = list(c("sex", "age"), c("income", "state")))

expect_true(file.exists(fst_file), info = "Saving multiple files with keep")
expect_true(file.exists(rds_file), info = "Saving multiple files with keep")

all_df <- load_file_multi(c(fst_file, rds_file), stack_files = FALSE)

expect_equal(names(all_df[[1]]), c("sex", "age"), info = "Saving multiple files with keep")
expect_equal(names(all_df[[2]]), c("income", "state"), info = "Saving multiple files with keep")


# Saving multiple files with an object passed into keep
fst_file <- tempfile(fileext = ".fst")
rds_file <- tempfile(fileext = ".rds")
on.exit(unlink(c(fst_file, rds_file)), add = TRUE)

keep_list   <- list(c("sex", "age"), c("income", "state"))
keep_vector <- c("sex", "age")

save_file_multi(data_frame_list = list(dummy_df1, dummy_df2),
                file_list       = c(fst_file, rds_file),
                keep_list       = keep_list)

all_df <- load_file_multi(c(fst_file, rds_file), stack_files = FALSE)

expect_equal(names(all_df[[1]]), c("sex", "age"), info = "Saving multiple files with an object passed into keep")
expect_equal(names(all_df[[2]]), c("income", "state"), info = "Saving multiple files with an object passed into keep")

unlink(c(fst_file, rds_file))

save_file_multi(data_frame_list = list(dummy_df1, dummy_df2),
                file_list       = c(fst_file, rds_file),
                keep_list       = keep_vector)

all_df <- load_file_multi(c(fst_file, rds_file), stack_files = FALSE)

expect_equal(names(all_df[[1]]), c("sex", "age"), info = "Saving multiple files with an object passed into keep")
expect_equal(names(all_df[[2]]), c("sex", "age"), info = "Saving multiple files with an object passed into keep")

###############################################################################
# Warning checks
###############################################################################

# Loading throws warning when variables are not in loaded file
fst_file <- system.file("extdata", "qol_example_data_fst.fst", package = "qol")
rds_file <- system.file("extdata", "qol_example_data_rds.rds", package = "qol")

load_file(dirname(fst_file), basename(fst_file), keep = "test")
expect_warning(print_stack_as_messages("WARNING"), "Variables not found:", info = "Loading throws warning when variables are not in loaded file")

load_file(dirname(rds_file), basename(rds_file), keep = "test")
expect_warning(print_stack_as_messages("WARNING"), "Variables not found:", info = "Loading throws warning when variables are not in loaded file")


# Saving sets fst as file extension if it is otherwise invalid
test_dir <- tempdir()

file <- "test_file"

expected_path1 <- file.path(test_dir, paste0(file, "1.fst"))
expected_path2 <- file.path(test_dir, paste0(file, "2.fst"))

on.exit(unlink(c(expected_path1, expected_path2)), add = TRUE)

dummy_df1 |> save_file(test_dir, paste0(file, "1"))
expect_warning(print_stack_as_messages("WARNING"), "No file extension provided in <file>. 'fst' will be used.", info = "Saving sets fst as file extension if it is otherwise invalid")

dummy_df1 |> save_file(test_dir, paste0(file, "2.test"))
expect_warning(print_stack_as_messages("WARNING"), "Only 'fst' or 'rds' are allowed as file extensions in <file>.", info = "Saving sets fst as file extension if it is otherwise invalid")

expect_true(file.exists(expected_path1), info = "Saving sets fst as file extension if it is otherwise invalid")
expect_true(file.exists(expected_path2), info = "Saving sets fst as file extension if it is otherwise invalid")

###############################################################################
# Abort checks
###############################################################################

# Abort libname on invalid path
my_path <- libname("Test")

expect_error(print_stack_as_messages("ERROR"), "Path does not exist: ", info = "Abort libname on invalid path")


# Loading aborts with invalid file path
file <- system.file("extdata", "qol_example_data_fst.fst", package = "qol")

load_file(dirname(file), "test.fst")
expect_error(print_stack_as_messages("ERROR"), "File does not exist:", info = "Loading aborts with invalid file path")


# Loading aborts with invalid file extension
temp_file1 <- tempfile(fileext = "")
temp_file2 <- tempfile(fileext = ".test")
write("test", temp_file1)
write("test", temp_file2)

load_file(dirname(temp_file1), basename(temp_file1))
expect_error(print_stack_as_messages("ERROR"), "No file extension provided in <file>.", info = "Loading aborts with invalid file extension")

load_file(dirname(temp_file2), basename(temp_file2))
expect_error(print_stack_as_messages("ERROR"), "Only 'fst' or 'rds' are allowed as file extensions in <file>.", info = "Loading aborts with invalid file extension")
on.exit(unlink(c(temp_file1, temp_file2)), add = TRUE)


# Saving file has write protection
fst_file <- tempfile(fileext = ".fst")
rds_file <- tempfile(fileext = ".rds")
on.exit(unlink(c(fst_file, rds_file)), add = TRUE)

dummy_df1 |> save_file(dirname(fst_file), basename(fst_file))
dummy_df1 |> save_file(dirname(rds_file), basename(rds_file))

expect_true(file.exists(fst_file), info = "Saving file has write protection")
expect_true(file.exists(rds_file), info = "Saving file has write protection")

dummy_df1 |> save_file(dirname(fst_file), basename(fst_file))
expect_error(print_stack_as_messages("ERROR"), "File already exists:", info = "Saving file has write protection")

dummy_df1 |> save_file(dirname(rds_file), basename(rds_file))
expect_error(print_stack_as_messages("ERROR"), "File already exists:", info = "Saving file has write protection")


# Saving file aborts with invalid keep variables
fst_file <- tempfile(fileext = ".fst")
on.exit(unlink(fst_file), add = TRUE)

dummy_df1 |> save_file(dirname(fst_file), basename(fst_file), keep = "test")

expect_error(print_stack_as_messages("ERROR"), "The provided variables to <keep>", info = "Saving file aborts with invalid keep variables")

expect_false(file.exists(fst_file), info = "Saving file aborts with invalid keep variables")


# Saving multiple files aborts if data frame and file list are of unequal lengths
fst_file <- tempfile(fileext = ".fst")
rds_file <- tempfile(fileext = ".rds")
on.exit(unlink(c(fst_file, rds_file)), add = TRUE)

save_file_multi(data_frame_list = list(dummy_df1), file_list = c(fst_file, rds_file))

expect_error(print_stack_as_messages("ERROR"), "Data frame and file list are of unequal lengths. Saving will be aborted.", info = "Saving multiple files aborts if data frame and file list are of unequal lengths")

expect_false(file.exists(fst_file), info = "Saving multiple files aborts if data frame and file list are of unequal lengths")
expect_false(file.exists(rds_file), info = "Saving multiple files aborts if data frame and file list are of unequal lengths")


set_no_print()
