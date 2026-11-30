set_no_print(TRUE)

###############################################################################
# Suppressing some functions messages because they only output the information
# on how much time they took.
###############################################################################

dummy_df <- dummy_data(10)


# Add extensions to limited variables
new_names_df <- dummy_df |> add_extension(9, c("sum", "pct"))

expect_true(all(c("age_sum", "sex_pct") %in% names(new_names_df)), info = "Add extensions to limited variables")


# Add extensions to all remaining variables
new_names_df <- dummy_df |> add_extension(5, c("sum", "pct"), reuse = "last")

expect_true("weight_pct" %in% names(new_names_df), info = "Add extensions to all remaining variables")


# Renaming multiple variables
new_names_df <- dummy_df |> rename_multi("sex" = "var1", "age" = "var2")

expect_true(all(c("var1", "var2") %in% names(new_names_df)), info = "Renaming multiple variables")
expect_true(!all(c("sex", "age")  %in% names(new_names_df)), info = "Renaming multiple variables")


# Renaming multiple variables without quotation marks
new_names_df <- dummy_df |> rename_multi(sex = var1, age = var2)

expect_true(all(c("var1", "var2") %in% names(new_names_df)), info = "Renaming multiple variables without quotation marks")
expect_true(!all(c("sex", "age")  %in% names(new_names_df)), info = "Renaming multiple variables without quotation marks")


# Renaming multiple variables using vectors
old_names <- c("sex",  "age")
new_names <- c("var1", "var2")

new_names_df <- dummy_df |> rename_multi(old_names = new_names)

expect_true(all(c("var1", "var2") %in% names(new_names_df)), info = "Renaming multiple variables without quotation marks")
expect_true(!all(c("sex", "age")  %in% names(new_names_df)), info = "Renaming multiple variables without quotation marks")


# Renaming a single variable and a vector of variables in one call
old_names <- c("weight", "income")
new_names <- c("var1", "var2")

new_names_df <- dummy_df |> rename_multi("sex" = "var3", old_names = new_names)

expect_true(all(c("var1", "var2", "var3") %in% names(new_names_df)), info = "Renaming a single variable and a vector of variables in one call")

new_names_df <- dummy_df |> rename_multi(old_names = new_names, "sex" = "var3")

expect_true(all(c("var1", "var2", "var3") %in% names(new_names_df)), info = "Renaming a single variable and a vector of variables in one call")


# Renaming multiple vectors and single variables in between
old_names_1 <- c("weight", "income")
new_names_1 <- c("var1", "var2")
old_names_2 <- c("education", "balance")
new_names_2 <- c("var3", "var4")

new_names_df <- dummy_df |> rename_multi(sex         = var5,
                                         old_names_1 = new_names_1,
                                         age         = var6,
                                         old_names_2 = new_names_2)

expect_true(all(c("var1", "var2", "var3", "var4", "var5", "var6") %in% names(new_names_df)),
            info = "Renaming multiple vectors and single variables in between")


# Renaming with copy keeps the original variables and adds renamed copies
copy_df <- dummy_df |> rename_multi("sex" = "var1", "age" = "var2", copy = TRUE)

expect_true(all(c("sex", "age", "var1", "var2") %in% names(copy_df)), info = "Renaming with copy keeps the original variables")
expect_equal(copy_df[["var1"]], dummy_df[["sex"]], info = "Renaming with copy keeps the original variables")
expect_equal(copy_df[["var2"]], dummy_df[["age"]], info = "Renaming with copy keeps the original variables")


# Renaming based on first row in data frame
test_df <- data.frame(
              var1 = c("id", 1, 2, 3),
              var2 = c(NA, "a", "b", "c"),
              var3 = c("value", 1, 2, 3),
              var4 = c("", "a", "b", "c"),
              var5 = c(1, 2, 3, 4))

result_df <- test_df |> first_row_as_names()

expect_equal(names(result_df), c("id", "var2", "value", "var4", "1"), info = "Renaming based on first row in data frame")
expect_equal(nrow(test_df) - 1, nrow(result_df), info = "Renaming based on first row in data frame")


# Renaming based on first row uses numeric values as names
numeric_header_df <- data.frame(
              x1 = c(2017, 1, 3),
              x2 = c(2018, 2, 4),
              x3 = c("Min", 5, 6))

result_df <- numeric_header_df |> first_row_as_names()

expect_equal(names(result_df), c("2017", "2018", "Min"),
             info = "Renaming based on first row uses numeric values as names")


# Renaming doesnt overwrite if new variable name is already in data frame
new_names_df <- dummy_df |> rename_multi("sex" = "age", "education" = "edu", "state" = "weight")

expect_true(all(c("sex", "edu", "state") %in% names(new_names_df)), info = "Renaming aborts if new variable name is already in data frame")

###############################################################################
# Abort checks
###############################################################################

# Renaming aborts if old variable name not found in data frame
new_names_df <- dummy_df |> rename_multi("var1" = "var2")

expect_error(print_stack_as_messages("ERROR"), "The provided <old name> '", info = "Renaming aborts if old variable name not found in data frame")


# Renaming aborts if old and new name vectors differ in length
old_names <- c("sex", "age")
new_names <- "var1"

new_names_df <- dummy_df |> rename_multi(old_names = new_names)

expect_error(print_stack_as_messages("ERROR"), "differ in length", info = "Renaming aborts if old and new name vectors differ in length")


set_no_print()
