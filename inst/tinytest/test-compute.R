set_no_print(TRUE)

###############################################################################
# Suppressing some functions messages because they only output the information
# on how much time they took.
###############################################################################

test_df <- data.frame(var1 = c("a", "a", "a", "b", "b"),
                      var2 = c(1, 2, 3, 4, 5),
                      var3 = c(10, 20, 30, 40, 50))


# Compute evaluates simple expressions
result_df <- test_df |> compute.(sum = var2 + var3)

expected <- test_df[["var2"]] + test_df[["var3"]]

expect_equal(result_df[["sum"]], expected, info = "Compute evaluates simple expressions")


# Compute supports evaluation of functions
result_df <- test_df |> compute.(col_sum = collapse::fsum(var2))

expected <- collapse::fsum(test_df[["var2"]])

expect_equal(collapse::funique(result_df[["col_sum"]]), expected, info = "Compute supports evaluation of functions")


# Compute supports qol functions
result_df <- test_df |> compute.(row_sum = row_calculation("sum", var2, var3))

expected <- test_df[["var2"]] + test_df[["var3"]]

expect_equal(result_df[["row_sum"]], expected, info = "Compute supports qol functions")


# Compute passes newly created variables to qol functions in the same call
result_df <- test_df |> compute.(new_var  = var2 * 10,
                                 new_mean = retain_stat(new_var, statistics = "mean"))

expect_equal(result_df[["new_var"]], c(10, 20, 30, 40, 50), info = "Compute passes new variables to qol functions")
expect_equal(collapse::funique(result_df[["new_mean"]]), 30, info = "Compute passes new variables to qol functions")


# Compute supports value assignment
result_df <- test_df |> compute.(var4 = 1, var5 = "Hello")

expect_equal(collapse::funique(result_df[["var4"]]), 1, info = "Compute supports value assignment")
expect_equal(collapse::funique(result_df[["var5"]]), "Hello", info = "Compute supports value assignment")


# Compute respects do_if filtering
result_df <- test_df |>
    do_if(var1 == "a") |>
        compute.(sum = var2 + var3) |>
    end_do()

expected <- test_df[["var2"]] + test_df[["var3"]]
expected[test_df[["var1"]] != "a"] <- NA

expect_equal(result_df[["sum"]], expected, info = "Compute respects do_if filtering")


# Compute overwrites existing variable
result_df <- test_df |> compute.(var2 = var3)

expect_true(!identical(result_df[["var2"]], test_df[["var2"]]), info = "Compute overwrites existing variable")
expect_equal(result_df[["var2"]], result_df[["var3"]], info = "Compute overwrites existing variable")


# Compute as do over loop
variables  <- c("NEW_VAR1", "NEW_VAR2")
values     <- c(1, 2)

do_over_df <- test_df |> compute.(variables = values)

expect_true(all(c("NEW_VAR1", "NEW_VAR2") %in% names(do_over_df)), info = "Compute as do over loop")
expect_true(collapse::funique(do_over_df[["NEW_VAR1"]]) == 1, info = "Compute as do over loop")
expect_true(collapse::funique(do_over_df[["NEW_VAR2"]]) == 2, info = "Compute as do over loop")


# Compute as do over loop treats vectors of length 1 as fixed values
variables  <- c("NEW_VAR1", "NEW_VAR2", "NEW_VAR3")
values     <- c(1, 2, 3)
multiplier <- 10

do_over_df <- test_df |> compute.(variables = values * multiplier)

expect_true(all(c("NEW_VAR1", "NEW_VAR2", "NEW_VAR3") %in% names(do_over_df)),
            info = "Compute as do over loop treats vectors of length 1 as fixed values")
expect_equal(collapse::funique(do_over_df[["NEW_VAR1"]]), 10,
             info = "Compute as do over loop treats vectors of length 1 as fixed values")
expect_equal(collapse::funique(do_over_df[["NEW_VAR2"]]), 20,
             info = "Compute as do over loop treats vectors of length 1 as fixed values")
expect_equal(collapse::funique(do_over_df[["NEW_VAR3"]]), 30,
             info = "Compute as do over loop treats vectors of length 1 as fixed values")


# Unresolvable character entries in a do over vector are treated as plain text
targets <- c("LABEL1", "LABEL2")
labels  <- c("Geschlecht", "Bildung")

text_df <- test_df |> compute.(targets = labels)

expect_equal(collapse::funique(text_df[["LABEL1"]]), "Geschlecht",
             info = "Unresolvable character entries in a do over vector are treated as plain text")
expect_equal(collapse::funique(text_df[["LABEL2"]]), "Bildung",
             info = "Unresolvable character entries in a do over vector are treated as plain text")


# Compute handles multiple assignments
variables  <- c("NEW_VAR1", "NEW_VAR2")
values     <- c(1, 2)

result_df <- test_df |> compute.(sum       = var2 + var3,
                                 col_sum   = collapse::fsum(var2),
                                 row_sum   = row_calculation("sum", var2, var3),
                                 var4      = 1,
                                 var5      = "Hello",
                                 variables = values)

expect_true(all(c("sum", "col_sum", "row_sum", "var4", "var5", "NEW_VAR1", "NEW_VAR2") %in% names(result_df)),
            info = "Compute handles multiple assignments")


# Compute evaluates calls sequentially
result_df <- test_df |> compute.(sum1 = var2 + var3,
                                 sum2 = sum1 + var2)

expected <- test_df[["var2"]] * 2 + test_df[["var3"]]

expect_equal(result_df[["sum2"]], expected, info = "Compute evaluates calls sequentially")


# Compute evaluates list passed as argument
symbol <- list(sum = "var2 + var3")

result_df <- test_df |> compute.(symbol)

expected <- test_df[["var2"]] + test_df[["var3"]]

expect_equal(result_df[["sum"]], expected, info = "Compute evaluates list passed as argument")


# Type conversions within compute. keep the type of the calculated value
result_df <- test_df |> compute.(var2 = as.character(var2))

expect_equal(result_df[["var2"]], as.character(test_df[["var2"]]), info = "Type conversions within compute. keep the type of the calculated value")

# Assigning a value of a different type makes the calculated type win
result_df <- test_df |> compute.(var1 = var2)

expect_equal(result_df[["var1"]], test_df[["var2"]], info = "Assigning a value of a different type makes the calculated type win")


# Compute supports calculations written over multiple lines
result_df <- test_df |> compute.(multiline_sum = var2 +
                                     var3)

expect_equal(result_df[["multiline_sum"]], test_df[["var2"]] + test_df[["var3"]],
             info = "Compute supports calculations written over multiple lines")

###############################################################################
# Warning checks
###############################################################################

# Adding multiple variables of the same name in compute throws a warning
result_df <- test_df |> compute.(var4 = 1, var4 = 2)

expect_message(print_stack_as_messages("NOTE"), "Duplicate variable name",
               info = "Adding multiple variables of the same name in compute throws a warning")
expect_true("var4" %in% names(result_df))
expect_equal(collapse::funique(result_df[["var4"]]), 2,
             info = "The last assignment to a duplicated variable name overwrites the earlier one")


# Inner notes are displayed when used inside compute
note_df <- test_df
note_df[["factor_var"]] <- factor(c("a", "a", "b", "b", "b"))

factor_format <- discrete_format("A" = "a", "B" = "b")

result_df <- note_df |> compute.(new_var = recode.(factor_var = factor_format))

expect_message(print_stack_as_messages("NOTE"), "is a factor variable",
               info = "Inner notes are displayed when used inside compute")


# Inner warnings are displayed when used inside compute
multilabel_format <- discrete_format("A" = 1:2, "B" = 2:3)

result_df <- test_df |> compute.(new_var = recode.(var2 = multilabel_format))

expect_warning(print_stack_as_messages("WARNING"), "is a multilabel",
               info = "Inner warnings are displayed when used inside compute")

###############################################################################
# Abort checks
###############################################################################

# Compute aborts with no assignment
result_df <- test_df |> compute.()

expect_error(print_stack_as_messages("ERROR"), "No assignments. Evaluation will be aborted.", info = "Compute aborts with no assignment")


# Compute aborts with no assignment
variables  <- c("NEW_VAR1", "NEW_VAR2", "NEW_VAR3")
values     <- c(1, 2)

do_over_df <- test_df |> compute.(variables = values)

expect_error(print_stack_as_messages("ERROR"), "Passed vectors are of unequal lengths.", info = "Compute aborts with no assignment")


# Inner errors are displayed when used inside compute
result_df <- test_df |> compute.(new_var = retain_value())

expect_error(print_stack_as_messages("ERROR"), "Must provide <values> to retain",
             info = "Inner errors are displayed when used inside compute")


set_no_print()
