# The Jack Of All tRades Progression

The Jack Of All tRades offers to track ones progress. A persistent
progress file is saved to the users directory and is accesses when tasks
are finished.

`reset_progress()`: Resets the saved progress file after a security
question.

`complete_task()`: Enter a code from The Jack Of All tRades to update
the users progress.

`show_progress()`: Prints a list of all tasks to the console indicating
which of them are finished or still open.

## Usage

``` r
reset_progress()

complete_task(completed_id, ...)

show_progress()
```

## Arguments

- completed_id:

  A progress code for a finished task.

- ...:

  Is used internally to pass on progress files when called recursive.

## Value

`reset_progress()`: Returns NULL.

`complete_task()`: Returns an updated progress file or NULL.

`show_progress()`: Returns the console output as character.

## Examples

``` r
# Progress isn't deleted automatically, you have to answer the security question
# first to actually delete your progress.
# reset_progress()

# Complete a task
# complete_task("12345678")

# Show the current progress
# show_progress()
```
