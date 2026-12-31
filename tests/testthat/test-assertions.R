# assert_scalar ----------------------------------------------------------------
test_that("assert_scalar works", {
   expect_no_error(assert_scalar("A"))
   expect_error(assert_scalar(1:2), regexp = "1:2 must be atomic and length 1L")
})

# assert_scalar_not_empty ------------------------------------------------------
test_that("assert_scalar_not_empty works", {
   expect_no_error(assert_scalar_not_empty("A"))
   expect_error(assert_scalar_not_empty(1:2), regexp = "1:2 must be atomic and length 1L")
   expect_error(assert_scalar_not_empty(Inf), regexp = "Inf is empty in some way.")
})

test_that("assertion messages name the caller's variable, not the wrapper's argument", {
   my_arg <- NULL
   expect_error(assert_scalar(my_arg),           regexp = "^my_arg must be atomic")
   expect_error(assert_scalar_not_empty(my_arg), regexp = "^my_arg must be atomic")
   expect_error(assert_dir_exists(my_arg),       regexp = "^my_arg is NULL")
   my_arg <- ""
   expect_error(assert_scalar_not_empty(my_arg), regexp = "^my_arg is empty in some way")
   my_arg <- " "
   expect_error(assert_scalar_not_empty(my_arg), regexp = "^my_arg is empty in some way")
   my_arg <- 1L
   expect_error(assert_type(my_arg, "character"), regexp = "^my_arg must be of type character")
})

# assert_type ------------------------------------------------------------------
test_that("assert_type works", {
   expect_no_error(assert_type("A", "character"))
   expect_error(assert_type(1, "integer"), regexp = "1 must be of type integer")
})

# assert_named_list ------------------------------------------------------------------
test_that("assert_named_list works", {
   expect_no_error(assert_named_list(list(a = 1, b = 2)))
   expect_error(assert_named_list(NULL), regexp = "NULL must be a named list")
   expect_error(assert_named_list(1), regexp = "1 must be a named list, not vector or data.frame \\(list names may not be whitespace\\)")
   expect_error(assert_named_list(data.frame()), regexp = "data.frame\\(\\) must be a named list, not vector or data.frame \\(list names may not be whitespace\\)")
   expect_error(assert_named_list(list(1)), regexp = "list\\(1\\) must be a named list, not vector or data.frame \\(list names may not be whitespace\\)")
   # name the argument, not its contents
   blank_name <- list(" " = 1)
   expect_error(assert_named_list(blank_name), regexp = "^blank_name must be a named list")
})

# assert_dir_exists ------------------------------------------------------------
test_that("assert_dir_exists works", {
   expect_no_error(assert_dir_exists("."))
   expect_error(assert_dir_exists("nonexistent")) # don't check the error message here since it may differ by OS
})
