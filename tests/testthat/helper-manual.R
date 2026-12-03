# test_that() under another name, for tests inside manual_*() functions. IDE
# test explorers list every literal test_that() call, but these only run when
# their function is called by hand.
manual_test_that <- testthat::test_that
