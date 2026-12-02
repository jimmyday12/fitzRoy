# Legacy Tests - should remove eventually --------------------------------------
test_that("get_match_data work with different inputs", {
  skip_if_footywire_unreachable()

  footywire_resilient({
    expect_type(get_match_data(5000), "list")
    expect_error(get_match_data(1))
    expect_error(get_match_data("a"))
    expect_error(get_match_data())
    expect_error(get_match_data(1:2))
  })
})

test_that("old footywire stats functions are defunct", {
  expect_error(get_footywire_stats(5000), class = "defunctError")
  expect_error(get_footywire_stats(1), class = "defunctError")
  expect_error(get_footywire_stats("a"), class = "defunctError")
  expect_error(get_footywire_stats(), class = "defunctError")
  expect_error(get_footywire_stats(1:2), class = "defunctError")
  expect_error(update_footywire_stats(), class = "defunctError")
})
