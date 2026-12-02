test_that("group_details2 returns NULL when ungrouped", {
  #ungrouped
  details <- group_details2(se_simple)
  expect_null(details)
})

test_that("group_details2 returns values for grouped rows", {
  # rows
  gse <- group_by(se_simple, rows(direction))
  details <- group_details2(gse)
  expect_s4_class(details, "DFrame")
  expect_identical(names(details), "rows")
  expect_s4_class(details$rows, "IndexGrouping")
})

test_that("group_details2 returns values for grouped cols", {
  # cols
  gse <- group_by(se_simple, cols(condition))
  details <- group_details2(gse)
  expect_s4_class(details, "DFrame")
  expect_identical(names(details), "cols")
  expect_s4_class(details$cols, "IndexGrouping")
})

test_that("group_details2 returns values for grouped rows and cols", {
  # cols
  gse <- group_by(se_simple, rows(direction), cols(condition))
  details <- group_details2(gse)
  expect_s4_class(details, "DFrame")
  expect_identical(names(details), c("rows", "cols"))
  expect_s4_class(details$rows, "ReplicatedTimes")
  expect_s4_class(unreplicate(details$rows, TRUE), "IndexGrouping")
  expect_s4_class(details$cols, "ReplicatedEach")
  expect_s4_class(unreplicate(details$cols, TRUE), "IndexGrouping")
})
