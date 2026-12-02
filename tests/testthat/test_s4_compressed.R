test_that("vec_group_loc key returns same class for compressed", {
  cmp <- IRanges::CharacterList(as.list(letters), compress = TRUE)

  expect_identical(
    class(vec_group_loc(cmp)$key),
    class(cmp)
  )
})

test_that("vec_group_* is identical for A compressed list vs normal list", {
  lst <- as.list(letters)
  cmp <- IRanges::CharacterList(lst, compress = TRUE)

  expect_identical(
    vec_group_id(cmp),
    vec_group_id(lst)
  )

  expect_identical(
    vec_group_loc(cmp)$loc,
    vec_group_loc(lst)$loc
  )

  lst <- c(lst, lst)
  cmp <- IRanges::CharacterList(lst, compress = TRUE)

  expect_identical(
    vec_group_id(cmp),
    vec_group_id(lst)
  )

  expect_identical(
    vec_group_loc(cmp)$loc,
    vec_group_loc(lst)$loc
  )

  lst <- c(list("a", "b", c("a", "b"), "A"), lst)
  cmp <- IRanges::CharacterList(lst, compress = TRUE)

  expect_identical(
    vec_group_id(cmp),
    vec_group_id(lst)
  )

  expect_identical(
    vec_group_loc(cmp)$loc,
    vec_group_loc(lst)$loc
  )
})

test_that("vec_group_* is identical for character vector and as.list(character vector)", {
  let <- letters
  cmp <- IRanges::CharacterList(as.list(let), compress = TRUE)

  expect_identical(
    vec_group_id(cmp),
    vec_group_id(let)
  )

  expect_identical(
    vec_group_loc(cmp)$loc,
    vec_group_loc(let)$loc
  )
})
