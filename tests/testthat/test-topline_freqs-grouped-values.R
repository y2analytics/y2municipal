test_that("grouped topline keeps answers that only appear in later groups", {
  dataset <- tibble::tibble(
    s_var = c(1, 2, 3, 2, NA),
    n_var = c(0, 50, 100, 100, 100),
    groups = c('group 1', 'group 1', 'group 2', 'group 3', 'group 2')
  ) |>
    dplyr::group_by(groups)

  frequencies <- topline_freqs(dataset, silently = TRUE)
  s_var <- dplyr::filter(frequencies, variable == 's_var')

  expect_equal(s_var$value, c('1', '2', '3'))
  expect_equal(s_var$`n group 1`, c(1, 1, 0))
  expect_equal(s_var$`n group 2`, c(0, 0, 1))
  expect_equal(s_var$`n group 3`, c(0, 1, 0))
  expect_equal(s_var$`result group 2`, c(0, 0, 1))
})

test_that("grouped topline counts match the ungrouped counts", {
  dataset <- tibble::tibble(
    s_var = c(1, 2, 3, 2, NA),
    groups = c('group 1', 'group 1', 'group 2', 'group 3', 'group 2')
  )
  grouped <- topline_freqs(dplyr::group_by(dataset, groups), silently = TRUE)
  ungrouped <- topline_freqs(dataset, silently = TRUE)

  expect_equal(
    rowSums(as.data.frame(grouped)[paste('n group', 1:3)]),
    ungrouped$n
  )
})
