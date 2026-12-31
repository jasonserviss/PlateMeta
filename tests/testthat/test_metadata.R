context("metadata")

test_that("check that .processKeys outputs the expected result", {
  expect_identical(.processKeys(c("A.x", "A.y")), "A")
})

test_that("check that .layout outputs the expected result", {
  expect_true(tibble::is_tibble(.layout(384)))
  expect_true(tibble::is_tibble(.layout(96)))
})

test_that("check that .resolve works with nothing to resolve", {
  #setup input data
  wells <- dplyr::pull(testData[[3]], wells_in_plate)
  layout <- .layout(wells)
  base <- purrr::map_dfr(1:nrow(layout), function(x) testData[[3]]) |>
    dplyr::bind_cols(layout)
  bind1 <- dplyr::full_join(base, testData[[2]], by = "Column")
  keys1 <- .processKeys(colnames(bind1))
  
  #expected
  expected <- tibble::tibble()
  
  #output
  output <- purrr::map_dfc(keys1,  ~.resolve(bind1, .x))
  
  #test
  expect_identical(expected, output)
})

test_that("check that .resolve works with something to resolve", {
  #setup input data
  wells <- dplyr::pull(testData[[3]], wells_in_plate)
  layout <- .layout(wells)
  base <- purrr::map_dfr(1:nrow(layout), function(x) testData[[3]]) %>%
    dplyr::bind_cols(layout, .)
  resolved1 <- dplyr::full_join(base, testData[[2]], by = "Column")
  bind2 <- dplyr::full_join(resolved1, testData[[1]], by = "Well")
  keys2 <- .processKeys(colnames(bind2))
  
  #expected
  expected.sc.mult <- 48L
  expected.sc.new <- 8L
  expected.sc.sng <- 120L
  expected.sc.NA <- 208L
  expected.oc.X <- 61L
  expected.oc.Y <- 96L
  expected.oc.Z <- 3L
  expected.oc.NA <- 224L
  
  #output
  output <- purrr::map_dfc(keys2,  ~.resolve(bind2, .x))
  output.sc <- table(output$Sort_condition, useNA = "ifany")
  output.oc <- table(output$other_condition, useNA = "ifany")
  
  #test
  expect_identical(unname(output.sc["Multiplet"]), expected.sc.mult)
  expect_identical(unname(output.sc["new"]), expected.sc.new)
  expect_identical(unname(output.sc["Singlet"]), expected.sc.sng)
  expect_identical(unname(output.sc[is.na(names(output.sc))]), expected.sc.NA)
  
  expect_identical(unname(output.oc["X"]), expected.oc.X)
  expect_identical(unname(output.oc["Y"]), expected.oc.Y)
  expect_identical(unname(output.oc["Z"]), expected.oc.Z)
  expect_identical(unname(output.oc[is.na(names(output.sc))]), expected.oc.NA)
  
  expect_identical(.resolve(bind2, list()), bind2)
})

test_that("check that checkMeta errors when expected", {
  #check that unique_key exists
  tmp <- list(testData[[1]], testData[[2]], select(testData[[3]], -unique_key))
  expect_error(checkMeta(tmp), regexp = "unique_key key is missing from Plate sheet.")
  
  #check that file name matches unique key
  tmp <- testData
  names(tmp) <- rep("A", length(tmp))
  expect_error(checkMeta(tmp), regexp = "File name and unique_key do not match.")
  
  #check that the wells_in_plate variable is present in the Plate sheet
  tmp <- list(testData[[1]], testData[[2]], select(testData[[3]], -wells_in_plate))
  names(tmp) <- rep("test1", 3)
  expect_error(checkMeta(tmp), regexp = "wells_in_plate key missing from Plate sheet")
  
  #check that wells_in_plate is numeric
  tmp <- list(testData[[1]], testData[[2]], dplyr::mutate(testData[[3]], wells_in_plate = "A"))
  names(tmp) <- rep("test1", 3)
  expect_error(checkMeta(tmp), "wells_in_plate key must equal 384 or 96 or be the number of samples")
  
  #check that the Column key in the Columns sheet is present.
  tmp <- list(testData[[1]], select(testData[[2]], -Column), testData[[3]])
  names(tmp) <- rep("test1", 3)
  expect_error(checkMeta(tmp), regexp = "The Column key in the Columns sheet is missing.")
  
  #check that the Column key in the Columns sheet is correct.
  tmp <- list(testData[[1]], dplyr::mutate(testData[[2]], Column = c(NA, Column[-1])), testData[[3]])
  names(tmp) <- rep("test1", 3)
  expect_error(checkMeta(tmp), regexp = "The Column key in the Columns sheet is malformated.*")
  
  #check that the Well key in the Wells sheet is present.
  tmp <- list(select(testData[[1]], -Well), testData[[2]], testData[[3]])
  names(tmp) <- rep("test1", 3)
  expect_error(checkMeta(tmp), regexp = "The Well key in the Wells sheet is missing.")
  
  #check that the Wells key in the Wells sheet is correct.
  tmp <- list(dplyr::mutate(testData[[1]], Well = c(NA, Well[-1])), testData[[2]], testData[[3]])
  names(tmp) <- rep("test1", 3)
  expect_error(checkMeta(tmp), regexp = "The Well key in the Wells sheet is malformated.*")
})

test_that("check that .datesFormat outputs the expected result", {
  expect_is(dplyr::pull(testData[[3]], sample_recieve_date), "Date")
  
  #no date present
  tmp <- list(testData[[1]], testData[[2]], select(testData[[3]], -sample_recieve_date))
  expect_identical(tmp, .datesFormat(tmp))
  
  #malformatted dates
  tmp <- list(testData[[1]], testData[[2]], dplyr::mutate(testData[[3]], sample_recieve_date = "2018102"))
  expect_warning(.datesFormat(tmp))
  
  tmp <- list(testData[[1]], testData[[2]], dplyr::mutate(testData[[3]], sample_recieve_date = "2018-20-02"))
  expect_warning(.datesFormat(tmp))
})

test_that("check that resolvePlateMeta outputs the expected result", {
  output <- resolvePlateMeta(testData)
  expect_true(tibble::is_tibble(output))
  
  #check that all conflicts are resolved
  expect_false(all(stringr::str_detect(colnames(output), "\\.x$")))
  expect_false(all(stringr::str_detect(colnames(output), "\\.y$")))
  
  #check all columns present
  expected <- purrr::map(testData, colnames) %>% unlist() %>% unique()
  expect_true(all(expected %in% colnames(output)))
  
  #check dimensions
  expect_identical(nrow(output), 384L)
  expect_identical(ncol(output), 15L)
})

test_that("check that getPlateMeta outputs the expected result", {
  p <- system.file("testdata", package = "PlateMeta", mustWork = TRUE)
  output <- getPlateMeta(plate = "test1", path = p, local = TRUE)
  expect_is(output, "list")
  expect_identical(unique(names(output)), "test1")
  expect_true(all(unlist(purrr::map(output, tibble::is_tibble))))
  expect_identical(length(output), 3L)
})

