test_that("regen_coin", {

  # regen coin
  coin1 <- build_example_coin(quietly = TRUE)

  # regen
  coin2 <- Regen(coin1, quietly = FALSE)

  expect_s3_class(coin2, "coin")
  expect_equal(coin2, coin1)

  # check if can't regen
  coin2$Log$can_regen <- FALSE
  expect_error(Regen(coin2))

})

test_that("regen_purse", {

  purse <- build_example_purse(up_to = "Treat", quietly = TRUE)

  purse2 <- Regen(purse, quietly = TRUE)

  expect_s3_class(purse2, "purse")
  expect_equal(purse2, purse)

})

test_that("change_ind", {

  # example
  coin <- build_example_coin(quietly = TRUE)
  icodes <- na.omit(coin$Meta$Ind$iCode[coin$Meta$Ind$Level == 1])

  # exclude two indicators and regenerate
  coin2 <- change_ind(coin, drop = c("LPI", "Forest"), regen = TRUE)

  expect_s3_class(coin2, "coin")

  #check imeta
  icodes_ <- na.omit(coin2$Meta$Ind$iCode[coin2$Meta$Ind$Level == 1])
  expect_setequal(icodes_, setdiff(icodes, c("LPI", "Forest")))

  #check idata
  idata <- get_dset(coin2, "Raw", also_get = "none")
  expect_setequal(names(idata), setdiff(icodes, c("LPI", "Forest")))

  # replace indicator
  coin3 <- change_ind(coin2, add = "LPI", regen = TRUE)

  icodes_ <- na.omit(coin3$Meta$Ind$iCode[coin3$Meta$Ind$Level == 1])
  expect_setequal(icodes_, setdiff(icodes, c("Forest")))

  #check idata
  idata <- get_dset(coin3, "Raw", also_get = "none")
  expect_setequal(names(idata), setdiff(icodes, c("Forest")))

})

test_that("partial Regen and remove_elements work downstream of global purse steps", {
  purse <- build_example_purse(quietly = TRUE)
  coin <- purse$coin[[1]]

  # GLOBAL_STEP_NO_REGEN marker is recorded and can_regen remains logical FALSE
  expect_false(coin$Log$can_regen)
  expect_true("GLOBAL_STEP_NO_REGEN" %in% names(coin$Log))

  # Full regen and upstream partial regen must error and list valid downstream options
  expect_error(Regen(coin), 'from = "Aggregate"')
  expect_error(Regen(coin, from = "Treat"), 'from = "Aggregate"')

  # Downstream partial regen succeeds and preserves results
  coin2 <- Regen(coin, from = "Aggregate", quietly = TRUE)
  expect_equal(coin2$Data$Aggregated, coin$Data$Aggregated)
  expect_false(coin2$Log$can_regen)

  # remove_elements works on a coin extracted from a globally normalised purse
  l_rem <- remove_elements(coin, Level = 3, dset = "Aggregated", iCode = "Index", quietly = TRUE)
  expect_true(is.list(l_rem))
  expect_true("MeanAbsDiff" %in% names(l_rem))

  # Purse-level downstream regen also works
  purse2 <- Regen(purse, from = "Aggregate", quietly = TRUE)
  expect_equal(purse2$coin[[1]]$Data$Aggregated, purse$coin[[1]]$Data$Aggregated)

  # When no downstream steps exist after the global barrier, error explains none are available
  purse_no_agg <- build_example_purse(up_to = "Normalise", quietly = TRUE)
  expect_error(Regen(purse_no_agg$coin[[1]]), "no downstream steps are available")
})

test_that("multiple global purse steps advance the non-regenerable barrier", {
  purse <- build_example_purse(up_to = "new_coin", quietly = TRUE)
  purse <- Impute(purse, dset = "Raw", f_i = "impute_panel")
  purse <- Treat(purse, dset = "Imputed")
  purse <- Normalise(purse, dset = "Treated", global = TRUE)
  purse <- Aggregate(purse, dset = "Normalised")

  coin <- purse$coin[[1]]
  log_names <- names(coin$Log)
  expect_gt(which(log_names == "GLOBAL_STEP_NO_REGEN"), which(log_names == "Treat"))
  expect_lt(which(log_names == "GLOBAL_STEP_NO_REGEN"), which(log_names == "Aggregate"))

  expect_error(Regen(coin, from = "Treat"), 'from = "Aggregate"')
  expect_no_error(Regen(coin, from = "Aggregate", quietly = TRUE))
})

test_that("coin with can_regen = FALSE and no GLOBAL_STEP_NO_REGEN marker is completely blocked", {
  coin <- build_example_coin(quietly = TRUE)
  coin$Log$can_regen <- FALSE
  coin$Log$message <- "Regeneration has been disabled."

  expect_error(Regen(coin), "Regeneration has been disabled.")
  expect_error(Regen(coin, from = "Aggregate"), "Regeneration has been disabled.")
})
