context("test-parser.R")

test_that("Model parsing variety", {
  # Parse with no rhs and no specials
  parse1 <- model(us_deaths, no_specials(value))
  expect_equal(parse1[[1]][[1]]$fit, list())
  
  # Parse with no specials
  expect_warning(model(us_deaths, no_specials(value ~ rhs)), 
                 "Exogenous regressors are not supported")
  
  # Parse xreg
  parse_xreg <- model(us_deaths, specials(value ~ xreg(value, 3) + log(value)))
  expect_identical(parse_xreg[[1]][[1]]$fit$xreg[[1]], "xreg(value, 3)")
  
  parse_xreg <- model(us_deaths, specials(value ~ value + log(value)))
  expect_identical(parse_xreg[[1]][[1]]$fit$xreg[[1]], "xreg(value, log(value))")
  
  # Parse special
  parse_log5 <- model(us_deaths, specials(value ~ log5(value)))
  expect_identical(parse_log5[[1]][[1]]$fit$log5[[1]], logb(us_deaths$value, 5))
  
  # Parse specials using .vals
  parse_rnorm <- model(us_deaths, specials(value ~ rnorm(0,1)))
  expect_length(parse_rnorm[[1]][[1]]$fit$rnorm[[1]], NROW(us_deaths))
  
  # Parse multiple specials
  parse_multi <- model(us_deaths, specials(value ~ value + log(value) + rnorm(0,1) + log5(value)))
  expect_length(parse_multi[[1]][[1]]$fit, 3)
  expect_identical(parse_xreg[[1]][[1]]$fit$xreg[[1]], parse_multi[[1]][[1]]$fit$xreg[[1]])
  expect_identical(parse_log5[[1]][[1]]$fit$log5[[1]], parse_multi[[1]][[1]]$fit$log5[[1]])
  expect_identical(length(parse_rnorm[[1]][[1]]$fit$rnorm[[1]]), length(parse_multi[[1]][[1]]$fit$rnorm[[1]]))
  
  # Special causing error
  expect_warning(model(us_deaths, specials(value ~ oops())), "Not allowed")
  
  # Parse lhs transformation with no rhs
  parse_log1 <- model(us_deaths, specials(log(value)))
  mdl1_trans <- parse_log1[[1]][[1]]$transformation[[1]]
  log_trans <- new_transformation(
    function(value) log(value),
    function(value) exp(value)
  )
  expect_identical(capture.output(mdl1_trans), capture.output(log_trans))
  expect_equal(response_vars(parse_log1), "value")
  
  # Parse lhs transformation with rhs
  parse_log2 <- model(us_deaths, specials(log(value) ~ 1))
  mdl2_trans <- parse_log2[[1]][[1]]$transformation[[1]]
  expect_identical(capture.output(mdl1_trans), capture.output(mdl2_trans))
  expect_identical(response_vars(parse_log1), response_vars(parse_log2))
  
  # Parse lhs transformation with specials
  parse_log3 <- model(us_deaths, specials(log(value) ~ value + log(value) + rnorm(0,1) + log5(value)))
  mdl3_trans <- parse_log3[[1]][[1]]$transformation[[1]]
  expect_identical(capture.output(mdl1_trans), capture.output(mdl3_trans))
  expect_identical(response_vars(parse_log1), response_vars(parse_log3))
})


test_that("Model parsing scope", {
  # Test scoping without provided formula
  mdl <- eval({
    model(us_deaths, no_specials())
  }, envir = new_environment(list(no_specials = no_specials)))
  expect_equal(response_vars(mdl), "value")
  
  mdl <- eval({
    model(us_deaths, no_specials(value))
  }, envir = new_environment(list(no_specials = no_specials)))
  expect_equal(response_vars(mdl), "value")
  
  expect_error(
    eval({
      model(us_deaths, no_specials(nothing))
    }, envir = new_environment(list(no_specials = no_specials))),
    "nothing"
  )
  
  # Response variable from env
  mdl <- eval({
    something <- 1:72
    model(us_deaths, no_specials(something))
  }, envir = new_environment(list(no_specials = no_specials)))
  
  expect_equal(response_vars(mdl), "something")
  
  # Transformation from scalar
  mdl <- eval({
    scale <- pi
    model(us_deaths, no_specials(value/scale))
  }, envir = new_environment(list(no_specials = no_specials)))
  
  expect_equal(response_vars(mdl), "value")
  
  # Transformation from scalar in function env
  mdl <- eval({
    {function() {
      scale <- pi
      model(us_deaths, no_specials(value/scale))
    }} ()
  }, envir = new_environment(list(no_specials = no_specials)))
  
  expect_equal(response_vars(mdl), "value")
  
  # Specials missing values
  expect_warning(
    eval({
      model(us_deaths, specials(value ~ log5(mytrend)))
    }, envir = new_environment(list(specials = specials))),
    "mytrend"
  )
  
  # Specials with data from scope
  mdl <- eval({
    mytrend <- 1:72
    model(us_deaths, specials(value ~ log5(mytrend)))
  }, envir = new_environment(list(specials = specials)))
  
  expect_equal(mdl[[1]][[1]]$fit[[1]][[1]], log(1:72, 5))
})


test_that("Model formulas from the global environment snapshot values (#412)", {
  # Global values must be snapshotted, since .GlobalEnv isn't transported to future workers
  assign("test_412_val", 1:72, envir = globalenv())
  assign("value", 0, envir = globalenv())
  assign("specials", specials, envir = globalenv())
  on.exit(rm(list = c("test_412_val", "value", "specials"), envir = globalenv()))

  mdl <- eval(
    quote(specials(value ~ log5(test_412_val))),
    envir = globalenv()
  )
  snap <- snapshot_model_globals(mdl, data_cols = c("index", "value"))

  # The snapshot only adds values (skipping data columns) to the global scope
  formula_env <- rlang::get_env(snap$formula)
  expect_identical(parent.env(formula_env), globalenv())
  expect_equal(formula_env$test_412_val, 1:72)
  expect_false(exists("value", formula_env, inherits = FALSE))
  expect_identical(parent.env(snap$specials), formula_env)

  # The original model definition is unchanged
  expect_identical(rlang::get_env(mdl$formula), globalenv())
  expect_identical(parent.env(mdl$specials), globalenv())

  fit <- model(us_deaths, snap)
  expect_equal(fit[[1]][[1]]$fit[[1]][[1]], log(1:72, 5))
  expect_equal(model(us_deaths, mdl)[[1]][[1]]$fit[[1]][[1]], log(1:72, 5))
})

test_that("Model formulas can use global functions and late-bound values", {
  skip_if_not_installed("fable")
  env <- globalenv()
  assign("test_reg_fn", function(x) as.numeric(x) %% 12, envir = env)
  assign("test_scale", 1, envir = env)
  assign("test_logit", new_transformation(
    function(x) log(x / (1e5 - x)), function(x) 1e5 * exp(x) / (1 + exp(x))
  ), envir = env)
  assign("test_data", us_deaths, envir = env)
  on.exit(rm(list = c("test_reg_fn", "test_scale", "test_logit", "test_data"), envir = env))

  fit <- eval(quote(model(
    test_data,
    fn = fable::TSLM(value ~ test_reg_fn(index)),
    trans = fable::TSLM(test_logit(value) ~ trend())
  )), envir = env)
  expect_s3_class(fit$fn[[1]]$fit, "TSLM")
  expect_s3_class(fit$trans[[1]]$fit, "TSLM")

  # Global values are found when the model is estimated, not when it is specified
  spec <- eval(quote(fable::TSLM(value ~ I(test_scale * trend()))), envir = env)
  assign("test_scale", 2, envir = env)
  coef_2 <- tidy(model(us_deaths, spec))$estimate[2]
  assign("test_scale", 1, envir = env)
  coef_1 <- tidy(model(us_deaths, spec))$estimate[2]
  expect_equal(coef_2, coef_1 / 2)
})


test_that("Model response identification", {
  dt <- tsibble(
    idx = Sys.Date() - 1:10, GDP = rnorm(10), CPI = rnorm(10),
    index = idx
  )
  
  # Untransformed response
  mdl <- model(dt, no_specials(GDP))
  expect_equal(response_vars(mdl), "GDP")
  mdl <- model(dt, no_specials(resp(GDP)))
  expect_equal(response_vars(mdl), "GDP")
  
  # Scalar transformed response
  mdl <- model(dt, no_specials(GDP/pi))
  expect_equal(response_vars(mdl), "GDP")
  mdl <- model(dt, no_specials(resp(GDP)/pi))
  expect_equal(response_vars(mdl), "GDP")
  
  # Transformation with a tie
  mdl <- model(dt, no_specials(GDP/CPI))
  expect_equal(response_vars(mdl), "GDP/CPI")
  mdl <- model(dt, no_specials(resp(GDP)/CPI))
  mdl_trans <- mdl[[1]][[1]]$transformation[[1]]
  cpi_trans <- new_transformation(
    function(GDP) GDP/CPI,
    function(GDP) CPI * GDP
  )
  expect_identical(response_vars(mdl), "GDP")
  expect_identical(capture.output(mdl_trans), capture.output(cpi_trans))
  mdl <- model(dt, no_specials(GDP/resp(CPI)))
  mdl_trans <- mdl[[1]][[1]]$transformation[[1]]
  gdp_trans <- new_transformation(
    function(CPI) GDP/CPI,
    function(CPI) GDP/CPI
  )
  expect_equal(response_vars(mdl), "CPI")
  expect_identical(capture.output(mdl_trans), capture.output(gdp_trans))
})


test_that("formulas are parsed once for all series, unless the parse uses their data", {
  dt <- tsibble(
    k = rep(c("a", "b"), each = 5), idx = rep(1:5, 2), y = c(1:5, 11:15),
    key = k, index = idx
  )
  
  # The response is parsed once and shared by every series
  mdl <- model(dt, m = no_specials(log(y + 1)))
  expect_identical(mdl$m[[1]]$transformation, mdl$m[[2]]$transformation)
  
  # Length one values from the data are found for each series
  mdl <- model(dt, m = no_specials(log(y + mean(y))))
  expect_equal(get("mean(y)", get_env(mdl$m[[1]]$transformation[[1]])), 3)
  expect_equal(get("mean(y)", get_env(mdl$m[[2]]$transformation[[1]])), 13)
  
  # Back-transformations are checked with the data of each series
  spec <- no_specials(log(y + 1))
  estimate(dt[1:5, ], spec)
  expect_error(
    suppressWarnings(estimate(mutate(dt[6:10, ], y = -y), spec)),
    "valid back-transformation"
  )
})
