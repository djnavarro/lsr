outcome <- c(1.4, 2.1, 3.0, 2.1, 3.2, 4.7, 3.5, 4.5, 5.4)
treatment1 <- factor(c(1, 1, 1, 2, 2, 2, 3, 3, 3))
treatment2 <- factor(c(1, 2, 3, 1, 2, 3, 1, 2, 3))
anova1 <- aov(outcome ~ treatment1)
anova2 <- aov(outcome ~ treatment1 + treatment2)

test_that("etaSquared example works (regression guard)", {
  expect_equal(etaSquared(anova1)[1], 0.5497229, tolerance = 1e-6)
  expect_equal(etaSquared(anova1)[2], 0.5497229, tolerance = 1e-6)

  expect_equal(etaSquared(anova2)[1, 1], 0.5497229, tolerance = 1e-6)
  expect_equal(etaSquared(anova2)[2, 1], 0.4305727, tolerance = 1e-6)
  expect_equal(etaSquared(anova2)[1, 2], 0.9653961, tolerance = 1e-6)
  expect_equal(etaSquared(anova2)[2, 2], 0.9562393, tolerance = 1e-6)
})

test_that("etaSquared returns a matrix with the right column names", {
  result <- etaSquared(anova1)
  expect_true(is.matrix(result))
  expect_equal(colnames(result), c("eta.sq", "eta.sq.part"))
})

test_that("etaSquared values are between 0 and 1", {
  result <- etaSquared(anova2)
  expect_true(all(result >= 0 & result <= 1))
})

test_that("etaSquared type = 1 and type = 2 agree for balanced one-way ANOVA", {
  # For a balanced one-way design, Type I and Type II SS are identical
  result1 <- etaSquared(anova1, type = 1)
  result2 <- etaSquared(anova1, type = 2)
  expect_equal(result1, result2, tolerance = 1e-10)
})

test_that("etaSquared type = 3 runs without error and returns a numeric matrix", {
  result <- etaSquared(anova1, type = 3)
  expect_true(is.matrix(result))
  expect_equal(colnames(result), c("eta.sq", "eta.sq.part"))
})

test_that("etaSquared anova = TRUE returns the extended table with 7 columns", {
  result <- etaSquared(anova1, anova = TRUE)
  expect_true(is.matrix(result))
  expect_equal(colnames(result), c("eta.sq", "eta.sq.part", "SS", "df", "MS", "F", "p"))
})

test_that("etaSquared errors on invalid type", {
  expect_error(etaSquared(anova1, type = 4), "type must be equal to 1,2 or 3")
  expect_error(etaSquared(anova1, type = "II"), "type must be equal to 1,2 or 3")
})

test_that("etaSquared errors when x is not a linear model", {
  expect_error(etaSquared(list(a = 1)), '"x" must be a linear model object')
  expect_error(etaSquared("not a model"), '"x" must be a linear model object')
})

test_that("etaSquared errors on invalid anova argument", {
  expect_error(etaSquared(anova1, anova = "yes"))
  expect_error(etaSquared(anova1, anova = NA))
})

test_that("etaSquared handles weighted one-way models across SS types", {
  df <- data.frame(
    g = factor(rep(c("a", "b", "c"), each = 6)),
    y = c(
      0.55, -0.42, 1.13, -1.04, 0.28, 0.91,
      -0.73, 0.62, -0.15, 1.38, -0.89, 0.14,
      0.47, -1.21, 0.84, -0.33, 0.69, -0.52
    )
  )
  w <- c(
    0.6, 1.4, 0.8, 1.9, 1.1, 0.7,
    1.6, 0.9, 1.3, 0.5, 1.8, 1.0,
    1.2, 0.6, 1.5, 0.8, 1.7, 1.1
  )
  m_weighted <- aov(y ~ g, data = df, weights = w)
  m0 <- lm(y ~ 1, data = df, weights = w)
  m1 <- lm(y ~ g, data = df, weights = w)
  ss_between <- anova(m0, m1)[["Sum of Sq"]][2]
  expected <- ss_between / (ss_between + deviance(m1))

  for (ss_type in c(1, 2, 3)) {
    res <- expect_silent(etaSquared(m_weighted, type = ss_type))
    expect_true(all(res >= 0 & res <= 1))
    expect_equal(res[1, "eta.sq"], expected, tolerance = 1e-10)
    expect_equal(res[1, "eta.sq.part"], expected, tolerance = 1e-10)
  }

  res_anova <- etaSquared(m_weighted, type = 2, anova = TRUE)
  expect_equal(res_anova["g", "SS"], ss_between, tolerance = 1e-10)
  expect_equal(res_anova["Residuals", "SS"], deviance(m1), tolerance = 1e-10)
})

test_that("etaSquared handles weighted two-way unbalanced models with interactions", {
  df <- data.frame(
    g = factor(c("a", "a", "a", "a", "b", "b", "b", "c", "c", "c", "c", "c")),
    h = factor(c("x", "x", "y", "y", "x", "y", "y", "x", "x", "y", "y", "y")),
    y = c(1.2, 0.4, 2.1, 1.7, 0.8, 1.5, 2.4, 3.1, 2.2, 1.1, 0.9, 1.8)
  )
  w <- c(0.5, 1.8, 1.2, 0.7, 1.5, 0.9, 1.3, 0.6, 1.9, 1.1, 0.8, 1.4)
  m <- aov(
    y ~ g * h,
    data = df,
    weights = w,
    contrasts = list(g = stats::contr.sum, h = stats::contr.sum)
  )

  # Reference Type II SS via weighted nested lm() comparisons
  m_no_g <- lm(y ~ h, data = df, weights = w)
  m_add <- lm(y ~ g + h, data = df, weights = w)
  m_no_h <- lm(y ~ g, data = df, weights = w)
  ss_g <- anova(m_no_g, m_add)[["Sum of Sq"]][2]
  ss_h <- anova(m_no_h, m_add)[["Sum of Sq"]][2]
  ss_gh <- anova(m_add, m)[["Sum of Sq"]][2]
  ss_res <- deviance(m)
  ss_tot <- deviance(lm(y ~ 1, data = df, weights = w))

  res2 <- expect_silent(etaSquared(m, type = 2))
  expect_true(all(res2 >= 0 & res2 <= 1))
  expect_equal(
    unname(res2[, "eta.sq"]),
    c(ss_g, ss_h, ss_gh) / ss_tot,
    tolerance = 1e-10
  )
  expect_equal(
    unname(res2[, "eta.sq.part"]),
    c(ss_g, ss_h, ss_gh) / (c(ss_g, ss_h, ss_gh) + ss_res),
    tolerance = 1e-10
  )

  res3 <- expect_silent(etaSquared(m, type = 3))
  mm_full <- stats::model.matrix(m)
  assign_vec <- attr(mm_full, "assign")
  ss3 <- vapply(
    1:3,
    function(term_idx) {
      red <- stats::lm.wfit(mm_full[, assign_vec != term_idx, drop = FALSE], df$y, w)
      sum(w * red$residuals^2) - ss_res
    },
    numeric(1)
  )
  expect_true(all(res3 >= 0 & res3 <= 1))
  expect_equal(unname(res3[, "eta.sq"]), ss3 / ss_tot, tolerance = 1e-10)
  expect_equal(unname(res3[, "eta.sq.part"]), ss3 / (ss3 + ss_res), tolerance = 1e-10)
})

test_that("etaSquared is invariant to weight scaling and handles zero weights and na.exclude", {
  df <- data.frame(
    g = factor(rep(c("a", "b", "c"), each = 4)),
    h = factor(rep(c("x", "y"), times = 6)),
    y = c(1.1, 2.3, 0.7, 1.9, 2.8, 1.4, 3.0, 2.1, 0.9, 1.6, 2.5, 1.2)
  )
  w <- c(0.7, 1.5, 0.9, 1.3, 1.8, 0.6, 1.1, 1.4, 0.8, 1.7, 1.2, 0.5)
  m_base <- aov(y ~ g * h, data = df, weights = w)
  m_scaled <- aov(y ~ g * h, data = df, weights = w * 3.5)

  for (ss_type in c(1, 2, 3)) {
    expect_equal(
      etaSquared(m_base, type = ss_type),
      etaSquared(m_scaled, type = ss_type),
      tolerance = 1e-10
    )
  }

  w_zero <- w
  w_zero[1] <- 0
  m_zero <- aov(y ~ g * h, data = df, weights = w_zero)
  m_drop <- aov(y ~ g * h, data = df[-1, ], weights = w[-1])
  for (ss_type in c(1, 2, 3)) {
    expect_equal(
      expect_silent(etaSquared(m_zero, type = ss_type)),
      etaSquared(m_drop, type = ss_type),
      tolerance = 1e-10
    )
  }

  df_na <- df
  df_na$y[1] <- NA
  m_na <- aov(y ~ g * h, data = df_na, weights = w, na.action = stats::na.exclude)
  for (ss_type in c(1, 2, 3)) {
    expect_equal(
      expect_silent(etaSquared(m_na, type = ss_type)),
      etaSquared(m_drop, type = ss_type),
      tolerance = 1e-10
    )
  }
})
