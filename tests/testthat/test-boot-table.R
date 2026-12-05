# boot_table() lives in the shipped app script; evaluate only the functions needed.
load_boot_table <- function() {
  ex <- parse(file = system.file("app", "app.R", package = "csemapp"), encoding = "UTF-8")
  keep <- vapply(ex, function(e) {
    is.call(e) && identical(as.character(e[[1]]), "<-") && as.character(e[[2]])[1] %in% c("ci_fun", "boot_table")
  }, logical(1))
  env <- new.env(parent = asNamespace("stats"))
  for (e in ex[keep]) eval(e, env)
  env$boot_table
}

test_that("one-tailed bootstrap test is directional", {
  boot_table <- load_boot_table()
  set.seed(1); n <- 200
  M <- cbind(pos = rnorm(500, .30, .05), neg = rnorm(500, -.30, .05))
  O <- c(pos = .30, neg = -.30)
  up   <- boot_table(O, M, n, .05, FALSE, FALSE, +1)
  down <- boot_table(O, M, n, .05, FALSE, FALSE, -1)
  expect_equal(up$Significant, c("Yes", "No"))       # opposite-direction effect never significant
  expect_equal(down$Significant, c("No", "Yes"))
  expect_gt(up$`P values`[2], 0.5); expect_gt(down$`P values`[1], 0.5)
  expect_lt(up[[5]][2], 0)                           # T keeps its sign
  expect_true(all(is.na(up[[8]])) && !any(is.na(up[[7]])))  # one-sided bound only
})

test_that("t(n - 1) is the default reference distribution and the normal is optional", {
  boot_table <- load_boot_table()
  set.seed(2); n <- 30
  M <- cbind(x = rnorm(500, .2, .1)); O <- c(x = .2)
  tt <- O / sd(M[, 1])
  two <- boot_table(O, M, n, .05, TRUE, FALSE)
  expect_equal(two$`P values`, 2 * (1 - pt(abs(tt), n - 1)), ignore_attr = TRUE)
  nrm <- boot_table(O, M, n, .05, TRUE, FALSE, ref = "norm")
  expect_equal(nrm$`P values`, 2 * (1 - pnorm(abs(tt))), ignore_attr = TRUE)
  expect_gt(two$`P values`, nrm$`P values`)          # t is more conservative
})
