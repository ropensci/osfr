# setup -------------------------------------------------------------------

tree <- list(
  n0 = list(
    n01 = list(
      n011 = "n011",
      n012 = list(
        n0121 = "n0121"
      )
    ),
    n02 = list(
      n021 = "n021",
      n022 = "n022"
    ),
    n03 = "n03"
  )
)

# tests -------------------------------------------------------------------

test_that("tree coercion to character vector", {
  stree <- simplify_tree(tree)
  expect_length(stree, 9)
  expect_false(any(duplicated(stree)))
})

test_that("coerce tree leaf", {
  expect_error(simplify_tree(tree$n0$n03), "is.list\\(x\\) is not TRUE")
  expect_equal(
    simplify_tree(tree$n0["n03"]),
    c(n03 = "n03")
  )
})


# File system utilities ---------------------------------------------------

test_that("Reserved filenames are removed from osf-bound file paths", {
  expect_match(clean_osf_path("."),          ".")
  expect_match(clean_osf_path("/"),          ".")
  expect_match(clean_osf_path("../data"),    "data")
  expect_match(clean_osf_path("../../data"), "data")
  expect_match(clean_osf_path("./data"),     "data")
})


# URL utilities -----------------------------------------------------------

test_that("url_path() doesn't drop trailing slashes", {
  expect_equal(url_path("a/"), "a/")
})

test_that("url_path() removes multiple slashes", {
  expect_equal(url_path("a", "b"), "a/b")
  expect_equal(url_path("a/", "/b"), "a/b")
  expect_equal(url_path("a/", "/", "/b"), "a/b")
})

# API responses ----------------------------------------------------------

make_osf_error_response <- function(body, status = 503L) {
  url <- "https://api.osf.io/v2/nodes/example/"
  crul::HttpResponse$new(
    method = "get",
    url = url,
    status_code = status,
    content = charToRaw(body),
    request = list(url = list(url = url))
  )
}

test_that("OSF maintenance responses point users to the status page", {
  res <- make_osf_error_response(
    '{"meta":{"maintenance_mode":true,"status_page":"https://status.cos.io"}}'
  )
  err <- tryCatch(process_response(res), error = identity)
  expect_match(conditionMessage(err), "maintenance mode", fixed = TRUE)
  expect_match(conditionMessage(err), "https://status.cos.io", fixed = TRUE)
  expect_false(grepl("Please report this", conditionMessage(err), fixed = TRUE))
})

test_that("other server errors retain their existing diagnostics", {
  for (body in c('{"meta":{"maintenance_mode":false}}', "Service unavailable")) {
    res <- make_osf_error_response(body)
    err <- tryCatch(process_response(res), error = identity)
    expect_match(conditionMessage(err), "unexpected error", fixed = TRUE)
    expect_match(conditionMessage(err), "Status code: 503", fixed = TRUE)
    expect_match(conditionMessage(err), body, fixed = TRUE)
  }
  res <- make_osf_error_response('{"meta":{"maintenance_mode":true}}', 502L)
  expect_error(process_response(res), "Status code: 502", fixed = TRUE)
})
