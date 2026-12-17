precision_values <- c(33.9710038, 1 / 3, 0.1 + 0.2, 15000.123456789012,
                      1.5e-7, 123456789.123456789, 74, 0.75)

test_that("the JSON defaults return every double unchanged", {
  set.seed(1)
  values <- c(precision_values, stats::rnorm(500) * 10^sample(-8:8, 500, TRUE))
  json <- do.call(
    jsonlite::toJSON, c(list(x = values), novaRush:::getDefaultToJSONargs())
  )
  expect_identical(jsonlite::fromJSON(json), values)
})

test_that("whole numbers stay short", {
  json <- do.call(
    jsonlite::toJSON,
    c(list(x = list(a = 74, b = 2L, c = 0.75, d = 1e6)),
      novaRush:::getDefaultToJSONargs())
  )
  expect_identical(as.character(json), '{"a":74,"b":2,"c":0.75,"d":1000000}')
})

test_that("a transaction sends numbers at full precision", {
  captured <- NULL
  config <- setConfig(baseUrl = "http://fluree.test", ledger = "demo")
  testthat::local_mocked_bindings(
    .fluree_perform_request = function(method, url, headers, timeout, body) {
      captured <<- body
      list(status = 200L, text = '{"t":1}')
    },
    .package = "novaRush"
  )
  transaction <- list("@graph" = list(list(
    "@id" = "http://example.org/x",
    "http://example.org/values" = precision_values
  )))
  TransactionInstance$new(transaction, config, endpoint = "insert")$send()
  sent <- jsonlite::fromJSON(captured, simplifyVector = FALSE)
  expect_identical(
    unlist(sent[["@graph"]][[1]][["http://example.org/values"]]),
    precision_values
  )
})

test_that("a query sends numeric literals at full precision", {
  captured <- NULL
  config <- setConfig(baseUrl = "http://fluree.test", ledger = "demo")
  testthat::local_mocked_bindings(
    .fluree_perform_request = function(method, url, headers, timeout, body) {
      captured <<- body
      list(status = 200L, text = "[]")
    },
    .package = "novaRush"
  )
  QueryInstance$new(
    list(select = "?s", where = list(list("@id" = "?s", "ex:value" = 33.9710038))),
    config
  )$send()
  expect_match(as.character(captured), "33.971003799999998", fixed = TRUE)
  expect_identical(
    jsonlite::fromJSON(captured, simplifyVector = FALSE)$where[[1]][["ex:value"]],
    33.9710038
  )
})

test_that("filters and thresholds carry numbers at full precision", {
  expect_identical(novaRush:::filter_literal(33.9710038), "33.971003799999998")
  expect_identical(as.numeric(novaRush:::filter_literal(1 / 3)), 1 / 3)
  expect_identical(novaRush:::filter_literal(30), "30")
  expect_identical(novaRush:::filter_literal(30L), "30")
  expect_identical(novaRush:::filter_literal(1e6), "1000000")
  expect_identical(novaRush:::filter_literal(0.75), "0.75")
  expect_identical(novaRush:::filter_literal("a"), "\"a\"")
  expect_identical(novaRush:::filter_literal(TRUE), "true")
})

test_that("live Fluree returns the doubles it was sent", {
  skip_if_no_live_fluree()
  config <- live_fluree_config()
  createLedger(config)
  db <- FlureeInstance$new(config)$connect()
  entity_iri <- paste0(
    "https://data.nova.org/test/novarush/precision-",
    gsub("[^0-9]", "", format(Sys.time(), "%Y%m%dT%H%M%OS6", tz = "UTC")),
    "-", Sys.getpid()
  )
  db$insert(list("@graph" = list(list(
    "@id" = entity_iri,
    "https://data.nova.org/test/schema/measured" = precision_values
  ))))$send()
  result <- db$sparql(sprintf(
    "SELECT ?v WHERE { <%s> <https://data.nova.org/test/schema/measured> ?v }",
    entity_iri
  ))$send()
  returned <- sort(vapply(
    result$results$bindings, function(b) as.numeric(b$v$value), numeric(1)
  ))
  # Not expect_identical: Fluree 4.2.1 itself returns some doubles one unit in
  # the last place away from what it was sent. Rounding on our side would be
  # an error of 1e-5 or more.
  expect_equal(returned, sort(precision_values), tolerance = 1e-15)

  matches <- function(value) {
    length(db$query(list(
      select = list("?v"),
      where = list(
        list("@id" = entity_iri,
             "https://data.nova.org/test/schema/measured" = "?v"),
        list("filter", sprintf("(= ?v %s)", novaRush:::filter_literal(value)))
      )
    ))$send())
  }
  expect_identical(matches(33.9710038), 1L)
  expect_identical(matches(74), 1L)
})
