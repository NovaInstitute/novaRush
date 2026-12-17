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
  sent <- 33.9710038
  db$insert(list("@graph" = list(list(
    "@id" = entity_iri,
    "https://data.nova.org/test/schema/measured" = list(
      "@value" = sent, "@type" = "http://www.w3.org/2001/XMLSchema#double"
    )
  ))))$send()
  result <- db$sparql(sprintf(
    "SELECT ?v WHERE { <%s> <https://data.nova.org/test/schema/measured> ?v }",
    entity_iri
  ))$send()
  expect_identical(as.numeric(result$results$bindings[[1]]$v$value), sent)
})
