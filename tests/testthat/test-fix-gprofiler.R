# Regression tests for the g:Profiler ORA strategy (review items H1 and H4).

gp_term <- function(source, id, p, sig, term_size = 50, query_size = 10, k = 3) {
  list(source = source, native = id, name = paste("term", id), p_value = p, term_size = term_size,
       query_size = query_size, intersection_size = k, significant = sig,
       intersections = list(list("IDA"), list(), list("IEA")))
}

gp_reply <- function(terms, domains = list(`GO:BP` = 18000, KEGG = 8500)) {
  list(result = terms,
       meta = list(genes_metadata = list(query = list(query_1 = list(
                     ensgs = list("ENSG00000141510", "ENSG00000135679", "ENSG00000124762"),
                     mapping = list(TP53 = list("ENSG00000141510"), MDM2 = list("ENSG00000135679"),
                                    CDKN1A = list("ENSG00000124762"))))),
                   result_metadata = lapply(domains, function(d) list(domain_size = d))))
}

# Stub the HTTP call; returns an environment that records the request body.
stub_gprofiler <- function(reply, env = parent.frame()) {
  sent <- new.env()
  local_mocked_bindings(POST = function(url, body, ...) { sent$body <- jsonlite::fromJSON(body); structure(list(), class = "fake_resp") },
                        status_code = function(...) 200L,
                        content = function(...) jsonlite::toJSON(reply, auto_unbox = TRUE), .package = "httr", .env = env)
  sent
}

gp_params <- list(datasources = c("GO:BP", "KEGG"), threshold = 0.05, metric = "bonferroni")

test_that("a custom background asks g:Profiler for significant terms only (H1)", {
  sent <- stub_gprofiler(gp_reply(list(gp_term("KEGG", "KEGG:04115", 1e-4, TRUE))))
  out <- GProfilerORAStrategy$new()$run(c("TP53", "MDM2", "CDKN1A"), 9606, paste0("G", 1:30), gp_params)
  expect_false(sent$body$all_results)
  expect_equal(sent$body$domain_scope, "custom")
  expect_equal(out$result$Term_ID, "map04115")
  expect_equal(out$backgroundSize, 30)
})

test_that("terms g:Profiler flags as not significant are dropped (H1)", {
  stub_gprofiler(gp_reply(list(gp_term("GO:BP", "GO:0000001", 1e-6, TRUE), gp_term("GO:BP", "GO:0000002", 0.9, FALSE),
                               gp_term("KEGG", "KEGG:04115", 1, FALSE))))
  out <- GProfilerORAStrategy$new()$run(c("TP53", "MDM2", "CDKN1A"), 9606, paste0("G", 1:30), gp_params)
  expect_equal(out$result$Term_ID, "GO:0000001")
  stub_gprofiler(gp_reply(list(gp_term("GO:BP", "GO:0000002", 0.9, FALSE))))
  none <- GProfilerORAStrategy$new()$run(c("TP53", "MDM2", "CDKN1A"), 9606, paste0("G", 1:30), gp_params)
  expect_equal(nrow(none$result), 0)
})

test_that("each term carries its own source's domain size as background (H4)", {
  stub_gprofiler(gp_reply(list(gp_term("GO:BP", "GO:0000001", 1e-6, TRUE), gp_term("KEGG", "KEGG:04115", 1e-4, TRUE))))
  out <- GProfilerORAStrategy$new()$run(c("TP53", "MDM2", "CDKN1A"), 9606, NULL, gp_params)
  res <- out$result
  expect_equal(res$`Background Size`[res$Source == "GO:BP"], 18000)
  expect_equal(res$`Background Size`[res$Source == "KEGG"], 8500)
  expect_equal(out$backgroundSize, 18000)  # single size kept for display
  # FE from the per-row background: KEGG is not inflated by 18000/8500
  fe <- (res$`Intersection Size` / res$`Query size`) / (res$`Term Size` / res$`Background Size`)
  expect_equal(fe[res$Source == "KEGG"], (3 / 10) / (50 / 8500))
})

test_that("a custom background gives every term the custom size (H4)", {
  stub_gprofiler(gp_reply(list(gp_term("GO:BP", "GO:0000001", 1e-6, TRUE), gp_term("KEGG", "KEGG:04115", 1e-4, TRUE))))
  out <- GProfilerORAStrategy$new()$run(c("TP53", "MDM2", "CDKN1A"), 9606, paste0("G", 1:30), gp_params)
  expect_equal(out$result$`Background Size`, c(30, 30))
})
