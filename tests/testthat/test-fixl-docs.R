# Review items L64, L72 and L73: the OpenAPI document (api/openapi.R) matches what the routes accept and return.
# The spec is built the way api/run.R builds it, from the route files; nothing is served or fetched.

.fixl_spec <- function() {
  root <- normalizePath(testthat::test_path("..", ".."))
  withr::local_envvar(FLAME_DB = tempfile(fileext = ".sqlite"))
  e <- new.env(parent = globalenv())
  e$FLAME_ROOT <- root
  suppressMessages(source(file.path(root, "api", "helpers.R"), local = e))
  source(file.path(root, "api", "openapi.R"), local = e)
  pr <- plumber::pr()
  routes <- list()
  for (f in sort(list.files(file.path(root, "api", "routes"), pattern = "\\.R$", full.names = TRUE))) {
    name <- sub("\\.R$", "", basename(f))
    sub <- plumber::pr(f, envir = new.env(parent = e))
    pr <- plumber::pr_mount(pr, paste0("/api/v1/", name), sub)
    for (eps in sub$endpoints) for (ep in eps) for (v in ep$verbs) {
      p <- sub("(.)/$", "\\1", paste0("/api/v1/", name, gsub("<([a-zA-Z]+)>", "{\\1}", ep$path)))
      routes[[paste(v, p)]] <- paste(deparse(body(ep$getFunc())), collapse = "\n")
    }
  }
  pr <- plumber::pr_set_api_spec(pr, e$flame_openapi)
  list(spec = pr$getApiSpec(), routes = routes, e = e)
}
.fixl <- local({ x <- NULL; function() { if (is.null(x)) x <<- .fixl_spec(); x } })
.body_schema <- function(s, method, path) s$paths[[path]][[method]]$requestBody$content$`application/json`
.opts <- function(d) trimws(strsplit(sub("\\.$", "", sub("^[^:]*: ", "", d)), "|", fixed = TRUE)[[1]])

test_that("every body key names a real endpoint, and the spec serialises (L64)", {
  x <- .fixl()
  keys <- names(x$e$BODIES)
  have <- unlist(lapply(names(x$spec$paths), function(p) paste(toupper(names(x$spec$paths[[p]])), p)))
  expect_length(setdiff(keys, have), 0)
  expect_silent(jsonlite::toJSON(x$spec, auto_unbox = TRUE, null = "null"))
})

test_that("POST and PATCH endpoints that read a body document it, so Swagger sends one (L64 point 7)", {
  x <- .fixl()
  reads <- names(x$routes)[grepl("^(POST|PUT|PATCH) ", names(x$routes)) & grepl("body_of(req)", unlist(x$routes), fixed = TRUE)]
  expect_true(all(c("POST /api/v1/runs/{id}/gsea-plot", "POST /api/v1/comparisons/norma", "POST /api/v1/inputs/expression/km") %in% reads))
  missing <- Filter(function(k) { mp <- strsplit(k, " ")[[1]]; is.null(.body_schema(x$spec, tolower(mp[1]), mp[2])) }, reads)
  expect_length(missing, 0)
  # gsea-plot answers 400 "Choose at least one term." without terms: the example sends one.
  gp <- .body_schema(x$spec, "post", "/api/v1/runs/{id}/gsea-plot")
  expect_true("terms" %in% unlist(gp$schema$required))
  expect_length(gp$example$terms, 1)
})

test_that("the run view body lists only views and sort keys the code knows (L64 points 1-2)", {
  x <- .fixl()
  b <- .body_schema(x$spec, "post", "/api/v1/runs/{id}/view")
  expect_setequal(.opts(b$schema$properties$view$description), VIEW_IDS)
  sorts <- .opts(sub("\\. Other.*$", "", b$schema$properties$sortBy$description))
  sorts <- sub(" \\(.*$", "", sorts)
  expect_setequal(sorts, c("-log10Pvalue", "Term Coverage", "Gene Ratio", "Fold Enrichment", "NES"))
  # Each documented key really ranks by itself (apply_top_sort falls back to -log10Pvalue for unknown keys).
  d <- fake_results(); d$NES <- c(-1, 3, 2, -4)
  for (s in sorts) expect_identical(attr(apply_top_sort(d, "all", s), "sortBy"), s)
  expect_identical(attr(apply_top_sort(d, "all", "coverage"), "sortBy"), "-log10Pvalue")
  # Arena3D and NORMA take network views only (runs.R), and their examples use one.
  runs <- paste(readLines(file.path(x$e$FLAME_ROOT, "api", "routes", "runs.R")), collapse = "\n")
  for (op in c("arena3d", "norma")) {
    a <- .body_schema(x$spec, "post", sprintf("/api/v1/runs/{id}/%s", op))
    views <- .opts(sub(" \\(default.*$", "", a$schema$properties$view$description))
    expect_true(grepl(sprintf("if (!view %%in%% c(%s))", paste0('"', views, '"', collapse = ", ")), runs, fixed = TRUE), info = op)
    expect_true(a$example$view %in% views, info = op)
  }
})

test_that("overview-terms documents the kind and metric values the route matches (L72)", {
  x <- .fixl()
  b <- .body_schema(x$spec, "post", "/api/v1/comparisons/overview-terms")
  expect_setequal(unlist(b$schema$required), c("runIds", "kind", "metric"))
  expect_setequal(sub(" .*$", "", .opts(b$schema$properties$kind$description)), c("bubble", "pin"))
  m <- strsplit(b$schema$properties$metric$description, "; ")[[1]]
  pairs <- unlist(lapply(m, function(s) paste(sub(":.*$", "", s), .opts(s))))
  # Exactly the keys comparison_overview_terms switches on; anything else returns an empty list.
  code <- paste(deparse(body(comparison_overview_terms)), collapse = "\n")
  keys <- regmatches(code, gregexpr('["`](bubble|pin) [A-Za-z]+["`]', code))[[1]]
  expect_setequal(pairs, gsub('["`]', "", keys))
  expect_true(paste(b$example$kind, b$example$metric) %in% pairs)
})

test_that("the STRING score lists the values ppi_network keeps (L73)", {
  x <- .fixl()
  code <- paste(deparse(ppi_network), collapse = " ")
  m <- regmatches(code, regexpr("score %in% c\\([0-9L, ]+\\)", code))
  kept <- as.integer(regmatches(m, gregexpr("[0-9]+", m))[[1]])
  expect_setequal(kept, c(150L, 400L, 700L, 900L))
  for (p in c("/api/v1/utilities/ppi", "/api/v1/utilities/ppi/arena3d")) {
    sc <- .body_schema(x$spec, "post", p)$schema$properties$score
    expect_setequal(unlist(sc$enum), kept)
    expect_false(grepl("999", sc$description))
  }
  expect_false(grepl("150–999", paste(deparse(x$e$BODIES), collapse = " "), fixed = TRUE))
})

test_that("documented status codes match the routes: 201 on create, 200 or 202 on POST /runs (L64 points 4-5)", {
  x <- .fixl()
  for (k in c("POST /api/v1/workspace", "POST /api/v1/lists", "POST /api/v1/sources", "POST /api/v1/legacy", "GET /api/v1/legacy")) {
    mp <- strsplit(k, " ")[[1]]
    resp <- x$spec$paths[[mp[2]]][[tolower(mp[1])]]$responses
    expect_true("201" %in% names(resp), info = k)
    expect_false("200" %in% names(resp), info = k)
  }
  # The routes do answer 201 (legacy through .legacy_import).
  src <- function(f) paste(readLines(file.path(x$e$FLAME_ROOT, "api", "routes", f)), collapse = "\n")
  for (f in c("workspace.R", "lists.R", "sources.R", "legacy.R")) expect_match(src(f), "res$status <- 201", fixed = TRUE)
  runs <- x$spec$paths[["/api/v1/runs"]]$post$responses
  expect_true(all(c("200", "202") %in% names(runs)))
  expect_match(src("runs.R"), "res$status <- if (length(created) > 0) 202 else 200", fixed = TRUE)
  for (p in c("/api/v1/analyses", "/api/v1/variants")) expect_false("200" %in% names(x$spec$paths[[p]]$post$responses), info = p)
})

# ---- L104, L106, L108, L109: page texts agree with the server's settings and data ----

.page_text <- function(f) {
  root <- normalizePath(testthat::test_path("..", ".."))
  gsub("<[^>]+>", "", paste(readLines(file.path(root, "web", "src", "pages", f), encoding = "UTF-8", warn = FALSE), collapse = "\n"))
}

test_that("Help counts the Reactome species Flame offers (L106)", {
  tax <- TOOL_ORGANISMS$Reactome
  sci <- unique(sub("^(\\S+ \\S+).*$", "\\1", ORGANISMS$print_name[ORGANISMS$taxid %in% setdiff(tax, 9606)]))
  expect_length(sci, 13)   # two S. cerevisiae strains count once
  expect_match(.page_text("Help.tsx"), sprintf("inferred pathways for %d other species", length(sci)), fixed = TRUE)
})

test_that("GSEA help names the default sources and only C2 options that exist (L108)", {
  expect_true("KEGG" %in% GSEA_DEFAULT_DATASOURCES)
  expect_false("KEGG_MEDICUS" %in% GSEA_DEFAULT_DATASOURCES)
  c2 <- unlist(lapply(MSIGDB_COLLECTIONS, function(x) names(x$sources)))
  expect_true(all(c("KEGG", "KEGG_MEDICUS") %in% c2))
  expect_false(any(grepl("LEGACY", c2[grepl("KEGG", c2)])))
  help <- .page_text("Help.tsx")
  expect_false(grepl("KEGG legacy", help, fixed = TRUE))
  expect_match(help, "Hallmark, GO BP, Reactome and KEGG (current pathways from KEGG) are selected by default.", fixed = TRUE)
})

test_that("the API page gives the server's default job limit (L104)", {
  root <- normalizePath(testthat::test_path("..", ".."))
  h <- paste(readLines(file.path(root, "api", "helpers.R")), collapse = "\n")
  n <- regmatches(h, regexpr('FLAME_MAX_ACTIVE_JOBS", "[0-9]+"', h))
  n <- sub('.*"([0-9]+)"$', "\\1", n)
  expect_match(.page_text("Info.tsx"), sprintf("up to %s jobs queued or running per workspace", n), fixed = TRUE)
  expect_false(grepl("8 jobs in progress", .page_text("Info.tsx"), fixed = TRUE))
})

test_that("the Home volcano card describes the example it opens (L109)", {
  local_mocked_bindings(.tcga_tn = function() list(cancers = list(LIHC = list(genes = data.frame(gene = "TP53", log2FC = 1, q = 0.01)))))
  ex <- example_input("volcano")
  expect_match(ex$fileName, "liver")
  home <- paste(readLines(file.path(normalizePath(testthat::test_path("..", "..")), "web", "src", "pages", "Home.tsx"), warn = FALSE), collapse = "\n")
  card <- regmatches(home, regexpr("kind: 'volcano'[^}]*", home))
  expect_match(card, "Liver tumour vs normal liver (TCGA LIHC)", fixed = TRUE)
  expect_false(grepl("^[^:]*text: 'Dexamethasone", sub("^.*text: ", "text: ", card)))
})
