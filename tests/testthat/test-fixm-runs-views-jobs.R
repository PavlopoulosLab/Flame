# Review items M42, M43, M48, M49, M51, M52, M53, M67, M70, M73, M75, M76: result views,
# Arena3D/NORMA exports, analyses and background jobs. No network: services are stubbed.

.rvj_api_env <- function() {
  root <- normalizePath(testthat::test_path("..", ".."))
  e <- new.env(parent = globalenv())
  e$FLAME_ROOT <- root
  Sys.setenv(FLAME_DB = tempfile(fileext = ".sqlite"))
  suppressMessages(source(file.path(root, "api", "helpers.R"), local = e))
  source(file.path(root, "api", "jobs.R"), local = e)
  withr::defer(try(DBI::dbDisconnect(e$.flame_db$con), silent = TRUE), envir = parent.frame())
  e
}

# The route handler in an api/routes file whose body mentions `marker`
.rvj_route <- function(e, file, marker) {
  env <- new.env(parent = e)
  fns <- list()
  for (x in parse(file.path(e$FLAME_ROOT, "api", "routes", file))) {
    v <- eval(x, env)
    if (is.function(v) && grepl(marker, paste(deparse(body(v)), collapse = "\n"), fixed = TRUE)) fns <- c(fns, v)
  }
  fns[[1]]
}

.rvj_call <- function(handler, body = NULL, ...) {
  res <- new.env(); res$status <- 200L; res$setHeader <- function(...) invisible(NULL)
  out <- handler(req = list(HTTP_X_FLAME_WORKSPACE = "", body = body), res = res, ...)
  list(status = res$status, body = out)
}

# A results table with `n` terms, each hitting a random set of genes.
.rvj_results <- function(n, genes = paste0("G", 1:300), hits = 3:40, seed = 1) {
  set.seed(seed)
  ids <- sprintf("GO:%07d", seq_len(n))
  p <- sort(runif(n, 1e-10, 0.04))
  data.frame(Source = "GO:BP", Term_ID = ids, Function = paste("term", seq_len(n)),
             `P-value` = p, `-log10Pvalue` = -log10(p), `Term Size` = 100, `Query size` = 300,
             `Intersection Size` = 5, `Gene Ratio` = 0.1, `Term Coverage %` = 5, `Fold Enrichment` = 2,
             `Positive Hits` = vapply(seq_len(n), function(i) paste(sample(genes, sample(hits, 1)), collapse = ","), ""),
             Term_ID_noLinks = ids, check.names = FALSE, stringsAsFactors = FALSE)
}

# The implementations before the fix, as references for the results.
.rvj_old_tt <- function(data) {
  pairs <- .term_pairs(data); terms <- unique(as.character(data$Term_ID_noLinks))
  genesBy <- split(pairs$gene, pairs$term)
  grid <- expand.grid(a = terms, b = terms, stringsAsFactors = FALSE)
  common <- mapply(function(a, b) length(intersect(genesBy[[a]], genesBy[[b]])), grid$a, grid$b)
  total <- mapply(function(a, b) length(union(genesBy[[a]], genesBy[[b]])), grid$a, grid$b)
  keep <- common > 0
  data.frame(source = grid$a[keep], target = grid$b[keep], common = common[keep], total = total[keep],
             similarity = round(common[keep] / total[keep] * 100, 2), stringsAsFactors = FALSE)
}
.rvj_old_gg <- function(data) {
  pairs <- .term_pairs(data)
  m <- merge(pairs, pairs, by = "term")
  agg <- stats::aggregate(term ~ gene.x + gene.y, data = m, FUN = length)
  data.frame(source = agg$gene.x, target = agg$gene.y, shared = agg$term, stringsAsFactors = FALSE)
}
.rvj_old_ssgsea <- function(m, sets, alpha = 0.25) {
  sapply(seq_len(ncol(m)), function(j) {
    x <- m[, j]; o <- order(x, decreasing = TRUE); g <- rownames(m)[o]; r <- abs(rank(x)[o])^alpha
    vapply(sets, function(s) {
      hit <- g %in% s; nh <- sum(hit)
      if (nh < 3 || nh == length(g)) return(NA_real_)
      ph <- cumsum(hit * r) / sum(r[hit]); pm <- cumsum(!hit) / (length(g) - nh)
      sum(ph - pm)
    }, 0)
  })
}

test_that("M43/M49: term-term and gene-gene pairs match the old pairwise code", {
  r <- .rvj_results(60, genes = c(paste0("g", 1:150), "Abc", "abd", "ABE"), hits = 1:20, seed = 2)
  new <- term_similarity_edges(r); rownames(new) <- NULL
  expect_equal(new, .rvj_old_tt(r))
  new <- gene_cooccurrence_edges(r); rownames(new) <- NULL
  expect_equal(new, .rvj_old_gg(r))
  # Still right on the shared fixture.
  tt <- term_similarity_edges(fake_results())
  expect_equal(tt$similarity[tt$source == "GO:1" & tt$target == "GO:2"], round(3 / 7 * 100, 2))
  expect_equal(nrow(term_similarity_edges(fake_results()[0, ])), 0)
})

test_that("M43/M49: 'all' on the pairwise views is capped and quick", {
  r <- .rvj_results(800, hits = 40:80)
  for (v in c("heatmap-tt", "heatmap-gg", "network-tt", "network-gg")) {
    t0 <- Sys.time()
    x <- build_view(r, v, top = .Machine$integer.max, settings = list(similarityCutoff = 90, minShared = 60))
    expect_lt(as.numeric(difftime(Sys.time(), t0, units = "secs")), 20)
    expect_equal(x$shownCount, PAIRWISE_VIEW_MAX_TERMS, info = v)
    expect_equal(x$topCap, PAIRWISE_VIEW_MAX_TERMS, info = v)
    expect_equal(x$filteredCount, 800, info = v)
  }
  # Heatmap cells are a data frame, sent as the same JSON records.
  hm <- build_view(r, "heatmap-tt", top = 10)
  expect_null(hm$topCap)
  expect_s3_class(hm$cells, "data.frame")
  j <- jsonlite::fromJSON(jsonlite::toJSON(hm["cells"], auto_unbox = TRUE, dataframe = "rows"), simplifyVector = FALSE)
  expect_named(j$cells[[1]], c("source", "target", "common", "total", "similarity"))
  # Other views still show every term.
  expect_equal(build_view(r, "table", top = .Machine$integer.max)$shownCount, 800)
})

test_that("M52: a term whose ID is also one of its genes gets a network", {
  r <- fake_results()
  r$Term_ID[1] <- r$Term_ID_noLinks[1] <- "A"          # term "A" (e.g. a regulon) hits gene "A"
  v <- build_view(r, "network-tg", top = 10)
  ids <- vapply(v$network$nodes, `[[`, "", "id")
  expect_false(anyDuplicated(ids) > 0)
  gene <- Filter(function(n) identical(n$kind, "gene") && identical(n$label, "A"), v$network$nodes)
  expect_length(gene, 1)
  expect_equal(gene[[1]]$id, "gene:A")
  expect_true("A" %in% ids)                              # the term keeps its own ID
  # Genes without a clash keep their plain IDs.
  expect_true("B" %in% ids)
  # NORMA names the gene by its symbol.
  p <- norma_payload_for_view(r, "network-tg", top = 10)
  targets <- vapply(p$edges, `[[`, "", "target")
  expect_true("A" %in% targets)
  expect_false(any(grepl("^gene:", targets)))
})

test_that("M70: 'all' sends every term to Arena3D and NORMA", {
  r <- .rvj_results(60)
  expect_equal(nrow(apply_top_sort(r, "all")), 60)
  expect_equal(length(build_view(r, "network-tg", top = "all")$terms), 60)
  e <- .rvj_api_env()
  e$require_workspace <- function(req) "w"
  e$run_output <- function(ws, id) list(results = r)
  e$get_run_row <- function(ws, id) list(taxid = 9606L, tool = "g:Profiler", list_name = "L")
  e$fetch_async <- function(res, expr, args = list(), ...) "queued"
  got <- list()
  e$arena3d_payload_for_view <- function(results, view, filters, top, ...) { got$arena <<- top; list() }
  e$norma_payload_for_view <- function(results, view, filters, top, ...) { got$norma <<- top; list() }
  .rvj_call(.rvj_route(e, "runs.R", "arena3d_payload_for_view"), list(view = "network-tg", top = "all"), id = "x")
  .rvj_call(.rvj_route(e, "runs.R", "norma_payload_for_view"), list(view = "network-tg", top = "all"), id = "x")
  expect_equal(got$arena, .Machine$integer.max)
  expect_equal(got$norma, .Machine$integer.max)
  .rvj_call(.rvj_route(e, "runs.R", "arena3d_payload_for_view"), list(view = "network-tg", top = 30), id = "x")
  expect_equal(got$arena, 30)
})

test_that("M75: a non-numeric REVIGO cut-off uses the cached answer, never a fetch on the API thread", {
  local_mocked_bindings(revigo_fetch = function(...) stop("REVIGO fetched on the API thread"))
  r <- .rvj_results(12, seed = 75)
  p <- revigo_pending(r, list(reduce = TRUE, reduceMethod = "revigo", reduceCutoff = "x"), 9606L)
  expect_false(is.null(p))
  expect_equal(p$cutoff, 0.7)
  expect_identical(p$key, revigo_cache_key(p$ids, p$pvalues, 9606L, 0.7, "SIMREL"))
  # The worker caches REVIGO's answer under that key; building the view then finds it.
  revigo_cache_set(p$key, data.frame(id = p$ids, representative = NA_character_, stringsAsFactors = FALSE))
  for (cut in list("x", NA, list(), NULL)) {
    filters <- list(reduce = TRUE, reduceMethod = "revigo", reduceCutoff = cut)
    expect_null(revigo_pending(r, filters, 9606L))
    v <- build_view(r, "table", filters, top = 20L, taxid = 9606L)
    expect_equal(v$reduction$method, "revigo")
    expect_equal(v$reduction$cutoff, 0.7)
  }
})

test_that("M51: a large STRING network keeps every evidence channel in Arena3D and says what it left out", {
  set.seed(51)
  n <- 4000
  prot <- paste0("P", 1:400)
  e <- data.frame(from = sample(prot, n, TRUE), to = sample(prot, n, TRUE), score = runif(n, 0.4, 1), stringsAsFactors = FALSE)
  for (k in c("escore", "dscore", "tscore", "ascore", "nscore", "fscore", "pscore")) e[[k]] <- ifelse(runif(n) < 0.5, runif(n), 0)
  net <- list(edges = e, nodes = data.frame(id = prot, degree = 10, query = TRUE))
  b <- arena3d_payload_for_ppi(net)
  channels <- vapply(b$edges, `[[`, "", "channel")
  expect_lte(length(b$edges), ARENA3D_MAX_EDGES)
  expect_setequal(unique(channels), c("Experiments", "Databases", "Text mining", "Co-expression", "Neighbourhood", "Gene fusion", "Co-occurrence"))
  expect_length(b$.warnings, 1)
  expect_match(b$.warnings[[1]], "weakest interactions were left out")
  # Kept interactions are the strongest, each with all its channels.
  kept <- unique(paste(vapply(b$edges, `[[`, "", "source"), vapply(b$edges, `[[`, "", "target")))
  strongest <- e[order(-e$score), ][1, ]
  expect_true(paste(strongest$from, strongest$to) %in% kept)
  # The note reaches the answer, and is not sent to Arena3D.
  sent <- NULL
  local_mocked_bindings(
    POST = function(url, body, ...) { sent <<- jsonlite::fromJSON(body, simplifyVector = FALSE); structure(list(), class = "fake_resp") },
    status_code = function(x) 200L,
    content = function(x, as) charToRaw('{"url": "https://arena3d.org/x", "layers": ["Proteins"], "nodes": 1, "edges": 1, "warnings": ["w"]}'),
    .package = "httr")
  out <- arena3d_open(b)
  expect_null(sent$.warnings)
  expect_length(sent$edges, length(b$edges))
  expect_equal(out$warnings[[1]], b$.warnings[[1]])
  expect_equal(out$warnings[[2]], "w")
  # A small network is unchanged and has no note.
  small <- arena3d_payload_for_ppi(list(edges = e[1:50, ], nodes = net$nodes))
  expect_null(small$.warnings)
})

test_that("M53: LINCS connectivity lists only perturbations with adjusted p < 0.05", {
  fake <- function(genes, library) data.frame(
    term = c("drugA Up", "drugA Down", "drugB Up", "drugB Down", "drugC Down"),
    p = 0.01, combined = 1, padj = c(0.4, 0.6, 0.01, 0.9, 0.3), genes = "X,Y", stringsAsFactors = FALSE)
  local_mocked_bindings(.enrichr_enrich = fake)
  d <- drug_connectivity(paste0("U", 1:10), paste0("D", 1:10))
  agents <- function(x) vapply(x, `[[`, "", "agent")
  # drugB: up genes in its Up signature at adj. p 0.01 -> mimics; its reverse score has no direction below 0.05.
  expect_equal(agents(d$mimic), "drugB")
  # drugB's Up signature also holds the down genes (adj. p 0.01) -> reverses.
  expect_equal(agents(d$reverse), "drugB")
  expect_match(d$note, "below 0.05")
  none <- function(genes, library) data.frame(term = c("drugA Up", "drugA Down"), p = 0.1, combined = 1, padj = c(0.3, 0.8),
                                              genes = "X", stringsAsFactors = FALSE)
  local_mocked_bindings(.enrichr_enrich = none)
  d <- drug_connectivity(paste0("U", 1:10), paste0("D", 1:10))
  expect_length(d$mimic, 0)
  expect_length(d$reverse, 0)
})

test_that("M42: robustness names only the sources it tested; KEGG is left out", {
  genes <- paste0("G", 1:400)
  set.seed(42)
  sets <- do.call(rbind, lapply(1:60, function(i) {
    g <- sample(genes, 30)
    data.frame(term = paste0("T", i), gene = g, symbol = g, source = if (i <= 30) "GO:BP" else "REAC", name = paste("set", i), stringsAsFactors = FALSE)
  }))
  asked <- NULL
  local_mocked_bindings(msigdb_sets = function(taxid, sources) { asked <<- sources; sets })
  r <- enrichment_robustness(genes[1:60], 9606L, c("GO:BP", "KEGG", "REAC"), nBoot = 2L, nRandom = 2L)
  expect_match(r$method, "MSigDB sets of GO:BP, REAC.", fixed = TRUE)
  expect_match(r$method, "KEGG was not tested")
  expect_equal(unlist(r$sources), c("GO:BP", "REAC"))
  r <- enrichment_robustness(genes[1:60], 9606L, c("GO:BP", "REAC"), nBoot = 2L, nRandom = 2L)
  expect_false(grepl("KEGG", r$method))
  expect_false("KEGG" %in% eval(formals(enrichment_robustness)$sources))

  # The API builds its label and stored sources without KEGG, and refuses KEGG alone.
  e <- .rvj_api_env()
  e$require_workspace <- function(req) "w"
  e$get_list <- function(ws, id) list(ids_json = jsonlite::toJSON(genes[1:60]), taxid = 9606L, name = "L")
  task <- NULL
  e$submit_task <- function(ws, type, fn, args, label = type, listId = NULL, meta = list()) { task <<- list(args = args, label = label, meta = meta); "t1" }
  e$task_state <- function(ws, id, withResult = TRUE) list(label = task$label)
  h <- .rvj_route(e, "analyses.R", "enrichment_robustness")
  out <- .rvj_call(h, list(type = "robustness", listId = "l1", sources = list("GO:BP", "KEGG", "REAC")))
  expect_equal(out$status, 202)
  # KEGG still reaches the worker, so the result can say it was not tested.
  expect_equal(task$args$sources, c("GO:BP", "REAC", "KEGG"))
  expect_equal(task$label, "Robustness of L (GO:BP, REAC)")
  expect_equal(unlist(task$meta$sources), c("GO:BP", "REAC"))
  out <- .rvj_call(h, list(type = "robustness", listId = "l1"))
  expect_equal(task$args$sources, c("GO:BP", "REAC"))
  task <- NULL
  out <- .rvj_call(h, list(type = "robustness", listId = "l1", sources = list("KEGG")))
  expect_equal(out$status, 400)
  expect_match(out$body$error, "KEGG")
  expect_null(task)
  # The worker, given the route's sources, writes the KEGG note into the result.
  asked <- NULL
  .rvj_call(h, list(type = "robustness", listId = "l1", sources = list("GO:BP", "KEGG", "REAC")))
  r <- do.call(enrichment_robustness, c(task$args, list(nBoot = 2L, nRandom = 2L)))
  expect_match(r$method, "KEGG was not tested")
  expect_match(r$method, "MSigDB sets of GO:BP, REAC.", fixed = TRUE)
  expect_equal(asked, c("GO:BP", "REAC", "KEGG"))
})

test_that("M76: metabolite names with commas stay whole when given one per line", {
  e <- .rvj_api_env()
  e$require_workspace <- function(req) "w"
  task <- NULL
  e$submit_task <- function(ws, type, fn, args, label = type, listId = NULL, meta = list()) { task <<- list(args = args, label = label); "t1" }
  e$task_state <- function(ws, id, withResult = TRUE) list(label = task$label)
  h <- .rvj_route(e, "analyses.R", "metabolite_enrichment")
  txt <- "1,3-Bisphospho-D-glycerate\n2,3-Bisphospho-D-glycerate\n3',5'-Cyclic AMP\r\nC00031\n"
  out <- .rvj_call(h, list(type = "metabolites", text = txt))
  expect_equal(out$status, 202)
  expect_equal(task$args$ids, c("1,3-Bisphospho-D-glycerate", "2,3-Bisphospho-D-glycerate", "3',5'-Cyclic AMP", "C00031"))
  # A single line may still be separated by commas or semicolons.
  out <- .rvj_call(h, list(type = "metabolites", text = "C00031, C00022; C00186"))
  expect_equal(task$args$ids, c("C00031", "C00022", "C00186"))
})

test_that("M48: vectorised ssGSEA gives the same scores, much faster", {
  set.seed(48)
  m <- matrix(round(rnorm(3000 * 12), 1), 3000, 12, dimnames = list(paste0("G", 1:3000), paste0("S", 1:12)))
  m[1:5, 1] <- NA_real_                                       # missing values and ties as in real tables
  rownames(m)[3000] <- "G1"                                   # a duplicated gene
  sets <- stats::setNames(lapply(1:300, function(i) sample(rownames(m), sample(c(1:2, 3:150), 1))), paste0("s", 1:300))
  sets$all <- rownames(m)
  new <- .ssgsea(m, sets)
  old <- .rvj_old_ssgsea(m, sets)
  expect_equal(dim(new), c(length(sets), ncol(m)))
  expect_equal(unname(new), unname(old))
  one <- .ssgsea(m[, 1, drop = FALSE], sets[1:5])
  expect_equal(dim(one), c(5L, 1L))
  # Larger: 300 sets x 12 samples above in well under the old time; here 2,000 sets x 20 samples.
  big <- matrix(rnorm(8000 * 20), 8000, 20, dimnames = list(paste0("G", 1:8000), NULL))
  bs <- lapply(1:2000, function(i) sample(rownames(big), 100))
  t0 <- Sys.time(); .ssgsea(big, bs)
  expect_lt(as.numeric(difftime(Sys.time(), t0, units = "secs")), 5)
})

test_that("M67: runs and variant analyses left running by a restart become errors at startup", {
  e <- .rvj_api_env()
  e$db_exec("INSERT INTO workspaces (id, created, last_seen) VALUES (?, 1, 1)", list("w"))
  add_run <- function(id, status) e$db_exec("INSERT INTO runs (id, ws, seq, display, tool, list_name, taxid, params_json, status, created) VALUES (?, 'w', 1, 1, 't', 'L', 9606, '{}', ?, 1)", list(id, status))
  add_run("a", "running"); add_run("b", "queued"); add_run("c", "complete"); add_run("d", "error")
  for (v in list(c("v1", "running"), c("v2", "complete")))
    e$db_exec("INSERT INTO variant_analyses (id, ws, name, taxid, status, created) VALUES (?, 'w', 'V', 9606, ?, 1)", as.list(v))
  e$reset_interrupted_jobs()
  runs <- e$db_query("SELECT id, status, error, finished FROM runs WHERE ws = ? ORDER BY id", list("w"))
  expect_equal(runs$status, c("error", "error", "complete", "error"))
  expect_match(runs$error[1], "server restart")
  expect_false(is.na(runs$finished[1]))
  expect_true(is.na(runs$error[3]))
  va <- e$db_query("SELECT id, status, error FROM variant_analyses WHERE ws = ? ORDER BY id", list("w"))
  expect_equal(va$status, c("error", "complete"))
  # The email check no longer sees a pending run.
  expect_equal(e$db_query("SELECT COUNT(*) AS n FROM runs WHERE ws = ? AND status IN ('queued','running')", list("w"))$n, 0)
  # The server calls it at startup, after the database opens and before workers start.
  calls <- vapply(as.list(parse(file.path(e$FLAME_ROOT, "api", "run.R"))), function(x) paste(deparse(x), collapse = " "), "")
  at <- function(p) which(grepl(p, calls, fixed = TRUE))[1]
  expect_false(is.na(at("reset_interrupted_jobs()")))
  expect_gt(at("reset_interrupted_jobs()"), at("invisible(db())"))
  expect_lt(at("reset_interrupted_jobs()"), at("start_job_workers()"))
})

test_that("M73: the results email has From, To and Date headers, and a failure is logged", {
  e <- .rvj_api_env()
  withr::local_envvar(FLAME_SMTP_URL = "smtp://mail.invalid", FLAME_SMTP_FROM = "flame@example.org", FLAME_PUBLIC_URL = "")
  e$db_exec("INSERT INTO workspaces (id, created, last_seen, email) VALUES (?, 1, 1, ?)", list("w", "user@example.com"))
  sent <- NULL
  local_mocked_bindings(send_mail = function(mail_from, mail_rcpt, message, ...) { sent <<- list(from = mail_from, to = mail_rcpt, msg = message, args = list(...)); invisible() },
                        .package = "curl")
  expect_true(e$notify_by_email("w", "r1"))
  hdr <- strsplit(strsplit(sent$msg, "\r\n\r\n", fixed = TRUE)[[1]][1], "\r\n", fixed = TRUE)[[1]]
  expect_true("From: flame@example.org" %in% hdr)
  expect_true("To: user@example.com" %in% hdr)
  expect_true("Subject: Your Flame results are ready" %in% hdr)
  date <- sub("^Date: ", "", grep("^Date: ", hdr, value = TRUE))
  expect_match(date, "^(Mon|Tue|Wed|Thu|Fri|Sat|Sun), [0-9]{2} (Jan|Feb|Mar|Apr|May|Jun|Jul|Aug|Sep|Oct|Nov|Dec) [0-9]{4} [0-9]{2}:[0-9]{2}:[0-9]{2} \\+0000$")
  expect_equal(e$.mail_date(as.POSIXct("2026-12-01 10:23:33", tz = "UTC")), "Tue, 01 Dec 2026 10:23:33 +0000")
  # A refused message is logged, not hidden.
  local_mocked_bindings(send_mail = function(...) stop("550 missing From"), .package = "curl")
  expect_message(e$notify_by_email("w", "r1"), "550 missing From")
})
