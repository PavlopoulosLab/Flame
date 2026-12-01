# Medium-severity fixes in R/core-nutrition.R (M2, M6, M8, M18). No network: HTTP is stubbed.

.clear_nutri_cache <- function() rm(list = ls(.nutri_cache, all.names = TRUE), envir = .nutri_cache)

# One RummaGEO signature node: "<gse>-<a>-vs-<b>-human up|dn".
.geo_node <- function(gse, contrast, dir, title, titles, species = "human")
  list(id = paste(gse, contrast, dir), term = sprintf("%s-%s-%s %s", gse, contrast, species, dir), gse = gse, title = title,
       sampleGroups = list(titles = titles), geneSetById = list(species = species))

# Stub the RummaGEO search and the gene sets (sets: node id -> genes).
.mock_geo <- function(nodes, sets, env = parent.frame()) {
  .clear_nutri_cache(); withr::defer(.clear_nutri_cache(), envir = env)
  local_mocked_bindings(.gql = function(url, query, variables = list()) list(geneSetTermSearch = list(nodes = nodes)),
                        geo_genes = function(id) list(genes = lapply(sets[[id]], function(g) list(gene = g))), .env = env)
}
.gene_names <- function(r) vapply(r$genes, `[[`, "", "gene")

test_that("M2: GEO titles match the compound whatever its case", {
  ttl <- list(`1` = "control", `2` = "curcumin 10 uM")
  nodes <- list(.geo_node("GSE1", "1-vs-2", "up", "Curcumin effect on hepatocytes", ttl),
                .geo_node("GSE2", "1-vs-2", "up", "Effect of curcumin on macrophages", ttl))
  .mock_geo(nodes, setNames(list(c("A", "B"), c("A", "B")), vapply(nodes, `[[`, "", "id")))
  r <- expect_no_warning(nutrition_geo("Curcumin"))
  expect_setequal(vapply(r$studies, `[[`, "", "gse"), c("GSE1", "GSE2"))
  expect_setequal(.gene_names(r), c("A", "B"))
  expect_equal(r$genes[[1]]$note, "↑ in 2 of 2 studies")
})

test_that("M6: a contrast that leaves the compound out of a multi-arm study is not counted", {
  ttl <- list(`0` = "bleomycin psc27", `1` = "control psc27", `2` = "bleo/curcumin psc27")
  nodes <- list(.geo_node("GSE3", "1-vs-0", "up", "curcumin and bleomycin in fibroblasts", ttl),     # bleomycin vs control
                .geo_node("GSE3", "0-vs-2", "up", "curcumin and bleomycin in fibroblasts", ttl))     # curcumin arm is group 2
  .mock_geo(nodes, setNames(list(c("X", "Y"), c("A", "B")), vapply(nodes, `[[`, "", "id")))
  r <- nutrition_geo("curcumin")
  expect_setequal(.gene_names(r), c("A", "B"))
  expect_match(r$citation, "Consensus of 1 RummaGEO signatures")
  # only the bleomycin contrast: nothing can be oriented
  .mock_geo(nodes[1], setNames(list(c("X", "Y")), nodes[[1]]$id))
  expect_error(nutrition_geo("curcumin"), "no contrast of treated against control")
  # groups that never name the compound still fall back on the control group
  nodes2 <- list(.geo_node("GSE4", "1-vs-2", "up", "curcumin in colon cells", list(`1` = "vehicle", `2` = "treated 24h")))
  .mock_geo(nodes2, setNames(list(c("C")), nodes2[[1]]$id))
  expect_equal(.gene_names(nutrition_geo("curcumin")), "C")
})

test_that("M18: one study's up and down sets count as one contrast", {
  ttl <- list(`1` = "control", `2` = "curcumin", `3` = "curcumin high dose")
  one <- list(.geo_node("GSE1", "1-vs-2", "up", "curcumin study", ttl), .geo_node("GSE1", "1-vs-2", "dn", "curcumin study", ttl))
  .mock_geo(one, setNames(list(c("A", "B", "C"), c("D", "E")), vapply(one, `[[`, "", "id")))
  r <- nutrition_geo("curcumin")
  expect_setequal(.gene_names(r), c("A", "B", "C", "D", "E"))
  dirs <- setNames(vapply(r$genes, `[[`, "", "direction"), .gene_names(r))
  expect_equal(unname(dirs[c("A", "B", "C", "D", "E")]), c("up", "up", "up", "down", "down"))
  expect_equal(r$genes[[1]]$note, "↑ in 1 of 1 contrasts")
  two <- c(one, list(.geo_node("GSE1", "1-vs-3", "up", "curcumin study", ttl), .geo_node("GSE1", "1-vs-3", "dn", "curcumin study", ttl)))
  .mock_geo(two, setNames(list(c("A", "B"), c("D"), c("A", "F"), c("D", "G")), vapply(two, `[[`, "", "id")))
  r <- nutrition_geo("curcumin")
  expect_setequal(.gene_names(r), c("A", "D"))                    # two contrasts: a gene needs both
  notes <- setNames(vapply(r$genes, `[[`, "", "note"), .gene_names(r))
  expect_equal(unname(notes[c("A", "D")]), c("↑ in 2 of 2 contrasts", "↓ in 2 of 2 contrasts"))
})

test_that("M8: UniProt proteins of a compound are all fetched, not the first 500", {
  .clear_nutri_cache(); withr::defer(.clear_nutri_cache())
  seen <- new.env()
  local_mocked_bindings(.chebi_of = function(term) list(obo_id = "CHEBI:30616", label = "ATP"),
                        .http_text = function(url, query = NULL, timeout = 120) {
                          seen$url <- url; seen$query <- query
                          paste(c("Gene Names (primary)\tProtein names", sprintf("G%d\tProtein %d", 1:600, 1:600)), collapse = "\n")
                        })
  r <- nutrition_uniprot("ATP")
  expect_match(seen$url, "/uniprotkb/stream$")
  expect_null(seen$query$size)
  expect_equal(r$total, 600L)
  expect_length(r$genes, 600L)
})
