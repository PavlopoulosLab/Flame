# =============================================================================
# FLAME core: input card "From interactors"
# =============================================================================
#   Partners of seed genes from three live interaction databases, merged into one
#   ranked gene list (a GeneResult, see R/core-idb.R for the shared HTTP helper):
#     * STRING    functional or physical partners, optionally rescored on chosen evidence channels
#     * OmniPath  directed, signed signalling partners (human, mouse and rat)
#     * IntAct    experimentally detected partners with MI-scores (PSICQUIC, MITAB 2.5)
#   Each database function returns a data frame of interactions with the columns
#   seed, partner, score, direction ("" | "upstream" | "downstream"),
#   sign ("" | "activation" | "inhibition" | "both") and evidence (short text).
# =============================================================================

STRING_CHANNELS <- c(neighborhood = "nscore", fusion = "fscore", cooccurrence = "pscore", coexpression = "ascore",
                     experiments = "escore", database = "dscore", textmining = "tscore")
STRING_PRIOR <- 0.041
OMNIPATH_DATASETS <- c("omnipath", "pathwayextra", "kinaseextra", "ligrecextra", "collectri", "dorothea")
OMNIPATH_TAXIDS <- c(9606L, 10090L, 10116L)
INTERACTOR_DATABASES <- c(string = "STRING", omnipath = "OmniPath", intact = "IntAct")
INTERACTOR_CITATIONS <- c(
  string = "STRING: Szklarczyk D et al. (2025) Nucleic Acids Res 53:D730–D737.",
  omnipath = "OmniPath: Türei D et al. (2026) Nucleic Acids Res 54:D652–D660.",
  intact = "IntAct: del Toro N et al. (2022) Nucleic Acids Res 50:D648–D653.")
INTERACTOR_VALUE_LABELS <- c(string = "STRING score", omnipath = "OmniPath resources", intact = "IntAct MI-score")

# An empty interactions table (the shape every database function returns).
.ia_empty <- function() data.frame(seed = character(), partner = character(), score = numeric(), direction = character(),
                                   sign = character(), evidence = character(), stringsAsFactors = FALSE)

# A number from a parameter list, defaulted when missing and kept within [lo, hi].
.ia_num <- function(x, default, lo, hi) {
  v <- suppressWarnings(as.numeric(unlist(x %||% default))[1])
  if (is.na(v)) v <- default
  min(max(v, lo), hi)
}

# "a, b, c +2" for a short evidence column.
.ia_short <- function(x, max = 4L) {
  x <- unique(x[nzchar(x) & !is.na(x)])
  if (length(x) > max) paste0(paste(x[seq_len(max)], collapse = ", "), " +", length(x) - max) else paste(x, collapse = ", ")
}

# The user's seed for each name (case-insensitive), NA when the name is not a seed.
.ia_seed_of <- function(names, seeds) seeds[match(toupper(names), toupper(seeds))]

# -----------------------------------------------------------------------------
# STRING
# -----------------------------------------------------------------------------

#' Combined STRING score from the chosen channels only, with STRING's prior correction
#' (subtract the prior from each channel, combine as independent evidence, add the prior back).
string_combined_score <- function(channel_scores, prior = STRING_PRIOR) {
  s <- pmax((as.numeric(channel_scores) - prior) / (1 - prior), 0)
  comb <- 1 - prod(1 - s)
  min(comb + prior * (1 - comb), 0.999)   # STRING itself never reports more than 0.999
}

#' Interaction partners of the seeds in STRING (one request for all seeds).
#' `limit` is the number of partners per seed; `channels` are STRING evidence channel names.
interactors_string <- function(seeds, taxid = 9606L, score = 0.4, networkType = "functional",
                               channels = names(STRING_CHANNELS), limit = 50L) {
  if (!tool_supports_organism(ToolId$STRING, taxid))
    stop("STRING does not cover this organism. Choose another organism or another database.", call. = FALSE)
  score <- .ia_num(score, 0.4, 0, 1)
  limit <- as.integer(round(.ia_num(limit, 50, 1, 500)))
  networkType <- if (identical(as.character(networkType)[1], "physical")) "physical" else "functional"
  channels <- intersect(as.character(unlist(channels %||% names(STRING_CHANNELS))), names(STRING_CHANNELS))
  if (!length(channels)) stop("Choose at least one STRING evidence channel.", call. = FALSE)
  species <- stringSpecies(taxid)
  # STRING ranks and cuts partners by its own 7-channel score. With fewer channels the rescored order differs,
  # so ask for STRING's maximum per seed and keep the top `limit` partners per seed here, after rescoring.
  rescore <- length(channels) < length(STRING_CHANNELS)
  form <- list(identifiers = paste(seeds, collapse = "\r"), species = species, required_score = round(score * 1000),
               network_type = networkType, limit = if (rescore) 500L else limit, caller_identity = "flame")
  rows <- .string_call("https://string-db.org/api/json/interaction_partners", form)
  if (!length(rows)) return(.ia_empty())
  fld <- function(r, k) { v <- r[[k]]; if (is.null(v) || !length(v)) NA else v[[1]] }
  df <- data.frame(
    a = vapply(rows, function(r) as.character(fld(r, "preferredName_A")), ""),
    partner = vapply(rows, function(r) as.character(fld(r, "preferredName_B")), ""),
    score = vapply(rows, function(r) as.numeric(fld(r, "score")), 0), stringsAsFactors = FALSE)
  ch <- vapply(STRING_CHANNELS[channels], function(k) vapply(rows, function(r) as.numeric(fld(r, k)), 0), numeric(length(rows)))
  ch <- matrix(ch, nrow = length(rows), dimnames = list(NULL, channels))
  ch[is.na(ch)] <- 0
  # STRING names each seed its own way (P04637 becomes TP53): map those names back to the seeds as typed.
  # Seeds without rows under their own name are looked up, so two names of one protein (TP53 and P04637)
  # are reported as merged, not as a seed without partners.
  df$seed <- .ia_seed_of(df$a, seeds)
  merged <- character()   # seed as typed -> the seed that holds its rows
  left <- seeds[!toupper(seeds) %in% toupper(df$seed)]
  if (length(left)) {
    # When every row already has its seed, the lookup only spots merged names: a failed lookup must not lose the partners.
    map <- if (anyNA(df$seed)) .string_names(left, species) else tryCatch(.string_names(left, species), error = function(e) character())
    if (!length(map)) map <- stats::setNames(character(), character())
    q <- .ia_seed_of(unname(map), seeds); p <- names(map)
    ok <- !is.na(q); q <- q[ok]; p <- p[ok]
    holder <- .ia_seed_of(p, seeds)                   # a seed typed as STRING's own name holds the rows,
    holder[is.na(holder)] <- q[match(p, p)][is.na(holder)]   # else the first seed STRING maps to that name
    na <- is.na(df$seed)
    df$seed[na] <- holder[match(toupper(df$a[na]), p)]
    same <- toupper(q) != toupper(holder)
    merged <- stats::setNames(holder[same], q[same])
  }
  df$seed[is.na(df$seed)] <- df$a[is.na(df$seed)]
  # STRING sends at most 500 partners per seed. When rescoring, a seed that reached it may miss partners
  # ranked lower by STRING's combined score that would pass on the chosen channels.
  # Count partners, not rows: two names of one protein (TP53, P04637) each bring the same rows.
  capped <- if (rescore) { u <- unique(df[, c("seed", "partner")]); names(which(table(u$seed) >= 500L)) } else character()
  if (rescore) {   # rescore on the chosen channels and drop what falls below the cut-off
    df$score <- round(apply(ch, 1, string_combined_score), 3)
    keep <- df$score >= score - 1e-9 & apply(ch, 1, function(x) any(x > 0))
    df <- df[keep, , drop = FALSE]; ch <- ch[keep, , drop = FALSE]
  }
  if (!nrow(df)) return(.string_notes(.ia_empty(), capped, character(), limit, merged))
  df$evidence <- apply(ch, 1, function(x) paste(channels[x > 0], collapse = ", "))
  df <- df[df$partner != df$a & nzchar(df$partner), , drop = FALSE]
  df <- df[order(-df$score, df$partner), , drop = FALSE]
  df <- df[!duplicated(paste(df$seed, df$partner)), , drop = FALSE]
  if (rescore && nrow(df)) df <- df[stats::ave(seq_len(nrow(df)), df$seed, FUN = seq_along) <= limit, , drop = FALSE]
  out <- data.frame(seed = df$seed, partner = df$partner, score = df$score, direction = "", sign = "",
                    evidence = df$evidence, stringsAsFactors = FALSE)
  rownames(out) <- NULL
  # Seeds that reached the partner limit may have more partners above the cut-off.
  full <- names(which(table(out$seed) >= limit))
  .ia_with_aliases(.string_notes(out, capped, full, limit, merged), df$a, df$seed)
}

# The notes of a STRING answer (attr "note") and the seeds merged into another seed (attr "merged"):
# `capped` seeds reached STRING's 500-partner cap before rescoring, `full` seeds reached the user's limit.
.string_notes <- function(out, capped, full, limit, merged) {
  notes <- character()
  if (length(capped))
    notes <- c(notes, sprintf(paste("STRING sends at most 500 partners per gene, ranked by its combined score. %s reached that cap,",
                                    "so partners ranked lower were not rescored on the chosen evidence and may be missing.",
                                    "Raise the confidence cut-off until fewer than 500 pass to rescore them all."),
                              .ia_short(capped, 5L)))
  if (limit >= 500L) full <- setdiff(full, capped)   # below 500, raising "Partners per gene" still shows more
  if (length(full))
    notes <- c(notes, if (limit < 500L)
      sprintf("STRING: %s reached the limit of %d partners per gene. Raise \"Partners per gene\" (up to 500) to see more.",
              .ia_short(full, 5L), as.integer(limit))
    else sprintf("STRING: %s reached 500 partners per gene, the most STRING sends, so some partners above the cut-off are not listed.",
                 .ia_short(full, 5L)))
  merged <- merged[toupper(merged) %in% toupper(out$seed)]
  if (length(merged)) {
    attr(out, "merged") <- merged
    notes <- c(notes, if (length(merged) == 1)
      sprintf("STRING: %s names the same protein as %s, so its partners are listed under %s.", names(merged), merged, merged)
    else sprintf("STRING: these seeds name the same protein as another seed, so their partners are listed under it: %s.",
                 .ia_short(sprintf("%s (as %s)", names(merged), merged), 5L)))
  }
  if (length(notes)) attr(out, "note") <- paste(notes, collapse = " ")
  out
}

# Remember the names a database gave the seeds (STRING calls P04637 "TP53"), so the merge can tell
# that a partner named "TP53" is the seed typed as P04637.
.ia_with_aliases <- function(df, names, seeds) {
  ok <- !is.na(names) & nzchar(names) & !is.na(seeds)
  al <- stats::setNames(seeds[ok], toupper(names[ok]))
  attr(df, "aliases") <- al[!duplicated(names(al))]
  df
}

# The seed each name stands for: the seed itself (case-insensitive) or a name a database gave it. NA otherwise.
.ia_resolve <- function(names, seeds, aliases = character()) {
  k <- .ia_seed_of(names, seeds)
  miss <- is.na(k)
  if (any(miss) && length(aliases)) {
    v <- unname(aliases[toupper(names[miss])])
    k[miss] <- seeds[match(toupper(v), toupper(seeds))]
  }
  k
}

# A STRING request; STRING answers HTTP 404 when it knows none of the identifiers (no partners, not an error).
.string_call <- function(url, form) {
  tryCatch(.idb_http(url, form = form),
           error = function(e) if (grepl("HTTP 404", conditionMessage(e), fixed = TRUE)) list() else stop(e))
}

# STRING's preferred name (upper case) -> the seed as typed, for seeds STRING renamed.
.string_names <- function(seeds, species) {
  rows <- .string_call("https://string-db.org/api/json/get_string_ids",
                       list(identifiers = paste(seeds, collapse = "\r"), species = species, limit = 1, echo_query = 1, caller_identity = "flame"))
  if (!length(rows)) return(character())
  q <- vapply(rows, function(r) as.character(r$queryItem %||% NA), "")
  p <- vapply(rows, function(r) as.character(r$preferredName %||% NA), "")
  ok <- !is.na(q) & !is.na(p)
  stats::setNames(q[ok], toupper(p[ok]))
}

# -----------------------------------------------------------------------------
# OmniPath
# -----------------------------------------------------------------------------

#' Signalling partners of the seeds in OmniPath (human, mouse, rat). `limit` is the total number
#' of partners kept, those listed by the most resources first.
interactors_omnipath <- function(seeds, taxid = 9606L, datasets = "omnipath", direction = "both", limit = 500L) {
  taxid <- as.integer(taxid)
  if (!taxid %in% OMNIPATH_TAXIDS) stop("OmniPath covers human, mouse and rat.", call. = FALSE)
  datasets <- intersect(as.character(unlist(datasets %||% "omnipath")), OMNIPATH_DATASETS)
  if (!length(datasets)) stop("Choose at least one OmniPath dataset.", call. = FALSE)
  direction <- as.character(direction %||% "both")[1]
  if (!direction %in% c("both", "upstream", "downstream")) direction <- "both"
  limit <- as.integer(round(.ia_num(limit, 500, 1, 2000)))
  query_seeds <- if (taxid == 9606L) toupper(seeds) else seeds
  rows <- .idb_http("https://omnipathdb.org/interactions",
                    query = list(partners = paste(query_seeds, collapse = ","), genesymbols = "yes", organisms = taxid,
                                 datasets = paste(datasets, collapse = ","), fields = "sources,curation_effort,type", format = "json"))
  if (!length(rows)) return(.ia_empty())
  chr <- function(r, k) { v <- r[[k]]; if (is.null(v) || !length(v)) "" else as.character(v[[1]]) }
  lgl <- function(r, k) isTRUE(as.logical(r[[k]]))
  out <- list(); al_names <- character(); al_seeds <- character()

  for (r in rows) {
    src <- chr(r, "source"); tgt <- chr(r, "target")
    sg <- chr(r, "source_genesymbol"); tg <- chr(r, "target_genesymbol")
    s_seed <- .ia_seed_of(sg, seeds); if (is.na(s_seed)) s_seed <- .ia_seed_of(src, seeds)
    t_seed <- .ia_seed_of(tg, seeds); if (is.na(t_seed)) t_seed <- .ia_seed_of(tgt, seeds)
    directed <- lgl(r, "is_directed")
    sign <- if (lgl(r, "consensus_stimulation") && lgl(r, "consensus_inhibition")) "both"
            else if (lgl(r, "consensus_stimulation")) "activation" else if (lgl(r, "consensus_inhibition")) "inhibition" else ""
    res <- unique(as.character(unlist(r$sources)))
    add <- function(seed, id, symbol, dir) {
      m <- .omnipath_genes(id, symbol)
      for (i in seq_len(nrow(m))) {
        # skip the seed itself, whether OmniPath names it by symbol or by UniProt id (a seed typed as P04637)
        if (toupper(seed) %in% toupper(c(m$gene[i], m$id[i], sub("-.*$", "", m$id[i])))) next
        out[[length(out) + 1]] <<- list(seed = seed, partner = m$gene[i], direction = if (directed) dir else "",
                                        sign = sign, sources = res)
      }
    }
    if (!is.na(s_seed)) { add(s_seed, tgt, tg, "downstream"); al_names <- c(al_names, sg); al_seeds <- c(al_seeds, s_seed) }   # seed -> partner: downstream
    if (!is.na(t_seed)) { add(t_seed, src, sg, "upstream"); al_names <- c(al_names, tg); al_seeds <- c(al_seeds, t_seed) }     # partner -> seed: upstream
  }
  if (!length(out)) return(.ia_empty())
  if (direction != "both") out <- Filter(function(x) x$direction == direction, out)
  df <- .omnipath_combine(out)
  notes <- character()
  if (taxid != 9606L) {   # mouse and rat: partners without a gene symbol come back as UniProt accessions
    acc <- grepl(UNIPROT_ACCESSION, df$partner)
    if (any(acc)) {
      n <- length(unique(df$partner[acc]))
      notes <- c(notes, sprintf("OmniPath left out %d %s without a gene symbol.", n, if (n == 1) "partner" else "partners"))
      df <- df[!acc, , drop = FALSE]
    }
  }
  if (!nrow(df)) return(.ia_with_aliases(structure(.ia_empty(), note = if (length(notes)) paste(notes, collapse = " ")), al_names, al_seeds))
  best <- tapply(df$score, df$partner, max)
  ranked <- names(best)[order(-best, names(best))]
  if (length(ranked) > limit) {
    df <- df[df$partner %in% ranked[seq_len(limit)], , drop = FALSE]
    notes <- c(notes, sprintf("OmniPath listed %s partners, and the %s listed by the most resources are kept. %s",
                              format(length(ranked), big.mark = ","), format(limit, big.mark = ","),
                              if (limit < 2000L) "Raise \"Most partners\" (up to 2,000) to keep more."
                              else "2,000 is the most Flame keeps: use fewer seed genes, one direction or fewer datasets to see the rest."))
  }
  df <- df[order(-df$score, df$partner), , drop = FALSE]
  rownames(df) <- NULL
  if (length(notes)) attr(df, "note") <- paste(notes, collapse = " ")
  .ia_with_aliases(df, al_names, al_seeds)
}

# One row per seed, partner and direction. OmniPath can list a pair in several records (a complex and the
# direct pair, or one record per interaction type): score = the resources over all of them, signs and evidence merged.
.omnipath_combine <- function(out) {
  if (!length(out)) return(.ia_empty())
  key <- vapply(out, function(x) paste(x$seed, x$partner, x$direction, sep = "\t"), "")
  groups <- split(seq_along(out), factor(key, levels = unique(key)))
  first <- vapply(groups, `[`, 0L, 1L)
  res <- lapply(groups, function(i) unique(unlist(lapply(out[i], `[[`, "sources"))))
  sign <- vapply(groups, function(i) {
    s <- unique(vapply(out[i], `[[`, "", "sign")); s <- s[nzchar(s)]
    if ("both" %in% s || length(s) > 1) "both" else if (length(s)) s else ""
  }, "")
  data.frame(seed = vapply(out[first], `[[`, "", "seed"), partner = vapply(out[first], `[[`, "", "partner"),
             score = as.numeric(lengths(res)), direction = vapply(out[first], `[[`, "", "direction"),
             sign = unname(sign), evidence = vapply(res, .ia_short, "", max = 5L), stringsAsFactors = FALSE, row.names = NULL)
}

# A UniProt accession (with an optional isoform suffix), as UniProt defines it.
UNIPROT_ACCESSION <- "^([OPQ][0-9][A-Z0-9]{3}[0-9]|[A-NR-Z][0-9]([A-Z][A-Z0-9]{2}[0-9]){1,2})(-[0-9]+)?$"

# Gene symbols and ids of an OmniPath node, one row per gene: a protein complex
# ("COMPLEX:P11802_P24385", "CDK4_CCND1") gives its members.
.omnipath_genes <- function(id, symbol) {
  sym <- if (nzchar(symbol)) symbol else sub("^COMPLEX:", "", id)
  if (!startsWith(id, "COMPLEX:")) return(data.frame(gene = sym, id = id, stringsAsFactors = FALSE))
  g <- strsplit(sym, "_", fixed = TRUE)[[1]]
  ids <- strsplit(sub("^COMPLEX:", "", id), "_", fixed = TRUE)[[1]]
  if (length(ids) != length(g)) ids <- rep("", length(g))
  m <- data.frame(gene = g, id = ids, stringsAsFactors = FALSE)
  m[!duplicated(m$gene), , drop = FALSE]
}

# -----------------------------------------------------------------------------
# IntAct (PSICQUIC, MITAB 2.5)
# -----------------------------------------------------------------------------

#' MIQL terms for the seeds. Quotes and backslashes are removed, seeds without a letter or digit
#' ("-") are left out, and every term other than a plain name (letters, digits, - _ . and starting with
#' a letter or digit) is quoted, as are the words AND, OR, NOT and TO.
.miql_terms <- function(seeds) {
  s <- trimws(gsub("[\"\\\\]", "", as.character(seeds)))
  s <- s[grepl("[[:alnum:]]", s)]
  plain <- grepl("^[A-Za-z0-9][A-Za-z0-9._-]*$", s) & !toupper(s) %in% c("AND", "OR", "NOT", "TO")
  ifelse(plain, s, paste0("\"", s, "\""))
}

#' MIQL query for the seeds (see .miql_terms); NULL when no seed can be searched.
intact_miql <- function(seeds, taxid) {
  q <- .miql_terms(seeds)
  if (!length(q)) return(NULL)
  sprintf("identifier:(%s) AND taxidA:%s AND taxidB:%s", paste(q, collapse = " OR "), taxid, taxid)
}

# Items of a MITAB field ("db:value(type)|db:value(type)") as a data frame of db, value, type.
.mitab_items <- function(x) {
  it <- strsplit(x, "|", fixed = TRUE)[[1]]
  it <- it[nzchar(it) & it != "-"]
  db <- sub(":.*$", "", it)
  rest <- sub("^[^:]*:", "", it)
  type <- ifelse(grepl("\\(([^()]*)\\)$", rest), sub("^.*\\(([^()]*)\\)$", "\\1", rest), "")
  value <- gsub("^\"|\"$", "", sub("\\([^()]*\\)$", "", rest))
  data.frame(db = db, value = value, type = type, stringsAsFactors = FALSE)
}

# One side of a MITAB record: gene name, UniProt accession, and the gene a gene-type interactor
# ("cdkn1a_human_gene") stands for. `name` is what Flame lists it as, NA when the side is not a gene
# or protein Flame can name (RNA probes, clone labels, bare database ids).
.mitab_side <- function(id, aliases, taxid = 9606L) {
  a <- .mitab_items(aliases)
  gene <- a$value[a$type == "gene name"]
  gene <- gene[nzchar(gene) & !grepl("^[a-z0-9]+(_[a-z0-9]+)+$", gene)][1]   # "rl10_rl10l_human" is an entry label, not a gene name
  short <- a$value[a$db == "psi-mi" & a$type == "display_short"][1]
  i <- .mitab_items(id)
  uni <- if (nrow(i) && i$db[1] == "uniprotkb") i$value[1] else NA_character_
  label <- if (is.na(uni)) .mitab_gene_label(short, taxid) else NA_character_
  name <- if (!is.na(gene)) gene else if (!is.na(uni)) sub("-.*$", "", uni) else label
  list(gene = if (is.na(gene)) NA_character_ else gene, uniprot = uni, label = label, name = name)
}

# The gene of a gene-type interactor labelled "<gene>_<species>_gene" (cdkn1a_human_gene): upper case
# for human, capitalised for mouse and rat (Mdm2). NA for other labels or organisms.
.mitab_gene_label <- function(short, taxid) {
  m <- regmatches(short %||% "", regexec("^([A-Za-z0-9.-]+)_(human|mouse|rat)_gene$", short %||% ""))[[1]]
  if (length(m) != 3) return(NA_character_)
  tx <- c(human = 9606L, mouse = 10090L, rat = 10116L)[[m[3]]]
  if (!identical(tx, as.integer(taxid))) return(NA_character_)
  g <- tolower(m[2])
  if (tx == 9606L) toupper(g) else paste0(toupper(substr(g, 1, 1)), substring(g, 2))
}

#' Experimentally detected partners of the seeds in IntAct. `limit` is the number of MITAB records read;
#' `minScore` the lowest IntAct MI-score kept.
interactors_intact <- function(seeds, taxid = 9606L, minScore = 0.45, limit = 1000L) {
  minScore <- .ia_num(minScore, 0.45, 0, 1)
  limit <- as.integer(round(.ia_num(limit, 1000, 50, 5000)))
  miql <- intact_miql(seeds, as.integer(taxid))
  if (is.null(miql)) return(.ia_empty())                 # no seed IntAct can search for (only punctuation)
  url <- paste0("https://www.ebi.ac.uk/Tools/webservices/psicquic/intact/webservices/current/search/query/",
                utils::URLencode(miql, reserved = TRUE))
  text <- .idb_http(url, query = list(format = "tab25", firstResult = 0, maxResults = limit), accept = "text/plain", as = "text")
  intact_parse(text, seeds, minScore = minScore, limit = limit, taxid = taxid)
}

#' Parse a MITAB 2.5 answer into the interactions table, keeping only records where one side is a seed.
#' A partner side counts only with a gene name, a UniProt id or a "<gene>_<species>_gene" label (see .mitab_side).
intact_parse <- function(text, seeds, minScore = 0.45, limit = NA, taxid = 9606L) {
  lines <- strsplit(text %||% "", "\r?\n")[[1]]
  lines <- lines[nzchar(trimws(lines))]
  n_records <- length(lines)
  out <- list(); al_names <- character(); al_seeds <- character()
  known <- character()   # gene names of protein sides in the whole answer
  ids_of <- function(s) toupper(stats::na.omit(c(s$gene, s$uniprot, sub("-.*$", "", s$uniprot), s$label)))
  for (ln in lines) {
    f <- strsplit(ln, "\t", fixed = TRUE)[[1]]
    if (length(f) < 15) next
    A <- .mitab_side(f[1], f[5], taxid); B <- .mitab_side(f[2], f[6], taxid)
    known <- c(known, stats::na.omit(c(A$gene, B$gene)))
    seed_of <- function(s) { k <- seeds[toupper(seeds) %in% ids_of(s)]; if (length(k)) k[1] else NA_character_ }
    sa <- seed_of(A); sb <- seed_of(B)
    if (is.na(sa) && is.na(sb)) next                       # the search also matched aliases of unrelated proteins
    score <- suppressWarnings(as.numeric(sub("^.*intact-miscore:([0-9.]+).*$", "\\1", f[15])))
    if (!grepl("intact-miscore:", f[15], fixed = TRUE)) score <- NA_real_
    method <- .mitab_items(f[7])$type[1]
    pubs <- .mitab_items(f[9])
    pmids <- pubs$value[pubs$db == "pubmed"]
    add <- function(seed, me, side) {
      if (!is.na(me$name)) { al_names <<- c(al_names, me$name); al_seeds <<- c(al_seeds, seed) }
      p <- side$name
      if (is.na(p) || !nzchar(p)) return(invisible())                                 # not a gene or protein Flame can name
      if (toupper(seed) %in% c(ids_of(side), toupper(p))) return(invisible())          # the seed itself (homodimers, P04637 and TP53)
      out[[length(out) + 1]] <<- list(seed = seed, partner = p, score = score, method = method %||% "", pmids = pmids,
                                      fromLabel = is.na(side$gene) && is.na(side$uniprot))
    }
    if (!is.na(sa)) add(sa, A, B)
    if (!is.na(sb)) add(sb, B, A)
  }
  # A "<x>_human_gene" label is often a UniProt entry name (cp24a for CYP24A1), not the gene symbol: keep it only when
  # the same name is a gene name of a protein elsewhere in the answer, spelled as there.
  if (length(out)) {
    kn <- unique(known); kn_up <- toupper(kn)
    out <- Filter(Negate(is.null), lapply(out, function(x) {
      if (!isTRUE(x$fromLabel)) return(x)
      hit <- match(toupper(x$partner), kn_up)
      if (is.na(hit)) return(NULL)
      x$partner <- kn[hit]; x
    }))
  }
  df <- .ia_empty()
  if (length(out)) {
    key <- vapply(out, function(x) paste(x$seed, x$partner, sep = "\t"), "")
    df <- do.call(rbind, lapply(split(out, factor(key, levels = unique(key))), function(g) {
      sc <- suppressWarnings(max(vapply(g, function(x) x$score, 0), na.rm = TRUE))
      methods <- unique(vapply(g, function(x) x$method, ""))
      np <- length(unique(unlist(lapply(g, `[[`, "pmids"))))
      data.frame(seed = g[[1]]$seed, partner = g[[1]]$partner, score = if (is.finite(sc)) sc else NA_real_, direction = "", sign = "",
                 evidence = paste0(.ia_short(methods, 3L), "; ", np, if (np == 1) " PubMed article" else " PubMed articles"),
                 stringsAsFactors = FALSE)
    }))
    df <- df[!is.na(df$score) & df$score >= minScore - 1e-9, , drop = FALSE]
    df <- df[order(-df$score, df$partner), , drop = FALSE]
    rownames(df) <- NULL
  }
  if (!is.na(limit) && n_records >= limit)
    attr(df, "note") <- sprintf("IntAct has more than %d records for these genes and only the first %d were read. Raise the number of records to see more partners.", limit, limit)
  .ia_with_aliases(df, al_names, al_seeds)
}

# -----------------------------------------------------------------------------
# Merge
# -----------------------------------------------------------------------------

#' Partners of seed genes from one or more databases, merged into a ranked GeneResult.
#' `databases`: any of "string", "omnipath", "intact". `params`: per-database settings
#' (list(string = list(score, networkType, channels, limit), omnipath = list(datasets, direction, limit),
#' intact = list(minScore, limit))). Seeds are kept in the list only with includeSeeds = TRUE or when they
#' are also a partner of another seed.
interactors_fetch <- function(seeds, databases = "string", taxid = 9606L, params = list(), includeSeeds = FALSE) {
  seeds <- idb_seeds(seeds)
  if (!length(seeds)) stop("Enter at least one seed gene.", call. = FALSE)
  if (length(seeds) > 200) stop(sprintf("Use at most 200 seed genes (you gave %d).", length(seeds)), call. = FALSE)
  databases <- unique(tolower(as.character(unlist(databases))))
  bad <- setdiff(databases, names(INTERACTOR_DATABASES))
  if (length(bad)) stop(sprintf("Unknown interaction database: %s. Use STRING, OmniPath or IntAct.", paste(bad, collapse = ", ")), call. = FALSE)
  if (!length(databases)) stop("Choose at least one interaction database.", call. = FALSE)
  databases <- names(INTERACTOR_DATABASES)[names(INTERACTOR_DATABASES) %in% databases]   # fixed order: STRING, OmniPath, IntAct
  taxid <- as.integer(taxid %||% 9606L)
  params <- params %||% list()

  results <- list(); failed <- character(); notes <- character()
  for (db in databases) {
    p <- params[[db]] %||% list()
    df <- tryCatch(switch(db,
      string = interactors_string(seeds, taxid, score = p$score %||% 0.4, networkType = p$networkType %||% "functional",
                                  channels = p$channels %||% names(STRING_CHANNELS), limit = p$limit %||% 50L),
      omnipath = interactors_omnipath(seeds, taxid, datasets = p$datasets %||% "omnipath", direction = p$direction %||% "both",
                                      limit = p$limit %||% 500L),
      intact = interactors_intact(seeds, taxid, minScore = p$minScore %||% 0.45, limit = p$limit %||% 1000L)),
      error = function(e) { failed[[db]] <<- conditionMessage(e); NULL })
    if (is.null(df)) next
    if (!is.null(attr(df, "note"))) notes <- c(notes, attr(df, "note"))
    results[[db]] <- df
  }
  if (!length(results)) {
    if (length(failed) == 1) stop(failed[[1]], call. = FALSE)
    stop(paste(sprintf("%s did not answer: %s", INTERACTOR_DATABASES[names(failed)], failed), collapse = " "), call. = FALSE)
  }
  used <- names(results)
  fail_notes <- if (length(failed)) sprintf("%s did not answer: %s", INTERACTOR_DATABASES[names(failed)], failed) else character()

  ia <- do.call(rbind, lapply(used, function(db) { d <- results[[db]]; if (nrow(d)) cbind(d, database = INTERACTOR_DATABASES[[db]], stringsAsFactors = FALSE) else NULL }))
  if (is.null(ia)) ia <- cbind(.ia_empty(), database = character())
  # Names the databases gave the seeds (P04637 is "TP53" in STRING): a partner with such a name is that seed,
  # and a row where a seed lists itself under another name is dropped.
  aliases <- unlist(lapply(unname(results), function(d) attr(d, "aliases")))
  aliases <- aliases[!duplicated(names(aliases))]
  ia <- .ia_drop_self(ia, seeds, aliases)
  # Seeds a database merged into another seed (TP53 and P04637 in STRING) count as found when that seed has partners.
  merged <- unlist(lapply(unname(results), function(d) attr(d, "merged"))) %||% character()
  merged <- merged[!duplicated(toupper(names(merged))) & toupper(merged) %in% toupper(ia$seed)]
  seedsFound <- seeds[toupper(seeds) %in% toupper(c(ia$seed, names(merged)))]
  seedsMissing <- setdiff(seeds, seedsFound)

  genes <- .ia_merge(ia, seeds, used, includeSeeds, aliases, merged)
  if (!nrow(ia)) notes <- c(sprintf("No interactions were found for %s with these settings.", if (length(seeds) == 1) seeds else "these genes"), notes)

  one <- length(used) == 1
  term <- if (length(seeds) <= 3) paste("Interactors of", paste(seeds, collapse = ", ")) else sprintf("Interactors of %s +%d", seeds[1], length(seeds) - 1)
  if (nchar(term) > 70) term <- sprintf("Interactors of %s +%d", seeds[1], length(seeds) - 1)
  interactions <- lapply(seq_len(nrow(ia)), function(i) list(seed = ia$seed[i], partner = ia$partner[i], database = ia$database[i],
                                                             score = ia$score[i], direction = ia$direction[i], sign = ia$sign[i],
                                                             evidence = ia$evidence[i]))
  note <- c(fail_notes, notes)
  list(genes = genes, organismTaxId = taxid, source = paste(INTERACTOR_DATABASES[used], collapse = ", "), term = term,
       valueLabel = if (one) INTERACTOR_VALUE_LABELS[[used]] else "databases", ranked = TRUE, defaultTop = NULL,
       total = length(genes), citation = paste(INTERACTOR_CITATIONS[used], collapse = " "), link = NULL,
       note = if (length(note)) paste(note, collapse = " ") else NULL,
       interactions = interactions, seedsFound = as.list(seedsFound), seedsMissing = as.list(seedsMissing))
}

# How a partner relates to one seed, for the note column: "TP53 (0.999)", "TP53 → (activation, 6)".
.ia_pair_label <- function(rows, seed) {
  dirs <- unique(rows$direction[nzchar(rows$direction)])
  arrow <- if (all(c("upstream", "downstream") %in% dirs)) paste(seed, "↔")
           else if ("downstream" %in% dirs) paste(seed, "→") else if ("upstream" %in% dirs) paste("→", seed) else seed
  signs <- unique(rows$sign[nzchar(rows$sign)])
  sign <- if ("both" %in% signs || length(signs) > 1) "activation and inhibition" else if (length(signs)) signs else character()
  prob <- rows$score[rows$database %in% c("STRING", "IntAct")]
  sc <- if (length(prob)) format(round(max(prob), 3), nsmall = 2) else as.character(max(rows$score))
  paste0(arrow, " (", paste(c(sign, sc), collapse = ", "), ")")
}

# Rows where a seed lists itself under another name (seed P04637, partner TP53) are dropped.
.ia_drop_self <- function(ia, seeds, aliases = character()) {
  if (!nrow(ia)) return(ia)
  self <- toupper(.ia_resolve(ia$partner, seeds, aliases)) == toupper(ia$seed)
  ia[is.na(self) | !self, , drop = FALSE]
}

# One gene per partner (and seeds when asked), ranked as described in interactors_fetch.
.ia_merge <- function(ia, seeds, used, includeSeeds, aliases = character(), merged = character()) {
  one <- length(used) == 1
  ia <- .ia_drop_self(ia, seeds, aliases)
  if (!nrow(ia) && !isTRUE(includeSeeds)) return(list())
  partners <- unique(ia$partner)
  # A seed stays a "seed" (not a partner) unless another seed lists it. A partner is a seed when it has the
  # seed's name or the name a database gave the seed (TP53 for a seed typed as P04637).
  as_seed <- .ia_resolve(partners, seeds, aliases)
  keep <- vapply(seq_along(partners), function(i) {
    if (is.na(as_seed[i])) return(TRUE)
    any(toupper(ia$seed[ia$partner == partners[i]]) != toupper(as_seed[i]))
  }, TRUE)
  partners <- partners[keep]; as_seed <- as_seed[keep]
  # Scale each database's score to 0..1 for tie-breaking across databases (OmniPath counts resources).
  scaled <- ia$score
  om <- ia$database == "OmniPath"
  if (any(om)) scaled[om] <- ia$score[om] / max(ia$score[om], 1)
  rows <- lapply(partners, function(p) {
    r <- ia[ia$partner == p, , drop = FALSE]
    dbs <- unname(INTERACTOR_DATABASES[INTERACTOR_DATABASES %in% r$database])
    sd <- unique(r$seed)
    best_by_seed <- vapply(sd, function(s) max(scaled[ia$partner == p & ia$seed == s]), 0)
    sd <- sd[order(-best_by_seed, sd)]
    labels <- vapply(sd, function(s) .ia_pair_label(r[r$seed == s, , drop = FALSE], s), "")
    note <- paste("with", paste(utils::head(labels, 5), collapse = ", "))
    if (length(labels) > 5) note <- paste0(note, " +", length(labels) - 5)
    list(gene = p, n_db = length(dbs), n_seed = length(sd), best = max(r$score), best_scaled = max(scaled[ia$partner == p]),
         from = as.list(dbs), note = note)
  })
  if (length(rows)) {
    n_db <- vapply(rows, `[[`, 0L, "n_db"); n_seed <- vapply(rows, `[[`, 0L, "n_seed")
    best <- vapply(rows, `[[`, 0, "best"); bs <- vapply(rows, `[[`, 0, "best_scaled")
    g <- vapply(rows, `[[`, "", "gene")
    ord <- if (one) order(-best, -n_seed, g) else order(-n_db, -n_seed, -bs, g)
    rows <- rows[ord]
  }
  genes <- lapply(rows, function(x) list(gene = x$gene, name = "", value = if (one) x$best else x$n_db, from = x$from, note = x$note))
  if (isTRUE(includeSeeds)) {
    have <- toupper(c(vapply(genes, `[[`, "", "gene"), stats::na.omit(as_seed)))   # a seed listed under its gene name is not added again
    extra <- seeds[!toupper(seeds) %in% have]
    # Seed genes have no value on purpose (no score was measured for them): the gene picker leaves them out of
    # a list saved with scores instead of giving them a made-up 0 at the top of a ranked list.
    merged_up <- stats::setNames(unname(merged), toupper(names(merged)))
    seed_genes <- lapply(extra, function(s) {
      holder <- if (toupper(s) %in% names(merged_up)) merged_up[[toupper(s)]] else s
      dbs <- unname(INTERACTOR_DATABASES[INTERACTOR_DATABASES %in% ia$database[toupper(ia$seed) == toupper(holder)]])
      note <- if (!identical(holder, s)) sprintf("seed gene (same protein as %s)", holder) else if (length(dbs)) "seed gene" else "seed gene (no partners found)"
      list(gene = s, name = "", from = as.list(dbs), note = note)
    })
    genes <- c(seed_genes, genes)
  }
  genes
}
