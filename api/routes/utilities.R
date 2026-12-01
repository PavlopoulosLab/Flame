# /api/utilities — quick actions on a list: convert IDs, find orthologs, PPI network

.list_ids <- function(r) as.character(from_json(r$ids_json))
# The STRING score: one of the values STRING offers (150, 400, 700, 900), else 400 Bad Request.
.string_score <- function(x, default = 400L) {
  sc <- suppressWarnings(as.integer(x %||% default)[1])
  if (is.na(sc) || !sc %in% c(150L, 400L, 700L, 900L)) api_abort(400, "score must be 150, 400, 700 or 900.")
  sc
}
# Arguments of ppi_network() for the external-service workers (which only know the flame package).
.ppi_args <- function(r, b, extra = list())
  c(list(ids = .list_ids(r), taxid = r$taxid, nt = b$networkType %||% "functional", ne = b$networkEdges %||% "evidence", sc = .string_score(b$score)), extra)

#* Convert a list's IDs (g:Convert). Body: { listId, targetFormat, mappingMode: all|best }
#* @post /convert
#* @serializer flamejson
function(req, res) {
  api_handle(res, {
    ws <- require_workspace(req)
    b <- body_of(req)
    r <- get_list(ws, as.character(b$listId %||% ""))
    # g:Convert is a web service: ask it from the external-service workers (errors become 422 there).
    fetch_async(res, quote({ out <- convert_list_ids(ids, taxid, target, mode); out$source <- src; out }),
                list(ids = .list_ids(r), taxid = r$taxid, target = as.character(b$targetFormat %||% ""),
                     mode = if (identical(b$mappingMode, "best")) "best" else "all", src = list_row_to_obj(r)))
  })
}

#* Annotate a list's genes (MyGene.info): current symbol, name, gene type, location, Ensembl and Entrez IDs,
#* with a status per ID (ok, alias, notfound) and duplicates after mapping. Body: { listId }
#* @post /annotate
#* @serializer flamejson
function(req, res) {
  api_handle(res, {
    ws <- require_workspace(req)
    b <- body_of(req)
    r <- get_list(ws, as.character(b$listId %||% ""))
    # MyGene.info is a web service: ask it from the external-service workers.
    fetch_async(res, quote({ out <- annotate_genes(ids, taxid); out$source_list <- src; out }),
                list(ids = .list_ids(r), taxid = r$taxid, src = list_row_to_obj(r)))
  })
}

#* Find orthologs (g:Orth). Body: { listId, targetTaxId, mappingMode: all|best }
#* @post /orthologs
#* @serializer flamejson
function(req, res) {
  api_handle(res, {
    ws <- require_workspace(req)
    b <- body_of(req)
    r <- get_list(ws, as.character(b$listId %||% ""))
    target <- suppressWarnings(as.integer(b$targetTaxId))
    if (is.na(target) || !target %in% ORGANISMS$taxid) api_abort(400, "Choose a target organism.")
    # g:Orth is a web service: ask it from the external-service workers.
    fetch_async(res, quote({ out <- find_orthologs(ids, taxid, target, idFormat, mode); out$source <- src; out$targetTaxId <- target; out }),
                list(ids = .list_ids(r), taxid = r$taxid, target = target, idFormat = r$id_format,
                     mode = if (identical(b$mappingMode, "best")) "best" else "all", src = list_row_to_obj(r)))
  })
}

#* STRING protein–protein interaction network.
#* Body: { listId, networkType: functional|physical, networkEdges: evidence|confidence, score: 150|400|700|900 }
#* @post /ppi
#* @serializer flamejson
function(req, res) {
  api_handle(res, {
    ws <- require_workspace(req)
    b <- body_of(req)
    r <- get_list(ws, as.character(b$listId %||% ""))
    # STRING is a web service: ask it from the external-service workers.
    fetch_async(res, quote({ out <- ppi_network(ids, taxid, nt, ne, sc); out$source <- src; out }),
                .ppi_args(r, b, list(src = list_row_to_obj(r))))
  })
}

#* Open the STRING network in Arena3D (evidence types as edge channels). Same body as /ppi.
#* @post /ppi/arena3d
#* @serializer flamejson
function(req, res) {
  api_handle(res, {
    ws <- require_workspace(req)
    b <- body_of(req)
    r <- get_list(ws, as.character(b$listId %||% ""))
    # STRING and Arena3D are web services: both run on the external-service workers.
    fetch_async(res, quote(arena3d_open(arena3d_payload_for_ppi(ppi_network(ids, taxid, nt, ne, sc)))), .ppi_args(r, b))
  })
}
