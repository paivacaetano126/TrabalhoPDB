library(tidyverse)
library(jsonlite)

# referencia independente pro extrator do 02: os codigos pdb que a mineracao de texto
# da europe pmc achou em cada artigo. Serve pra medir concordancia (precisao/sensibilidade)
# e pra montar o funil (quantos artigos havia antes do filtro de >= 3 codigos)
api_busca <- "https://www.ebi.ac.uk/europepmc/webservices/rest/search"
api_anotacoes <- "https://www.ebi.ac.uk/europepmc/annotations_api/annotationsByArticleIds"
revistas <- c("IUCrJ", "PLoS Comput Biol")

le_json <- function(url, ...) {
  for (tentativa in 1:3) {
    res <- tryCatch(suppressWarnings(fromJSON(url, ...)), error = function(e) NULL)
    if (!is.null(res)) return(res)
    Sys.sleep(5)
  }
  NULL
}

# tamanho do universo de busca (antes do filtro), por revista
universo <- map(revistas, function(rev) {
  consulta <- sprintf('JOURNAL:"%s" AND OPEN_ACCESS:y AND ACCESSION_TYPE:pdb', rev)
  res <- le_json(paste0(api_busca, "?query=", URLencode(consulta, reserved = TRUE), "&format=json&pageSize=1"))
  tibble(revista = rev, n_universo = res$hitCount, data_consulta = Sys.Date())
}) %>% list_rbind()
write_csv(universo, "saida/universo_busca.csv")

artigos <- read.csv("dados/artigos_selecionados.csv")
arq <- "saida/anotacoes_epmc.csv"
feitos <- if (file.exists(arq)) unique(read.csv(arq)$pmcid) else c()

novos <- map(setdiff(artigos$pmcid, feitos), function(pmc) {
  Sys.sleep(0.5)
  url <- paste0(api_anotacoes, "?articleIds=PMC:", pmc, "&type=Accession%20Numbers&format=JSON")
  res <- le_json(url, simplifyVector = FALSE)
  if (is.null(res)) return(NULL)
  anot <- keep(res[[1]]$annotations, ~ identical(.x$subType, "PDBe"))
  cods <- unique(toupper(map_chr(anot, "exact")))
  # linha com NA marca artigo consultado sem codigo, pra nao buscar de novo
  if (length(cods) == 0) cods <- NA_character_
  tibble(pmcid = pmc, codigo_pdb = cods)
}) %>% list_rbind()

if (file.exists(arq)) novos <- bind_rows(read.csv(arq), novos)
write.csv(novos, arq, row.names = FALSE)
message(n_distinct(novos$pmcid), " artigos com anotacao")
