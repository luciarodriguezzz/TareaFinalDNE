################################################################################
# PROYECTO FINAL - DATOS NO ESTRUCTURADOS
# ¿Investiga la ciencia lo que preocupa a los pacientes?
# El tumor del estroma gastrointestinal (GIST) en PubMed y en Reddit
#
# Script 1: descarga de los corpus
#   - La voz de la ciencia: resúmenes de PubMed (API E-utilities de NCBI)
#   - La voz de pacientes y cuidadores: Reddit (volcados de Academic Torrents)
#   - Pacientes en España: comentarios del blog del Colectivo GIST España (scraping)
################################################################################

library(tidyverse)
library(httr2)
library(xml2)
library(jsonlite)
library(rvest)
library(robotstxt)


## ------------------------------------------------------------
## 1. PUBMED
## ------------------------------------------------------------

# La API E-utilities funciona en dos pasos:
#   esearch -> busca y guarda los resultados en el servidor (WebEnv + query_key)
#   efetch  -> descarga los registros guardados en bloques, en XML
# PubMed solo deja recuperar 10.000 registros por búsqueda, por eso se hace
# una búsqueda por año de publicación.

base_eutils <- "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/"

# Artículos indexados con el MeSH de GIST o que lo nombran en título/resumen,
# con resumen y en inglés
consulta <- '("gastrointestinal stromal tumors"[MeSH Terms] OR "gastrointestinal stromal"[Title/Abstract]) AND hasabstract AND english[Language]'

# Función para pasar el XML de un bloque de artículos a una tabla
leer_articulos <- function(xml) {
  articulos <- xml_find_all(xml, "//PubmedArticle")

  tibble(
    pmid       = xml_text(xml_find_first(articulos, ".//MedlineCitation/PMID")),
    anio       = str_extract(xml_text(xml_find_first(articulos, ".//JournalIssue/PubDate")), "\\d{4}"),
    revista    = xml_text(xml_find_first(articulos, ".//Journal/Title")),
    titulo     = xml_text(xml_find_first(articulos, ".//ArticleTitle")),
    # el resumen puede venir partido en apartados (background, methods...)
    resumen    = map_chr(articulos, ~ paste(xml_text(xml_find_all(.x, ".//Abstract/AbstractText")), collapse = " ")),
    tipo       = map_chr(articulos, ~ paste(xml_text(xml_find_all(.x, ".//PublicationType")), collapse = "; ")),
    mesh       = map_chr(articulos, ~ paste(xml_text(xml_find_all(.x, ".//MeshHeading/DescriptorName")), collapse = "; ")),
    afiliacion = xml_text(xml_find_first(articulos, ".//AuthorList/Author[1]/AffiliationInfo/Affiliation"))
  )
}

pubmed <- list()

for (anio in 2000:2026) {

  # Paso 1: búsqueda del año
  busqueda <- request(paste0(base_eutils, "esearch.fcgi")) |>
    req_url_query(db        = "pubmed",
                  term      = paste0(consulta, " AND ", anio, "[pdat]"),
                  usehistory = "y",
                  retmax    = 0,
                  retmode   = "json") |>
    req_retry(max_tries = 5) |>
    req_perform() |>
    resp_body_json()

  total <- as.numeric(busqueda$esearchresult$count)

  # Paso 2: descarga en bloques de 500 registros
  for (inicio in seq(0, total - 1, by = 500)) {

    xml <- request(paste0(base_eutils, "efetch.fcgi")) |>
      req_url_query(db        = "pubmed",
                    query_key = busqueda$esearchresult$querykey,
                    WebEnv    = busqueda$esearchresult$webenv,
                    retstart  = inicio,
                    retmax    = 500,
                    retmode   = "xml") |>
      req_retry(max_tries = 5) |>
      req_perform() |>
      resp_body_xml()

    pubmed[[paste(anio, inicio)]] <- leer_articulos(xml)

    # NCBI permite 3 peticiones por segundo sin clave
    Sys.sleep(0.5)
  }
}

pubmed <- bind_rows(pubmed) |>
  distinct(pmid, .keep_all = TRUE) |>
  filter(nzchar(resumen)) |>
  mutate(anio = as.numeric(anio))

nrow(pubmed)
count(pubmed, anio)

write_csv(pubmed, "pubmed_gist.csv")


## ------------------------------------------------------------
## 2. REDDIT
## ------------------------------------------------------------

# La API de Arctic Shift dejó de funcionar en diciembre de 2026 y Reddit ya no
# da acceso nuevo a su API, así que se usan los volcados públicos de Reddit
# separados por subreddit (hasta diciembre de 2025), publicados en Academic Torrents:
# https://academictorrents.com/details/3e3f64dee22dc304cdd2546254ca1f8e8ae542b4
#
# Cada subreddit son dos archivos .zst (publicaciones y comentarios) con un
# objeto JSON por línea. Se descargan con qBittorrent en esta misma carpeta
# (quedan dentro de reddit/subreddits25/) y para descomprimirlos hace falta
# zstd (en Mac: brew install zstd).
#
# No hay ningún subreddit propio de GIST, así que se usan las comunidades donde
# pacientes y familiares preguntan por su cáncer.

carpeta    <- "reddit/subreddits25/"
# Fase 1: las tres comunidades pequeñas, para ver cuántos mensajes salen.
# Fase 2 (si hacen falta más): añadir "AskDocs" y, si acaso, otras como
# "medical_advice", "AskMedical", "HealthAnxiety", "CaregiverSupport" o "coloncancer".
# Cada nombre tiene que tener sus dos archivos .zst descargados.
subreddits <- c("cancer", "CancerFamilySupport", "CancertheCrab")

# RStudio no siempre ve los programas instalados con Homebrew: se añade su
# carpeta a la ruta de búsqueda para que encuentre zstd
Sys.setenv(PATH = paste("/opt/homebrew/bin", Sys.getenv("PATH"), sep = ":"))

# Los archivos ocupan varios GB descomprimidos. Para no cargarlos enteros en R,
# se descomprimen con zstd y grep se queda solo con las líneas que contienen
# alguna de las palabras buscadas (-w: palabra completa, -i: sin distinguir
# mayúsculas, -F: texto literal). Después ya se leen en R.
leer_lineas <- function(archivo, palabras) {
  writeLines(palabras, "palabras.txt")
  system(paste("zstd -dc --long=31", shQuote(archivo), "| grep -i -w -F -f palabras.txt"),
         intern = TRUE)
}

# Criterio para decidir si un texto habla de GIST. "gist" en minúscula solo
# cuenta si va con tumor o cancer, porque en inglés también significa "la idea".
es_gist <- function(texto) {
  str_detect(texto, regex("gastrointestinal stromal|stromal tumou?rs?|\\bgists? (tumou?rs?|cancer)", ignore_case = TRUE)) |
    str_detect(texto, "\\bGISTs?\\b")
}


### 2.1. Publicaciones

posts <- map(subreddits, function(sub) {

  lineas <- leer_lineas(paste0(carpeta, sub, "_submissions.zst"),
                        c("gist", "gists", "stromal"))

  # cada línea es un JSON: se queda solo con los campos que interesan
  map_dfr(lineas, function(linea) {
    x <- fromJSON(linea)
    tibble(id           = x$id,
           created_utc  = as.numeric(x$created_utc),
           subreddit    = x$subreddit,
           author       = x$author %||% NA,
           title        = x$title %||% "",
           selftext     = x$selftext %||% "",
           score        = as.numeric(x$score %||% NA),
           num_comments = as.numeric(x$num_comments %||% NA))
  })
}, .progress = TRUE) |>
  bind_rows()

# Filtro de pertinencia, bots fuera y sin nombres de usuario
posts <- posts |>
  mutate(selftext = if_else(selftext %in% c("[removed]", "[deleted]"), "", selftext)) |>
  filter(es_gist(paste(title, selftext)),
         !author %in% c("AutoModerator"),
         !str_detect(author, "(?i)bot$")) |>
  distinct(id, .keep_all = TRUE) |>
  mutate(fecha = as_datetime(created_utc),
         anio  = year(fecha)) |>
  select(id, fecha, anio, subreddit, title, selftext, score, num_comments)

nrow(posts)
count(posts, subreddit, sort = TRUE)
count(posts, anio)

write_csv(posts, "reddit_posts_gist.csv")


### 2.2. Comentarios

# Se guardan los comentarios de las publicaciones anteriores y, además, los
# comentarios de cualquier otro hilo que hablen de GIST.
comentarios <- map(subreddits, function(sub) {

  ids_hilos <- paste0("t3_", posts$id[posts$subreddit == sub])

  lineas <- leer_lineas(paste0(carpeta, sub, "_comments.zst"),
                        c("gist", "gists", "stromal", ids_hilos))

  map_dfr(lineas, function(linea) {
    x <- fromJSON(linea)
    tibble(id          = x$id,
           link_id     = x$link_id,
           parent_id   = x$parent_id %||% NA,
           created_utc = as.numeric(x$created_utc),
           subreddit   = x$subreddit,
           author      = x$author %||% NA,
           flair       = x$author_flair_text %||% NA,   # en AskDocs indica si es médico
           body        = x$body %||% "",
           score       = as.numeric(x$score %||% NA))
  })
}, .progress = TRUE) |>
  bind_rows()

comentarios <- comentarios |>
  mutate(id_post     = str_remove(link_id, "^t3_"),
         en_hilo_gist = id_post %in% posts$id) |>
  filter(en_hilo_gist | es_gist(body),
         !body %in% c("[removed]", "[deleted]"),
         !author %in% c("AutoModerator"),
         !str_detect(author, "(?i)bot$")) |>
  distinct(id, .keep_all = TRUE) |>
  mutate(fecha = as_datetime(created_utc),
         anio  = year(fecha)) |>
  select(id, id_post, parent_id, fecha, anio, subreddit, flair, en_hilo_gist, body, score)

nrow(comentarios)
count(comentarios, subreddit, en_hilo_gist)

write_csv(comentarios, "reddit_comentarios_gist.csv")


## ------------------------------------------------------------
## 3. COLECTIVO GIST ESPAÑA (scraping del blog)
## ------------------------------------------------------------
## Permiso concedido por el Colectivo (25/12/2026).
## Esta sección carga sus propios paquetes, así que se puede ejecutar sola
## en una sesión nueva de R (si falta alguno: install.packages(c("rvest", "robotstxt"))).
library(tidyverse)
library(rvest)
library(robotstxt)
##
## Antes de ejecutar, comprobar en el navegador (clic derecho > Inspeccionar sobre
## un comentario) que los nombres de las clases coinciden con los de este blog:
##   - cada comentario es un <li class="comment ...">
##   - el texto está dentro de .comment-content
##   - la fecha está en <time datetime="...">
##   - los del administrador llevan la clase bypostauthor o comment-author-colectivogist
## Comprobar también cuántas páginas de comentarios hay (ahora son 7).
## Solo se guardan el identificador, la fecha y el texto; ningún nombre.

url_blog <- "https://colectivogist.wordpress.com/comentarios-y-aportaciones/comment-page-"
paginas  <- 1:7

# robots.txt: comprobar que el sitio permite leer las páginas de comentarios
get_robotstxt("colectivogist.wordpress.com")          # ver las reglas completas
paths_allowed(paste0(url_blog, paginas, "/"))         # tiene que dar TRUE en todas

colectivo <- map_dfr(paginas, function(p) {
  Sys.sleep(2)                                   # pausa entre páginas
  html        <- read_html(paste0(url_blog, p, "/"))
  comentarios <- html_elements(html, "li.comment")
  clases      <- html_attr(comentarios, "class")

  tibble(id          = html_attr(comentarios, "id"),
         fecha       = html_attr(html_element(comentarios, "time"), "datetime"),
         texto       = html_text2(html_element(comentarios, ".comment-content")),
         es_respuesta = !str_detect(clases, "depth-1"),
         admin       = str_detect(clases, "bypostauthor|comment-author-colectivogist"))
}, .progress = TRUE)

colectivo <- colectivo |>
  distinct(id, .keep_all = TRUE) |>
  filter(!is.na(texto), nzchar(texto)) |>
  mutate(fecha = as_date(ymd_hms(fecha)),
         anio  = year(fecha))

nrow(colectivo)
count(colectivo, admin)
range(colectivo$fecha, na.rm = TRUE)

write_csv(colectivo, "colectivo_gist.csv")
