# Script 2: anonimización de los corpus
#   Parte de los CSV que crea el script 1 (descargas_corpus.R)

library(tidyverse)
library(jsonlite)
library(rvest)

# Crea copias de los corpus en la carpeta corpus_entrega: cada persona con un código (usuario_001...) y sin nombres, correos ni teléfonos dentro de los textos.
# Los CSV originales no se modifican. Solo se ejecuta una vez y hace falta tener los .zst.

posts     <- read_csv("reddit_posts_gist.csv")
com       <- read_csv("reddit_comentarios_gist.csv")
colectivo <- read_csv("colectivo_gist.csv")

## 1. Quién escribió cada mensaje de Reddit

# Se leen otra vez los .zst y perl se queda solo con las líneas cuyo id está en ids.txt (con tantos ids, grep tarda horas)

writeLines(c(posts$id, com$id), "ids.txt")
Sys.setenv(PATH = paste("/opt/homebrew/bin", Sys.getenv("PATH"), sep = ":"))
filtro   <- r"---(perl -ne 'BEGIN { open F, "ids.txt"; while (<F>) { chomp; $ids{$_} = 1 } } while (/"id": ?"(\w+)"/g) { if ($ids{$1}) { print; last } }')---"
archivos <- list.files("reddit/subreddits25", pattern = "zst$", full.names = TRUE)

autores_reddit <- map_dfr(archivos, function(a) {
  print(a)
  lineas <- system(paste("zstd -dc --long=31", a, "|", filtro), intern = TRUE)
  map_dfr(lineas, function(linea) {
    x <- fromJSON(linea)
    tibble(id = x$id, autor = x$author)
  })
}) |>
  filter(id %in% c(posts$id, com$id))

## 2. Quién escribió cada comentario del blog

# El nombre está en la cabecera del comentario, delante de la fecha

base <- "https://colectivogist.wordpress.com/comentarios-y-aportaciones/"
urls <- c(base, paste0(base, "comment-page-", 6:0, "/"))

autores_blog <- map_dfr(urls, function(u) {
  Sys.sleep(2)
  entradas <- read_html(u) |> html_elements("div.comment-entry")
  cabecera <- map_chr(entradas, function(e) {
    e |> html_elements(xpath = "preceding-sibling::*") |> html_text2() |>
      paste(collapse = " ")
  })
  tibble(id = entradas |> html_attr("id"), cabecera = cabecera)
}) |>
  distinct(id, .keep_all = TRUE) |>
  filter(id %in% colectivo$id) |>
  mutate(autor = cabecera |> str_remove("\\d{1,2} \\p{L}+, \\d{4}[\\s\\S]*") |> str_squish()) |>
  select(id, autor)

## 3. Un código para cada persona

codigos <- bind_rows(autores_reddit,
                     autores_blog |> mutate(autor = paste("blog", autor))) |>
  mutate(usuario = sprintf("usuario_%03d", match(autor, unique(autor))),
         usuario = if_else(autor == "[deleted]", "usuario_desconocido", usuario)) |>
  select(id, usuario)

## 4. Nombres, correos y teléfonos dentro de los textos

# Los nombres se sacan de los propios datos: los autores del blog y las palabras con mayúscula que van detrás de "Hola", "Soy", "Dr."...
# Los correos y teléfonos del blog ya se quitaron en la descarga.

buscar_nombres <- function(textos, delante) {
  textos |>
    str_extract_all(paste0("\\b(?i:", delante, ")[ ,.:]{1,3}\\p{Lu}\\p{Ll}+( \\p{Lu}\\p{Ll}+)?")) |>
    unlist() |>
    str_extract_all("\\p{Lu}\\p{Ll}{2,}") |>
    unlist()
}

# Palabras normales: las que salen más de 5 veces en minúscula (buenas, gracias, julio...)

palabras_comunes <- function(textos) {
  tibble(palabra = unlist(str_extract_all(textos, "\\b\\p{Ll}{3,}\\b"))) |>
    count(palabra) |>
    filter(n > 5) |>
    pull(palabra) |>
    str_to_title()
}

textos_reddit <- c(posts$title, posts$selftext, com$body) |> na.omit()

nombres_blog <- c(buscar_nombres(colectivo$texto, "hola|soy|llamo|nombre es|estimad[oa]|querid[oa]|gracias|abrazo|saludos?|besos?|dra?|doctora?|noches|tardes|d[ií]as|[aá]nimo"),
                  unlist(str_extract_all(str_to_title(autores_blog$autor), "\\p{L}{4,}"))) |>
  unique() |>
  setdiff(palabras_comunes(colectivo$texto))

nombres_reddit <- buscar_nombres(textos_reddit, "dr|doctor|names?|name is|dear|hi|hello|love|thanks|thank you|daughter|son|grandson|friend|husband|wife|surgeon") |>
  unique() |>
  setdiff(palabras_comunes(textos_reddit))

# Mirar las dos listas: lo que no sea un nombre de persona se añade a no_son

sort(nombres_blog)
sort(nombres_reddit)

no_son <- c("Dra", "Dtor", "Dear", "Hello", "Google", "Colectivogist", "Colectivo", "Gist", "Sevilla", "Valencia",
            "Mexicana", "Profe", "Estimado", "Estimada", "Estimados", "Querida", "Querido", "Cordiales", "Leí", "Muak",
            "Boss", "Vanderbilt", "Caro", "Rueda", "León", "Cruz", "Gloria")

nombres_blog   <- setdiff(nombres_blog, no_son)
nombres_reddit <- setdiff(nombres_reddit, no_son)

quitar_nombres <- function(texto, nombres) {
  str_replace_all(texto, regex(paste0("\\b(", paste(nombres, collapse = "|"), ")\\b"), ignore_case = TRUE), "[nombre]")
}

anonimizar_reddit <- function(texto) {
  texto |>
    str_replace_all("\\S+@\\S+\\.\\w+", "[correo]") |>
    str_replace_all("\\b\\d{3}[ .-]?\\d{3}[ .-]?\\d{3,4}\\b", "[telefono]") |>
    str_replace_all("\\bu/[\\w-]+", "[usuario]") |>
    str_replace_all("https?://\\S*(imgur|redd\\.it|reddit\\.com/r/\\w+/comments)[^\\s)\\]]*", "[enlace]") |>   # fotos y mensajes de los propios usuarios
    quitar_nombres(nombres_reddit)
}

posts_anon <- posts |>
  left_join(codigos, by = "id") |>
  mutate(title = anonimizar_reddit(title), selftext = anonimizar_reddit(selftext))

# La etiqueta de AskDocs (flair) dice si quien contesta es sanitario. Se guarda solo eso, porque en otros subreddits la etiqueta cuenta el diagnóstico de la persona.

com_anon <- com |>
  left_join(codigos, by = "id") |>
  mutate(profesional = subreddit == "AskDocs" & str_detect(flair, "Physician|Nurse|Medical Student"),
         profesional = replace_na(profesional, FALSE),
         body = anonimizar_reddit(body)) |>
  select(-flair)

colectivo_anon <- colectivo |>
  left_join(codigos, by = "id") |>
  mutate(texto = quitar_nombres(texto, nombres_blog))

hilos <- unique(c(posts$id, com$id_post))

posts_anon <- posts_anon |>
  mutate(id_post = sprintf("hilo_%03d", match(id, hilos)),
         id      = sprintf("post_%03d", row_number()),
         fecha   = as_date(fecha))

com_anon <- com_anon |>
  mutate(id_post = sprintf("hilo_%03d", match(id_post, hilos)),
         id      = sprintf("com_%04d", row_number()),
         fecha   = as_date(fecha)) |>
  select(-parent_id)

colectivo_anon <- colectivo_anon |>
  mutate(id = sprintf("blog_%03d", row_number()))

# Comprobaciones: mensajes sin código (tiene que dar 0 en los tres) y número de personas

sum(is.na(posts_anon$usuario))
sum(is.na(com_anon$usuario))
sum(is.na(colectivo_anon$usuario))
n_distinct(codigos$usuario)

dir.create("corpus_entrega")
write_csv(posts_anon,     "corpus_entrega/reddit_posts_anon.csv")
write_csv(com_anon,       "corpus_entrega/reddit_comentarios_anon.csv")
write_csv(colectivo_anon, "corpus_entrega/colectivo_anon.csv")
file.copy("pubmed_gist.csv", "corpus_entrega/pubmed_gist.csv")
