# etiquetas_ola3.R: compara la etiqueta de cada variable que usa el programa en las tres olas de ELSI-Brazil.
# Lee cero filas de cada base (n_max = 0), así que no ve ninguna respuesta. Se corrió antes del paso «preparar» de la ola 3.
# Uso, desde la raíz del proyecto:  Rscript 02_salidas/verificacion_independiente/etiquetas_ola3.R
suppressPackageStartupMessages(library(haven)); here::i_am("02_salidas/verificacion_independiente/etiquetas_ola3.R")
L <- readLines(here::here("01_scripts", "funciones", "elsi.R")); a <- grep("^construir <- function", L); b <- grep("^# Distribución ponderada", L); txt <- paste(L[a:b], collapse = "\n")
u <- unique(sub("^d[$]", "", regmatches(txt, gregexpr("\\bd[$][A-Za-z0-9_]+", txt))[[1]]))
u <- setdiff(unique(c(u, paste0("s", 1:9), paste0("r", 1:9), paste0("p", c(6:9, 37, 40, 43, 46, 49, 55)), "mf27", "mf28", "mf29", "mf35s", "mf38s", "n59")), c("ola", "hogar", "n_hogar", "nuevo"))
D <- lapply(1:3, function(o) { d <- read_dta(here::here("00_datos_crudos", sprintf("elsi_ola%d.dta", o)), n_max = 0); names(d) <- tolower(names(d)); d })
et <- function(d, v) if (!v %in% names(d)) "(no está)" else { l <- attr(d[[v]], "label"); if (is.null(l)) "(sin etiqueta)" else l }
norm <- function(x) trimws(gsub("[^a-z0-9]+", " ", tolower(x)))
cat("Variables que usa el programa:", length(u), "\nNo están en la ola 3 con ese nombre:", paste(u[!u %in% names(D[[3]])], collapse = ", "), "\n\n")
E <- t(vapply(u, function(v) vapply(D, et, "", v), character(3))); igual <- apply(E, 1, function(e) length(unique(norm(e))) == 1)
cat("Etiqueta igual en las tres olas:", sum(igual), "\nEtiqueta distinta en alguna:\n"); for (v in u[!igual]) cat("\n", v, "\n   1: ", E[v, 1], "\n   2: ", E[v, 2], "\n   3: ", E[v, 3], "\n", sep = "")
