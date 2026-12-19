# =========================================================
# DOWNLOAD DA MÍDIA EM SEGUNDO PLANO
# =========================================================
# O download (imagens, vídeos e áudios) roda num processo R separado, para o app
# continuar respondendo: dá para pausar, continuar e parar a qualquer momento.
# Tudo fica em saidas/download/ do projeto:
#   fila.rds      as postagens a baixar (na ordem)
#   estado.json   andamento, escrito pelo processo a cada postagem
#   pausar, parar arquivos-sinal: o processo para depois da postagem atual
# Só entra na fila o que ainda falta (falta_midia), e o que já foi baixado nunca é
# baixado de novo (baixar_arquivo pula arquivos que já existem).
# =========================================================

PASTA_DOWNLOAD <- "saidas/download"
arquivo_download <- function(nome) file.path(PASTA_DOWNLOAD, nome)

ler_estado_download <- function() {
  arq <- arquivo_download("estado.json")
  if (!file.exists(arq)) return(NULL)
  tryCatch(read_json(arq), error = function(e) NULL)
}

gravar_estado_download <- function(estado) {
  dir.create(PASTA_DOWNLOAD, showWarnings = FALSE, recursive = TRUE)
  tmp <- arquivo_download("estado.tmp")
  write_json(estado, tmp, auto_unbox = TRUE, pretty = TRUE)
  file.rename(tmp, arquivo_download("estado.json"))
}

# Executável do R para o processo filho: o mesmo R do app. No Mac e no Linux, o
# executável interno (bin/exec/R), como o programa faz; no Windows, Rterm.exe.
executavel_r <- function() {
  if (.Platform$OS.type == "windows") {
    exe <- file.path(R.home("bin"), "Rterm.exe")
    if (file.exists(exe)) return(exe)
    return("same")
  }
  exe <- file.path(R.home(), "bin", "exec", "R")
  if (file.exists(exe)) exe else "same"
}

# Começa (ou continua, a partir da postagem `inicio`) o download da fila
iniciar_download_bg <- function(fila = NULL, inicio = 1L) {
  dir.create(PASTA_DOWNLOAD, showWarnings = FALSE, recursive = TRUE)
  unlink(arquivo_download(c("pausar", "parar")))
  if (!is.null(fila)) {
    saveRDS(fila, arquivo_download("fila.rds"))
    gravar_estado_download(list(status = "rodando", pos = 0L, total = nrow(fila), imagens = 0L, videos = 0L,
                                audios = 0L, erros = 0L, negados_seguidos = 0L,
                                inicio = format(Sys.time(), "%Y-%m-%dT%H:%M:%S")))
  } else {
    e <- ler_estado_download()
    e$status <- "rodando"; e$negados_seguidos <- 0L
    gravar_estado_download(e)
  }
  callr::r_bg(
    function(app, pasta, inicio) {
      PASTA_APP <<- app
      source(file.path(app, "R/carregar.R"), encoding = "UTF-8")
      setwd(pasta)
      executar_download(inicio)
    },
    args = list(app = PASTA_APP, pasta = getwd(), inicio = as.integer(inicio)),
    arch = executavel_r(), supervise = TRUE,
    stdout = arquivo_download("registro.txt"), stderr = "2>&1"
  )
}

# Roda no processo filho: baixa postagem por postagem, registrando o andamento
executar_download <- function(inicio = 1L) {
  fila <- readRDS(arquivo_download("fila.rds"))
  registrar_postagens(fila)
  e <- ler_estado_download()
  total <- nrow(fila)
  for (i in seq(from = inicio, length.out = max(0, total - inicio + 1))) {
    if (file.exists(arquivo_download("parar"))) { e$status <- "parado"; gravar_estado_download(e); return(invisible()) }
    if (file.exists(arquivo_download("pausar"))) { e$status <- "pausado"; gravar_estado_download(e); return(invisible()) }
    r <- tryCatch(baixar_midia_base(fila[i, ]),
                  error = function(err) tibble(imagens = 0L, video = FALSE, audio = FALSE, erros = 1L, negados = 0L))
    e$pos <- i
    e$imagens <- e$imagens + sum(r$imagens); e$videos <- e$videos + sum(r$video); e$audios <- e$audios + sum(r$audio)
    e$erros <- e$erros + sum(r$erros)
    # Vários "acesso negado" seguidos: os links expiraram no meio do caminho
    e$negados_seguidos <- if (sum(r$negados) > 0 && sum(r$imagens) == 0 && !any(r$video)) e$negados_seguidos + 1L else 0L
    if (e$negados_seguidos >= 5) { e$status <- "expirado"; gravar_estado_download(e); return(invisible()) }
    gravar_estado_download(e)
  }
  e$status <- "terminado"
  gravar_estado_download(e)
  invisible()
}

pedir_pausa_download <- function() { dir.create(PASTA_DOWNLOAD, showWarnings = FALSE, recursive = TRUE); file.create(arquivo_download("pausar")) }
pedir_parada_download <- function() { dir.create(PASTA_DOWNLOAD, showWarnings = FALSE, recursive = TRUE); file.create(arquivo_download("parar")) }
