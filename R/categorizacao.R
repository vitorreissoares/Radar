# =========================================================
# ETAPA 1 — CATEGORIZAÇÃO
# Lê os arquivos coletados, seleciona as postagens mais curtidas
# de cada candidato no período escolhido, baixa imagens e vídeos, transcreve
# os vídeos e classifica legenda, imagem e transcrição com IA.
# =========================================================

library(httr2)
# Os pacotes do tidyverse que o projeto usa (os mesmos que library(tidyverse) carrega)
for (pacote in c("dplyr", "tidyr", "purrr", "stringr", "readr", "lubridate", "tibble")) {
  suppressPackageStartupMessages(library(pacote, character.only = TRUE))
}
library(readxl)
library(jsonlite)

# ---------------------------------------------------------
# 1. Ler os arquivos coletados (Excel do Instagram)
# ---------------------------------------------------------

# Valor especial para arquivos com vários candidatos misturados:
# o candidato é identificado pela coluna "alt" de cada postagem
CANDIDATO_PELA_ALT <- "__alt__"

# Lê a base de um candidato: .xlsx, .json / .jsonl (bases grandes do Apify) ou .csv.
# Todos viram a mesma tabela, com as colunas do .xlsx do Apify ("images/0",
# "latestComments/0/text" etc.), para o resto do programa não precisar mudar.
.cache_planilhas <- new.env(parent = emptyenv())

ler_planilha <- function(arquivo, nome = arquivo) {
  # A mesma base (mesmo arquivo, tamanho e data) é lida uma vez só: bases em JSON
  # podem ser grandes e o app as lê ao escolher, ao adicionar e ao montar a seleção
  info <- file.info(arquivo)
  chave <- paste(normalizePath(arquivo, mustWork = FALSE), info$size, as.numeric(info$mtime), sep = "|")
  if (!is.null(.cache_planilhas[[chave]])) return(.cache_planilhas[[chave]])
  dados <- ler_planilha_arquivo(arquivo, nome)
  if (length(ls(.cache_planilhas)) >= 6) rm(list = ls(.cache_planilhas), envir = .cache_planilhas)
  assign(chave, dados, envir = .cache_planilhas)
  dados
}

ler_planilha_arquivo <- function(arquivo, nome = arquivo) {
  ext <- tolower(tools::file_ext(nome))
  if (!nzchar(ext)) ext <- tolower(tools::file_ext(arquivo))
  if (ext %in% c("json", "jsonl", "ndjson")) return(ler_json_instagram(arquivo, nome))
  if (ext == "csv") return(conferir_colunas(read_csv(arquivo, col_types = cols(.default = col_character()),
                                                     show_col_types = FALSE, progress = FALSE), nome))
  dados <- read_excel(arquivo) %>% mutate(across(everything(), as.character))
  conferir_colunas(dados, nome)
}

# Nome antigo, usado em vários lugares
ler_xlsx <- function(arquivo, nome = arquivo) ler_planilha(arquivo, nome)

conferir_colunas <- function(dados, arquivo) {
  obrigatorias <- c("caption", "timestamp", "likesCount", "commentsCount",
                    "shortCode", "url", "type")
  faltando <- setdiff(obrigatorias, names(dados))
  if (length(faltando) > 0) {
    stop(basename(arquivo), ": faltam as colunas ", paste(faltando, collapse = ", "))
  }
  dados
}

# ---------------------------------------------------------
# JSON do Apify (Instagram Scraper): uma lista de postagens, cada uma com campos
# aninhados (images: [...], latestComments: [{text, ownerUsername, ...}], ...).
# Cada campo vira uma coluna com o caminho separado por "/", com listas numeradas
# a partir de 0, como no .xlsx que o Apify exporta. Aceita também JSON Lines
# (uma postagem por linha) e {"items": [...]}.
# ---------------------------------------------------------

# Subcampos grandes que o Radar não usa (ficam de fora para poupar memória)
JSON_IGNORAR <- c("childPosts", "replies", "taggedUsers", "coauthorProducers", "musicInfo", "latestComments/[0-9]+/owner")

achatar_json <- function(x, prefixo = "") {
  if (nzchar(prefixo) && any(str_detect(prefixo, paste0("(^|/)(", paste(JSON_IGNORAR, collapse = "|"), ")$")))) return(NULL)
  if (is.null(x) || length(x) == 0) return(NULL)
  if (is.list(x)) {
    nomes <- names(x)
    if (is.null(nomes)) nomes <- as.character(seq_along(x) - 1L)   # listas: 0, 1, 2...
    sub <- map2(x, nomes, \(v, n) achatar_json(v, if (nzchar(prefixo)) paste0(prefixo, "/", n) else n))
    return(unlist(unname(sub), recursive = FALSE) %||% NULL)
  }
  if (length(x) > 1) return(achatar_json(as.list(x), prefixo))
  valor <- if (is.logical(x)) tolower(as.character(x)) else
    if (is.numeric(x)) format(x, scientific = FALSE, trim = TRUE, digits = 15) else as.character(x)
  set_names(list(valor), prefixo)
}

ler_json_instagram <- function(arquivo, nome = arquivo) {
  # Primeiro caractere que não é espaço nem marca BOM: "[" = lista de postagens
  bytes <- readBin(arquivo, "raw", 256)
  bytes <- bytes[!bytes %in% as.raw(c(0x20, 0x09, 0x0a, 0x0d, 0xef, 0xbb, 0xbf))]
  primeiro <- if (length(bytes)) rawToChar(bytes[1]) else ""
  postagens <- if (identical(primeiro, "[")) {
    fromJSON(arquivo, simplifyVector = FALSE, bigint_as_char = TRUE)
  } else {
    # Um objeto só ({"items": [...]}) ou JSON Lines (um objeto por linha)
    linhas <- readLines(arquivo, warn = FALSE, encoding = "UTF-8")
    linhas <- linhas[nzchar(trimws(linhas))]
    um <- tryCatch(fromJSON(paste(linhas, collapse = "\n"), simplifyVector = FALSE, bigint_as_char = TRUE), error = function(e) NULL)
    if (!is.null(um) && !is.null(names(um))) {
      lista <- um$items %||% um$data %||% um$posts
      if (is.null(lista)) list(um) else lista
    } else {
      map(linhas, \(l) fromJSON(l, simplifyVector = FALSE, bigint_as_char = TRUE))
    }
  }
  postagens <- keep(postagens, \(p) is.list(p) && !is.null(names(p)))
  if (length(postagens) == 0) stop(basename(nome), ": nenhuma postagem encontrada no JSON.")
  planas <- map(postagens, achatar_json)
  rm(postagens)
  colunas <- unique(unlist(map(planas, names)))
  dados <- map(set_names(colunas), \(col) map_chr(planas, \(p) { v <- p[[col]]; if (is.null(v)) NA_character_ else v })) %>%
    as_tibble()
  conferir_colunas(dados, nome)
}

# Junta os arquivos; `candidatos` diz de quem é cada arquivo (mesma ordem de `arquivos`)
ler_base <- function(arquivos, candidatos) {

  stopifnot(length(arquivos) == length(candidatos))

  map2(arquivos, candidatos, \(arquivo, candidato) {
    dados <- ler_planilha(arquivo)
    if (identical(candidato, CANDIDATO_PELA_ALT)) {
      dados$candidato <- identificar_candidato(dados$alt %||% rep(NA_character_, nrow(dados)))
    } else {
      dados$candidato <- candidato
    }
    dados
  }) %>%
    bind_rows() %>%
    # A mesma postagem pode vir em dois arquivos (ex.: collab entre perfis)
    distinct(shortCode, .keep_all = TRUE) %>%
    # Links das imagens (carrossel) num só campo, na ordem images/0, images/1, ...
    juntar_urls_imagens() %>%
    mutate(data = ler_data_postagem(.)) %>%
    rename(
      likes = likesCount,
      comentarios = commentsCount,
      formato = type
    ) %>%
    # Visualizações: só os vídeos têm. videoPlayCount (reproduções) é o número que o
    # Instagram mostra; videoViewCount fica só para coletas que não trazem o primeiro
    mutate(visualizacoes = coalesce(coluna_numerica(., "videoPlayCount"), coluna_numerica(., "videoViewCount"))) %>%
    mutate(across(c(likes, comentarios), as.numeric)) %>%
    registrar_postagens()
}

# Data da postagem. O Apify costuma mandar "2026-10-01T12:00:00.000Z", mas outros
# coletores trazem só a data, o formato brasileiro ou segundos desde 1970.
ler_data_postagem <- function(d) {
  bruto <- coalesce(!!!map(intersect(c("timestamp", "takenAt", "taken_at_timestamp", "taken_at", "date", "data"), names(d)),
                           \(col) na_if(as.character(d[[col]]), "")), NA_character_)
  converter_data(bruto)
}

converter_data <- function(x) {
  x <- str_trim(as.character(x))
  data <- as.Date(suppressWarnings(parse_date_time(x, orders = c("Ymd HMS", "Ymd HM", "Ymd", "dmY HMS", "dmY HM", "dmY"),
                                                   quiet = TRUE, tz = "UTC")))
  # Números: segundos (ou milissegundos) desde 1970
  num <- suppressWarnings(as.numeric(x))
  epoca <- !is.na(num) & is.na(data) & num > 1e8
  if (any(epoca)) {
    seg <- ifelse(num[epoca] > 1e11, num[epoca] / 1000, num[epoca])
    data[epoca] <- as.Date(as.POSIXct(seg, origin = "1970-01-01", tz = "UTC"))
  }
  data
}

# Resumo de cada base da lista: quantas postagens entram de fato na pesquisa e por
# que alguma ficou de fora (sem data reconhecida, sem candidato, repetida em outra base)
diagnostico_bases <- function(arquivos, candidatos) {
  vistos <- character()
  map2_dfr(arquivos, candidatos, \(arquivo, candidato) {
    d <- tryCatch(ler_planilha(arquivo), error = function(e) NULL)
    if (is.null(d)) return(tibble(postagens = NA_integer_, validas = 0L, sem_data = 0L, sem_candidato = 0L, repetidas = 0L,
                                  primeira = as.Date(NA), ultima = as.Date(NA), erro = TRUE))
    datas <- ler_data_postagem(d)
    cand <- if (identical(candidato, CANDIDATO_PELA_ALT)) identificar_candidato(d$alt %||% rep(NA_character_, nrow(d))) else rep(candidato, nrow(d))
    repetida <- d$shortCode %in% vistos | duplicated(d$shortCode)
    vistos <<- c(vistos, d$shortCode)
    ok <- !is.na(datas) & !is.na(cand) & !repetida
    tibble(postagens = nrow(d), validas = sum(ok), sem_data = sum(is.na(datas)), sem_candidato = sum(is.na(cand)),
           repetidas = sum(repetida & !duplicated(d$shortCode)),
           primeira = if (any(ok)) min(datas[ok]) else as.Date(NA), ultima = if (any(ok)) max(datas[ok]) else as.Date(NA),
           erro = FALSE)
  })
}

coluna_numerica <- function(d, nome) {
  if (nome %in% names(d)) suppressWarnings(as.numeric(d[[nome]])) else rep(NA_real_, nrow(d))
}

juntar_urls_imagens <- function(dados) {
  colunas <- grep("^images/[0-9]+$", names(dados), value = TRUE)
  colunas <- colunas[order(as.integer(sub("images/", "", colunas)))]
  dados$urls_imagens <- if (length(colunas) == 0) NA_character_ else
    apply(dados[colunas], 1, \(u) paste(u[!is.na(u) & u != ""], collapse = " | "))
  for (col in c("displayUrl", "videoUrl")) if (!col %in% names(dados)) dados[[col]] <- NA_character_
  dados %>% select(-matches("^images", ignore.case = TRUE))
}

normalizar_nome <- function(x) {
  x %>% stringi::stri_trans_general("Latin-ASCII") %>% str_to_lower() %>% str_squish()
}

# Procura cada padrão de CANDIDATOS na coluna alt (primeira correspondência vence)
identificar_candidato <- function(alt) {
  resultado <- rep(NA_character_, length(alt))
  for (id in names(CANDIDATOS)) {
    achou <- is.na(resultado) &
      str_detect(coalesce(alt, ""), regex(CANDIDATOS[[id]], ignore_case = TRUE))
    resultado[achou] <- id
  }
  nome_completo(resultado)
}

# Sugere o candidato de um arquivo pelo nome do arquivo ou pela coluna alt.
# Devolve "" quando não reconhece (aí a pessoa digita).
sugerir_candidato <- function(arquivo, nome_arquivo = basename(arquivo)) {
  info <- ler_candidatos_info()
  chaves <- tibble(nome = info$nome, chave = normalizar_nome(info$id)) %>%
    bind_rows(tibble(nome = info$nome, chave = normalizar_nome(info$nome))) %>%
    filter(nchar(chave) >= 3)

  nome_arq <- normalizar_nome(nome_arquivo)
  pelo_arquivo <- chaves$nome[str_detect(nome_arq, fixed(chaves$chave))]
  if (length(unique(pelo_arquivo)) == 1) return(pelo_arquivo[1])

  alt <- tryCatch(head(ler_planilha(arquivo, nome_arquivo)$alt, 200), error = function(e) NULL)
  if (length(alt) > 0) {
    encontrados <- identificar_candidato(alt) %>% discard(is.na)
    if (length(encontrados) > 0) {
      contagem <- sort(table(encontrados), decreasing = TRUE)
      # Mais de um candidato com presença relevante: arquivo misturado
      if (length(contagem) > 1 && contagem[2] >= 0.2 * sum(contagem)) return(CANDIDATO_PELA_ALT)
      return(names(contagem)[1])
    }
  }
  ""
}

calcular_semana <- function(data) {
  n <- as.integer(floor_date(data, unit = "week") - INICIO_SEMANA_01) %/% 7 + 1
  sprintf("semana_%02d", n)
}

# Quantas postagens entram por candidato: proporção arredondada para cima
# (garante ao menos 1 postagem por candidato) ou para baixo
quantas_no_topo <- function(n, proporcao) {
  if (ARREDONDAMENTO_TOP == "baixo") floor(n * proporcao) else ceiling(n * proporcao)
}

# Critério da seleção: os X% mais curtidos, mais visualizados ou mais comentados
CRITERIOS_SELECAO <- c(likes = "curtidas", visualizacoes = "visualizadas", comentarios = "comentadas",
                       aleatorio = "sorteadas")
SEMENTE_SORTEIO <- 2026   # o sorteio é sempre o mesmo para a mesma base e o mesmo período

# Filtra o período escolhido (alguns dias, uma semana, um mês, um ano...) e mantém
# os X% de CADA candidato com mais curtidas, visualizações ou comentários nesse período.
# Postagens sem legenda também entram: imagens e vídeos são analisados.
# Só os vídeos têm visualizações: pelo critério de visualizações, as postagens sem
# esse número ficam no fim da fila.
preparar_dados <- function(dados, data_inicio, data_fim, proporcao = PROPORCAO_TOP_PADRAO,
                           criterio = "likes") {
  if (!criterio %in% names(CRITERIOS_SELECAO) || (criterio != "aleatorio" && !criterio %in% names(dados))) criterio <- "likes"
  if (criterio == "aleatorio") {
    # Amostra aleatória simples de X% das postagens de cada candidato (reproduzível)
    no_periodo <- dados %>%
      filter(!is.na(candidato), candidato != "", data >= as.Date(data_inicio), data <= as.Date(data_fim)) %>%
      mutate(semana = calcular_semana(data)) %>%
      arrange(candidato, shortCode)
    sorteio <- local({
      set.seed(SEMENTE_SORTEIO)
      no_periodo %>% mutate(.ordem = runif(n()))
    })
    return(sorteio %>% group_by(candidato) %>% arrange(.ordem, .by_group = TRUE) %>%
             filter(row_number() <= quantas_no_topo(n(), proporcao)) %>% ungroup() %>%
             select(-.ordem) %>% arrange(candidato, data))
  }

  dados %>%
    filter(
      !is.na(candidato), candidato != "",
      data >= as.Date(data_inicio),
      data <= as.Date(data_fim)
    ) %>%
    mutate(semana = calcular_semana(data)) %>%
    group_by(candidato) %>%
    arrange(desc(coalesce(as.numeric(.data[[criterio]]), -Inf)), .by_group = TRUE) %>%
    filter(row_number() <= quantas_no_topo(n(), proporcao)) %>%
    ungroup() %>%
    arrange(candidato, data)
}

# Resumo para conferência: postagens e selecionadas por candidato no período
resumo_selecao <- function(dados, selecionados, data_inicio, data_fim) {
  dados %>%
    filter(!is.na(candidato), candidato != "",
           data >= as.Date(data_inicio), data <= as.Date(data_fim)) %>%
    group_by(candidato) %>%
    summarise(postagens = n(), primeira = min(data), ultima = max(data), .groups = "drop") %>%
    left_join(count(selecionados, candidato, name = "selecionadas"), by = "candidato") %>%
    mutate(selecionadas = coalesce(selecionadas, 0L))
}

# ---------------------------------------------------------
# 2. Chamada à IA (OpenRouter)
# ---------------------------------------------------------

# A chave pode ficar salva na pasta do projeto (config/chave_openrouter.txt, pelo app)
# ou no .Renviron do computador. "Apagar chave" remove dos dois lugares,
# para a pasta poder ser compartilhada sem a chave.
ARQUIVO_CHAVE <- "config/chave_openrouter.txt"
arquivo_renviron <- function() Sys.getenv("R_ENVIRON_USER", path.expand("~/.Renviron"))

carregar_chave <- function() {
  if (file.exists(ARQUIVO_CHAVE)) {
    chave <- str_trim(paste(readLines(ARQUIVO_CHAVE, warn = FALSE), collapse = ""))
    if (nzchar(chave)) Sys.setenv(OPENROUTER_API_KEY = chave)
  }
  invisible(Sys.getenv("OPENROUTER_API_KEY"))
}

salvar_chave <- function(chave) {
  chave <- str_trim(chave)
  stopifnot(nzchar(chave))
  dir.create(dirname(ARQUIVO_CHAVE), showWarnings = FALSE)
  writeLines(chave, ARQUIVO_CHAVE)
  Sys.setenv(OPENROUTER_API_KEY = chave)
}

# Onde a chave atual está guardada: "projeto", "renviron", "sessao" ou "" (nenhuma)
origem_chave <- function() {
  if (Sys.getenv("OPENROUTER_API_KEY") == "") return("")
  if (file.exists(ARQUIVO_CHAVE)) return("projeto")
  ren <- arquivo_renviron()
  if (file.exists(ren) && any(grepl("^\\s*OPENROUTER_API_KEY\\s*=", readLines(ren, warn = FALSE)))) return("renviron")
  "sessao"
}

apagar_chave <- function() {
  if (file.exists(ARQUIVO_CHAVE)) file.remove(ARQUIVO_CHAVE)
  ren <- arquivo_renviron()
  if (file.exists(ren)) {
    linhas <- readLines(ren, warn = FALSE)
    manter <- !grepl("^\\s*OPENROUTER_API_KEY\\s*=", linhas)
    if (!all(manter)) writeLines(linhas[manter], ren)
  }
  Sys.unsetenv("OPENROUTER_API_KEY")
}

# "sk-or-v1-...abcd" -> "••••abcd" (para mostrar sem revelar a chave)
chave_mascarada <- function() {
  k <- Sys.getenv("OPENROUTER_API_KEY")
  if (k == "") "" else paste0("••••", substr(k, nchar(k) - 3, nchar(k)))
}

# "conteudo" pode ser um texto ou uma lista de partes (texto, imagem, áudio)
chamar_ia <- function(conteudo, modelo, timeout = 300) {

  chave <- Sys.getenv("OPENROUTER_API_KEY")
  if (chave == "") {
    stop("Chave do OpenRouter não encontrada. Informe a chave na aba 1 (Categorização), ",
         "no quadro \"Chave da IA\".")
  }

  resposta <- request("https://openrouter.ai/api/v1/chat/completions") |>
    req_headers(Authorization = paste("Bearer", chave)) |>
    req_body_json(list(
      model = modelo,
      messages = list(list(role = "user", content = conteudo))
    )) |>
    req_timeout(timeout) |>
    # Erros temporários (limite de uso, servidor fora) são repetidos com espera crescente
    repetir_requisicao() |>
    # Mostra o motivo que o OpenRouter devolve (ex.: modelo inexistente, sem crédito)
    req_error(body = \(resp) explicar_erro_openrouter(resp, modelo)) |>
    req_perform()

  conteudo <- resp_body_json(resposta)$choices[[1]]$message$content
  if (is.null(conteudo)) "" else trimws(conteudo)
}

# Erros temporários (limite de uso, servidor fora) e, nas versões do httr2 que
# permitem, tempo esgotado ou conexão caída são repetidos com espera crescente
repetir_requisicao <- function(req) {
  args <- list(req, max_tries = 3,
               is_transient = \(resp) resp_status(resp) %in% c(408, 429, 500, 502, 503, 504),
               backoff = \(tentativa) min(60, 5 * 2^(tentativa - 1)))
  if ("retry_on_failure" %in% names(formals(req_retry))) args$retry_on_failure <- TRUE
  do.call(req_retry, args)
}

explicar_erro_openrouter <- function(resp, modelo) {
  msg <- tryCatch(resp_body_json(resp)$error$message, error = function(e) NULL) %||% ""
  dica <- switch(as.character(resp_status(resp)),
    "404" = sprintf(paste0("O modelo \"%s\" não está disponível no OpenRouter ou não aceita este tipo de conteúdo ",
                           "(imagens ou áudio). Troque o modelo no painel \"Modelos de IA\" da aba 1."), modelo),
    "401" = "A chave do OpenRouter não foi aceita. Confira a chave no painel \"Chave da IA\".",
    "402" = "Sem crédito no OpenRouter. Acrescente crédito em openrouter.ai/settings/credits.",
    NULL)
  c(if (nzchar(msg)) paste("OpenRouter:", msg), dica)
}

# ---------------------------------------------------------
# Conferir os modelos antes de categorizar: a lista de modelos do OpenRouter é
# pública. Confere se cada modelo existe e aceita o que vai receber.
# ---------------------------------------------------------
.cache_modelos <- new.env(parent = emptyenv())

modelos_openrouter <- function() {
  if (!is.null(.cache_modelos$lista) && difftime(Sys.time(), .cache_modelos$quando, units = "mins") < 30) {
    return(.cache_modelos$lista)
  }
  lista <- tryCatch({
    d <- request("https://openrouter.ai/api/v1/models") |> req_timeout(20) |> req_perform() |> resp_body_json()
    map_dfr(d$data, \(m) tibble(id = m$id, nome = m$name %||% m$id,
                                entrada = paste(unlist(m$architecture$input_modalities %||% list("text")), collapse = ",")))
  }, error = function(e) NULL)
  if (!is.null(lista)) { .cache_modelos$lista <- lista; .cache_modelos$quando <- Sys.time() }
  lista
}

# modelos: vetor nomeado (ex.: c(texto = "...", imagem = "...", transcricao = "..."))
# Devolve uma tabela com os problemas (vazia se está tudo certo; NULL se não deu para conferir)
conferir_modelos <- function(modelos) {
  lista <- modelos_openrouter()
  if (is.null(lista)) return(NULL)
  precisa <- c(texto = "text", imagem = "image", transcricao = "audio", comentarios = "text")
  map_dfr(names(modelos), \(uso) {
    id <- str_trim(modelos[[uso]] %||% "")
    m <- lista[lista$id == id, ]
    problema <- if (!nzchar(id)) "nenhum modelo informado"
      else if (nrow(m) == 0) "não existe (mais) no OpenRouter"
      else if (!str_detect(m$entrada[1], precisa[[uso]] %||% "text")) sprintf("não aceita %s",
               c(text = "texto", image = "imagens", audio = "áudio")[[precisa[[uso]]]])
      else NA_character_
    tibble(uso = uso, modelo = id, problema = problema)
  }) %>% filter(!is.na(problema))
}

# Sugestões de modelos que aceitam o tipo de conteúdo (os mais conhecidos primeiro)
sugerir_modelos <- function(tipo = "text", n = 4) {
  lista <- modelos_openrouter()
  if (is.null(lista)) return(character())
  ok <- lista %>% filter(str_detect(entrada, tipo), !str_detect(id, ":free$|preview|beta"))
  preferidos <- "^(openai/gpt|google/gemini|anthropic/claude|meta-llama/llama|mistralai/mistral)"
  c(ok$id[str_detect(ok$id, preferidos)], ok$id[!str_detect(ok$id, preferidos)]) %>% head(n)
}

ler_texto <- function(arquivo) {
  paste(readLines(arquivo, encoding = "UTF-8", warn = FALSE), collapse = "\n")
}

# Prompt de uma fonte ("legenda", "imagem" ou "transcricao")
montar_prompt <- function(fonte, texto = "") {
  ler_texto(PROMPTS[[fonte]]) %>%
    sub("{definicoes}", ler_texto(PROMPTS$definicoes), x = ., fixed = TRUE) %>%
    sub("{instrucao}", ler_texto(PROMPTS$instrucao), x = ., fixed = TRUE) %>%
    sub("{texto}", texto, x = ., fixed = TRUE)
}

vazio_rotulos <- function() set_names(rep(NA_integer_, length(CHAVES)), CHAVES)

# Converte a resposta da IA ({"prog_pautas": 0, ...}) num vetor 0/1 com as 10 chaves.
# Resposta fora do formato -> NA (é pedida de novo)
ler_rotulos <- function(resposta) {
  json <- str_extract(resposta %||% "", "\\{[\\s\\S]*\\}")
  if (is.na(json)) return(vazio_rotulos())
  lista <- tryCatch(fromJSON(json), error = function(e) NULL)
  if (is.null(lista)) return(vazio_rotulos())
  names(lista) <- normalizar_nome(names(lista))
  valores <- map_int(CHAVES, \(k) {
    v <- suppressWarnings(as.integer(lista[[k]] %||% NA))
    if (length(v) == 1 && v %in% c(0L, 1L)) v else NA_integer_
  })
  if (anyNA(valores)) vazio_rotulos() else set_names(valores, CHAVES)
}

# Pede a classificação até obter uma resposta válida (até 3 vezes)
classificar_conteudo <- function(conteudo, modelo, timeout = 300) {
  for (tentativa in 1:3) {
    rotulos <- ler_rotulos(chamar_ia(conteudo, modelo, timeout = timeout))
    if (!anyNA(rotulos)) return(rotulos)
    Sys.sleep(2)
  }
  vazio_rotulos()
}

texto_vazio <- function(texto) {
  is.na(texto) || trimws(texto) == "" || texto %in% c("[SEM ÁUDIO]", "[SEM FALA]")
}

classificar_legenda <- function(legenda, modelo) {
  if (texto_vazio(legenda)) return(vazio_rotulos())
  classificar_conteudo(montar_prompt("legenda", legenda), modelo)
}

classificar_transcricao <- function(transcricao, modelo) {
  if (texto_vazio(transcricao)) return(vazio_rotulos())
  classificar_conteudo(montar_prompt("transcricao", transcricao), modelo)
}

imagem_data_uri <- function(arquivo) {
  paste0("data:image/jpeg;base64,",
         base64_enc(readBin(arquivo, "raw", file.info(arquivo)$size)) %>% str_remove_all("\n"))
}

# Todas as imagens da postagem; carrosséis grandes vão em lotes e o resultado
# é combinado (a subcategoria vale 1 se aparecer em qualquer lote)
classificar_imagens <- function(shortCode, modelo) {
  arquivos <- arquivos_imagens(shortCode)
  if (length(arquivos) == 0) return(vazio_rotulos())
  lotes <- split(arquivos, ceiling(seq_along(arquivos) / MAX_IMAGENS_POR_REQUISICAO))
  resultados <- map(lotes, \(lote) {
    partes <- c(
      list(list(type = "text", text = montar_prompt("imagem"))),
      map(lote, \(a) list(type = "image_url", image_url = list(url = imagem_data_uri(a))))
    )
    classificar_conteudo(partes, modelo, timeout = 600)
  })
  m <- do.call(rbind, resultados)
  if (anyNA(m)) return(vazio_rotulos())
  set_names(as.integer(apply(m, 2, max)), CHAVES)
}

# ---------------------------------------------------------
# 3. Imagens, vídeos, áudios e comentários: uma pasta por candidato
#    midia/<Candidato>/imagens/AAAA-MM-DD_SHORTCODE.jpg (carrossel: _1, _2, ...)
#    midia/<Candidato>/videos/AAAA-MM-DD_SHORTCODE.mp4
#    midia/<Candidato>/audios/AAAA-MM-DD_SHORTCODE.mp3
#    midia/<Candidato>/comentarios/AAAA-MM-DD_SHORTCODE.csv
#  O candidato e a data de cada postagem vêm de um índice preenchido sempre que
#  as postagens são lidas (registrar_postagens). Arquivos baixados por versões
#  antigas (midia/postagens/SHORTCODE.jpg etc.) continuam sendo encontrados.
# ---------------------------------------------------------

.indice_midia <- new.env(parent = emptyenv())

registrar_postagens <- function(d) {
  if (is.null(d) || !nrow(d) || !all(c("shortCode", "candidato", "data") %in% names(d))) return(invisible(d))
  ok <- !is.na(d$shortCode) & nzchar(d$shortCode)
  for (i in which(ok)) {
    assign(d$shortCode[i], list(candidato = as.character(d$candidato[i]),
                                data = as.character(as.Date(substr(as.character(d$data[i]), 1, 10)))),
           envir = .indice_midia)
  }
  invisible(d)
}

local_midia <- function(shortCode) {
  if (exists(shortCode, envir = .indice_midia, inherits = FALSE)) get(shortCode, envir = .indice_midia) else NULL
}

# Pasta e prefixo dos arquivos de uma postagem (NULL se o candidato não é conhecido)
destino_midia <- function(shortCode, tipo) {
  l <- local_midia(shortCode)
  if (is.null(l)) return(NULL)
  prefixo <- if (!is.na(l$data)) paste0(l$data, "_", shortCode) else shortCode
  list(pasta = file.path(PASTA_MIDIA, pasta_candidato(l$candidato), tipo), prefixo = prefixo)
}

caminho_midia <- function(shortCode, tipo, extensao, legado) {
  d <- destino_midia(shortCode, tipo)
  novo <- if (!is.null(d)) file.path(d$pasta, paste0(d$prefixo, extensao)) else NA_character_
  antigo <- file.path(legado, paste0(shortCode, extensao))
  if (!is.na(novo) && file.exists(novo)) return(novo)
  if (file.exists(antigo)) return(antigo)
  if (!is.na(novo)) novo else antigo   # onde gravar
}

criar_pastas_midia <- function() {
  dir.create(PASTA_MIDIA, showWarnings = FALSE, recursive = TRUE)
}

arquivos_imagens <- function(shortCode) {
  d <- destino_midia(shortCode, "imagens")
  achados <- character()
  if (!is.null(d) && dir.exists(d$pasta)) {
    achados <- list.files(d$pasta, full.names = TRUE, pattern = paste0("^", str_escape(d$prefixo), "(_[0-9]+)?\\.jpg$"))
  }
  if (!length(achados) && dir.exists(PASTA_IMAGENS)) {
    achados <- list.files(PASTA_IMAGENS, full.names = TRUE, pattern = paste0("^", str_escape(shortCode), "(_[0-9]+)?\\.jpg$"))
  }
  ordem <- suppressWarnings(as.integer(str_match(achados, "_([0-9]+)\\.jpg$")[, 2]))
  achados[order(coalesce(ordem, 0L))]
}

arquivo_video <- function(shortCode) {
  v <- caminho_midia(shortCode, "videos", ".mp4", PASTA_VIDEOS)
  if (file.exists(v)) v else NA_character_
}

arquivo_audio <- function(shortCode) caminho_midia(shortCode, "audios", ".mp3", PASTA_AUDIOS)

baixar_arquivo <- function(url, destino) {
  if (file.exists(destino) && file.size(destino) > 0) return("já existia")
  if (is.na(url) || url == "") return("sem url")
  status <- tryCatch({
    request(url) |>
      req_user_agent("Mozilla/5.0") |>
      req_timeout(120) |>
      req_retry(max_tries = 3) |>
      req_perform(path = destino)
    "ok"
  }, error = function(e) {
    if (file.exists(destino)) file.remove(destino)
    paste("erro:", conditionMessage(e))
  })
  Sys.sleep(runif(1, min = 0.5, max = 1.5))
  status
}

# Baixa imagens e vídeo de uma postagem; devolve o registro dos downloads
baixar_midia <- function(post) {
  criar_pastas_midia()
  sc <- post$shortCode
  tipo <- post$formato %||% ""

  if (tipo == "Sidecar") {
    urls <- str_split_1(coalesce(post$urls_imagens, ""), fixed(" | "))
    urls <- urls[urls != ""]
    if (length(urls) == 0) urls <- post$displayUrl
  } else if (tipo == "Image" || (tipo == "Video" && BAIXAR_CAPAS_VIDEOS)) {
    urls <- post$displayUrl
  } else {
    urls <- character(0)
  }
  urls <- urls[!is.na(urls) & urls != ""]
  registrar_postagens(post)
  di <- destino_midia(sc, "imagens") %||% list(pasta = PASTA_IMAGENS, prefixo = sc)
  dir.create(di$pasta, recursive = TRUE, showWarnings = FALSE)
  nomes <- if (length(urls) == 1) paste0(di$prefixo, ".jpg") else paste0(di$prefixo, "_", seq_along(urls), ".jpg")

  registro <- map2(urls, nomes, \(u, nome) {
    destino <- file.path(di$pasta, nome)
    tibble(shortCode = sc, arquivo = destino, status = baixar_arquivo(u, destino))
  })
  if (tipo == "Video") {
    destino <- caminho_midia(sc, "videos", ".mp4", PASTA_VIDEOS)
    dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
    registro <- c(registro, list(tibble(shortCode = sc, arquivo = destino,
                                        status = baixar_arquivo(post$videoUrl, destino))))
  }
  log <- bind_rows(registro, tibble(shortCode = character(), arquivo = character(), status = character()))
  if (nrow(log) > 0) {
    arquivo_log <- file.path(PASTA_MIDIA, "log_downloads.csv")
    write_csv(log %>% mutate(quando = format(Sys.time())), arquivo_log, append = file.exists(arquivo_log))
  }
  log
}

# Baixa imagens, vídeos e o áudio dos vídeos de todas as postagens, sem IA
# (o áudio só é extraído se houver o pacote av ou o ffmpeg)
baixar_midia_base <- function(dados, progresso = NULL) {
  total <- nrow(dados)
  res <- map_dfr(seq_len(total), \(i) {
    post <- dados[i, ]
    if (is.function(progresso)) progresso(i, total, "baixando imagens e vídeo")
    log <- tryCatch(baixar_midia(post), error = function(e) tibble(status = paste("erro:", conditionMessage(e))))
    sc <- post$shortCode
    video <- arquivo_video(sc)
    audio <- if (!is.na(video) && pode_extrair_audio()) {
      if (is.function(progresso)) progresso(i, total, "extraindo o áudio")
      destino <- arquivo_audio(sc)
      dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
      tryCatch(file.exists(destino) || extrair_audio(video, destino), error = function(e) FALSE)
    } else FALSE
    status <- log$status %||% character()
    tibble(shortCode = sc, imagens = length(arquivos_imagens(sc)), video = !is.na(video), audio = isTRUE(audio),
           erros = sum(str_detect(status, "^erro")),
           # 403/410: link expirado (o Instagram só libera a mídia por ~24 h depois da coleta)
           negados = sum(str_detect(status, "^erro.*\\b(403|410)\\b")))
  })
  res
}

# Postagens que ainda não têm nenhuma mídia baixada (imagens ou vídeo)
sem_midia <- function(dados) {
  dados %>% filter(map_lgl(shortCode, \(s) length(arquivos_imagens(s)) == 0 && is.na(arquivo_video(s))))
}

# O que ainda falta baixar: postagens sem imagens nem vídeo, vídeos que não vieram
# e vídeos ainda sem o áudio extraído. O que já foi baixado não é baixado de novo.
falta_midia <- function(dados) {
  audio_ok <- pode_extrair_audio()
  dados %>% filter(map2_lgl(shortCode, formato %||% rep("", n()), \(s, tipo) {
    sem_imagem <- length(arquivos_imagens(s)) == 0
    video <- arquivo_video(s)
    if (identical(tipo, "Video")) is.na(video) || (audio_ok && !file.exists(arquivo_audio(s)))
    else sem_imagem && is.na(video)
  }))
}

# Os links de mídia do Instagram trazem a data em que expiram (parâmetro "oe",
# em hexadecimal). Devolve, para cada postagem, quando o primeiro link expira
# (NA quando o link não traz a data).
expiracao_link <- function(urls) {
  hex <- str_match(coalesce(urls, ""), "[?&]oe=([0-9A-Fa-f]{6,10})")[, 2]
  as.POSIXct(suppressWarnings(as.numeric(strtoi(hex, 16L))), origin = "1970-01-01", tz = "UTC")
}

expiracao_midia <- function(dados) {
  primeira_imagem <- str_extract(coalesce(dados$urls_imagens %||% NA_character_, ""), "^[^ |]+")
  cand <- cbind(as.numeric(expiracao_link(dados$displayUrl %||% NA_character_)),
                as.numeric(expiracao_link(dados$videoUrl %||% NA_character_)),
                as.numeric(expiracao_link(primeira_imagem)))
  menor <- suppressWarnings(apply(cand, 1, \(x) if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE)))
  as.POSIXct(menor, origin = "1970-01-01", tz = "UTC")
}

# Extrai o áudio do vídeo (pacote av) e pede a transcrição ao modelo de áudio
# Extração do áudio dos vídeos: pelo pacote av ou, se ele não estiver
# instalado (ex.: programa no Mac com chip Apple), pelo programa ffmpeg
programa_ffmpeg <- function() {
  f <- Sys.which("ffmpeg")
  if (nzchar(f)) unname(f) else NA_character_
}

pode_extrair_audio <- function() requireNamespace("av", quietly = TRUE) || !is.na(programa_ffmpeg())

# Devolve TRUE se gravou o áudio e FALSE se o vídeo não tem som
extrair_audio <- function(video, audio) {
  if (requireNamespace("av", quietly = TRUE)) {
    info <- tryCatch(av::av_media_info(video), error = function(e) NULL)
    if (is.null(info) || is.null(info$audio) || NROW(info$audio) == 0) return(FALSE)
    av::av_audio_convert(video, audio, channels = 1, sample_rate = 16000,
                         bit_rate = 48000, verbose = FALSE)
    return(TRUE)
  }
  ffmpeg <- programa_ffmpeg()
  if (is.na(ffmpeg)) {
    stop("Para transcrever vídeos, instale o pacote av: install.packages(\"av\")")
  }
  saida <- suppressWarnings(system2(ffmpeg, c("-hide_banner", "-y", "-i", shQuote(video), "-vn", "-ac", "1",
                                              "-ar", "16000", "-b:a", "48k", shQuote(audio)),
                                    stdout = TRUE, stderr = TRUE))
  if (file.exists(audio) && file.info(audio)$size > 0) return(TRUE)
  if (any(grepl("does not contain any stream|matches no streams", saida))) return(FALSE)
  stop("Não foi possível extrair o áudio do vídeo: ", paste(tail(saida, 3), collapse = " "))
}

transcrever_video <- function(shortCode, modelo = MODELO_TRANSCRICAO) {
  video <- arquivo_video(shortCode)
  if (is.na(video)) return(NA_character_)

  audio <- arquivo_audio(shortCode)
  dir.create(dirname(audio), recursive = TRUE, showWarnings = FALSE)
  if (!file.exists(audio) && !extrair_audio(video, audio)) return("[SEM ÁUDIO]")
  conteudo <- list(
    list(type = "text", text = ler_texto(PROMPTS$transcrever)),
    list(type = "input_audio", input_audio = list(
      data = base64_enc(readBin(audio, "raw", file.info(audio)$size)) %>% str_remove_all("\n"),
      format = "mp3"
    ))
  )
  texto <- chamar_ia(conteudo, modelo, timeout = 600)
  if (texto == "") NA_character_ else texto
}

# ---------------------------------------------------------
# 4. Classificar a base inteira (com cache para retomar)
# ---------------------------------------------------------

colunas_fonte <- function(fonte) paste0("ia_", fonte, "_", CHAVES)
COLUNAS_IA <- unlist(map(names(FONTES), colunas_fonte))

ler_cache <- function() {
  if (!file.exists(ARQUIVO_CACHE)) return(tibble(shortCode = character()))
  read_csv(ARQUIVO_CACHE, col_types = cols(.default = col_character()), show_col_types = FALSE) %>%
    group_by(shortCode) %>% slice_tail(n = 1) %>% ungroup() %>%
    mutate(across(any_of(COLUNAS_IA), as.integer))
}

salvar_no_cache <- function(linha) {
  dir.create(dirname(ARQUIVO_CACHE), showWarnings = FALSE, recursive = TRUE)
  linha <- linha %>% mutate(across(everything(), as.character), quando = format(Sys.time()))
  if (file.exists(ARQUIVO_CACHE)) {
    # mantém as colunas na mesma ordem do arquivo
    cab <- names(read_csv(ARQUIVO_CACHE, n_max = 0, show_col_types = FALSE))
    for (col in setdiff(cab, names(linha))) linha[[col]] <- NA_character_
    write_csv(linha[cab], ARQUIVO_CACHE, append = TRUE, na = "")
  } else {
    write_csv(linha, ARQUIVO_CACHE, na = "")
  }
}

# Sugestão combinada da IA: subcategorias marcadas por pelo menos metade
# das fontes disponíveis (legenda, imagem, transcrição)
sugestao_combinada <- function(dados) {
  for (k in CHAVES) {
    m <- as.matrix(dados[paste0("ia_", names(FONTES), "_", k)])
    n <- rowSums(!is.na(m))
    soma <- rowSums(m, na.rm = TRUE)
    dados[[paste0("ia_sugestao_", k)]] <- ifelse(n == 0, NA_integer_, as.integer(soma / n >= 0.5))
  }
  dados
}

# Fontes que ainda faltam classificar numa postagem (as que ela tem e ainda não foram feitas)
fontes_pendentes <- function(post, cache_linha, fontes) {
  transcricao <- if (nrow(cache_linha) > 0) cache_linha$transcricao %||% NA_character_ else NA_character_
  sem_fala <- !is.na(transcricao) && transcricao %in% c("[SEM ÁUDIO]", "[SEM FALA]")
  esperadas <- c(
    legenda = !texto_vazio(post$caption),
    imagem = length(arquivos_imagens(post$shortCode)) > 0,
    transcricao = !is.na(arquivo_video(post$shortCode)) || !texto_vazio(transcricao)
  )
  feitas <- map_lgl(names(FONTES), \(f) {
    cols <- colunas_fonte(f)
    nrow(cache_linha) > 0 && all(cols %in% names(cache_linha)) && !anyNA(unlist(cache_linha[cols]))
  }) %>% set_names(names(FONTES))
  feitas["transcricao"] <- feitas["transcricao"] || sem_fala
  intersect(fontes, names(FONTES)[esperadas & !feitas])
}

# modelos: list(texto = , imagem = , transcricao = )
# fontes: quais fontes analisar (por padrão as três)
# progresso: função opcional chamada a cada passo, progresso(i, total, mensagem)
classificar_base <- function(dados, modelos = list(texto = MODELO_PADRAO, imagem = MODELO_PADRAO,
                                                   transcricao = MODELO_TRANSCRICAO),
                             fontes = names(FONTES), baixar = TRUE, progresso = NULL) {
  cache <- ler_cache()
  total <- nrow(dados)
  falhas <- character()
  falhas_seguidas <- 0L
  avisar <- function(i, msg) if (is.function(progresso)) progresso(i, total, msg)
  linhas <- vector("list", total)

  for (i in seq_len(total)) {
    post <- dados[i, ]
    sc <- post$shortCode
    anterior <- cache %>% filter(shortCode == sc)

    pendentes <- fontes_pendentes(post, anterior, fontes)
    linha <- if (nrow(anterior) > 0) anterior else tibble(shortCode = sc)
    for (col in c("transcricao", COLUNAS_IA)) if (!col %in% names(linha)) linha[[col]] <- NA

    if (length(pendentes) == 0) {
      avisar(i, "já classificada (cache)")
    } else tryCatch({
      if (baixar && any(c("imagem", "transcricao") %in% fontes)) {
        avisar(i, "baixando imagens e vídeo")
        baixar_midia(post)
        pendentes <- fontes_pendentes(post, anterior, fontes)
      }
      if ("transcricao" %in% pendentes && is.na(linha$transcricao) && !is.na(arquivo_video(sc))) {
        avisar(i, "transcrevendo o vídeo")
        linha$transcricao <- transcrever_video(sc, modelos$transcricao)
      }
      if ("legenda" %in% pendentes) {
        avisar(i, "classificando a legenda")
        linha[colunas_fonte("legenda")] <- as.list(classificar_legenda(post$caption, modelos$texto))
      }
      if ("imagem" %in% pendentes) {
        avisar(i, "classificando as imagens")
        linha[colunas_fonte("imagem")] <- as.list(classificar_imagens(sc, modelos$imagem))
      }
      if ("transcricao" %in% pendentes) {
        avisar(i, "classificando a transcrição")
        linha[colunas_fonte("transcricao")] <- as.list(classificar_transcricao(linha$transcricao, modelos$texto))
      }
      salvar_no_cache(linha %>% select(shortCode, transcricao, all_of(COLUNAS_IA)))
      falhas_seguidas <- 0L
    }, error = function(e) {
      # Chave, crédito ou modelo errado valem para todas as postagens: para tudo
      if (erro_fatal_ia(e)) stop(e)
      # Tempo esgotado, servidor fora etc.: guarda o que deu certo, pula esta e segue
      salvar_no_cache(linha %>% select(shortCode, transcricao, all_of(COLUNAS_IA)))
      falhas <<- c(falhas, sc)
      falhas_seguidas <<- falhas_seguidas + 1L
      avisar(i, "o OpenRouter não respondeu; segue para a próxima")
      if (falhas_seguidas >= 5) {
        stop("O OpenRouter não respondeu para 5 postagens seguidas (internet ou serviço instável). ",
             "O que já foi feito está salvo; tente de novo daqui a pouco. Último erro: ", conditionMessage(e), call. = FALSE)
      }
    })
    linhas[[i]] <- linha %>% select(shortCode, transcricao, all_of(COLUNAS_IA)) %>%
      mutate(transcricao = as.character(transcricao), across(all_of(COLUNAS_IA), as.integer))
  }

  resultado <- bind_rows(linhas)
  saida <- dados %>%
    select(-any_of(c("transcricao", COLUNAS_IA))) %>%
    left_join(resultado, by = "shortCode") %>%
    mutate(
      n_imagens = map_int(shortCode, \(s) length(arquivos_imagens(s))),
      tem_video = map_lgl(shortCode, \(s) !is.na(arquivo_video(s))),
      data = as.character(data)
    ) %>%
    sugestao_combinada() %>%
    select(any_of(COLUNAS_SAIDA), any_of(c("videoUrl", "displayUrl", "urls_imagens", "n_imagens", "tem_video")),
           starts_with("ia_"))
  attr(saida, "falhas") <- falhas   # postagens que ficaram para a próxima vez
  saida
}

# Erros que valem para todas as postagens (não adianta seguir): chave recusada,
# sem crédito, modelo inexistente ou sem chave
erro_fatal_ia <- function(e) {
  inherits(e, c("httr2_http_401", "httr2_http_402", "httr2_http_403", "httr2_http_404")) ||
    grepl("Chave do OpenRouter não encontrada", conditionMessage(e), fixed = TRUE)
}

# ---------------------------------------------------------
# 5. Tudo de uma vez, sem a interface (uso no console)
# ---------------------------------------------------------
# Exemplo:
#   source("R/carregar.R")
#   rodar_categorizacao(c("dados/lula.xlsx", "dados/cury.xlsx"), c("Lula", "Augusto Cury"),
#                       "2026-09-27", "2026-10-03")

rodar_categorizacao <- function(arquivos, candidatos, data_inicio, data_fim,
                                proporcao = PROPORCAO_TOP_PADRAO, modelo = MODELO_PADRAO, criterio = "likes") {

  dados <- ler_base(arquivos, candidatos) %>%
    preparar_dados(data_inicio, data_fim, proporcao, criterio)

  message(nrow(dados), " postagens para classificar.")

  classificados <- classificar_base(
    dados, list(texto = modelo, imagem = modelo, transcricao = MODELO_TRANSCRICAO),
    progresso = \(i, n, msg) message(sprintf("[%d/%d] %s", i, n, msg))
  )

  pasta <- criar_rodada(classificados, data_inicio, data_fim, proporcao, modelo, criterio)
  salvar_comentarios(comentarios_da_planilha(dados))   # versão demo dos comentários
  message("Pronto! Rodada salva em ", pasta)
  invisible(pasta)
}
