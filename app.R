# =========================================================
# RADAR — monitoramento de postagens no Instagram
#   1 · Categorização    arquivos .xlsx -> postagens classificadas pela IA
#   2 · Validação        conferência humana (aqui no app ou pela Planilha Google)
#   3 · Relatório        um relatório só, com os botões Semana, Mês, Ano e Tudo
#
# Para abrir: no RStudio, abra este arquivo e clique em "Run App"
# =========================================================

library(shiny)
library(bslib)
library(DT)

PASTA_APP <- normalizePath(Sys.getenv("RADAR_APP", getwd()))
source(file.path(PASTA_APP, "R/carregar.R"), encoding = "UTF-8")
usar_pasta_dados()   # programa instalado: dados na pasta do usuário
abrir_ultimo_projeto()   # e volta ao último projeto aberto

options(shiny.maxRequestSize = 2000 * 1024^2)   # bases em JSON podem ser grandes (até ~2 GB)

`%|%` <- function(a, b) if (length(a) == 0 || is.na(a[1]) || identical(a[1], "")) b else a

# Imagens e vídeos baixados ficam acessíveis no app em "midia/..."
criar_pastas_midia()

# Chaves do OpenRouter e do Apify salvas no projeto (se houver)
carregar_chave()
carregar_chave_apify()

indicador_ocupado <- div(class = "indicador-ocupado", role = "status", span(class = "giro"),
                         "Processando… pode levar alguns minutos")

estilos <- tags$head(
  tags$script(src = "https://www.instagram.com/embed.js", async = NA),
  tags$script(HTML("
    // Escolher pasta: no programa instalado abre a janela do sistema
    function escolherPasta(campo, titulo) {
      if (!(window.radar && window.radar.escolherPasta)) {
        alert('Digite o caminho da pasta no campo ao lado.');
        return;
      }
      window.radar.escolherPasta(titulo).then(function(pasta) {
        if (!pasta) return;
        var el = document.getElementById(campo);
        el.value = pasta;
        el.dispatchEvent(new Event('change', { bubbles: true }));
        Shiny.setInputValue(campo, pasta, { priority: 'event' });
      });
    }
    // Limpa os campos de arquivo depois de adicionar uma base
    Shiny.addCustomMessageHandler('limpar_arquivos', function(msg) {
      msg.ids.forEach(function(id) {
        var el = document.getElementById(id);
        if (!el) return;
        el.value = '';
        var grupo = el.closest('.form-group');
        if (!grupo) return;
        var texto = grupo.querySelector('input[type=text]');
        if (texto) texto.value = '';
        var barra = grupo.querySelector('.progress');
        if (barra) barra.style.visibility = 'hidden';
      });
    });
    Shiny.addCustomMessageHandler('instagram', function(msg) {
      setTimeout(function() { if (window.instgrm) window.instgrm.Embeds.process(); }, 300);
    });
    // Tabela de validação: envia ao servidor as subcategorias ligadas
    function enviarFinal() {
      var tab = document.getElementById('tabela-validacao');
      if (!tab) return;
      var marcadas = Array.from(tab.querySelectorAll('input.final:checked')).map(function(x) { return x.value; });
      var cont = document.getElementById('contador-final');
      if (cont) { cont.textContent = marcadas.length + (marcadas.length === 1 ? ' selecionada' : ' selecionadas'); }
      tab.querySelectorAll('tr[data-chave]').forEach(function(tr) { tr.classList.toggle('escolhida', tr.querySelector('input.final').checked); });
      Shiny.setInputValue('v_final', { sc: tab.dataset.sc, chaves: marcadas }, { priority: 'event' });
    }
    $(document).on('change', '#tabela-validacao input.final', enviarFinal);
    $(document).on('click', '#v_nenhuma', function() {
      document.querySelectorAll('#tabela-validacao input.final').forEach(function(x) { x.checked = false; }); enviarFinal();
    });
    $(document).on('click', '#v_sugestao', function() {
      document.querySelectorAll('#tabela-validacao input.final').forEach(function(x) { x.checked = x.dataset.sugestao === '1'; }); enviarFinal();
    });
    // Miniaturas do carrossel
    $(document).on('click', '.miniatura', function() {
      document.getElementById('imagem-grande').src = this.src;
      document.querySelectorAll('.miniatura').forEach(function(m) { m.classList.remove('ativa'); });
      this.classList.add('ativa');
    });
    // Ao mostrar uma nova postagem, já calcula o contador e envia a seleção inicial
    $(document).on('shiny:value', function(e) { if (e.name === 'cartao_validacao') setTimeout(enviarFinal, 150); });
    // Se a sessão cair, mostra uma caixa com o botão de recarregar (em vez de só a tela cinza)
    $(document).on('shiny:disconnected', function() {
      if (document.getElementById('aviso-desconectado')) return;
      var caixa = document.createElement('div');
      caixa.id = 'aviso-desconectado';
      caixa.innerHTML = '<div><b>O programa encontrou um erro e precisou parar esta tela.</b>' +
        '<p>Seus dados estão salvos. Clique em Recarregar para continuar de onde parou. ' +
        'Se o erro voltar, envie o arquivo do menu Ajuda → Registro do programa.</p>' +
        '<button type=\"button\" class=\"btn btn-primary\" onclick=\"location.reload()\">Recarregar</button></div>';
      document.body.appendChild(caixa);
    });
    // Validação dos comentários: envia a valência escolhida em cada comentário da amostra
    function enviarValencias() {
      var lista = document.getElementById('lista-comentarios');
      if (!lista) return;
      var itens = Array.from(lista.querySelectorAll('.comentario')).map(function(el) {
        var marcado = el.querySelector('input:checked');
        return { id: el.dataset.id, v: marcado ? marcado.value : '' };
      });
      Shiny.setInputValue('com_confirmar', { sc: lista.dataset.sc, itens: itens, t: Date.now() }, { priority: 'event' });
    }
    $(document).on('click', '#com_sugestao_ia', function() {
      document.querySelectorAll('#lista-comentarios .comentario').forEach(function(el) {
        var r = el.dataset.ia && el.querySelector('input[value=' + el.dataset.ia + ']');
        if (r) r.checked = true;
      });
    });
    // Copiar para a área de transferência
    Shiny.addCustomMessageHandler('copiar', function(msg) {
      navigator.clipboard.writeText(msg.texto).then(function() {}, function() { prompt('Copie o texto:', msg.texto); });
    });
  ")),
  tags$style(HTML("
    /* ---------- base ---------- */
    :root { --linha: #eceef2; --suave: #8a90a0; --texto2: #5b6170; --fundo: #f7f8fa; }
    body { background: var(--fundo); }
    .navbar { background: #fff !important; border-bottom: 1px solid var(--linha); box-shadow: none; }
    .navbar-brand { font-weight: 700; letter-spacing: -.02em; font-size: 1.05rem; display: flex; align-items: center; gap: 8px; }
    .navbar-brand .marca { width: 26px; height: 26px; border-radius: 8px; display: inline-flex; align-items: center; justify-content: center;
                           background: linear-gradient(135deg, #3f5bd8, #8b5cf6); color: #fff; font-size: .8rem; }
    .navbar .nav-link { font-size: .86rem; font-weight: 500; color: var(--texto2); }
    .navbar .nav-link.active { color: var(--bs-primary) !important; }
    .nav-num { display: inline-flex; width: 20px; height: 20px; border-radius: 50%; background: #eef0f4; color: var(--texto2);
               font-size: .68rem; font-weight: 600; align-items: center; justify-content: center; margin-right: 6px; }
    .nav-link.active .nav-num { background: var(--bs-primary); color: #fff; }
    h4, h5 { letter-spacing: -.01em; }
    .btn { font-weight: 500; border-radius: 9px; }
    .btn-sm { font-size: .78rem; border-radius: 8px; }
    .table { font-size: .82rem; }
    a { text-decoration: none; } a:hover { text-decoration: underline; }
    .nav-link:hover, .accordion-button:hover, .btn:hover { text-decoration: none; }
    .form-control, .form-select { font-size: .86rem; padding: .4rem .65rem; }
    .selectize-input { font-size: .86rem; padding: .4rem .65rem; }
    .form-label, .control-label { font-size: .8rem; font-weight: 500; color: var(--texto2); }
    .table th { font-weight: 600; color: var(--texto2); }
    .shiny-notification { border-radius: 10px; font-size: .85rem; }
    .modal-content { border-radius: 14px; border: none; }

    /* ---------- barra lateral ---------- */
    .bslib-sidebar-layout > .sidebar { background: #fff; border-right: 1px solid var(--linha); font-size: .84rem; }
    .sidebar .form-label, .sidebar .control-label, .sidebar label { font-size: .77rem; font-weight: 500; color: var(--texto2); }
    .sidebar .form-control, .sidebar .form-select, .sidebar .selectize-input, .sidebar .input-group .btn { font-size: .83rem; }
    .sidebar .form-group, .sidebar .shiny-input-container { margin-bottom: .7rem; }
    .sidebar .accordion { --bs-accordion-border-color: var(--linha); }
    .sidebar .accordion-button { font-size: .82rem; font-weight: 600; padding: .7rem 1rem; color: #2a2f3a; }
    .sidebar .accordion-button:not(.collapsed) { color: var(--bs-primary); }
    .sidebar .accordion-body { padding: .1rem 1rem .9rem; }
    .sidebar .form-control, .sidebar .form-select { padding: .35rem .6rem; }
    .sidebar .selectize-input { padding: .35rem .6rem; min-height: 0; box-shadow: none; }
    .sidebar .selectize-input, .sidebar .selectize-input input, .sidebar .selectize-dropdown { font-size: .83rem !important; }
    .sidebar .input-group .btn, .sidebar .input-group .form-control { padding: .3rem .6rem; font-size: .8rem; }
    .sidebar .shiny-input-container:has(input[type=file]) { margin-bottom: .4rem; }
    .sidebar .shiny-file-input-progress { display: none !important; }
    .sidebar .accordion-button .accordion-icon { color: var(--suave); }
    .sidebar .irs--shiny .irs-bar { background: var(--bs-primary); border-color: var(--bs-primary); }
    .dica { font-size: .75rem; color: var(--suave); line-height: 1.45; }
    .titulo-lateral { font-size: .68rem; font-weight: 700; text-transform: uppercase; letter-spacing: .08em; color: var(--suave); margin: .2rem 0 .5rem; }
    /* Aviso discreto enquanto o R está trabalhando (bases grandes, downloads...) */
    .indicador-ocupado { position: fixed; top: 10px; right: 16px; z-index: 2000; display: flex; align-items: center; gap: 8px;
                         background: #111827; color: #fff; font-size: .8rem; padding: 6px 12px; border-radius: 999px;
                         box-shadow: 0 4px 14px rgba(0,0,0,.18); opacity: 0; visibility: hidden; transition: opacity .2s; }
    html.shiny-busy .indicador-ocupado { opacity: .92; visibility: visible; transition: opacity .2s .6s, visibility 0s .6s; }
    .indicador-ocupado .giro { width: 12px; height: 12px; border: 2px solid rgba(255,255,255,.35); border-top-color: #fff;
                               border-radius: 50%; animation: girar .8s linear infinite; }
    @keyframes girar { to { transform: rotate(360deg); } }
    .giro-azul { display: inline-block; width: 10px; height: 10px; border: 2px solid rgba(67,97,238,.3); border-top-color: #4361ee;
                 border-radius: 50%; animation: girar .8s linear infinite; vertical-align: -1px; }
    .acao-final { position: sticky; bottom: 0; background: #fff; padding: .7rem 0 .3rem; z-index: 5;
                  box-shadow: 0 -10px 12px -10px rgba(16, 24, 40, .08); }
    .status-linha { display: flex; align-items: center; gap: 6px; font-size: .78rem; }
    .bolinha { width: 7px; height: 7px; border-radius: 50%; display: inline-block; background: #12b76a; }
    .bolinha.off { background: #f04438; }

    /* ---------- cartões e indicadores ---------- */
    .card { border: 1px solid var(--linha); box-shadow: none; border-radius: 14px; }
    .card-header { background: transparent; font-weight: 600; font-size: .88rem; border-bottom: 1px solid #f1f2f5; }
    .card-header.ok { color: #067647; background: #f0fdf4; }
    .cabecalho-acoes { display: flex; justify-content: space-between; align-items: center; gap: 8px; flex-wrap: wrap; }
    .indicadores { display: grid; grid-template-columns: repeat(auto-fit, minmax(170px, 1fr)); gap: 12px; margin-bottom: 1rem; }
    .indicador { background: #fff; border: 1px solid var(--linha); border-radius: 12px; padding: 12px 14px; }
    .indicador .titulo { font-size: .68rem; text-transform: uppercase; letter-spacing: .06em; color: var(--suave); font-weight: 600;
                         display: flex; gap: 6px; align-items: center; }
    .indicador .valor { font-size: 1.45rem; font-weight: 650; line-height: 1.2; margin-top: 4px; color: #1f2430; }
    .indicador .detalhe { font-size: .74rem; color: var(--suave); margin-top: 2px; }
    .indicador.destaque .valor { color: var(--bs-primary); }
    .indicador.aviso .valor { color: #b54708; }
    .indicador.ok .valor { color: #067647; }
    .vazio { text-align: center; padding: 48px 20px; }
    .vazio .icone { width: 52px; height: 52px; border-radius: 16px; background: #eef1fd; color: var(--bs-primary);
                    display: inline-flex; align-items: center; justify-content: center; font-size: 1.3rem; margin-bottom: 12px; }
    .vazio h5 { font-weight: 650; } .vazio p { color: var(--suave); max-width: 520px; margin: 0 auto; font-size: .88rem; }
    .etapas { display: flex; gap: 10px; justify-content: center; flex-wrap: wrap; margin-top: 22px; }
    .etapa { border: 1px solid var(--linha); border-radius: 12px; padding: 10px 14px; font-size: .8rem; color: var(--texto2); background: #fff;
             display: flex; align-items: center; gap: 8px; }
    .etapa b { color: #1f2430; }
    .accordion.principal { --bs-accordion-border-color: var(--linha); --bs-accordion-border-radius: 14px; margin-bottom: 1rem; }
    .accordion.principal .accordion-button { font-size: .88rem; font-weight: 600; }
    .accordion.principal .accordion-item { background: #fff; }
    .nav-underline .nav-link, .card-header .nav-link { font-size: .84rem; }

    /* ---------- validação ---------- */
    .legenda { white-space: pre-wrap; line-height: 1.55; max-height: 240px; overflow: auto;
               background: var(--bs-tertiary-bg); padding: 12px 14px; border-radius: 10px; font-size: .9rem; }
    .rotulo-secao { font-size: .7rem; font-weight: 700; text-transform: uppercase; letter-spacing: .06em;
                    color: var(--suave); margin: 12px 0 6px; }
    details > summary { cursor: pointer; }
    .cv-lista { max-height: 560px; overflow: auto; border: 1px solid var(--bs-border-color); border-radius: 10px; }
    .cv-item { display: flex; justify-content: space-between; gap: 12px; padding: 8px 12px; border-bottom: 1px solid var(--bs-border-color); }
    .cv-item:last-child { border-bottom: 0; }
    .cv-item .shiny-input-container { margin: 0; width: auto !important; flex-shrink: 0; }
    .cv-item .form-check-inline { margin-right: 8px; font-size: .8rem; }
    .cv-texto { font-size: .86rem; line-height: 1.45; }
    .cv-meta { font-size: .72rem; color: var(--bs-secondary-color); margin-top: 2px; }
    .cv-ia.cv-positivo { background: #16a34a; } .cv-ia.cv-neutro { background: #64748b; } .cv-ia.cv-negativo { background: #dc2626; }
    .cv-acoes { display: flex; flex-wrap: wrap; gap: 8px; align-items: center; margin-top: 10px; }
    .cv-baixar { display: inline-flex; align-items: center; gap: 6px; border: 1px solid var(--bs-border-color); border-radius: 8px; padding: 2px 4px 2px 10px; }
    .cv-baixar .shiny-input-container { margin: 0; }
    .cv-baixar input { padding: 2px 6px; height: 30px; }
    .cv-amostra { background: var(--bs-tertiary-bg); border-radius: 10px; padding: 6px 12px; margin-top: 10px; }
    .cv-amostra .shiny-input-container { margin: 0; display: inline-block; vertical-align: middle; }
    .cv-amostra input { padding: 2px 6px; height: auto; }
    .pill { display: inline-block; background: var(--bs-tertiary-bg); padding: 4px 10px;
            border-radius: 99px; margin-right: 6px; font-size: .82rem; text-decoration: none; color: inherit; }
    .midia { background: #f8fafc; border-radius: 12px; padding: 10px; text-align: center; }
    .midia img#imagem-grande, .midia video { max-width: 100%; max-height: 460px; border-radius: 8px; }
    .miniaturas { display: flex; gap: 6px; justify-content: center; flex-wrap: wrap; margin-top: 8px; }
    .miniatura { width: 58px; height: 58px; object-fit: cover; border-radius: 6px; cursor: pointer; opacity: .6; border: 2px solid transparent; }
    .miniatura.ativa { opacity: 1; border-color: var(--bs-primary); }
    .instagram-wrap { display: flex; justify-content: center; max-height: 600px; overflow: auto; }
    .instagram-wrap .instagram-media { min-width: 300px !important; max-width: 460px !important; }
    .tabela-validacao { width: 100%; border-collapse: collapse; font-size: .88rem; }
    .tabela-validacao th { font-size: .66rem; text-transform: uppercase; letter-spacing: .05em; color: var(--suave);
                           text-align: center; padding: 6px 4px; font-weight: 600; }
    .tabela-validacao th:first-child, .tabela-validacao td:first-child { text-align: left; }
    .tabela-validacao td { padding: 6px 4px; border-top: 1px solid var(--linha); text-align: center; }
    .tabela-validacao tr.grupo td { background: var(--bs-tertiary-bg); font-weight: 700; font-size: .7rem;
                                    text-transform: uppercase; letter-spacing: .05em; }
    .tabela-validacao td.categoria-unica { font-weight: 700; font-size: .72rem; text-transform: uppercase; letter-spacing: .05em;
                                           color: var(--cor); border-left: 3px solid var(--cor); padding-left: 8px; }
    .tabela-validacao tr.escolhida td { background: #eef4ff; }
    .ponto { display: inline-block; width: 13px; height: 13px; border-radius: 50%; border: 2px solid #cfd4dc; }
    .ponto.on { background: var(--bs-primary); border-color: var(--bs-primary); }
    .sem-fonte { color: #c0c6cf; }
    .interruptor { position: relative; display: inline-block; width: 40px; height: 22px; margin: 0; }
    .interruptor input { opacity: 0; width: 0; height: 0; }
    .interruptor span { position: absolute; inset: 0; background: #d0d5dd; border-radius: 99px; transition: .2s; cursor: pointer; }
    .interruptor span:before { content: ''; position: absolute; width: 16px; height: 16px; left: 3px; top: 3px;
                               background: #fff; border-radius: 50%; transition: .2s; }
    .interruptor input:checked + span { background: #087443; }
    .interruptor input:checked + span:before { transform: translateX(18px); }
    #contador-final { font-weight: 700; }

    #aviso-desconectado { position: fixed; inset: 0; z-index: 100001; display: flex; align-items: center; justify-content: center; }
    #aviso-desconectado > div { background: #fff; border-radius: 14px; padding: 22px 26px; max-width: 460px;
                                box-shadow: 0 20px 50px rgba(16, 24, 40, .25); font-size: .92rem; }
    #aviso-desconectado p { color: var(--texto2); margin: 8px 0 14px; }

    /* ---------- comentários ---------- */
    #lista-comentarios { max-height: 640px; overflow: auto; border: 1px solid var(--linha); border-radius: 10px; }
    .comentario { display: flex; gap: 12px; align-items: center; justify-content: space-between; padding: 9px 12px;
                  border-bottom: 1px solid var(--linha); font-size: .86rem; }
    .comentario:last-child { border-bottom: 0; }
    .comentario.validado { background: #f6fef9; }
    .comentario-texto { flex: 1; min-width: 0; overflow-wrap: anywhere; }
    .comentario-meta { font-size: .72rem; color: var(--suave); margin-top: 2px; }
    .val-grupo { display: inline-flex; border: 1px solid var(--linha); border-radius: 99px; padding: 2px; flex-shrink: 0; }
    .val-opcao { margin: 0; cursor: pointer; }
    .val-opcao input { display: none; }
    .val-opcao span { display: inline-block; padding: 3px 10px; border-radius: 99px; font-size: .72rem; font-weight: 600; color: var(--texto2); }
    .val-opcao.pos input:checked + span { background: #dcfae6; color: #067647; }
    .val-opcao.neu input:checked + span { background: #eef0f4; color: #344054; }
    .val-opcao.neg input:checked + span { background: #fee4e2; color: #b42318; }
    .val-badge { font-weight: 600; } .val-badge.positivo { color: #067647; } .val-badge.negativo { color: #b42318; } .val-badge.neutro { color: #475467; }

    /* ---------- listas ---------- */
    .lista-arquivos { list-style: none; padding: 0; margin: 0 0 .5rem; }
    .foto-mini { width: 34px; height: 34px; border-radius: 50%; object-fit: cover; flex-shrink: 0; }
    .foto-mini.vazia { display: inline-flex; align-items: center; justify-content: center; background: var(--bs-tertiary-bg); color: var(--suave); }
    .projeto-atual { font-size: .9rem; overflow-wrap: anywhere; }
    .projeto-atual .nome-arquivo { font-size: .72rem; color: var(--suave); }
    .lista-arquivos li { display: flex; justify-content: space-between; gap: 8px; align-items: center;
                         border: 1px solid var(--linha); border-radius: 10px; padding: 7px 10px; margin-bottom: 6px; font-size: .82rem; }
    .lista-arquivos .nome-arquivo { font-size: .72rem; color: var(--suave); overflow-wrap: anywhere; }
    .lista-arquivos .remover { color: var(--suave); cursor: pointer; } .lista-arquivos .remover:hover { color: var(--bs-danger); }
    .quadro-sobre textarea, .quadro-sobre input { font-size: .85rem; }
    #texto_rel { font-size: .9rem; line-height: 1.6; }

    /* ---------- passos da validação compartilhada ---------- */
    .passos .accordion-button { font-size: .88rem; font-weight: 600; }
    .passos .num { display: inline-flex; width: 22px; height: 22px; border-radius: 50%; background: #eef0f4; color: var(--texto2);
                   align-items: center; justify-content: center; font-size: .72rem; margin-right: 10px; flex-shrink: 0; }
    .passos .feito .num { background: #dcfae6; color: #067647; }
    .passos .accordion-body { font-size: .85rem; }
  "))
)

# Tabela de validação: uma linha por subcategoria, com o que cada fonte da IA marcou
# e um interruptor para a classificação final
tabela_validacao <- function(r, selecionadas) {
  fontes_disp <- names(FONTES)[map_lgl(names(FONTES), \(f) !all(is.na(unlist(r[paste0("ia_", f, "_", CHAVES)]))))]
  sugestao <- chaves_marcadas(r, "ia_sugestao_")
  linhas <- list()
  for (cat in unique(SUBCATEGORIAS_TAB$categoria)) {
    chaves_cat <- SUBCATEGORIAS_TAB$chave[SUBCATEGORIAS_TAB$categoria == cat]
    so_categoria <- !any(SUBCATEGORIAS_TAB$subcategoria[SUBCATEGORIAS_TAB$categoria == cat])
    # Categorias com subcategorias ganham um cabeçalho; Partido e Políticas são uma linha só
    if (!so_categoria) {
      linhas[[length(linhas) + 1]] <- tags$tr(class = "grupo",
                                              tags$td(colspan = 5, style = sprintf("color:%s", CORES_CATEGORIAS[[cat]]), cat))
    }
    for (k in chaves_cat) {
      pontos <- map(names(FONTES), \(f) {
        if (!f %in% fontes_disp) return(tags$td(class = "sem-fonte", title = "A postagem não tem esta fonte", "—"))
        on <- identical(as.integer(r[[paste0("ia_", f, "_", k)]]), 1L)
        tags$td(span(class = paste("ponto", if (on) "on"), title = if (on) "A IA marcou" else "A IA não marcou"))
      })
      escolhida <- k %in% selecionadas
      linhas[[length(linhas) + 1]] <- tags$tr(
        `data-chave` = k, class = if (escolhida) "escolhida",
        if (so_categoria) tags$td(class = "categoria-unica", style = sprintf("--cor:%s", CORES_CATEGORIAS[[cat]]), cat)
        else tags$td(rotulo_de(k)),
        pontos,
        tags$td(tags$label(class = "interruptor",
                           tags$input(type = "checkbox", class = "final", value = k,
                                      `data-sugestao` = as.integer(k %in% sugestao),
                                      checked = if (escolhida) NA),
                           tags$span()))
      )
    }
  }
  tags$table(
    class = "tabela-validacao", id = "tabela-validacao", `data-sc` = r$shortCode,
    tags$tr(tags$th("Categoria / subcategoria"), map(FONTES, \(n) tags$th(sub(" \\(.*", "", n))), tags$th("Final")),
    linhas
  )
}

# Imagens/vídeo baixados da postagem (ou a prévia do Instagram, se não houver)
midia_postagem <- function(r) {
  imagens <- arquivos_imagens(r$shortCode)
  video <- arquivo_video(r$shortCode)
  web <- function(arq) paste0("midia/", sub(paste0("^", PASTA_MIDIA, "/"), "", arq))
  if (!is.na(video)) {
    return(div(class = "midia",
               tags$video(src = web(video), controls = NA, preload = "metadata",
                          poster = if (length(imagens)) web(imagens[1]))))
  }
  if (length(imagens) > 0) {
    return(div(class = "midia",
               tags$img(id = "imagem-grande", src = web(imagens[1])),
               if (length(imagens) > 1)
                 div(class = "miniaturas",
                     imap(imagens, \(a, i) tags$img(class = paste("miniatura", if (i == 1) "ativa"), src = web(a)))),
               if (length(imagens) > 1) div(class = "small text-muted mt-1", sprintf("Carrossel com %d imagens", length(imagens)))))
  }
  if (!is.na(r$url)) {
    return(div(class = "instagram-wrap",
               tags$blockquote(class = "instagram-media", `data-instgrm-permalink` = r$url,
                               `data-instgrm-version` = "14",
                               tags$a(href = r$url, target = "_blank", "Ver no Instagram"))))
  }
  div(class = "midia text-muted", "Sem imagem ou vídeo")
}

# Tabela HTML simples (para tabelas pequenas dentro de renderUI)
tabela_simples <- function(df) {
  tags$table(class = "table table-sm w-auto",
             tags$tr(map(names(df), tags$th)),
             pmap(df, \(...) tags$tr(map(list(...), \(x) tags$td(as.character(x))))))
}

# Indicadores compactos (substituem os value boxes grandes)
indicador <- function(titulo, valor, detalhe = NULL, icone = NULL, tom = NULL) {
  div(class = paste("indicador", tom),
      div(class = "titulo", if (!is.null(icone)) icon(icone), titulo),
      div(class = "valor", valor),
      if (!is.null(detalhe)) div(class = "detalhe", detalhe))
}
indicadores <- function(...) div(class = "indicadores", ...)

# Tela vazia com ícone, título e texto
vazio <- function(icone, titulo, ...) {
  div(class = "vazio", div(class = "icone", icon(icone)), h5(titulo), ...)
}

# Passo da validação compartilhada (painel que abre e fecha)
passo <- function(numero, titulo, feito = FALSE, ...) {
  accordion_panel(
    title = span(class = paste("d-flex align-items-center", if (feito) "feito"),
                 span(class = "num", if (feito) icon("check") else numero), titulo),
    value = paste0("passo", numero), ...
  )
}

aba <- function(numero, titulo) tagList(span(class = "nav-num", numero), titulo)

ui <- page_navbar(
  id = "abas",
  title = span(span(class = "marca", icon("chart-simple")), "Radar"),
  window_title = "Radar",
  theme = bs_theme(
    version = 5, primary = "#3f5bd8", font_scale = 0.92,
    base_font = font_collection(font_google("Inter", local = FALSE), "system-ui", "-apple-system", "Segoe UI", "sans-serif"),
    "border-radius" = "0.6rem"
  ),
  header = tagList(estilos, indicador_ocupado),

  # =======================================================
  # 1 · CATEGORIZAÇÃO
  # =======================================================
  nav_panel(
    aba(1, "Categorização"), value = "categorizacao",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 330,
        uiOutput("status_chave"),
        accordion(
          id = "acc_cat", multiple = TRUE, open = c("projeto", "arquivos", "acoes"),
          accordion_panel(
            "Projeto", value = "projeto", icon = icon("folder-open"),
            uiOutput("painel_projeto")
          ),
          accordion_panel(
            "Chave da IA", value = "chave", icon = icon("key"),
            uiOutput("painel_chave")
          ),
          accordion_panel(
            "Importar", value = "arquivos", icon = icon("file-excel"),
            p(class = "dica mb-2", "Um arquivo por vez (.xlsx, .json ou .csv do Apify): escolha o arquivo, confira o candidato e clique em Adicionar."),
            # Campos fixos na tela (não dependem do servidor para aparecer)
            fileInput("arquivo_novo", NULL, accept = c(".xlsx", ".json", ".jsonl", ".csv"), multiple = FALSE,
                      buttonLabel = "Escolher arquivo", placeholder = ".xlsx, .json ou .csv"),
            selectizeInput("candidato_novo", "Candidato deste arquivo", choices = NULL,
                           options = list(create = TRUE, placeholder = "Escolha ou digite o nome")),
            textInput("partido_novo", "Partido e número (opcional)", placeholder = "Ex.: PT · 13"),
            fileInput("foto_nova", "Foto do candidato (opcional)", accept = c(".jpg", ".jpeg", ".png", ".webp"),
                      buttonLabel = "Escolher", placeholder = "Usada no relatório"),
            actionButton("adicionar_arquivo", "Adicionar à lista", icon = icon("plus"),
                         class = "btn-outline-primary btn-sm w-100 mb-3"),
            uiOutput("lista_arquivos"),
            div(class = "titulo-lateral mt-3", "Pesquisas e desempenho (opcional)"),
            p(class = "dica mb-2", "Um .csv com ", code("data"), ", ", code("candidato"), " e uma coluna por métrica ",
              "(ex.: ", code("intencao_voto"), ", ", code("seguidores_ig"), "). As colunas de intenção de voto também ",
              "entram na comparação com o índice dos comentários. Sem o arquivo, essas seções não aparecem no relatório."),
            fileInput("performance_arquivo", NULL, accept = c(".csv", ".txt"), buttonLabel = "Escolher", placeholder = ".csv"),
            uiOutput("performance_resumo")
          ),
          accordion_panel(
            "Selecionar", value = "periodo", icon = icon("calendar"),
            dateRangeInput("periodo", "Período", language = "pt-BR",
                           format = "dd/mm/yyyy", separator = "até"),
            radioButtons("criterio", "Selecionar as postagens…",
                         c("Mais curtidas" = "likes", "Mais visualizadas" = "visualizacoes",
                           "Mais comentadas" = "comentarios", "Aleatórias" = "aleatorio"),
                         inline = TRUE),
            sliderInput("proporcao", "% de cada candidato no período",
                        min = 5, max = 100, value = PROPORCAO_TOP_PADRAO * 100, step = 5, post = "%"),
            conditionalPanel("input.criterio == 'visualizacoes'",
                             p(class = "dica", "Só os vídeos têm visualizações: as demais postagens ficam no fim da fila.")),
            conditionalPanel("input.criterio == 'aleatorio'",
                             p(class = "dica", "Amostra aleatória simples de cada candidato. O sorteio é sempre o mesmo ",
                               "para a mesma base e o mesmo período (dá para refazer a análise)."))
          ),
          accordion_panel(
            "Analisar", value = "fontes", icon = icon("eye"),
            checkboxGroupInput("fontes", NULL,
                               choices = c("Legenda" = "legenda", "Imagens (todas as do carrossel)" = "imagem",
                                           "Vídeos (o áudio é transcrito)" = "transcricao"),
                               selected = names(FONTES)),
            uiOutput("aviso_av")
          ),
          accordion_panel(
            "Modelos de IA", value = "modelos", icon = icon("gear"),
            textInput("modelo", "Legenda e transcrição", MODELO_PADRAO),
            textInput("modelo_imagem", "Imagens (precisa aceitar imagens)", MODELO_PADRAO),
            textInput("modelo_transcricao", "Transcrição de áudio (precisa aceitar áudio)", MODELO_TRANSCRICAO),
            uiOutput("status_modelos"),
            p(class = "dica", "Os nomes são os do OpenRouter (ex.: ", code("google/gemini-2.5-flash-lite"), "). Lista completa em ",
              tags$a(href = "https://openrouter.ai/models", target = "_blank", "openrouter.ai/models"), ".")
          ),
          accordion_panel(
            "Baixar e categorizar", value = "acoes", icon = icon("play"),
            uiOutput("status_midia"),
            uiOutput("progresso_midia"),
            actionButton("baixar_midia", "Baixar imagens, vídeos e áudios", class = "btn-outline-primary w-100 mb-2",
                         icon = icon("download")),
            actionButton("rodar", "Categorizar postagens", class = "btn-primary w-100", icon = icon("play"))
          )
        )
      ),

      uiOutput("resumo"),
      uiOutput("resultado"),
      conditionalPanel(
        "output.tem_arquivos",
        card(
          card_header("Prévia da seleção por candidato"),
          tableOutput("tabela_selecao")
        )
      )
    )
  ),

  # =======================================================
  # 2 · VALIDAÇÃO
  # =======================================================
  nav_panel(
    aba(2, "Validação"), value = "validacao",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 290,
        selectInput("rodada_val", "Rodada", choices = NULL),
        uiOutput("progresso_val"),
        textInput("avaliador", "Seu nome", placeholder = "Fica registrado em cada validação"),
        checkboxInput("so_pendentes", "Navegar só pelas pendentes", TRUE),
        numericInput("cv_margem", "Margem de erro desejada nos comentários (pontos, de 0 a 100)", value = 5,
                     min = 1, max = 50, step = 1),
        accordion(
          open = FALSE,
          accordion_panel(
            "Comentários (todas as postagens)", value = "comentarios", icon = icon("comments"),
            uiOutput("progresso_com"),
            radioButtons("com_origem", "Coletar", c("Pelo Apify, direto do app" = "apify", "Arquivo baixado do Apify" = "arquivo")),
            conditionalPanel(
              "input.com_origem == 'apify'",
              uiOutput("painel_chave_apify"),
              numericInput("com_limite", "Comentários por postagem (máximo)", COMENTARIOS_POR_POSTAGEM_PADRAO,
                           min = 1, max = 5000, step = 10),
              checkboxInput("com_so_novas", "Só postagens ainda sem comentários do Apify", TRUE),
              numericInput("com_preco", "Preço do Apify (US$ por 1.000 comentários)", APIFY_PRECO_MIL, min = 0, step = 0.1),
              uiOutput("com_estimativa"),
              actionButton("com_coletar", "Coletar para todas as postagens", icon = icon("cloud-arrow-down"),
                           class = "btn-outline-primary btn-sm w-100 mb-3")
            ),
            conditionalPanel(
              "input.com_origem == 'arquivo'",
              p(class = "dica mb-2", "No Apify, rode o Instagram Comments Scraper com os links das postagens e baixe o ",
                "resultado em CSV ou JSON. Os comentários vão para a pasta de cada candidato."),
              fileInput("com_arquivo", NULL, multiple = TRUE, accept = c(".csv", ".json"),
                        buttonLabel = "Escolher", placeholder = ".csv ou .json")
            ),
            textInput("com_modelo", "Modelo de IA para os comentários", MODELO_PADRAO),
            uiOutput("com_pendentes_ia"),
            actionButton("com_classificar", "Classificar todos os comentários", icon = icon("robot"),
                         class = "btn-outline-primary btn-sm w-100")
          ),
          accordion_panel(
            "Mais opções", icon = icon("ellipsis"),
            downloadButton("baixar_validada", "Baixar base validada (.csv)", class = "btn-sm w-100 mb-2"),
            actionLink("excluir_rodada", tagList(icon("trash-can"), " Excluir esta rodada"), class = "small text-danger")
          )
        )
      ),
      navset_card_underline(
        id = "sub_validacao",
        nav_panel(
          "Validar", icon = icon("list-check"),
          div(uiOutput("conclusao_val"),
              uiOutput("aviso_remoto"),
              uiOutput("cartao_validacao"),
              uiOutput("comentarios_val"))
        ),
        nav_panel(
          "Comentários", icon = icon("comments"),
          uiOutput("resumo_com"), DTOutput("tabela_com")
        ),
        nav_panel(
          "Acurácia da IA", icon = icon("bullseye"),
          uiOutput("painel_acuracia"),
          div(class = "mt-4", h5(icon("comments"), " Comentários"), uiOutput("acuracia_com"))
        ),
        nav_panel(
          "Validação compartilhada", icon = icon("people-group"),
          uiOutput("painel_remoto")
        )
      )
    )
  ),

  # =======================================================
  # 4 · RELATÓRIO
  # =======================================================
  nav_panel(
    aba(3, "Relatório"), value = "relatorio",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 300,
        accordion(
          id = "acc_rel", multiple = TRUE, open = c("base", "periodo", "idioma"),
          accordion_panel(
            "Idioma do relatório", value = "idioma", icon = icon("language"),
            radioButtons("rel_idioma", NULL, inline = TRUE,
                         choices = set_names(names(IDIOMAS), IDIOMAS),
                         selected = "pt"),
            p(class = "dica mb-0", "Textos, gráficos e rascunho saem no idioma escolhido.")
          ),
          accordion_panel(
            "Base validada", value = "base", icon = icon("database"),
            uiOutput("base_rel_info"),
            conditionalPanel("output.varias_rodadas", selectInput("rodada_rel", "Rodada", choices = NULL)),
            fileInput("csv_validado", "…ou importar um CSV já validado", accept = ".csv",
                      multiple = TRUE, buttonLabel = "Escolher", placeholder = ".csv")
          ),
          accordion_panel(
            "Texto por botão do relatório", value = "periodo", icon = icon("calendar"),
            p(class = "dica mb-2", "O período da pesquisa é o escolhido na aba 1. Aqui você escolhe qual botão do ",
              "relatório (Semana, Mês, Ano, Tudo) recebe as considerações finais e em qual ele abre."),
            radioButtons("periodo_tipo", NULL,
                         c("Semana (últimos 7 dias)" = "semana", "Mês (último mês)" = "mes",
                           "Ano (último ano)" = "ano", "Tudo" = "tudo")),
            uiOutput("periodo_datas_txt")
          ),
          accordion_panel(
            "Comentários", value = "comentarios_rel", icon = icon("comments"),
            radioButtons("rel_comentarios", NULL,
                         c("Validados; os demais com a classificação da IA" = "todos",
                           "Só os comentários validados" = "validados"))
          )

        ),
        div(class = "acao-final",
            actionButton("gerar_rel", "Gerar relatório", class = "btn-primary w-100", icon = icon("file-lines")),
            p(class = "dica mt-2 mb-0", "O relatório abre no botão escolhido acima."))
      ),

      uiOutput("resumo_rel"),
      uiOutput("resultado_rel"),
      card(
        card_header(
          class = "cabecalho-acoes",
          span("Considerações finais deste período"),
          div(class = "d-flex gap-1 flex-wrap",
              actionButton("rascunho", "Rascunho", icon = icon("rotate"), class = "btn-sm btn-light",
                           title = "Refazer o rascunho automático com os números do período"),
              actionButton("redigir_ia", "Redigir com IA", icon = icon("wand-magic-sparkles"), class = "btn-sm btn-light"),
              actionButton("salvar_periodo", "Salvar texto", icon = icon("floppy-disk"), class = "btn-sm btn-outline-primary"))
        ),
        p(class = "dica mb-1",
          "Os números vêm da base validada. Complete os trechos entre [colchetes] e separe os parágrafos com uma linha em branco. ",
          "Botões sem texto salvo recebem um texto automático só com os números."),
        textAreaInput("texto_rel", NULL, width = "100%", rows = 12, resize = "vertical")
      ),
      accordion(
        class = "principal", open = FALSE, multiple = TRUE,
        accordion_panel(
          "Análises salvas", value = "salvas", icon = icon("bookmark"),
          uiOutput("lista_periodos")
        ),
        accordion_panel(
          "Candidatos", value = "candidatos", icon = icon("user"),
          p(class = "dica", "Clique duas vezes numa célula para editar. As mudanças ficam salvas para as próximas análises."),
          DTOutput("tabela_candidatos"),
          layout_columns(
            col_widths = c(4, 5, 3),
            selectInput("foto_candidato", "Trocar a foto de", choices = NULL),
            fileInput("foto_arquivo", "Nova foto (.jpg ou .png)", accept = c(".jpg", ".jpeg", ".png"),
                      buttonLabel = "Escolher", placeholder = "Nenhuma foto"),
            div(class = "pt-4",
                textInput("novo_candidato", NULL, placeholder = "Nome do novo candidato"),
                actionButton("adicionar_candidato", "Adicionar candidato", icon = icon("plus"),
                             class = "btn-sm btn-light"))
          ),
          p(class = "dica", "As fotos ficam em ", code("assets/img_cand/"), ".")
        ),
        accordion_panel(
          "Sobre a pesquisa", value = "sobre", icon = icon("circle-info"),
          uiOutput("campos_relatorio"),
          tags$hr(),
          p(class = "dica",
            "Os 7 quadros da seção “Sobre a pesquisa”. {proporcao} e {modelo} são preenchidos ",
            "automaticamente. Parágrafos são separados por uma linha em branco; links podem ser ",
            "escritos como <a href=\"...\">texto</a>."),
          textInput("modelo_rotulo", "Modelo citado na metodologia ({modelo})", MODELO_ROTULO),
          uiOutput("quadros_sobre"),
          actionButton("salvar_sobre", "Salvar cabeçalho, rodapé e textos", icon = icon("floppy-disk"), class = "btn-sm btn-outline-primary")
        )
      )
    )
  )
)

server <- function(input, output, session) {

  # Lista de rodadas compartilhada entre as abas
  rodadas <- reactiveVal(listar_rodadas())
  atualizar_listas <- function(selecionar = NULL) {
    ids <- listar_rodadas()
    rodadas(ids)
    escolhas <- set_names(ids, map_chr(ids, rotulo_rodada))
    sel <- selecionar %||% ids[1]
    updateSelectInput(session, "rodada_val", choices = escolhas, selected = sel)
    updateSelectInput(session, "rodada_rel", choices = escolhas, selected = sel)
  }
  atualizar_listas()

  # Todos os avisos passam por aqui: texto fora do UTF-8 derrubaria a sessão
  showNotification <- function(ui, ...) {
    if (is.character(ui)) ui <- texto_utf8(ui)
    tryCatch(shiny::showNotification(ui, ...),
             error = function(e) message("Falha ao mostrar um aviso: ", texto_utf8(conditionMessage(e))))
  }

  notificar_erro <- function(prefixo) {
    function(e) {
      # req() usa um "erro silencioso" para dizer "ainda não"; esse não é um erro de verdade
      if (inherits(e, "shiny.silent.error")) stop(e)
      message("Erro: ", prefixo, " ", texto_utf8(conditionMessage(e)))   # vai para o registro
      tryCatch(showNotification(texto_utf8(paste(prefixo, conditionMessage(e))), type = "error", duration = NULL),
               error = function(e2) NULL)
      NULL
    }
  }

  # Erro inesperado: fica gravado no registro do programa (Ajuda → Registro do programa)
  if (exists("onUnhandledError", asNamespace("shiny"))) {
    shiny::onUnhandledError(function(e) {
      message("ERRO INESPERADO: ", texto_utf8(conditionMessage(e)))
      try(message("  em: ", paste(deparse(conditionCall(e)), collapse = " ")), silent = TRUE)
    })
  }

  # =======================================================
  # 1 · CATEGORIZAÇÃO
  # =======================================================

  # ---- Projeto -------------------------------------------
  # A mídia baixada fica acessível no app em "midia/..." (pasta do projeto aberto)
  addResourcePath("midia", normalizePath(PASTA_MIDIA))
  dir.create(PASTA_FOTOS, recursive = TRUE, showWarnings = FALSE)
  addResourcePath("fotos", normalizePath(PASTA_FOTOS))
  versao_fotos <- reactiveVal(0)
  foto_mini <- function(nome) {
    info <- tryCatch(ler_candidatos_info(), error = function(e) NULL)
    f <- if (!is.null(info)) info$foto[match(nome, info$nome)] else NA
    if (is.na(f) || !file.exists(file.path(PASTA_FOTOS, f))) return(span(class = "foto-mini vazia", icon("user")))
    tags$img(class = "foto-mini", src = paste0("fotos/", utils::URLencode(f), "?v=", as.integer(file.mtime(file.path(PASTA_FOTOS, f)))))
  }

  output$painel_projeto <- renderUI({
    pr <- info_projeto()
    tagList(
      div(class = "projeto-atual", icon(if (pr$antigo) "box-archive" else "folder"), " ", strong(pr$nome),
          div(class = "nome-arquivo", title = pr$pasta, pr$pasta)),
      if (pr$antigo) p(class = "dica mt-1 mb-2",
                       "Esta é a pasta de dados das versões anteriores. Para uma pesquisa nova, crie um projeto: ",
                       "candidatos, períodos e mídias de cada pesquisa ficam separados."),
      div(class = "d-flex gap-2 mt-2",
          actionButton("novo_projeto", "Novo projeto", icon = icon("folder-plus"), class = "btn-sm btn-primary"),
          actionButton("abrir_projeto", "Abrir projeto", icon = icon("folder-open"), class = "btn-sm btn-outline-primary"))
    )
  })

  campo_pasta <- function(id, valor, titulo) {
    div(class = "d-flex gap-2 align-items-end",
        div(class = "flex-grow-1", textInput(id, "Pasta", valor, width = "100%")),
        tags$button(type = "button", class = "btn btn-outline-secondary mb-3",
                    onclick = sprintf("escolherPasta('%s', '%s')", id, titulo), icon("folder-open"), " Escolher…"))
  }

  observeEvent(input$novo_projeto, {
    sugestao <- file.path(dirname(PASTA_BASE), "Radar - projetos")
    showModal(modalDialog(
      title = tagList(icon("folder-plus"), " Novo projeto"),
      textInput("np_nome", "Nome da pesquisa", placeholder = "Ex.: Eleições Texas 2026"),
      campo_pasta("np_pasta", sugestao, "Onde salvar o projeto"),
      p(class = "dica", "O Radar cria, dentro da pasta escolhida, uma pasta com o nome da pesquisa. Nela ficam as bases, ",
        "a mídia de cada candidato (", code("midia/<Candidato>/imagens, videos, audios, comentarios"), "), a categorização, ",
        "a validação e o relatório. O cabeçalho e o rodapé do relatório vêm do projeto atual."),
      footer = tagList(modalButton("Cancelar"), actionButton("criar_projeto", "Criar e abrir", class = "btn-primary"))
    ))
  })
  observeEvent(input$criar_projeto, {
    nome <- str_trim(input$np_nome %||% "")
    if (!nzchar(nome)) return(showNotification("Dê um nome à pesquisa.", type = "warning"))
    pasta <- file.path(path.expand(input$np_pasta %||% ""), pasta_candidato(nome))
    ok <- tryCatch({ criar_projeto(pasta, nome); abrir_projeto(pasta); TRUE },
                   error = notificar_erro("Não foi possível criar o projeto:"))
    req(ok)
    removeModal()
    session$reload()
  })

  observeEvent(input$abrir_projeto, {
    lista <- ler_projetos()$lista
    opcoes <- set_names(map_chr(lista, "pasta"), map_chr(lista, \(x) sprintf("%s — %s", x$nome, x$pasta)))
    opcoes <- c(opcoes, set_names(PASTA_BASE, sprintf("Pasta de dados do Radar (versões anteriores) — %s", PASTA_BASE)))
    opcoes <- opcoes[!duplicated(opcoes)]
    showModal(modalDialog(
      title = tagList(icon("folder-open"), " Abrir projeto"),
      radioButtons("ap_lista", "Projetos recentes", choices = opcoes, selected = normalizePath(getwd())),
      campo_pasta("ap_pasta", "", "Pasta do projeto"),
      p(class = "dica", "Escolha da lista ou indique a pasta de um projeto (a que tem a pasta ", code("config"), ")."),
      footer = tagList(modalButton("Cancelar"), actionButton("confirmar_abrir_projeto", "Abrir", class = "btn-primary"))
    ))
  })
  observeEvent(input$confirmar_abrir_projeto, {
    pasta <- if (nzchar(str_trim(input$ap_pasta %||% ""))) path.expand(str_trim(input$ap_pasta)) else input$ap_lista
    ok <- tryCatch({ abrir_projeto(pasta); TRUE }, error = notificar_erro("Não foi possível abrir o projeto:"))
    req(ok)
    removeModal()
    session$reload()
  })

  # Bases do projeto (as planilhas importadas ficam guardadas em bases/)
  arquivos <- reactiveVal(ler_bases())
  arquivo_pendente <- reactiveVal(NULL)

  # Depois de adicionar, os campos de arquivo e foto voltam a ficar vazios
  foto_pendente <- reactiveVal(NULL)
  observeEvent(input$foto_nova, foto_pendente(input$foto_nova))
  limpar_campos_arquivo <- function() session$sendCustomMessage("limpar_arquivos", list(ids = c("arquivo_novo", "foto_nova")))

  opcoes_candidatos <- function() {
    nomes <- ler_candidatos_info()$nome
    c(set_names(nomes, nomes), "Vários candidatos (pela coluna alt)" = CANDIDATO_PELA_ALT)
  }

  observe({
    updateSelectizeInput(session, "candidato_novo", choices = opcoes_candidatos(), selected = "",
                         options = list(create = TRUE, placeholder = "Escolha ou digite o nome"))
  })

  # Ao escolher o arquivo, sugere o candidato (pelo nome do arquivo ou pelo conteúdo)
  observeEvent(input$arquivo_novo, {
    arq <- input$arquivo_novo
    arquivo_pendente(arq)
    sugestao <- withProgress(
      message = "Lendo a base…", detail = "bases grandes (.json) podem levar alguns minutos", value = 0.3,
      tryCatch(sugerir_candidato(arq$datapath, arq$name), error = function(e) ""))
    updateSelectizeInput(session, "candidato_novo", choices = opcoes_candidatos(),
                         selected = sugestao,
                         options = list(create = TRUE, placeholder = "Escolha ou digite o nome"))
  })

  observeEvent(input$adicionar_arquivo, {
    arq <- arquivo_pendente()
    candidato <- str_squish(input$candidato_novo %||% "")
    if (is.null(arq)) return(showNotification("Escolha primeiro o arquivo da base (.xlsx, .json ou .csv).", type = "warning"))
    if (!nzchar(candidato)) return(showNotification("Escreva o nome do candidato.", type = "warning"))

    dados <- tryCatch(withProgress(message = "Lendo a base…", detail = "bases grandes (.json) podem levar alguns minutos",
                                   value = 0.5, ler_planilha(arq$datapath, arq$name)),
                      error = notificar_erro("Não foi possível ler o arquivo:"))
    req(dados)
    # Postagens já categorizadas em rodadas anteriores ganham as visualizações e os
    # comentários que vêm nesta planilha
    tryCatch({
      b <- ler_base(arq$datapath, candidato)
      n_vis <- atualizar_visualizacoes(b)
      ja <- unlist(map(listar_rodadas(), \(id) ler_classificados(id)$shortCode))
      n_com <- sum(salvar_comentarios(comentarios_da_planilha(b %>% filter(shortCode %in% ja)))$novos)
      if (n_vis + n_com > 0) {
        showNotification(sprintf("Postagens já categorizadas: %d com visualizações atualizadas e %d comentários novos da planilha.",
                                 n_vis, n_com), type = "message", duration = 8)
        versao_val(versao_val() + 1)
      }
    }, error = notificar_erro("Não foi possível atualizar as postagens já categorizadas:"))
    # Candidato do relatório: nome, partido e número, foto
    if (candidato != CANDIDATO_PELA_ALT) {
      foto <- foto_pendente()
      tryCatch(salvar_candidato(candidato, str_squish(input$partido_novo %||% ""), foto$datapath, foto$name),
               error = notificar_erro("Não foi possível guardar a foto do candidato:"))
    }
    arquivos(guardar_base(arq$datapath, arq$name, candidato, nrow(dados)))
    arquivo_pendente(NULL)
    foto_pendente(NULL)
    limpar_campos_arquivo()
    # Avisa na hora se parte da base ficou de fora
    dg <- tryCatch(diagnostico_bases(arquivos()$caminho, arquivos()$candidato), error = function(e) NULL)
    if (!is.null(dg) && nrow(dg)) {
      ult <- dg[nrow(dg), ]
      if (!isTRUE(ult$erro) && ult$validas < ult$postagens) {
        showModal(modalDialog(
          title = tagList(icon("triangle-exclamation"), " Parte da base ficou de fora"),
          p(sprintf("Das %d postagens de %s, %d entram na pesquisa.", ult$postagens, candidato, ult$validas)),
          tags$ul(
            if (ult$sem_data > 0) tags$li(sprintf("%d sem data reconhecida na coluna timestamp.", ult$sem_data)),
            if (ult$sem_candidato > 0) tags$li(sprintf(paste0("%d sem candidato: a opção \"Vários candidatos (pela coluna alt)\" não ",
                                                              "achou o nome. Remova a base e adicione de novo escolhendo o nome do candidato."), ult$sem_candidato)),
            if (ult$repetidas > 0) tags$li(sprintf(paste0("%d já estavam em outra base da lista (mesmo código de postagem). ",
                                                          "Confira se não é o mesmo arquivo de outro candidato."), ult$repetidas))),
          easyClose = TRUE, footer = modalButton("Entendi")))
      }
    }
    updateSelectizeInput(session, "candidato_novo", choices = opcoes_candidatos(), selected = "",
                         options = list(create = TRUE, placeholder = "Escolha ou digite o nome"))
    updateTextInput(session, "partido_novo", value = "")
    showNotification(sprintf("%s adicionado (%d postagens). Escolha o próximo arquivo.",
                             if (candidato == CANDIDATO_PELA_ALT) arq$name else candidato,
                             nrow(dados)), type = "message")
  })

  # Quantas postagens de cada base entram de fato (e por que alguma ficou de fora)
  diag_bases <- reactive({
    a <- arquivos()
    if (nrow(a) == 0) return(NULL)
    tryCatch(diagnostico_bases(a$caminho, a$candidato), error = function(e) NULL)
  })

  texto_diagnostico <- function(dg) {
    if (is.null(dg) || isTRUE(dg$erro)) return(NULL)
    problemas <- c(
      if (dg$sem_data > 0) sprintf("%d sem data reconhecida", dg$sem_data),
      if (dg$sem_candidato > 0) sprintf("%d sem candidato identificado", dg$sem_candidato),
      if (dg$repetidas > 0) sprintf("%d já estavam em outra base da lista", dg$repetidas))
    tagList(
      div(class = "nome-arquivo", sprintf("%d na pesquisa%s", dg$validas,
                                          if (!is.na(dg$primeira)) sprintf(" · %s a %s", format(dg$primeira, "%d/%m/%Y"),
                                                                           format(dg$ultima, "%d/%m/%Y")) else "")),
      if (length(problemas)) div(class = "nome-arquivo text-danger", icon("triangle-exclamation"), " Ficaram de fora: ",
                                 paste(problemas, collapse = "; "), "."))
  }

  output$lista_arquivos <- renderUI({
    a <- arquivos()
    if (nrow(a) == 0) return(p(class = "dica", "Nenhum arquivo adicionado ainda."))
    dg <- diag_bases()
    tagList(
      div(class = "titulo-lateral", sprintf("%d arquivo(s) na lista", nrow(a))),
      tags$ul(class = "lista-arquivos",
        map(seq_len(nrow(a)), \(i) {
          tags$li(
            foto_mini(a$candidato[i]),
            div(class = "flex-grow-1", tags$b(if (a$candidato[i] == CANDIDATO_PELA_ALT) "Vários candidatos" else a$candidato[i]),
                div(class = "nome-arquivo", sprintf("%s · %d postagens", a$nome[i], a$postagens[i])),
                if (!is.null(dg) && nrow(dg) >= i) texto_diagnostico(dg[i, ])),
            tags$span(class = "remover", title = "Remover da lista", icon("xmark"),
                      onclick = sprintf("Shiny.setInputValue('remover_arquivo', %d, {priority: 'event'})", i))
          )
        })
      )
    )
  })

  observeEvent(input$remover_arquivo, {
    arquivos(remover_base(input$remover_arquivo))
  })

  base <- reactive({
    a <- arquivos()
    req(nrow(a) > 0)
    tryCatch(ler_base(a$caminho, a$candidato), error = notificar_erro("Erro ao ler os arquivos:"))
  })

  # Período = da data mais antiga à mais recente dos arquivos da lista
  # Período e seleção: ficam salvos no projeto. Ao abrir, volta o que estava escolhido
  # (ou, na primeira vez, todo o período das bases); ao adicionar uma base, o período
  # passa a cobrir todas as bases.
  selecao_restaurada <- reactiveVal(FALSE)
  observeEvent(arquivos(), {
    b <- base()
    req(b, nrow(b) > 0)
    salva <- ler_selecao()
    if (!selecao_restaurada() && !is.null(salva$inicio)) {
      updateDateRangeInput(session, "periodo", start = as.Date(salva$inicio), end = as.Date(salva$fim))
      if (!is.null(salva$criterio)) updateRadioButtons(session, "criterio", selected = salva$criterio)
      if (!is.null(salva$proporcao)) updateSliderInput(session, "proporcao", value = salva$proporcao)
    } else {
      updateDateRangeInput(session, "periodo", start = min(b$data, na.rm = TRUE), end = max(b$data, na.rm = TRUE))
    }
    selecao_restaurada(TRUE)
  })
  observeEvent(list(input$periodo, input$criterio, input$proporcao), {
    req(selecao_restaurada(), input$periodo[1], input$periodo[2])
    salvar_selecao(list(inicio = as.character(input$periodo[1]), fim = as.character(input$periodo[2]),
                        criterio = input$criterio, proporcao = input$proporcao))
  }, ignoreInit = TRUE)

  previa <- reactive({
    b <- req(base())
    req(input$periodo[1], input$periodo[2])
    preparar_dados(b, input$periodo[1], input$periodo[2], input$proporcao / 100, input$criterio %||% "likes")
  })

  # ---- Chave do OpenRouter -------------------------------
  versao_chave <- reactiveVal(0)
  trocar_chave <- reactiveVal(FALSE)

  output$painel_chave <- renderUI({
    versao_chave()
    origem <- origem_chave()
    if (nzchar(origem) && !trocar_chave()) {
      onde <- switch(origem,
                     projeto = "salva nesta pasta do projeto",
                     renviron = "salva no .Renviron deste computador",
                     sessao = "usada só nesta sessão")
      return(tagList(
        div(class = "text-success small mb-1", icon("circle-check"),
            sprintf(" Chave %s (%s).", chave_mascarada(), onde)),
        div(class = "d-flex gap-3 mb-1",
            actionLink("trocar_chave", tagList(icon("pen"), " Trocar"), class = "small"),
            actionLink("apagar_chave", tagList(icon("trash-can"), " Apagar chave"), class = "small text-danger")),
        p(class = "small text-muted", "Apague a chave antes de compartilhar a pasta com outra pessoa.")
      ))
    }
    tagList(
      if (!nzchar(origem)) div(class = "text-danger small mb-1", icon("triangle-exclamation"), " Nenhuma chave informada."),
      passwordInput("chave_nova", NULL, placeholder = "Cole a chave (sk-or-...)"),
      div(class = "d-flex gap-2 align-items-center",
          actionButton("salvar_chave", "Salvar chave", icon = icon("floppy-disk"), class = "btn-sm btn-primary"),
          if (trocar_chave()) actionLink("cancelar_chave", "Cancelar", class = "small"),
          tags$a(href = "https://openrouter.ai/keys", target = "_blank", class = "small ms-auto", "Onde consigo uma chave?"))
    )
  })

  observeEvent(input$trocar_chave, trocar_chave(TRUE))
  observeEvent(input$cancelar_chave, trocar_chave(FALSE))

  observeEvent(input$salvar_chave, {
    chave <- str_trim(input$chave_nova %||% "")
    if (!nzchar(chave)) return(showNotification("Cole a chave antes de salvar.", type = "warning"))
    salvar_chave(chave)
    trocar_chave(FALSE)
    versao_chave(versao_chave() + 1)
    showNotification("Chave salva nesta pasta do projeto.", type = "message")
  })

  observeEvent(input$apagar_chave, {
    showModal(modalDialog(
      title = "Apagar a chave do OpenRouter?",
      p("A chave será removida desta pasta do projeto e do .Renviron deste computador. ",
        "Para categorizar de novo, será preciso informar uma chave."),
      footer = tagList(modalButton("Cancelar"),
                       actionButton("confirmar_apagar_chave", "Apagar chave", class = "btn-danger")),
      easyClose = TRUE
    ))
  })
  observeEvent(input$confirmar_apagar_chave, {
    apagar_chave()
    removeModal()
    versao_chave(versao_chave() + 1)
    showNotification("Chave apagada.", type = "message")
  })

  output$resumo <- renderUI({
    if (nrow(arquivos()) == 0) {
      return(card(vazio(
        "cloud-arrow-up", "Comece importando os arquivos",
        p("Adicione uma base (.xlsx, .json ou .csv) por candidato na barra ao lado. O app junta tudo, seleciona as postagens mais ",
          "curtidas, visualizadas ou comentadas de cada candidato no período e as analisa com IA: legenda, imagens e vídeos."),
        div(class = "etapas",
            div(class = "etapa", icon("file-excel"), tags$b("1"), "Adicione os arquivos"),
            div(class = "etapa", icon("calendar"), tags$b("2"), "Escolha período e %"),
            div(class = "etapa", icon("download"), tags$b("3"), "Baixe a mídia"),
            div(class = "etapa", icon("play"), tags$b("4"), "Categorize"))
      )))
    }
    p <- req(previa())
    b <- req(base())
    novas <- sum(!p$shortCode %in% ler_cache()$shortCode)
    indicadores(
      indicador("Postagens nos arquivos", num(nrow(b)),
                tagList(sprintf("%d arquivo(s) · ", nrow(arquivos())),
                        downloadLink("baixar_unificada", "baixar base unificada")), "database"),
      indicador("Selecionadas", num(nrow(p)),
                if (identical(input$criterio, "aleatorio")) sprintf("%d%% sorteadas de cada candidato", input$proporcao)
                else sprintf("%d%% mais %s de cada candidato", input$proporcao, CRITERIOS_SELECAO[[input$criterio %||% "likes"]]),
                "filter", "destaque"),
      # ~8 s por fonte analisada + download e transcrição
      indicador("A classificar", num(novas),
                sprintf("~%d min · %d já no cache", ceiling(novas * 8 * length(input$fontes) / 60), nrow(p) - novas),
                "robot")
    )
  })

  # Mostra a prévia só quando há arquivos na lista
  output$tem_arquivos <- reactive(nrow(arquivos()) > 0)
  outputOptions(output, "tem_arquivos", suspendWhenHidden = FALSE)

  # Linha de status da chave no topo da barra lateral (abre o painel ao clicar)
  output$status_chave <- renderUI({
    versao_chave()
    tem <- nzchar(origem_chave())
    div(class = "status-linha mb-2",
        span(class = paste("bolinha", if (!tem) "off")),
        if (tem) "Chave da IA configurada" else "Falta a chave da IA",
        tags$a(href = "#", class = "ms-auto small",
               onclick = "Shiny.setInputValue('abrir_chave', Date.now()); return false;",
               if (tem) "ver" else "informar"))
  })
  observeEvent(input$abrir_chave, accordion_panel_open("acc_cat", "chave"))
  # Sem chave: o painel já abre sozinho
  observeEvent(versao_chave(), {
    if (!nzchar(origem_chave())) accordion_panel_open("acc_cat", "chave")
  })
  # Depois do primeiro arquivo, abre o painel de período
  observeEvent(nrow(arquivos()), {
    if (nrow(arquivos()) == 1) accordion_panel_open("acc_cat", "periodo")
  }, ignoreInit = TRUE)

  output$tabela_selecao <- renderTable({
    resumo_selecao(req(base()), req(previa()), input$periodo[1], input$periodo[2]) %>%
      transmute(Candidato = candidato,
                `Postagens no período` = postagens,
                `Primeira` = format(primeira, "%d/%m/%Y"), `Última` = format(ultima, "%d/%m/%Y"),
                Selecionadas = selecionadas)
  }, digits = 0)

  output$baixar_unificada <- downloadHandler(
    filename = function() "base_unificada.csv",
    content = function(file) write_excel_csv(base(), file, na = "")
  )

  output$aviso_av <- renderUI({
    if ("transcricao" %in% input$fontes && !pode_extrair_audio()) {
      div(class = "alert alert-warning small p-2",
          icon("triangle-exclamation"), " Para transcrever vídeos, instale o pacote ", code("av"),
          ": rode ", code('install.packages("av")'), " no R e abra o app de novo.")
    }
  })

  ultima_rodada <- reactiveVal(NULL)
  versao_midia <- reactiveVal(0)

  # ---- Baixar imagens, vídeos e áudios (sem IA, sem custo) ----
  # O download roda num processo R separado (R/download_midia.R): o app continua
  # respondendo, e dá para pausar, continuar ou parar. Só entra o que ainda falta.
  processo_dl <- reactiveVal(NULL)
  estado_dl <- reactiveVal(ler_estado_download())
  ultimo_status_dl <- reactiveVal(NULL)
  fila_validas <- reactiveVal(NULL)

  # Ao abrir: um download que ficou "rodando" (o programa foi fechado no meio) vira "pausado"
  local({
    e <- ler_estado_download()
    if (!is.null(e) && identical(e$status, "rodando")) { e$status <- "pausado"; gravar_estado_download(e); estado_dl(e) }
  })

  formatar_hora <- function(x) format(x, "%d/%m/%Y às %H:%M", tz = Sys.timezone())

  observeEvent(input$baixar_midia, {
    dados <- req(previa())
    if (nrow(dados) == 0) return(showNotification("Nenhuma postagem no período escolhido.", type = "warning"))
    if (identical(estado_dl()$status, "rodando")) return(showNotification("O download já está em andamento.", type = "message"))
    fila <- falta_midia(dados)
    if (nrow(fila) == 0) {
      return(showNotification("A mídia de todas as postagens selecionadas já foi baixada.", type = "message"))
    }
    expira <- expiracao_midia(fila)
    vencidas <- !is.na(expira) & expira < Sys.time()
    if (all(vencidas)) {
      showModal(modalDialog(
        title = tagList(icon("clock"), " Os links desta base expiraram"),
        p("Não dá para baixar a mídia: os links das imagens e vídeos expiraram em ", strong(formatar_hora(max(expira))), "."),
        p("O Instagram só libera a mídia por cerca de 24 horas depois da coleta no Apify. Colete a base de novo no Apify, ",
          "importe o arquivo novo (pode remover o antigo da lista) e clique em baixar logo em seguida."),
        p(class = "text-muted small", "As postagens já baixadas continuam guardadas e não são baixadas de novo."),
        easyClose = TRUE, footer = modalButton("Entendi")
      ))
      return()
    }
    if (any(vencidas)) {
      fila_validas(fila[!vencidas, ])
      showModal(modalDialog(
        title = tagList(icon("clock"), " Parte dos links expirou"),
        p(strong(sum(vencidas)), " de ", nrow(fila), " postagens têm links expirados (o Instagram libera a mídia por ",
          "cerca de 24 horas depois da coleta no Apify). Para elas, colete a base de novo."),
        p("As outras ", strong(sum(!vencidas)), " ainda podem ser baixadas",
          if (any(!is.na(expira[!vencidas]))) tagList(" até ", strong(formatar_hora(min(expira[!vencidas], na.rm = TRUE)))), "."),
        footer = tagList(modalButton("Cancelar"),
                         actionButton("baixar_validas", sprintf("Baixar as %d válidas", sum(!vencidas)), class = "btn-primary"))
      ))
      return()
    }
    comecar_download(fila)
  })
  observeEvent(input$baixar_validas, { removeModal(); comecar_download(req(fila_validas())) })

  comecar_download <- function(fila = NULL, inicio = 1L) {
    p <- tryCatch(iniciar_download_bg(fila, inicio), error = notificar_erro("Não foi possível iniciar o download:"))
    req(p)
    processo_dl(p)
    ultimo_status_dl("rodando")
    estado_dl(ler_estado_download())
  }

  # Acompanha o andamento (lê o arquivo de estado a cada segundo enquanto roda)
  observe({
    req(identical(estado_dl()$status, "rodando"))
    invalidateLater(1000, session)
    e <- ler_estado_download()
    p <- processo_dl()
    # O processo terminou sem registrar o fim (erro inesperado): fica pausado
    if (identical(e$status, "rodando") && !is.null(p) && !p$is_alive()) {
      e$status <- "pausado"; gravar_estado_download(e)
      showNotification(paste("O download parou inesperadamente. Clique em Continuar.",
                             "Detalhes em saidas/download/registro.txt."), type = "warning", duration = 10)
    }
    estado_dl(e)
    if (!identical(e$status, isolate(ultimo_status_dl()))) {
      ultimo_status_dl(e$status)
      versao_midia(isolate(versao_midia()) + 1)
      avisar_fim_download(e)
    }
  })

  avisar_fim_download <- function(e) {
    resumo <- sprintf("%d imagens, %d vídeos e %d áudios", e$imagens, e$videos, e$audios)
    if (identical(e$status, "terminado")) {
      showNotification(sprintf("Download concluído: %s%s.", resumo,
                               if (e$erros > 0) sprintf(" (%d arquivos falharam; clique em baixar de novo para tentar só o que falta)", e$erros) else ""),
                       type = if (e$erros > 0) "warning" else "message", duration = 12)
    } else if (identical(e$status, "expirado")) {
      showModal(modalDialog(
        title = tagList(icon("clock"), " Os links pararam de funcionar"),
        p("O Instagram recusou as últimas postagens (acesso negado). Os links desta base provavelmente expiraram: ",
          "eles valem cerca de 24 horas depois da coleta no Apify."),
        p("O que já foi baixado está salvo (", resumo, "). Colete a base de novo no Apify, importe-a e clique em baixar: ",
          "só o que falta será baixado."),
        easyClose = TRUE, footer = modalButton("Entendi")))
    } else if (identical(e$status, "pausado")) {
      showNotification(sprintf("Download pausado na postagem %d de %d. O que já foi baixado está salvo.", e$pos, e$total),
                       type = "message")
    } else if (identical(e$status, "parado")) {
      showNotification("Download interrompido. O que já foi baixado está salvo; clicando em baixar de novo, só o que falta é baixado.",
                       type = "message", duration = 8)
    }
  }

  observeEvent(input$pausar_midia, {
    pedir_pausa_download()
    showNotification("Pausando… o download para assim que terminar a postagem atual.", type = "message", duration = 4)
  })
  observeEvent(input$continuar_midia, {
    e <- ler_estado_download(); req(e)
    comecar_download(NULL, inicio = as.integer(e$pos) + 1L)
  })
  observeEvent(input$parar_midia, {
    e <- ler_estado_download()
    if (identical(e$status, "rodando")) {
      pedir_parada_download()
      showNotification("Parando… o download para assim que terminar a postagem atual.", type = "message", duration = 4)
    } else {
      e$status <- "parado"; gravar_estado_download(e); estado_dl(e); ultimo_status_dl("parado")
    }
  })
  session$onSessionEnded(function() {
    p <- isolate(processo_dl())
    if (!is.null(p) && p$is_alive()) pedir_pausa_download()
  })

  output$progresso_midia <- renderUI({
    e <- estado_dl()
    if (is.null(e) || !e$status %in% c("rodando", "pausado")) return(NULL)
    rodando <- identical(e$status, "rodando")
    pausando <- rodando && file.exists(arquivo_download("pausar"))
    div(class = "progresso-midia mb-2",
        div(class = "d-flex justify-content-between small mb-1",
            span(if (pausando) tagList(span(class = "giro-azul"), " Pausando…")
                 else if (rodando) tagList(span(class = "giro-azul"), " Baixando…") else tagList(icon("pause"), " Pausado")),
            span(tags$b(e$pos), sprintf(" de %d postagens", e$total))),
        div(class = "progress mb-1", style = "height: 6px",
            div(class = "progress-bar", style = sprintf("width: %d%%", round(100 * e$pos / max(1, e$total))))),
        div(class = "dica", sprintf("%d imagens · %d vídeos · %d áudios%s", e$imagens, e$videos, e$audios,
                                    if (e$erros > 0) sprintf(" · %d falhas", e$erros) else "")),
        div(class = "d-flex gap-2 mt-1",
            if (rodando) actionButton("pausar_midia", "Pausar", icon = icon("pause"), class = "btn-sm btn-outline-secondary")
            else actionButton("continuar_midia", "Continuar", icon = icon("play"), class = "btn-sm btn-outline-primary"),
            actionButton("parar_midia", "Parar", icon = icon("stop"), class = "btn-sm btn-outline-danger")))
  })

  output$status_midia <- renderUI({
    versao_midia()
    dados <- previa()
    if (is.null(dados) || nrow(dados) == 0) return(NULL)
    falta <- falta_midia(dados)
    faltam <- nrow(falta)
    expira <- if (faltam) expiracao_midia(falta) else as.POSIXct(NA)
    validade <- if (faltam && any(!is.na(expira))) {
      vencidas <- !is.na(expira) & expira < Sys.time()
      validas <- expira[!is.na(expira) & !vencidas]
      if (all(vencidas))
        div(class = "dica text-danger", icon("clock"), " Os links desta base expiraram em ", formatar_hora(max(expira, na.rm = TRUE)),
            ". Colete a base de novo no Apify para baixar a mídia.")
      else tagList(
        if (any(vencidas)) div(class = "dica text-danger", icon("clock"), sprintf(
          " %d postagens com links expirados: colete essa base de novo no Apify.", sum(vencidas))),
        if (length(validas)) div(class = "dica", icon("clock"), " Links das demais válidos até ", formatar_hora(min(validas)),
                                 " (cerca de 24 h depois da coleta no Apify)."))
    }
    tagList(
      div(class = "dica mb-1", icon(if (faltam) "circle-info" else "circle-check"), " ",
          if (faltam) sprintf("%d de %d postagens ainda sem mídia (ou sem o áudio do vídeo).", faltam, nrow(dados))
          else "Mídia de todas as postagens selecionadas já baixada."),
      validade)
  })

  observeEvent(input$rodar, {
    dados <- req(previa())
    if (nrow(dados) == 0) {
      showNotification("Nenhuma postagem no período escolhido.", type = "warning")
      return()
    }
    if (length(input$fontes) == 0) {
      showNotification("Marque pelo menos uma fonte para a IA analisar.", type = "warning")
      return()
    }
    faltam <- nrow(sem_midia(dados))
    if (faltam > 0 && any(c("imagem", "transcricao") %in% input$fontes)) {
      showModal(modalDialog(
        title = "Mídia ainda não baixada",
        p(faltam, " de ", nrow(dados), " postagens ainda não têm imagens nem vídeo baixados. ",
          "Sem eles, a IA analisa só a legenda dessas postagens."),
        p("Clique em ", strong("Baixar imagens, vídeos e áudios"), " antes, ou categorize assim mesmo."),
        footer = tagList(modalButton("Voltar"),
                         actionButton("rodar_mesmo_assim", "Categorizar assim mesmo", class = "btn-primary"))
      ))
      return()
    }
    categorizar(dados)
  })
  observeEvent(input$rodar_mesmo_assim, { removeModal(); categorizar(req(previa())) })

  modelos_em_uso <- function() {
    m <- c(texto = input$modelo)
    if ("imagem" %in% input$fontes) m["imagem"] <- input$modelo_imagem
    if ("transcricao" %in% input$fontes) m["transcricao"] <- input$modelo_transcricao
    m
  }
  nomes_uso <- c(texto = "Legenda e transcrição", imagem = "Imagens", transcricao = "Transcrição de áudio",
                 comentarios = "Comentários")

  output$status_modelos <- renderUI({
    m <- modelos_em_uso()
    probl <- conferir_modelos(m)
    if (is.null(probl)) return(p(class = "dica", icon("circle-info"), " Não deu para conferir os modelos agora (sem internet?)."))
    if (nrow(probl) == 0) return(p(class = "dica text-success", icon("circle-check"), " Modelos disponíveis no OpenRouter."))
    tagList(map(seq_len(nrow(probl)), \(i) p(class = "dica text-danger mb-1", icon("triangle-exclamation"), " ",
                                              strong(nomes_uso[[probl$uso[i]]]), ": ", code(probl$modelo[i]), " ", probl$problema[i], ".")))
  }) %>% bindEvent(input$modelo, input$modelo_imagem, input$modelo_transcricao, input$fontes)

  # Antes de categorizar: modelos que não existem ou não aceitam o conteúdo param tudo
  # no meio (erro 404). Melhor avisar antes, com sugestões.
  modelos_ok <- function() {
    probl <- conferir_modelos(modelos_em_uso())
    if (is.null(probl) || nrow(probl) == 0) return(TRUE)
    tipo <- c(texto = "text", imagem = "image", transcricao = "audio")
    sugeridos <- map(set_names(probl$uso), \(u) sugerir_modelos(tipo[[u]]))
    troca <- map_chr(sugeridos, \(x) x[1] %||% NA_character_)
    troca_modelos(troca[!is.na(troca)])
    showModal(modalDialog(
      title = tagList(icon("triangle-exclamation"), " Modelo de IA indisponível"),
      p("Antes de categorizar, troque no painel ", strong("Modelos de IA"), " (aba 1):"),
      tags$ul(map(seq_len(nrow(probl)), \(i) {
        sug <- sugeridos[[probl$uso[i]]]
        tags$li(strong(nomes_uso[[probl$uso[i]]]), ": ", code(probl$modelo[i]), " ", probl$problema[i], ".",
                if (length(sug)) tagList(br(), span(class = "small", "Opções que funcionam: ",
                                                    HTML(paste0("<code>", sug, "</code>", collapse = ", ")))))
      })),
      if (any(!is.na(troca))) p(class = "small text-muted", "O botão abaixo troca cada modelo indisponível pela primeira ",
                                 "opção da lista (conferida agora no OpenRouter). Depois, clique de novo em Categorizar."),
      easyClose = TRUE,
      footer = tagList(modalButton("Fechar"),
                       if (any(!is.na(troca))) actionButton("usar_sugeridos", "Usar os modelos sugeridos", class = "btn-primary"))))
    accordion_panel_open("acc_cat", "modelos")
    FALSE
  }
  # Modelo dos comentários: se não estiver disponível no OpenRouter, troca por um que
  # esteja (o da legenda, se servir; senão o primeiro sugerido) e avisa
  modelo_comentarios <- function() {
    atual <- isolate(input$com_modelo) %||% MODELO_PADRAO
    probl <- conferir_modelos(c(comentarios = atual))
    if (is.null(probl) || nrow(probl) == 0) return(atual)
    alternativa <- isolate(input$modelo)
    p2 <- conferir_modelos(c(comentarios = alternativa))
    if (is.null(p2) || nrow(p2) > 0) alternativa <- sugerir_modelos("text")[1]
    if (is.na(alternativa) || is.null(alternativa)) return(atual)
    updateTextInput(session, "com_modelo", value = alternativa)
    showNotification(sprintf("O modelo %s %s; os comentários serão classificados com %s.", atual, probl$problema[1], alternativa),
                     type = "warning", duration = 10)
    alternativa
  }

  troca_modelos <- reactiveVal(character())
  campo_modelo <- c(texto = "modelo", imagem = "modelo_imagem", transcricao = "modelo_transcricao")
  observeEvent(input$usar_sugeridos, {
    t <- troca_modelos()
    for (u in names(t)) updateTextInput(session, campo_modelo[[u]], value = t[[u]])
    # O modelo dos comentários segue o da legenda, se estiver indisponível
    if ("texto" %in% names(t)) {
      pc <- conferir_modelos(c(comentarios = input$com_modelo %||% ""))
      if (!is.null(pc) && nrow(pc) > 0) updateTextInput(session, "com_modelo", value = t[["texto"]])
    }
    removeModal()
    showNotification(paste0("Modelos trocados: ", paste(sprintf("%s → %s", nomes_uso[names(t)], t), collapse = "; "),
                            ". Clique em Categorizar de novo."), type = "message", duration = 10)
  })

  # Os modelos escolhidos ficam salvos (valem para todos os projetos)
  observe({
    m <- ler_modelos_salvos()
    for (campo in names(m)) if (campo %in% c("modelo", "modelo_imagem", "modelo_transcricao", "com_modelo"))
      updateTextInput(session, campo, value = m[[campo]])
  }) %>% bindEvent(TRUE, once = TRUE)
  observe({
    req(input$modelo, input$modelo_imagem, input$modelo_transcricao)
    salvar_modelos(list(modelo = input$modelo, modelo_imagem = input$modelo_imagem,
                        modelo_transcricao = input$modelo_transcricao, com_modelo = input$com_modelo %||% input$modelo))
  }) %>% bindEvent(input$modelo, input$modelo_imagem, input$modelo_transcricao, input$com_modelo, ignoreInit = TRUE)

  categorizar <- function(dados) {
    if (!modelos_ok()) return()
    completar_candidatos_info(unique(dados$candidato))

    resultado <- tryCatch(
      withProgress(message = "Categorizando postagens", value = 0, {
        classificar_base(
          dados,
          modelos = list(texto = input$modelo, imagem = input$modelo_imagem,
                         transcricao = input$modelo_transcricao),
          fontes = input$fontes, baixar = FALSE,
          progresso = \(i, n, msg) setProgress(i / n, detail = sprintf("Postagem %d de %d — %s", i, n, msg))
        )
      }),
      error = notificar_erro("A categorização parou (o que já foi feito está salvo; clique de novo para continuar):")
    )
    req(resultado)

    id <- basename(criar_rodada(resultado, input$periodo[1], input$periodo[2],
                                input$proporcao / 100, input$modelo, input$criterio %||% "likes"))
    # Versão demo dos comentários: os primeiros de cada postagem, que já vêm na planilha
    tryCatch(salvar_comentarios(comentarios_da_planilha(dados)),
             error = notificar_erro("Não foi possível guardar os comentários da planilha:"))
    ultima_rodada(list(id = id, dados = resultado))
    atualizar_listas(id)
    falhas <- attr(resultado, "falhas") %||% character()
    if (length(falhas)) {
      showModal(modalDialog(
        title = tagList(icon("triangle-exclamation"), " Categorização concluída, com pendências"),
        p(sprintf("%d de %d postagens ficaram sem resposta do OpenRouter (tempo esgotado ou serviço instável) e foram puladas. ",
                  length(falhas), nrow(resultado)),
          "As demais estão prontas para a validação."),
        p("Clique de novo em ", strong("Categorizar postagens"), " para tentar só as que faltaram: o que já foi feito não é refeito ",
          "nem cobrado de novo."),
        easyClose = TRUE, footer = modalButton("Entendi")))
    } else {
      showNotification("Categorização concluída!", type = "message")
    }
  }

  output$resultado <- renderUI({
    r <- req(ultima_rodada())
    d <- r$dados
    sem_sugestao <- sum(rowSums(as.matrix(d[paste0("ia_sugestao_", CHAVES)]) == 1, na.rm = TRUE) == 0)
    card(
      card_header(class = "ok", icon("circle-check"), " Categorização concluída"),
      card_body(
        p("Rodada ", code(r$id), " com ", nrow(d), " postagens · ",
          sum(d$n_imagens), " imagens e ", sum(d$tem_video), " vídeos salvos em ", code("midia/"), "."),
        if (sem_sugestao > 0)
          p(class = "text-muted small", sem_sugestao, " postagem(ns) sem nenhuma subcategoria sugerida pela IA; ",
            "confira-as na validação."),
        div(actionButton("ir_validacao", "Ir para a validação", icon = icon("arrow-right"),
                         class = "btn-primary")),
        tags$details(
          class = "mt-3",
          tags$summary(class = "small text-muted", "Ver a sugestão da IA por candidato"),
          p(class = "dica mt-2", "Subcategorias marcadas por pelo menos metade das fontes."),
          tableOutput("tabela_categorias"))
      )
    )
  })

  output$tabela_categorias <- renderTable({
    d <- req(ultima_rodada())$dados
    map(CHAVES, \(k) d %>% filter(.data[[paste0("ia_sugestao_", k)]] == 1) %>% count(candidato) %>%
          mutate(Categoria = categoria_de(k), Subcategoria = rotulo_de(k))) %>%
      bind_rows() %>%
      pivot_wider(names_from = candidato, values_from = n, values_fill = 0) %>%
      mutate(Total = rowSums(across(where(is.numeric))))
  }, digits = 0)

  observeEvent(input$ir_validacao, nav_select("abas", "validacao"))

  # =======================================================
  # 2 · VALIDAÇÃO
  # =======================================================

  versao_val <- reactiveVal(0)   # muda a cada validação salva/sincronizada
  posicao <- reactiveVal(1)

  dados_val <- reactive({
    versao_val()
    req(rodada_existe(input$rodada_val))
    base_validada_rodada(input$rodada_val) %>% arrange(candidato, data)
  })

  pendente <- function(d) !d$validada

  # Ao trocar de rodada: vai para a primeira pendente (e sincroniza se for remota)
  observeEvent(input$rodada_val, {
    req(rodada_existe(input$rodada_val))
    if (isTRUE(ler_rodada(input$rodada_val)$remota) && remota_configurada()) {
      tryCatch(sincronizar_google(input$rodada_val), error = function(e) NULL)
      versao_val(versao_val() + 1)
    }
    posicao(which(pendente(isolate(dados_val())))[1] %|% 1)
  })

  output$progresso_val <- renderUI({
    d <- dados_val()
    feitas <- sum(!pendente(d))
    tagList(
      div(class = "d-flex justify-content-between small mb-1",
          span(class = "text-muted", "Progresso"), span(tags$b(feitas), sprintf(" de %d", nrow(d)))),
      div(class = "progress mb-3", style = "height: 6px",
          div(class = "progress-bar", style = sprintf("width: %d%%", round(100 * feitas / max(1, nrow(d))))))
    )
  })

  ir_para <- function(direcao) {
    d <- dados_val()
    opcoes <- if (isTRUE(input$so_pendentes)) which(pendente(d)) else seq_len(nrow(d))
    atual <- posicao()
    destino <- if (direcao > 0) opcoes[opcoes > atual][1] else tail(opcoes[opcoes < atual], 1)
    if (length(destino) == 0 || is.na(destino)) {
      # Sem mais à frente: volta para a primeira pendente, se ainda houver
      primeira <- which(pendente(d))[1]
      if (direcao > 0 && !is.na(primeira) && primeira != atual) {
        posicao(primeira)
      } else {
        showNotification(if (direcao > 0) "Não há mais postagens pendentes." else "Esta é a primeira.",
                         type = "message")
      }
    } else {
      posicao(destino)
    }
  }
  observeEvent(input$val_proxima, ir_para(1))
  observeEvent(input$val_anterior, ir_para(-1))

  postagem_atual <- reactive({
    d <- dados_val()
    req(nrow(d) > 0)
    d[min(posicao(), nrow(d)), ]
  })

  # Seleção inicial: a validação já salva ou, se pendente, a sugestão da IA
  selecao_inicial <- function(r) {
    if (isTRUE(r$validada)) chaves_marcadas(r, "final_") else chaves_marcadas(r, "ia_sugestao_")
  }

  # Quando não há mais pendentes: aviso com o caminho para o relatório
  output$conclusao_val <- renderUI({
    d <- dados_val()
    req(nrow(d) > 0, !any(pendente(d)))
    div(class = "alert alert-success d-flex justify-content-between align-items-center flex-wrap gap-2",
        div(icon("circle-check"), tags$b(" Validação concluída: "),
            sprintf("as %d postagens desta rodada foram validadas. ", nrow(d)),
            actionLink("ver_acuracia", "Ver a acurácia da IA")),
        actionButton("ir_relatorio", "Ir para o relatório", icon = icon("arrow-right"),
                     class = "btn-success"))
  })

  ir_para_relatorio <- function() {
    removeModal()
    nav_select("abas", "relatorio")
  }
  observeEvent(input$ir_relatorio, ir_para_relatorio())
  observeEvent(input$ir_relatorio_modal, ir_para_relatorio())
  observeEvent(input$ver_acuracia, { removeModal(); nav_select("sub_validacao", "Acurácia da IA") })
  observeEvent(input$ver_acuracia_modal, { removeModal(); nav_select("sub_validacao", "Acurácia da IA") })

  output$aviso_remoto <- renderUI({
    id <- req(input$rodada_val)
    req(rodada_existe(id))
    if (!isTRUE(ler_rodada(id)$remota)) return(NULL)
    div(class = "alert alert-info small",
        icon("people-group"), " Esta rodada também está na Planilha Google. As validações feitas pelo link ",
        "aparecem aqui ao clicar em ", tags$b("Trazer validações"), " (aba Validação compartilhada).")
  })

  output$cartao_validacao <- renderUI({
    if (length(rodadas()) == 0) {
      return(div(class = "p-4 text-muted", "Nenhuma rodada ainda. Faça a categorização na aba 1."))
    }
    d <- dados_val()
    r <- postagem_atual()
    i <- min(posicao(), nrow(d))
    transcricao <- if (!texto_vazio(r$transcricao)) r$transcricao else NULL

    session$sendCustomMessage("instagram", list())

    tagList(
      div(class = "d-flex justify-content-between align-items-center flex-wrap gap-2 mb-3",
          div(tags$b(r$candidato), " · ", format(as.Date(r$data), "%d/%m/%Y"), " · ",
              span(class = "text-muted", r$shortCode, " · ", r$formato)),
          div(sprintf("%d de %d", i, nrow(d)),
              if (r$validada) span(class = "badge bg-success ms-2", "validada") else
                span(class = "badge bg-secondary ms-2", "pendente"))),
      layout_columns(
        col_widths = c(5, 7),
        div(midia_postagem(r),
            div(class = "mt-2",
                span(class = "pill", "♥ ", num(r$likes)),
                span(class = "pill", "💬 ", num(r$comentarios)),
                if (!is.na(r$url)) tags$a(class = "pill", href = r$url, target = "_blank", "Instagram ↗"))),
        div(
          div(class = "rotulo-secao", "Legenda"),
          div(class = "legenda", r$caption %|% "Sem legenda"),
          if (!is.null(transcricao))
            tags$details(tags$summary(class = "rotulo-secao", "Transcrição do vídeo"),
                         div(class = "legenda", transcricao))
          else if (!is.na(r$transcricao))
            div(class = "rotulo-secao", "Vídeo: ", span(class = "text-muted", r$transcricao)),
          div(class = "rotulo-secao d-flex justify-content-between",
              span("Classificação"), span(id = "contador-final")),
          tabela_validacao(r, selecao_inicial(r)),
          div(class = "small text-muted mt-1",
              span(class = "ponto on"), " = a IA marcou nesta fonte · — = a postagem não tem esta fonte · ",
              "Os interruptores começam com a sugestão da IA (o que pelo menos metade das fontes marcou).")
        )
      ),
      div(class = "d-flex justify-content-between align-items-center flex-wrap gap-2 mt-3 pt-3 border-top",
          div(radioButtons("v_fmt", "Formato", inline = TRUE,
                           c(set_names("manter", paste0("Manter (", r$formato %|% "—", ")")),
                             "Produzido por IA" = "ia"),
                           selected = if (identical(r$formato, "Produzido por IA")) "ia" else "manter")),
          div(class = "d-flex gap-2 flex-wrap",
              tags$button(id = "v_sugestao", type = "button", class = "btn btn-outline-secondary btn-sm",
                          icon("wand-magic-sparkles"), " Sugestão da IA"),
              tags$button(id = "v_nenhuma", type = "button", class = "btn btn-outline-secondary btn-sm",
                          "Nenhuma se aplica"))),
      div(class = "d-flex justify-content-between mt-3",
          actionButton("val_anterior", "Anterior", icon = icon("chevron-left")),
          div(actionButton("val_proxima", "Pular", icon = icon("forward")),
              actionButton("val_confirmar", "Confirmar e próxima", icon = icon("check"),
                           class = "btn-primary"),
              actionButton("val_aceitar_todas", "Aceitar classificação da IA", icon = icon("check-double"),
                           class = "btn-outline-success",
                           title = "Aceita a classificação da IA de todas as postagens pendentes e de todos os comentários da rodada")))
    )
  })

  observeEvent(input$val_confirmar, {
    r <- postagem_atual()
    escolha <- input$v_final
    final <- if (!is.null(escolha) && identical(escolha$sc, r$shortCode)) unlist(escolha$chaves) else selecao_inicial(r)
    final <- intersect(final %||% character(), CHAVES)
    formato_original <- ler_classificados(input$rodada_val) %>% filter(shortCode == r$shortCode) %>% pull(formato)
    salvar_validacao(
      input$rodada_val, r$shortCode, final,
      formato = if (identical(input$v_fmt, "ia")) "Produzido por IA" else formato_original[1],
      avaliador = input$avaliador
    )
    versao_val(versao_val() + 1)

    # Acabaram as pendentes: oferece ver a acurácia e ir para os comentários
    if (!any(pendente(dados_val()))) {
      showModal(modalDialog(
        title = tagList(icon("circle-check"), " Validação concluída"),
        sprintf("Todas as %d postagens da rodada foram validadas.", nrow(dados_val())),
        footer = tagList(
          modalButton("Continuar revisando"),
          actionButton("ver_acuracia_modal", "Ver acurácia da IA", icon = icon("bullseye")),
          actionButton("ir_relatorio_modal", "Ir para o relatório",
                       icon = icon("arrow-right"), class = "btn-primary")
        ),
        easyClose = TRUE
      ))
      return()
    }
    ir_para(1)
  })

  # ---- Aceitar a classificação da IA: postagens e comentários, de uma vez ----
  # 1. postagens pendentes ficam com a sugestão da IA;
  # 2. comentários ainda sem classificação são classificados pela IA (opcional);
  # 3. a classificação da IA dos comentários passa a valer como validada.
  observeEvent(input$val_aceitar_todas, {
    d <- dados_val()
    n_posts <- sum(pendente(d))
    b <- base_comentarios(d$shortCode)
    sem_ia <- sum(is.na(b$valencia_ia)); a_validar <- sum(!b$validado & !is.na(b$valencia_ia))
    if (n_posts + sem_ia + a_validar == 0) {
      return(showNotification("Tudo já foi aceito ou validado nesta rodada.", type = "message"))
    }
    showModal(modalDialog(
      title = tagList(icon("check-double"), " Aceitar a classificação da IA"),
      tags$ul(
        tags$li(strong(n_posts), " postagens pendentes ficam com a categorização sugerida pela IA."),
        tags$li(strong(num(a_validar)), " comentários já classificados pela IA passam a valer como validados."),
        if (sem_ia > 0) tags$li(strong(num(sem_ia)), " comentários ainda não foram classificados pela IA.")
      ),
      if (sem_ia > 0) checkboxInput("aceitar_classificar", sprintf(
        "Classificar agora com IA esses %s comentários e aceitar também (≈ %d min)", num(sem_ia),
        max(1, ceiling(sem_ia / COMENTARIOS_POR_LOTE * 8 / 60))), TRUE),
      p(class = "text-muted small", "Fica registrado como \"IA (aceita)\". As postagens e os comentários já validados ",
        "por você não mudam, e dá para revisar qualquer um depois."),
      footer = tagList(modalButton("Cancelar"),
                       actionButton("confirmar_aceitar_todas", "Aceitar e ir para o relatório", icon = icon("check-double"),
                                    class = "btn-success"))
    ))
  })
  observeEvent(input$confirmar_aceitar_todas, {
    removeModal()
    id <- input$rodada_val
    n_posts <- tryCatch(aceitar_sugestoes_ia(id), error = notificar_erro("Não foi possível aceitar as postagens:"))
    req(!is.null(n_posts))
    versao_val(versao_val() + 1)
    n_class <- 0
    if (isTRUE(input$aceitar_classificar)) {
      p <- posts_com() %>% filter(com_salvos > com_classificados)
      total <- sum(p$com_salvos - p$com_classificados)
      tryCatch(withProgress(message = "Classificando os comentários com IA", value = 0, {
        for (i in seq_len(nrow(p))) {
          post <- p[i, ] %>% mutate(subcategorias = categorias_txt)
          classificar_valencia_postagem(post, modelo_comentarios(), progresso = \(n) {
            n_class <<- n_class + n
            setProgress(n_class / max(1, total), detail = sprintf("Postagem %d de %d · %s de %s comentários",
                                                                  i, nrow(p), num(n_class), num(total)))
          })
        }
      }), error = notificar_erro("A classificação dos comentários parou (o que já foi feito está salvo; clique de novo para continuar):"))
    }
    n_com <- aceitar_valencia_ia(dados_val()$shortCode)
    versao_com(versao_com() + 1)
    showNotification(sprintf("Aceitos: %d postagens e %s comentários%s.", n_posts, num(n_com),
                             if (n_class) sprintf(" (%s classificados agora pela IA)", num(n_class)) else ""),
                     type = "message", duration = 10)
    nav_select("abas", "relatorio")
  })

  # ---- Comentários da postagem (continuação da validação) ----
  pagina_cv <- reactiveVal(1)
  POR_PAGINA_CV <- 25
  observeEvent(postagem_atual()$shortCode, pagina_cv(1), ignoreInit = TRUE)

  comentarios_atual <- reactive({
    versao_com()
    r <- postagem_atual()
    base_comentarios(r$shortCode) %>% arrange(desc(coalesce(as.numeric(curtidas), 0)))
  })

  output$comentarios_val <- renderUI({
    if (length(rodadas()) == 0) return(NULL)
    r <- postagem_atual()
    com <- comentarios_atual()
    total <- max(coalesce(as.numeric(r$comentarios), 0), nrow(com))
    margem_alvo <- (input$cv_margem %||% 5) / 100
    pr <- precisao_indice(com$valencia, total, margem_alvo)
    pv <- precisao_indice(com$valencia_final, total, margem_alvo)
    n_planilha <- sum(com$origem %in% "planilha"); n_apify <- sum(com$origem %in% "apify")
    pendentes_ia <- sum(is.na(com$valencia_ia))
    paginas <- max(1, ceiling(nrow(com) / POR_PAGINA_CV))
    pag <- min(pagina_cv(), paginas)
    visiveis <- if (nrow(com)) com[((pag - 1) * POR_PAGINA_CV + 1):min(nrow(com), pag * POR_PAGINA_CV), ] else com
    dec <- function(x) formatC(x, format = "f", digits = 2, decimal.mark = ",")
    fmt_m <- function(m) if (is.na(m)) "—" else paste0("±", dec(m))

    linha_comentario <- function(c, k) {
      escolhido <- coalesce(c$valencia_final, c$valencia_ia, "")
      div(class = "cv-item",
          div(class = "cv-texto", c$texto %|% "(sem texto)",
              div(class = "cv-meta", sprintf("@%s · %s curtida(s) · ", coalesce(c$usuario, "?"), num(coalesce(as.numeric(c$curtidas), 0))),
                  span(class = "text-muted", if (identical(c$origem, "planilha")) "da planilha" else "do Apify"),
                  if (!is.na(c$valencia_ia)) span(class = paste0("badge ms-2 cv-ia cv-", c$valencia_ia), "IA: ", VALENCIAS[[c$valencia_ia]]),
                  if (isTRUE(c$validado)) span(class = "badge bg-success ms-1", "validado"))),
          radioButtons(paste0("cv_", k), NULL, inline = TRUE,
                       choices = set_names(names(VALENCIAS), VALENCIAS),
                       selected = if (nzchar(escolhido)) escolhido else character(0)))
    }

    card(
      class = "mt-3",
      card_header(icon("comments"), " Comentários desta postagem"),
      card_body(
        indicadores(
          indicador("Comentários no Instagram", num(total), sprintf("%s salvos (%d da planilha · %d do Apify)",
                                                                       num(nrow(com)), n_planilha, n_apify), "comments"),
          indicador("Classificados", num(pr$n), sprintf("%s validados · índice %s", num(pv$n),
                                                          if (is.na(pr$indice)) "—" else formatC(pr$indice, format = "f", digits = 2, decimal.mark = ",")),
                    "robot"),
          indicador("Margem de erro com a amostra atual", fmt_m(pr$margem),
                    if (is.na(pr$margem)) "sem comentários classificados" else
                      sprintf("IC 95%%: %s a %s · %s de %s comentários · só validados: %s",
                              dec(max(0, pr$indice - pr$margem)), dec(min(1, pr$indice + pr$margem)),
                              num(pr$n), num(total), fmt_m(pv$margem)),
                    "bullseye", if (!is.na(pr$margem) && pr$margem <= margem_alvo) "destaque" else NULL)
        ),
        if (pendentes_ia > 0)
          div(class = "alert alert-warning small py-2 mt-2 mb-0", icon("triangle-exclamation"), " ",
              strong(num(pendentes_ia)), " comentários desta postagem ainda não foram classificados pela IA. ",
              "Use “Classificar com IA” abaixo ou “Aceitar classificação da IA”, que classifica e aceita tudo de uma vez."),
        div(class = "cv-amostra small",
            icon("calculator"),
            HTML(sprintf(paste0(" <b>Amostra representativa</b> (margem de ±%s): <b>%s</b> comentários classificados de %s%s ",
                                "<b>Amostra atual</b>: %s comentários, margem de %s."),
                         dec(margem_alvo), num(pr$necessarios), num(total),
                         if (pr$faltam > 0) paste0(" — faltam <b>", num(pr$faltam), "</b>.") else " (já atingida).",
                         num(pr$n), fmt_m(pr$margem)))),
        div(class = "cv-acoes",
            actionButton("cv_classificar", sprintf("Classificar com IA (%d pendentes)", pendentes_ia), icon = icon("robot"),
                         class = "btn-sm btn-outline-primary", disabled = if (pendentes_ia == 0) "disabled" else NULL),
            div(class = "cv-baixar",
                span(class = "small", "Baixar mais"),
                numericInput("cv_mais", NULL, value = max(10, pr$faltam), min = 1, step = 10, width = "90px"),
                actionButton("cv_baixar", "pelo Apify", icon = icon("cloud-arrow-down"), class = "btn-sm btn-outline-primary")),
            actionButton("cv_aceitar_post", "Aceitar a IA nos comentários desta postagem", icon = icon("check"),
                         class = "btn-sm btn-outline-success")),
        if (nrow(com) == 0)
          p(class = "text-muted mt-2", "Esta postagem ainda não tem comentários salvos. Baixe pelo Apify para classificá-los.")
        else tagList(
          div(class = "cv-lista mt-2", imap(split(visiveis, seq_len(nrow(visiveis))), \(c, k) linha_comentario(c, k))),
          div(class = "d-flex justify-content-between align-items-center mt-2",
              div(actionButton("cv_pag_ant", NULL, icon = icon("chevron-left"), class = "btn-sm"),
                  span(class = "small mx-2", sprintf("Página %d de %d", pag, paginas)),
                  actionButton("cv_pag_prox", NULL, icon = icon("chevron-right"), class = "btn-sm")),
              actionButton("cv_salvar", "Salvar validação desta página", icon = icon("floppy-disk"), class = "btn-sm btn-primary"))
        )
      )
    )
  })

  observeEvent(input$cv_pag_ant, pagina_cv(max(1, pagina_cv() - 1)))
  observeEvent(input$cv_pag_prox, pagina_cv(min(ceiling(nrow(comentarios_atual()) / POR_PAGINA_CV), pagina_cv() + 1)))

  observeEvent(input$cv_salvar, {
    com <- comentarios_atual()
    pag <- pagina_cv()
    visiveis <- com[((pag - 1) * POR_PAGINA_CV + 1):min(nrow(com), pag * POR_PAGINA_CV), ]
    escolhas <- map_chr(seq_len(nrow(visiveis)), \(k) input[[paste0("cv_", k)]] %||% NA_character_)
    mudou <- !is.na(escolhas) & (is.na(visiveis$valencia_final) | escolhas != coalesce(visiveis$valencia_final, ""))
    if (!any(mudou)) return(showNotification("Nada novo para salvar nesta página.", type = "message"))
    salvar_validacao_comentarios(visiveis$comentario_id[mudou], visiveis$shortCode[mudou], escolhas[mudou], input$avaliador)
    versao_com(versao_com() + 1)
    showNotification(sprintf("%d comentários validados.", sum(mudou)), type = "message")
    if (pag * POR_PAGINA_CV < nrow(com)) pagina_cv(pag + 1)
  })

  observeEvent(input$cv_classificar, {
    r <- postagem_atual()
    post <- r %>% mutate(subcategorias = if (validada) subcategorias else
      paste(rotulo_de(chaves_marcadas(r, "ia_sugestao_")), collapse = " · "), candidato = nome_completo(candidato))
    n <- tryCatch(withProgress(message = "Classificando os comentários desta postagem…", value = 0.3,
                               classificar_valencia_postagem(post, modelo_comentarios())),
                  error = notificar_erro("A classificação parou (o que já foi feito está salvo):"))
    versao_com(versao_com() + 1)
    if (!is.null(n)) showNotification(sprintf("%d comentários classificados.", n), type = "message")
  })

  observeEvent(input$cv_baixar, {
    r <- postagem_atual()
    if (!tem_chave_apify()) {
      showNotification("Informe a chave do Apify na aba 3 (painel Coletar comentários).", type = "warning", duration = 8)
      return()
    }
    com <- comentarios_atual()
    mais <- max(1, round(input$cv_mais %||% 10))
    # O Apify devolve os primeiros comentários: pede os já coletados por ele + os novos
    limite <- sum(com$origem %in% "apify") + mais
    custo <- custo_maximo_apify(1, limite, input$com_preco %||% APIFY_PRECO_MIL)
    showModal(modalDialog(
      title = "Baixar mais comentários",
      p("Pedir ao Apify até ", strong(num(limite)), " comentários desta postagem (", num(mais), " novos, além dos ",
        num(limite - mais), " já coletados por ele)."),
      p("Custo máximo estimado: ", strong(sprintf("US$ %.2f", custo)),
        ". O Apify cobra pelo total coletado, inclusive os que já estavam salvos."),
      footer = tagList(modalButton("Cancelar"),
                       actionButton("cv_confirmar_baixar", "Baixar", icon = icon("cloud-arrow-down"), class = "btn-primary"))
    ))
  })
  observeEvent(input$cv_confirmar_baixar, {
    removeModal()
    r <- postagem_atual()
    com <- comentarios_atual()
    limite <- sum(com$origem %in% "apify") + max(1, round(input$cv_mais %||% 10))
    res <- tryCatch(
      withProgress(message = "Coletando comentários no Apify…", value = 0.2, {
        d <- coletar_comentarios_apify(r$url, limite, input$com_preco %||% APIFY_PRECO_MIL,
                                       progresso = \(msg) setProgress(detail = msg))
        salvar_comentarios(d)
      }),
      error = notificar_erro("A coleta não deu certo:")
    )
    req(res)
    versao_com(versao_com() + 1)
    showNotification(sprintf("%s comentários novos.", num(sum(res$novos))), type = "message")
  })

  observeEvent(input$cv_aceitar_post, {
    n <- aceitar_valencia_ia(postagem_atual()$shortCode)
    versao_com(versao_com() + 1)
    showNotification(if (n) sprintf("%d comentários aceitos com a classificação da IA.", n)
                     else "Não há comentários classificados pela IA aguardando validação.", type = "message")
  })

  output$baixar_validada <- downloadHandler(
    filename = function() paste0("base_validada_", input$rodada_val, ".csv"),
    content = function(file) exportar_base_validada(input$rodada_val, file)
  )

  # ---- Acurácia da IA ------------------------------------
  output$painel_acuracia <- renderUI({
    d <- dados_val()
    if (sum(d$validada) == 0) {
      return(div(class = "p-4 text-muted", "A acurácia aparece aqui assim que houver postagens validadas."))
    }
    a <- acuracia(d)
    comb <- a %>% filter(fonte == "IA combinada")
    pct0 <- function(x) if (is.na(x)) "—" else paste0(round(100 * x), "%")
    tagList(
      p(class = "text-muted",
        "Calculada sobre as ", tags$b(sum(d$validada)), " postagens já validadas desta rodada. ",
        tags$b("Acurácia"), " = de tudo o que a IA marcou, quanto a validação humana manteve."),
      indicadores(
        indicador("Acurácia (IA combinada)", pct0(comb$acuracia),
                  sprintf("%d de %d marcações confirmadas", comb$acertos, comb$marcadas), "bullseye", "destaque"),
        indicador("Cobertura", pct0(comb$cobertura),
                  "das subcategorias finais a IA já tinha marcado", "magnifying-glass"),
        indicador("Postagens 100% certas", pct0(comb$exatas),
                  "a IA acertou exatamente o conjunto final", "circle-check")
      ),
      accordion(
        class = "principal", open = "fontes", multiple = TRUE,
        accordion_panel(
          "Por fonte", value = "fontes", icon = icon("layer-group"),
          tableOutput("tabela_acuracia_fontes"),
          p(class = "dica",
            "IA combinada = subcategorias marcadas por pelo menos metade das fontes (é a sugestão que já vem ligada na validação).")),
        accordion_panel("Por subcategoria (IA combinada)", value = "subs", icon = icon("list"),
                        tableOutput("tabela_acuracia_subs"))
      ),
      div(downloadButton("baixar_acuracia", "Baixar acurácia (.csv)", class = "btn-sm btn-light"))
    )
  })

  formatar_pct <- function(x) ifelse(is.na(x), "—", paste0(round(100 * x, 1), "%"))

  output$tabela_acuracia_fontes <- renderTable({
    acuracia(dados_val()) %>%
      transmute(Fonte = fonte, `Postagens` = postagens, `Marcações da IA` = marcadas,
                `Confirmadas` = acertos, `Acurácia` = formatar_pct(acuracia),
                `Cobertura` = formatar_pct(cobertura), `Postagens 100% certas` = formatar_pct(exatas))
  }, digits = 0)

  output$tabela_acuracia_subs <- renderTable({
    acuracia_por_subcategoria(dados_val()) %>%
      transmute(Categoria = categoria, Subcategoria = subcategoria, `IA marcou` = ia_marcou,
                `Confirmadas` = confirmadas, `Acrescentadas pela validação` = acrescentadas,
                `Acurácia` = formatar_pct(acuracia))
  }, digits = 0)

  output$baixar_acuracia <- downloadHandler(
    filename = function() paste0("acuracia_", input$rodada_val, ".csv"),
    content = function(file) {
      d <- dados_val()
      bind_rows(acuracia(d) %>% mutate(nivel = "fonte"),
                acuracia_por_subcategoria(d) %>% mutate(nivel = "subcategoria")) %>%
        write_csv(file, na = "")
    }
  )

  # ---- Excluir rodada --------------------------------------
  observeEvent(input$excluir_rodada, {
    id <- req(input$rodada_val)
    prog <- progresso_rodada(id)
    showModal(modalDialog(
      title = "Excluir esta rodada?",
      p(tags$b(rotulo_rodada(id)), sprintf(" — %d postagens, %d validadas.", prog$total, prog$feitas)),
      p("A classificação e as validações desta rodada serão apagadas. As imagens e vídeos baixados ",
        "continuam em ", code("midia/"), ". Esta ação não pode ser desfeita."),
      footer = tagList(modalButton("Cancelar"),
                       actionButton("confirmar_excluir_rodada", "Excluir rodada", class = "btn-danger")),
      easyClose = TRUE
    ))
  })
  observeEvent(input$confirmar_excluir_rodada, {
    excluir_rodada(input$rodada_val)
    removeModal()
    atualizar_listas()
    versao_val(versao_val() + 1)
    showNotification("Rodada excluída.", type = "message")
  })

  # ---- Validação compartilhada (Planilha Google) ---------
  versao_remota <- reactiveVal(0)
  status_remoto <- reactiveVal(NULL)
  editando_remota <- reactiveVal(FALSE)   # formulário do passo 1 aberto para trocar o link
  observeEvent(input$refazer_config, editando_remota(TRUE))
  observeEvent(input$cancelar_config, editando_remota(FALSE))

  output$painel_remoto <- renderUI({
    versao_remota()
    cfg <- ler_config_remota()
    configurada <- remota_configurada()
    id <- input$rodada_val
    enviada <- rodada_existe(id) && isTRUE(ler_rodada(id)$remota)
    st <- status_remoto()

    editando <- !configurada || editando_remota()
    feitos <- c(configurada, enviada, FALSE, FALSE)
    tagList(
      p(class = "text-muted small",
        "Para várias pessoas validarem ao mesmo tempo, cada uma no seu computador, por um link. ",
        "As postagens e as respostas ficam numa Planilha Google no seu Drive. Clique num passo para abri-lo."),
      if (configurada && !editando)
        div(class = "d-flex align-items-center gap-2 flex-wrap small border rounded-3 px-3 py-2 mb-3 bg-white",
            span(class = "bolinha"), tags$b("Planilha conectada:"),
            code(class = "text-break", cfg$url),
            actionLink("refazer_config", tagList(icon("pen"), " Trocar o link"), class = "ms-auto")),

      accordion(
      class = "principal passos", multiple = TRUE,
      # Abre o primeiro passo que falta (e o 4, quando já há andamento para mostrar)
      open = unique(c(if (editando) "passo1", paste0("passo", which(!feitos)[1]), if (enviada) c("passo3", "passo4"))),
      passo(1, "Preparar a planilha (só na primeira vez)", feito = configurada,
            if (configurada && !editando)
              p(class = "small mb-2", "Planilha conectada (veja o link acima)."),
            if (configurada && editando)
              div(class = "small mb-2",
                  "Cole o link novo abaixo e clique em Conectar e testar. ",
                  actionLink("cancelar_config", "Cancelar")),
            if (editando) tagList(
              tags$ol(class = "small",
                tags$li("No Google Drive, crie uma ", tags$b("Planilha Google"), " nova."),
                tags$li("Na planilha, abra ", tags$b("Extensões → Apps Script"), "."),
                tags$li("Apague o que estiver em ", code("Código.gs"), " e cole o conteúdo do arquivo ",
                        downloadLink("baixar_codigo_gs", "Codigo.gs"), "."),
                tags$li("Clique em ", tags$b("+ → HTML"), ", dê o nome ", code("Validador"),
                        " e cole o conteúdo de ", downloadLink("baixar_validador_html", "Validador.html"), "."),
                tags$li("Clique em ", tags$b("Implantar → Nova implantação → App da Web"), ", com ",
                        tags$b("Executar como: Eu"), " e ", tags$b("Quem pode acessar: Qualquer pessoa"),
                        ". Autorize quando o Google pedir."),
                tags$li("Copie o ", tags$b("URL do App da Web"), " (termina em /exec), cole abaixo e clique em ",
                        tags$b("Conectar e testar"), ". Este computador fica autorizado na planilha.")
              ),
              tags$details(
                class = "small text-muted mb-2",
                tags$summary("Usar a mesma planilha em outro computador, ou mudou o código do Apps Script?"),
                tags$ul(
                  class = "mt-2",
                  tags$li("Outro computador: no Apps Script, escolha a função ", code("autorizarOutroComputador"),
                          " no topo do editor e clique em ", tags$b("Executar"), ". Em até 30 minutos, clique em ",
                          tags$b("Conectar e testar"), " no outro computador."),
                  tags$li("Código alterado: só passa a valer depois de ", tags$b("Implantar → Gerenciar implantações → ",
                          "Editar (lápis) → Versão: Nova versão → Implantar"), ". O link continua o mesmo.")
                )
              ),
              div(class = "d-flex gap-2 align-items-end flex-wrap",
                  div(style = "flex: 1; min-width: 260px",
                      textInput("remota_url", NULL, cfg$url %||% "", width = "100%",
                                placeholder = "https://script.google.com/macros/s/.../exec")),
                  div(class = "mb-3", actionButton("salvar_remota", "Conectar e testar", icon = icon("plug"),
                                                   class = "btn-primary")))
            )),

      passo(2, "Enviar a rodada para a planilha", feito = enviada,
            p(class = "small", "Rodada escolhida na barra lateral: ", code(id %||% "—"),
              ". O que você já validou aqui vai junto, marcado como feito."),
            if (configurada)
              actionButton("enviar_remota", if (enviada) "Reenviar (acrescenta postagens novas)" else "Enviar esta rodada",
                           icon = icon("cloud-arrow-up"), class = if (enviada) "btn-sm" else "btn-primary")
            else p(class = "small text-muted", "Disponível depois do passo 1.")),

      passo(3, "Convidar os pesquisadores", feito = FALSE,
            if (configurada) tagList(
              div(class = "input-group mb-2",
                  tags$input(type = "text", class = "form-control", readonly = NA, value = cfg$url),
                  actionButton("copiar_link", "Copiar link", icon = icon("copy"), class = "btn-outline-primary")),
              actionButton("copiar_convite", "Copiar mensagem de convite", icon = icon("envelope"), class = "btn-sm"),
              tags$a(href = cfg$url, target = "_blank", class = "btn btn-sm btn-link", "Abrir o validador ↗"),
              p(class = "small text-muted mt-2",
                "Cada pessoa digita o nome e valida uma postagem por vez. Ninguém recebe a mesma postagem ao mesmo tempo.")
            ) else p(class = "small text-muted", "Disponível depois do passo 1.")),

      passo(4, "Acompanhar e trazer as validações", feito = FALSE,
            if (!enviada) p(class = "small text-muted", "Disponível depois de enviar a rodada (passo 2).")
            else div(class = "d-flex gap-2 flex-wrap mb-2",
                     actionButton("atualizar_status", "Ver andamento", icon = icon("rotate"), class = "btn-sm"),
                     actionButton("sincronizar", "Trazer validações para o app", icon = icon("cloud-arrow-down"),
                                  class = "btn-primary btn-sm")),
            if (!is.null(st)) tagList(
              div(class = "small mb-1", sprintf("Rodada no link: %s · %d de %d validadas", st$rodada, st$feitas, st$total)),
              div(class = "progress mb-2", style = "height: 8px",
                  div(class = "progress-bar bg-success", style = sprintf("width: %d%%", round(100 * st$feitas / max(1, st$total))))),
              if (length(st$avaliadores) > 0)
                tags$table(class = "table table-sm small w-auto",
                           tags$tr(tags$th("Pesquisador(a)"), tags$th("Validadas")),
                           imap(st$avaliadores, \(n, nome) tags$tr(tags$td(nome), tags$td(n))))
            ))
      )
    )
  })

  output$baixar_codigo_gs <- downloadHandler(
    filename = function() "Codigo.gs",
    content = function(file) writeLines(codigo_apps_script(), file, useBytes = TRUE)
  )
  output$baixar_validador_html <- downloadHandler(
    filename = function() "Validador.html",
    content = function(file) file.copy(arquivo_app("apps_script/Validador.html"), file)
  )

  observeEvent(input$salvar_remota, {
    salvar_config_remota(input$remota_url, token_remoto())
    resultado <- tryCatch(status_google(), error = notificar_erro("Não consegui falar com a planilha:"))
    if (!is.null(resultado)) {
      showNotification("Planilha Google conectada!", type = "message")
      status_remoto(resultado)
      editando_remota(FALSE)
    } else {
      editando_remota(TRUE)   # deu erro: o campo continua aberto para corrigir o link
    }
    versao_remota(versao_remota() + 1)
  })

  observeEvent(input$enviar_remota, {
    id <- req(input$rodada_val)
    r <- tryCatch(
      withProgress(message = "Enviando postagens para a planilha…", enviar_rodada_google(id)),
      error = notificar_erro("Não foi possível enviar:")
    )
    req(r)
    showNotification(sprintf("Planilha atualizada: %d postagens novas (%d já estavam lá). O link agora abre esta rodada.",
                             r$inseridas, r$ja_existiam), type = "message", duration = 10)
    status_remoto(tryCatch(status_google(), error = function(e) NULL))
    versao_remota(versao_remota() + 1)
  })

  observeEvent(input$copiar_link, {
    session$sendCustomMessage("copiar", list(texto = ler_config_remota()$url))
    showNotification("Link copiado!", type = "message")
  })
  observeEvent(input$copiar_convite, {
    texto <- paste0(
      "Olá! Preciso da sua ajuda para validar a classificação das postagens desta rodada.\n\n",
      "1. Abra o link: ", ler_config_remota()$url, "\n",
      "2. Digite o seu nome e clique em Começar.\n",
      "3. Para cada postagem, confira o que a IA encontrou na legenda, na imagem e no vídeo, ",
      "ligue ou desligue as subcategorias e clique em Confirmar e próxima.\n\n",
      "Você pode parar quando quiser e voltar depois. Obrigado!"
    )
    session$sendCustomMessage("copiar", list(texto = texto))
    showNotification("Mensagem de convite copiada! Cole no WhatsApp ou no e-mail.", type = "message")
  })

  observeEvent(input$atualizar_status, {
    status_remoto(tryCatch(status_google(), error = notificar_erro("Não foi possível ver o andamento:")))
  })

  observeEvent(input$sincronizar, {
    n <- tryCatch(
      withProgress(message = "Buscando validações na planilha…", sincronizar_google(input$rodada_val)),
      error = notificar_erro("Não foi possível sincronizar:")
    )
    req(!is.null(n))
    versao_val(versao_val() + 1)
    status_remoto(tryCatch(status_google(), error = function(e) NULL))
    showNotification(sprintf("%d validação(ões) nova(s) trazida(s) da planilha.", n), type = "message")
  })

  # =======================================================
  # 3 · COMENTÁRIOS
  # =======================================================

  versao_com <- reactiveVal(0)   # muda quando comentários são coletados, classificados ou validados
  posicao_com <- reactiveVal(1)

  # Postagens da rodada com as categorias (validadas ou, se ainda não, a sugestão da IA)
  # e os números dos comentários
  posts_com <- reactive({
    versao_val(); versao_com()
    id <- input$rodada_val
    req(rodada_existe(id))
    b <- base_validada_rodada(id) %>% arrange(candidato, data)
    sugestao <- map_chr(seq_len(nrow(b)), \(i) paste(rotulo_de(chaves_marcadas(b[i, ], "ia_sugestao_")), collapse = " · "))
    b %>%
      mutate(categorias_txt = if_else(validada, subcategorias, sugestao),
             candidato = nome_completo(candidato)) %>%
      left_join(valencia_por_postagem(b$shortCode), by = "shortCode") %>%
      mutate(across(starts_with("com_"), \(x) coalesce(x, 0L)))
  })

  # Andamento dos comentários da rodada (salvos, classificados pela IA, validados)
  output$progresso_com <- renderUI({
    p <- posts_com()
    salvos <- sum(p$com_salvos); class <- sum(p$com_classificados); val <- sum(p$com_validados)
    if (salvos == 0) return(p(class = "dica", "Nenhum comentário salvo para esta rodada ainda."))
    barra <- function(rotulo, n, cor) tagList(
      div(class = "d-flex justify-content-between small mb-1", span(class = "text-muted", rotulo),
          span(tags$b(num(n)), sprintf(" de %s", num(salvos)))),
      div(class = "progress mb-2", style = "height: 6px",
          div(class = paste("progress-bar", cor), style = sprintf("width: %d%%", round(100 * n / salvos)))))
    tagList(barra("Classificados pela IA", class, ""), barra("Validados", val, "bg-success"))
  })

  # ---- Chave do Apify -------------------------------------
  versao_chave_apify <- reactiveVal(0)
  trocar_chave_apify <- reactiveVal(FALSE)

  output$painel_chave_apify <- renderUI({
    versao_chave_apify()
    if (tem_chave_apify() && !trocar_chave_apify()) {
      return(div(class = "small mb-2",
                 div(class = "text-success", icon("circle-check"), sprintf(" Chave do Apify %s salva nesta pasta.", chave_apify_mascarada())),
                 div(class = "d-flex gap-3",
                     actionLink("trocar_chave_apify", tagList(icon("pen"), " Trocar")),
                     actionLink("apagar_chave_apify", tagList(icon("trash-can"), " Apagar"), class = "text-danger"))))
    }
    tagList(
      passwordInput("chave_apify_nova", "Chave (token) do Apify", placeholder = "apify_api_..."),
      div(class = "d-flex gap-2 align-items-center mb-2",
          actionButton("salvar_chave_apify", "Salvar", icon = icon("floppy-disk"), class = "btn-sm btn-primary"),
          if (trocar_chave_apify()) actionLink("cancelar_chave_apify", "Cancelar", class = "small"),
          tags$a(href = "https://console.apify.com/settings/integrations", target = "_blank", class = "small ms-auto",
                 "Onde encontro?"))
    )
  })
  observeEvent(input$trocar_chave_apify, trocar_chave_apify(TRUE))
  observeEvent(input$cancelar_chave_apify, trocar_chave_apify(FALSE))
  observeEvent(input$salvar_chave_apify, {
    chave <- str_trim(input$chave_apify_nova %||% "")
    if (!nzchar(chave)) return(showNotification("Cole a chave antes de salvar.", type = "warning"))
    salvar_chave_apify(chave)
    trocar_chave_apify(FALSE)
    versao_chave_apify(versao_chave_apify() + 1)
    showNotification("Chave do Apify salva nesta pasta.", type = "message")
  })
  observeEvent(input$apagar_chave_apify, {
    apagar_chave_apify()
    versao_chave_apify(versao_chave_apify() + 1)
    showNotification("Chave do Apify apagada.", type = "message")
  })

  # ---- Coleta -----------------------------------------------
  posts_para_coletar <- reactive({
    p <- posts_com() %>% filter(!is.na(url), url != "")
    if (isTRUE(input$com_so_novas)) p <- p %>% filter(com_apify == 0)
    p
  })

  output$com_estimativa <- renderUI({
    n <- nrow(posts_para_coletar())
    limite <- max(1, input$com_limite %||% 1)
    custo <- custo_maximo_apify(n, limite, input$com_preco %||% APIFY_PRECO_MIL)
    div(class = "small border rounded-3 px-2 py-2 mb-2 bg-light",
        tags$b(n), if (n == 1) " postagem" else " postagens", sprintf(" × até %s comentários = ", num(limite)),
        tags$b("no máximo ", num(n * limite), " comentários"), br(),
        "Custo máximo estimado: ", tags$b(sprintf("US$ %s", format(round(custo, 2), nsmall = 2, decimal.mark = ","))),
        div(class = "dica mt-1", "O Apify não cobra além desse total: o limite vai junto com a coleta."))
  })

  observeEvent(input$com_coletar, {
    if (!tem_chave_apify()) return(showNotification("Informe antes a chave do Apify.", type = "warning"))
    p <- posts_para_coletar()
    if (nrow(p) == 0) return(showNotification("Nenhuma postagem para coletar (todas já têm comentários salvos).", type = "message"))
    limite <- max(1, round(input$com_limite %||% 1))
    custo <- custo_maximo_apify(nrow(p), limite, input$com_preco %||% APIFY_PRECO_MIL)
    showModal(modalDialog(
      title = "Coletar comentários pelo Apify?",
      p(sprintf("%d postagens, até %s comentários em cada: no máximo %s comentários.", nrow(p), num(limite), num(nrow(p) * limite))),
      p("Custo máximo estimado: ", tags$b(sprintf("US$ %s", format(round(custo, 2), nsmall = 2, decimal.mark = ","))),
        " (cobrado na sua conta do Apify)."),
      p(class = "small text-muted", "A coleta pode levar alguns minutos. Os comentários de cada postagem ficam em ",
        code("midia/comentarios/SHORTCODE.csv"), "."),
      footer = tagList(modalButton("Cancelar"),
                       actionButton("confirmar_coleta", "Coletar", icon = icon("cloud-arrow-down"), class = "btn-primary")),
      easyClose = TRUE
    ))
  })

  observeEvent(input$confirmar_coleta, {
    removeModal()
    p <- posts_para_coletar()
    limite <- max(1, round(input$com_limite %||% 1))
    r <- tryCatch(
      withProgress(message = "Coletando comentários no Apify…", value = 0.2, {
        d <- coletar_comentarios_apify(p$url, limite, input$com_preco %||% APIFY_PRECO_MIL,
                                       progresso = \(msg) setProgress(detail = msg))
        salvar_comentarios(d)
      }),
      error = notificar_erro("A coleta não deu certo:")
    )
    req(r)
    versao_com(versao_com() + 1)
    showNotification(sprintf("%s comentários novos em %d postagens.", num(sum(r$novos)), nrow(r)), type = "message", duration = 10)
  })

  observeEvent(input$com_arquivo, {
    arq <- input$com_arquivo
    r <- tryCatch(importar_comentarios_apify(arq$datapath, arq$name),
                  error = notificar_erro("Não foi possível ler o arquivo do Apify:"))
    req(r)
    fora <- setdiff(r$shortCode, isolate(posts_com())$shortCode)
    versao_com(versao_com() + 1)
    showNotification(paste0(
      sprintf("%s comentários novos salvos, de %d postagens.", num(sum(r$novos)), nrow(r)),
      if (length(fora)) sprintf(" %d postagem(ns) do arquivo não estão nesta rodada (os comentários ficaram salvos mesmo assim).", length(fora)) else ""
    ), type = "message", duration = 12)
  })

  # ---- Classificação pela IA ---------------------------------
  output$com_pendentes_ia <- renderUI({
    p <- posts_com()
    pend <- sum(p$com_salvos - p$com_classificados)
    div(class = "dica mb-2",
        if (pend == 0) "Nenhum comentário aguardando classificação." else
          sprintf("%s comentários aguardando classificação (cerca de %s chamadas à IA).",
                  num(pend), num(sum(ceiling((p$com_salvos - p$com_classificados) / COMENTARIOS_POR_LOTE)))))
  })

  observeEvent(input$com_classificar, {
    p <- posts_com() %>% filter(com_salvos > com_classificados)
    if (nrow(p) == 0) return(showNotification("Não há comentários aguardando classificação.", type = "message"))
    total <- sum(p$com_salvos - p$com_classificados)
    feitos <- 0
    ok <- tryCatch({
      withProgress(message = "Classificando os comentários", value = 0, {
        for (i in seq_len(nrow(p))) {
          post <- p[i, ] %>% mutate(subcategorias = categorias_txt)
          classificar_valencia_postagem(post, modelo_comentarios(), progresso = \(n) {
            feitos <<- feitos + n
            setProgress(feitos / total, detail = sprintf("Postagem %d de %d · %s de %s comentários",
                                                         i, nrow(p), num(feitos), num(total)))
          })
        }
      })
      TRUE
    }, error = notificar_erro("A classificação parou (o que já foi feito está salvo; clique de novo para continuar):"))
    versao_com(versao_com() + 1)
    if (isTRUE(ok)) showNotification(sprintf("%s comentários classificados.", num(feitos)), type = "message")
  })

  # ---- Visão geral --------------------------------------------
  output$resumo_com <- renderUI({
    if (length(rodadas()) == 0) {
      return(vazio("comments", "Nenhuma rodada ainda", p("Faça a categorização das postagens na aba 1.")))
    }
    p <- posts_com()
    if (sum(p$com_salvos) == 0) {
      return(vazio("comments", "Comece coletando os comentários",
                   p("Use o painel ", tags$b("Coletar comentários"), " na barra ao lado: pelo Apify, direto do app, ",
                     "ou com o arquivo baixado do Apify. Depois, classifique com a IA e valide uma amostra."),
                   div(class = "etapas",
                       div(class = "etapa", icon("download"), tags$b("1"), "Colete"),
                       div(class = "etapa", icon("robot"), tags$b("2"), "Classifique com IA"),
                       div(class = "etapa", icon("user-check"), tags$b("3"), "Valide"))))
    }
    so_planilha <- sum(p$com_apify) == 0
    tagList(
      if (so_planilha)
        div(class = "alert alert-info small d-flex gap-2 align-items-start",
            icon("flask"),
            div(tags$b("Versão demo: "),
                "estes são os primeiros comentários de cada postagem, que já vieram na planilha do Instagram (sem custo). ",
                HTML("Dá para classificar, validar e gerar o relatório com eles. Para uma análise completa, colete mais ",
                     "comentários pelo Apify no painel <b>Coletar comentários</b>."))),
      indicadores(
        indicador("Postagens com comentários", sprintf("%d de %d", sum(p$com_salvos > 0), nrow(p)), NULL, "images"),
        indicador("Comentários salvos", num(sum(p$com_salvos)),
                  sprintf("%s da planilha (demo) · %s do Apify", num(sum(p$com_planilha)), num(sum(p$com_apify))), "comments"),
        indicador("Classificados pela IA", num(sum(p$com_classificados)),
                  if (sum(p$com_salvos) > sum(p$com_classificados)) sprintf("%s aguardando", num(sum(p$com_salvos) - sum(p$com_classificados))) else "todos",
                  "robot", "destaque"),
        indicador("Validados", num(sum(p$com_validados)), NULL, "user-check", "ok")
      )
    )
  })

  output$tabela_com <- renderDT({
    p <- posts_com() %>% filter(com_salvos > 0)
    req(nrow(p) > 0)
    tot <- pmax(1, p$com_pos + p$com_neu + p$com_neg)
    pctf <- function(x) paste0(format(round(100 * x / tot), trim = TRUE), "%")
    tab <- p %>% transmute(
      Candidato = candidato, Data = format(as.Date(data), "%d/%m/%Y"),
      Postagem = sprintf('<a href="%s" target="_blank">%s</a>', url, shortCode),
      Categorias = categorias_txt, Salvos = com_salvos, Classificados = com_classificados, Validados = com_validados,
      Positivos = pctf(com_pos), Neutros = pctf(com_neu), Negativos = pctf(com_neg),
      `Índice` = format(round(indice_valencia(com_pos, com_neu, com_neg), 2), nsmall = 2, decimal.mark = ",")
    )
    datatable(tab, escape = FALSE, rownames = FALSE,
              options = list(pageLength = 15, scrollX = TRUE, dom = "tp",
                             language = list(url = "https://cdn.datatables.net/plug-ins/1.13.6/i18n/pt-BR.json")))
  })

  # ---- Validação ---------------------------------------------
  output$acuracia_com <- renderUI({
    a <- acuracia_comentarios(posts_com()$shortCode)
    if (is.null(a)) return(div(class = "p-4 text-muted", "A acurácia aparece aqui assim que houver comentários classificados pela IA e validados."))
    pct0 <- function(x) if (is.na(x)) "—" else paste0(round(100 * x), "%")
    m <- a$matriz
    tagList(
      p(class = "text-muted small", "Calculada sobre os ", tags$b(num(a$n)), " comentários já validados desta rodada."),
      indicadores(
        indicador("Concordância IA × validação", pct0(a$acuracia), "comentários em que a IA acertou a valência", "bullseye", "destaque"),
        indicador("Comentários validados", num(a$n), NULL, "user-check")
      ),
      accordion(
        class = "principal", open = c("matriz", "classes"), multiple = TRUE,
        accordion_panel("Por valência", value = "classes", icon = icon("list"),
                        tabela_simples(a$por_classe %>% transmute(`Valência` = valencia, `IA marcou` = ia_marcou,
                                                                  Confirmados = confirmados,
                                                                  `Acurácia` = map_chr(precisao, pct0),
                                                                  Cobertura = map_chr(cobertura, pct0))),
                        p(class = "dica", "Acurácia: do que a IA marcou com a valência, quanto a validação manteve. ",
                          "Cobertura: dos comentários com a valência na validação, quantos a IA tinha acertado.")),
        accordion_panel("IA × validação (quantidade de comentários)", value = "matriz", icon = icon("table-cells"),
                        tags$table(class = "table table-sm w-auto",
                                   tags$tr(tags$th("IA \\ Validação"), map(colnames(m), tags$th)),
                                   map(rownames(m), \(l) tags$tr(tags$th(l), map(m[l, ], \(x) tags$td(x))))))
      )
    )
  })

  # =======================================================
  # 4 · RELATÓRIO
  # =======================================================

  versao_rel <- reactiveVal(0)   # muda quando análises/relatório são salvos ou excluídos

  observeEvent(input$csv_validado, {
    id <- tryCatch(importar_csv_validado(input$csv_validado$datapath),
                   error = notificar_erro("Não foi possível importar o CSV:"))
    req(id)
    atualizar_listas(id)
    showNotification(paste("CSV importado como a rodada", rotulo_rodada(id)), type = "message")
  })

  # Postagens validadas da base escolhida (uma rodada ou todas)
  output$varias_rodadas <- reactive(length(rodadas()) > 1)
  outputOptions(output, "varias_rodadas", suspendWhenHidden = FALSE)
  output$base_rel_info <- renderUI({
    ids <- rodadas()
    if (!length(ids)) return(p(class = "dica", "Nenhuma rodada ainda. Categorize na aba 1."))
    p(class = "dica mb-2", icon("folder"), " ", strong(info_projeto()$nome), " · ",
      if (length(ids) == 1) "postagens categorizadas na aba 1 (rodada única do projeto)."
      else "esta pasta tem várias rodadas; o relatório usa só a escolhida, sem misturar.")
  })

  base_rel <- reactive({
    versao_val()
    rodadas()
    # Uma rodada só: num projeto, a da pesquisa; em pastas antigas, a escolhida (nunca misturadas)
    req(rodada_existe(input$rodada_rel))
    d <- base_validada_rodada(input$rodada_rel) %>% mutate(rodada = input$rodada_rel)
    if (nrow(d) == 0) return(d)
    versao_com()
    d <- tryCatch(aplicar_validacao(d), error = notificar_erro("Erro ao ler a base:"))
    req(d)
    tryCatch(juntar_valencia(d, so_validados = identical(input$rel_comentarios, "validados")),
             error = function(e) { notificar_erro("Erro ao ler os comentários (o relatório segue sem eles):")(e); d })
  })

  # Postagens ainda não validadas na base escolhida
  pendentes_rel <- reactive({
    versao_val()
    ids <- req(input$rodada_rel)
    ids <- keep(ids, rodada_existe)
    sum(map_int(ids, \(id) { p <- progresso_rodada(id); p$total - p$feitas }))
  })

  # Período escolhido: um dos botões do relatório, com as datas tiradas da base
  idioma_rel <- reactive(input$rel_idioma %||% "pt")

  periodo_sel <- reactive({
    d <- base_rel()
    req(nrow(d) > 0)
    modo <- req(input$periodo_tipo)
    j <- janela_relatorio(d$data, modo, idioma_rel())
    list(tipo = modo, inicio = j$inicio, fim = j$fim, id = id_periodo(modo, j$inicio, j$fim),
         rotulo = j$rotulo, frase = j$texto_periodo)
  })

  # Datas atuais de cada botão (para saber quais textos salvos entram no relatório)
  botoes_atuais <- reactive({
    d <- base_rel()
    if (nrow(d) == 0) return(list())
    map(set_names(names(MODOS_RELATORIO)), \(m) {
      j <- janela_relatorio(d$data, m, idioma_rel())
      list(inicio = as.character(j$inicio), fim = as.character(j$fim))
    })
  })

  output$periodo_datas_txt <- renderUI({
    p <- periodo_sel()
    div(class = "dica", icon("calendar"), " ", p$rotulo)
  })

  d_periodo <- reactive({
    p <- periodo_sel()
    base_rel() %>% filter(data >= p$inicio, data <= p$fim)
  })

  # Ao mudar de período: rótulo e texto (o salvo, se houver; senão o rascunho automático)
  ultimo_periodo <- reactiveVal("")
  carregar_texto_periodo <- function(forcar_rascunho = FALSE) {
    p <- periodo_sel()
    d <- d_periodo()
    rascunho <- if (nrow(d) > 0) gerar_rascunho(d, p$frase, idioma_rel()) else ""
    salvo <- id_salvo(ler_periodos(), p$tipo, p$inicio, p$fim)
    texto <- if (forcar_rascunho || is.null(salvo)) rascunho else texto_salvo(salvo) %||% rascunho
    updateTextAreaInput(session, "texto_rel", value = texto)
  }
  observe({
    p <- tryCatch(periodo_sel(), error = notificar_erro("Erro ao preparar o período do relatório:"))
    req(p)
    chave <- paste(p$id, idioma_rel())
    anterior <- isolate(ultimo_periodo())
    if (identical(chave, anterior)) return()
    ultimo_periodo(chave)
    # Mesmo período, outro idioma: refaz o rascunho no idioma novo
    mudou_idioma <- nzchar(anterior) && identical(sub(" [a-z]+$", "", anterior), p$id)
    isolate(tryCatch(carregar_texto_periodo(forcar_rascunho = mudou_idioma), error = notificar_erro("Erro ao montar o texto do período:")))
  })
  observeEvent(input$rascunho, carregar_texto_periodo(forcar_rascunho = TRUE))

  observeEvent(input$redigir_ia, {
    d <- d_periodo()
    req(nrow(d) > 0)
    texto <- tryCatch(
      withProgress(message = "A IA está redigindo as considerações finais…", value = 0.3, {
        redigir_com_ia(d, input$texto_rel, MODELO_PADRAO, idioma_rel())
      }),
      error = notificar_erro("Não foi possível redigir com IA:")
    )
    req(texto)
    updateTextAreaInput(session, "texto_rel", value = texto)
    showNotification("Texto redigido. Revise antes de salvar.", type = "message")
  })

  texto_periodo_atual <- function() {
    p <- periodo_sel()
    salvo <- id_salvo(ler_periodos(), p$tipo, p$inicio, p$fim)
    if (is.null(salvo)) NULL else texto_salvo(salvo)
  }

  salvar_texto_atual <- function() {
    p <- periodo_sel()
    salvar_periodo(p$tipo, p$inicio, p$fim, p$rotulo, texto = input$texto_rel)
    versao_rel(versao_rel() + 1)
  }
  observeEvent(input$salvar_periodo, {
    req(nzchar(str_trim(input$texto_rel)))
    salvar_texto_atual()
    showNotification("Texto salvo. Ele aparece no relatório na próxima vez que você gerar.", type = "message")
  })

  output$resumo_rel <- renderUI({
    if (length(rodadas()) == 0) {
      return(card(vazio("file-lines", "Nenhuma rodada ainda",
                        p("Faça a categorização (aba 1) ou importe um CSV já validado na barra ao lado."))))
    }
    d <- d_periodo()
    pend <- pendentes_rel()
    ac <- if (nrow(d) > 0) acuracia(d) %>% filter(fonte == "IA combinada") else NULL
    indicadores(
      indicador("Postagens no período", num(nrow(d)), periodo_sel()$rotulo, "database"),
      indicador("Ainda sem validação", num(pend),
                if (pend > 0) "não entram no relatório" else "tudo validado", "user-check",
                if (pend > 0) "aviso" else "ok"),
      indicador("Acurácia da IA no período",
                if (is.null(ac) || is.na(ac$acuracia)) "—" else paste0(round(100 * ac$acuracia), "%"),
                "das marcações da IA mantidas na validação", "bullseye", "destaque")
    )
  })

  # ---- Análises salvas -------------------------------------
  output$lista_periodos <- renderUI({
    versao_rel()
    p <- ler_periodos() %>% arrange(desc(fim), desc(salvo_em))
    if (nrow(p) == 0) return(p(class = "text-muted small", "Nenhuma análise salva ainda."))
    atuais <- botoes_atuais()
    tipo <- c(periodo = "Datas", MODOS_RELATORIO)
    tagList(
    p(class = "small text-muted",
      "Aparecem no relatório os textos cujas datas são as do trecho mais recente de cada botão. ",
      "Os demais ficam guardados como registro."),
    tags$table(
      class = "table table-sm align-middle small",
      tags$tr(tags$th("Botão"), tags$th("Período"), tags$th("Texto"), tags$th("No relatório"), tags$th("")),
      map(seq_len(nrow(p)), \(i) {
        r <- p[i, ]
        resumo <- str_trunc(str_squish(texto_salvo(r$id) %||% ""), 90)
        no_rel <- names(atuais)[map_lgl(atuais, \(a) identical(a$inicio, r$inicio) && identical(a$fim, r$fim))]
        tags$tr(
          tags$td(tipo[[r$tipo]] %||% r$tipo), tags$td(r$rotulo), tags$td(class = "text-muted", resumo),
          tags$td(if (length(no_rel)) tags$span(class = "badge bg-success", paste(MODOS_RELATORIO[no_rel], collapse = ", "))
                  else tags$span(class = "text-muted", "registro")),
          tags$td(class = "text-nowrap",
                  if (length(no_rel)) tags$a(href = "#", class = "me-2",
                         onclick = sprintf("Shiny.setInputValue('editar_periodo', '%s', {priority: 'event'}); return false;", r$id),
                         icon("pen"), " Editar"),
                  tags$a(href = "#", class = "text-danger",
                         onclick = sprintf("Shiny.setInputValue('excluir_periodo', '%s', {priority: 'event'}); return false;", r$id),
                         icon("trash-can"), " Excluir"))
        )
      })
    ))
  })

  # Editar: escolhe o período salvo no formulário (o texto salvo é carregado)
  observeEvent(input$editar_periodo, {
    r <- ler_periodos() %>% filter(id == input$editar_periodo)
    req(nrow(r) == 1)
    atuais <- botoes_atuais()
    modo <- names(atuais)[map_lgl(atuais, \(a) identical(a$inicio, r$inicio) && identical(a$fim, r$fim))]
    req(length(modo) > 0)
    updateRadioButtons(session, "periodo_tipo", selected = if (r$tipo %in% modo) r$tipo else modo[1])
    ultimo_periodo("")   # força recarregar o texto salvo
  })

  observeEvent(input$excluir_periodo, {
    r <- ler_periodos() %>% filter(id == input$excluir_periodo)
    req(nrow(r) == 1)
    showModal(modalDialog(
      title = "Excluir esta análise?",
      p(tags$b(r$rotulo)),
      p("O texto deste período será apagado e ele deixa de aparecer no relatório ",
        "(os dados validados continuam guardados). Gere o relatório de novo para atualizar o arquivo."),
      footer = tagList(modalButton("Cancelar"),
                       actionButton("confirmar_excluir_periodo", "Excluir análise", class = "btn-danger")),
      easyClose = TRUE
    ))
  })
  observeEvent(input$confirmar_excluir_periodo, {
    excluir_periodo(input$excluir_periodo)
    removeModal()
    versao_rel(versao_rel() + 1)
    ultimo_periodo("")
    showNotification("Análise excluída.", type = "message")
  })

  # ---- Candidatos ----------------------------------------
  candidatos_info <- reactiveVal(ler_candidatos_info())

  observe({
    updateSelectInput(session, "foto_candidato", choices = candidatos_info()$nome)
  })

  output$tabela_candidatos <- renderDT({
    datatable(candidatos_info() %>% select(-id),
              colnames = c("Nome", "Partido · número", "Intenção de voto", "Seguidores IG", "Arquivo da foto"),
              editable = list(target = "cell"),
              rownames = FALSE, options = list(dom = "t", ordering = FALSE, pageLength = 50))
  })

  observeEvent(input$tabela_candidatos_cell_edit, {
    info <- candidatos_info()
    e <- input$tabela_candidatos_cell_edit
    info[e$row, e$col + 2] <- e$value   # +2: coluna "id" escondida e índice começando em 0
    salvar_candidatos_info(info)
    candidatos_info(info)
  })

  observeEvent(input$foto_arquivo, {
    nome <- req(input$foto_candidato)
    info <- candidatos_info()
    extensao <- tolower(tools::file_ext(input$foto_arquivo$name))
    base_nome <- normalizar_nome(info$id[info$nome == nome][1]) %>% str_replace_all("[^a-z0-9]+", "_")
    arquivo <- paste0(base_nome, ".", if (extensao == "jpeg") "jpg" else extensao)
    dir.create("assets/img_cand", showWarnings = FALSE, recursive = TRUE)
    file.copy(input$foto_arquivo$datapath, file.path("assets/img_cand", arquivo), overwrite = TRUE)
    info$foto[info$nome == nome] <- arquivo
    salvar_candidatos_info(info)
    candidatos_info(info)
    showNotification(paste("Foto de", nome, "atualizada."), type = "message")
  })

  # ---- Título, subtítulo, autoria e rodapé do relatório ----
  versao_logo <- reactiveVal(0)
  # Idioma dos campos de texto na tela (título, subtítulo, rodapé e "Sobre a pesquisa")
  idioma_campos <- reactiveVal(NULL)
  observeEvent(input$rel_idioma, {
    # Ao abrir: começa no idioma salvo
    if (is.null(idioma_campos())) {
      salvo <- ler_config_relatorio()$idioma %||% "pt"
      idioma_campos(salvo)
      if (!identical(input$rel_idioma, salvo)) updateRadioButtons(session, "rel_idioma", selected = salvo)
      return()
    }
    if (identical(input$rel_idioma, idioma_campos())) return()
    # Guarda o que está na tela no idioma anterior antes de trocar
    tryCatch({
      salvar_config_relatorio(config_relatorio_atual())
      salvar_sobre(sobre_atual(), idioma_campos())
    }, error = notificar_erro("Erro ao guardar os textos:"))
    idioma_campos(input$rel_idioma)
  })

  output$campos_relatorio <- renderUI({
    idi <- req(idioma_campos())
    cfg <- textos_no_idioma(ler_config_relatorio(), idi)
    em <- if (idi == "pt") "" else paste0(" (", IDIOMAS[[idi]], ")")
    tagList(
      if (idi != "pt") div(class = "alert alert-info py-2 small", icon("language"), " ",
                           "Editando os textos em ", strong(IDIOMAS[[idi]]),
                           ". Título, subtítulo, texto do rodapé e “Sobre a pesquisa” são guardados separadamente para cada idioma."),
      div(class = "titulo-lateral", "Cabeçalho do relatório"),
      textInput("rel_titulo", paste0("Título", em), cfg$titulo, width = "100%"),
      textInput("rel_subtitulo", paste0("Subtítulo (opcional)", em), cfg$subtitulo, width = "100%"),
      textInput("rel_autoria", "Assinatura acima do título (opcional)", cfg$autoria, width = "100%"),
      div(class = "titulo-lateral mt-3", "Rodapé"),
      layout_columns(
        col_widths = c(6, 6),
        textInput("rel_rodape_nome", "Nome", cfg$rodape_nome, width = "100%"),
        div(fileInput("logo_arquivo", "Foto (vira assets/img_cand/politica-logo)", accept = c(".png", ".jpg", ".jpeg", ".svg", ".webp"),
                      buttonLabel = "Escolher", placeholder = "Nenhuma foto nova"),
            uiOutput("logo_atual"))
      ),
      textInput("rel_rodape_cargo", paste0("Cargo ou formação", em), cfg$rodape_cargo, width = "100%",
                placeholder = "Ex.: Doutorando em Ciência Política pelo IESP-UERJ"),
      textAreaInput("rel_rodape_bio", paste0("Minibiografia", em), cfg$rodape_bio, rows = 3, width = "100%"),
      layout_columns(
        col_widths = c(4, 4, 4),
        !!!imap(LINKS_RODAPE, \(nome, chave) textInput(paste0("rel_link_", chave), paste("Link:", nome),
                                                       cfg$links[[chave]] %||% "", placeholder = "https://...", width = "100%"))
      ),
      textAreaInput("rel_rodape_texto", paste0("Nota final do rodapé (opcional)", em), cfg$rodape_texto, rows = 2, width = "100%"),
      p(class = "dica", "Os links preenchidos aparecem como ícones no rodapé; os vazios não aparecem.")
    )
  })
  outputOptions(output, "campos_relatorio", suspendWhenHidden = FALSE)

  # Campos da tela; se um ainda não existir, mantém o valor salvo
  config_relatorio_atual <- function() {
    cfg <- ler_config_relatorio()
    valor <- function(id, atual) input[[id]] %||% atual
    idi <- isolate(idioma_campos()) %||% "pt"
    no_idioma <- textos_no_idioma(cfg, idi)
    cfg <- guardar_textos_idioma(cfg, list(
      titulo = valor("rel_titulo", no_idioma$titulo),
      subtitulo = valor("rel_subtitulo", no_idioma$subtitulo),
      rodape_cargo = valor("rel_rodape_cargo", no_idioma$rodape_cargo),
      rodape_bio = valor("rel_rodape_bio", no_idioma$rodape_bio),
      rodape_texto = valor("rel_rodape_texto", no_idioma$rodape_texto)), idi)
    cfg$autoria <- valor("rel_autoria", cfg$autoria)
    cfg$rodape_nome <- valor("rel_rodape_nome", cfg$rodape_nome)
    for (chave in names(LINKS_RODAPE)) cfg$links[[chave]] <- valor(paste0("rel_link_", chave), cfg$links[[chave]])
    cfg$idioma <- input$rel_idioma %||% cfg$idioma
    cfg
  }

  output$logo_atual <- renderUI({
    versao_logo()
    arq <- arquivo_logo()
    if (!file.exists(arq)) return(p(class = "dica", "Nenhuma foto ainda: o rodapé fica sem imagem."))
    div(class = "dica", icon("image"), " Foto atual: ", code(basename(arq)))
  })
  observeEvent(input$logo_arquivo, {
    ext <- tolower(tools::file_ext(input$logo_arquivo$name))
    if (ext == "jpeg") ext <- "jpg"
    dir.create(PASTA_FOTOS, showWarnings = FALSE, recursive = TRUE)
    antigos <- list.files(PASTA_FOTOS, pattern = "^(politica-logo|logo)\\.(png|jpe?g|webp|svg)$", full.names = TRUE, ignore.case = TRUE)
    file.remove(antigos)
    file.copy(input$logo_arquivo$datapath, file.path(PASTA_FOTOS, paste0("politica-logo.", ext)), overwrite = TRUE)
    versao_logo(versao_logo() + 1)
    showNotification("Foto do rodapé atualizada. Ela aparece no relatório na próxima vez que você gerar.", type = "message")
  })

  observeEvent(input$adicionar_candidato, {
    nome <- str_squish(input$novo_candidato)
    req(nzchar(nome))
    candidatos_info(completar_candidatos_info(nome))
    updateTextInput(session, "novo_candidato", value = "")
  })

  # ---- Desempenho dos candidatos (performance.csv) --------
  versao_perf <- reactiveVal(0)
  observeEvent(input$performance_arquivo, {
    arq <- input$performance_arquivo
    candidatos <- unique(c(arquivos()$candidato, tryCatch(ler_candidatos_info()$nome, error = function(e) character())))
    p <- tryCatch(ler_performance_arquivo(arq$datapath, candidatos),
                  error = notificar_erro("Não foi possível ler o performance.csv:"))
    req(p)
    salvar_performance(p)
    versao_perf(versao_perf() + 1)
    showNotification(sprintf("%d valores importados (%s).", nrow(p), paste(unique(p$metrica), collapse = ", ")),
                     type = "message")
  })
  observeEvent(input$apagar_performance, {
    apagar_performance()
    versao_perf(versao_perf() + 1)
    showNotification("Desempenho removido.", type = "message")
  })
  output$performance_resumo <- renderUI({
    versao_perf()
    p <- ler_performance()
    if (nrow(p) == 0) return(p(class = "dica mb-0", "Nenhum arquivo importado."))
    metricas <- p %>% distinct(metrica, turno) %>%
      mutate(rotulo = if_else(is.na(turno), metrica, paste0(metrica, " (", turno, "º turno)"))) %>% pull(rotulo)
    sem_base <- setdiff(unique(p$candidato), arquivos()$candidato)
    tagList(
      div(class = "dica", icon("check"), " ", length(unique(p$data)), " datas (",
          format(min(p$data), "%d/%m/%Y"), " a ", format(max(p$data), "%d/%m/%Y"), ") · ",
          paste(unique(p$candidato), collapse = ", ")),
      div(class = "dica", strong("Métricas: "), paste(metricas, collapse = ", ")),
      if (any(eh_intencao(p$metrica))) div(class = "dica", icon("square-poll-vertical"),
                                            " Intenção de voto: entra também na comparação com o índice dos comentários."),
      if (length(sem_base) && nrow(arquivos())) div(class = "dica text-warning", icon("triangle-exclamation"),
                                                     " Sem base importada com esse nome: ", paste(sem_base, collapse = ", "), "."),
      actionLink("apagar_performance", tagList(icon("trash"), " Remover desempenho"), class = "text-danger small")
    )
  })

  # ---- Sobre a pesquisa ----------------------------------
  versao_sobre <- reactiveVal(0)
  output$quadros_sobre <- renderUI({
    versao_sobre()
    quadros <- ler_sobre(req(idioma_campos()))
    tagList(
      p(class = "dica", "O primeiro quadro abre a seção; os demais aparecem lado a lado. ",
        "Quadros sem título e sem texto não aparecem no relatório."),
      do.call(layout_columns, c(
        list(col_widths = 6),
        imap(quadros, \(q, i) {
          div(class = "quadro-sobre mb-2",
              div(class = "d-flex gap-2 align-items-start",
                  div(class = "flex-grow-1", textInput(paste0("sobre_titulo_", i), NULL, q$titulo, width = "100%")),
                  tags$button(type = "button", class = "btn btn-sm btn-outline-danger", title = "Excluir este quadro",
                              onclick = sprintf("Shiny.setInputValue('remover_quadro', %d, {priority: 'event'})", i),
                              icon("trash-can"))),
              textAreaInput(paste0("sobre_texto_", i), NULL, q$texto, rows = 5, width = "100%"))
        })
      )),
      actionButton("adicionar_quadro", "Adicionar quadro", icon = icon("plus"), class = "btn-sm btn-outline-primary mb-2")
    )
  })
  observeEvent(input$adicionar_quadro, {
    idi <- idioma_campos() %||% "pt"
    salvar_sobre(c(sobre_atual(), list(list(titulo = "Novo quadro", texto = ""))), idi)
    versao_sobre(versao_sobre() + 1)
  })
  observeEvent(input$remover_quadro, {
    idi <- idioma_campos() %||% "pt"
    quadros <- sobre_atual()
    i <- input$remover_quadro
    if (length(quadros) <= 1) return(showNotification("O relatório precisa de pelo menos um quadro.", type = "warning"))
    salvar_sobre(quadros[-i], idi)
    versao_sobre(versao_sobre() + 1)
    showNotification(sprintf("Quadro “%s” excluído.", quadros[[i]]$titulo %||% i), type = "message")
  })

  # Os campos ficam num painel recolhido: são criados mesmo com o painel fechado
  outputOptions(output, "quadros_sobre", suspendWhenHidden = FALSE)

  # Textos da tela; se um campo ainda não existir, mantém o texto salvo
  sobre_atual <- function() {
    salvos <- ler_sobre(isolate(idioma_campos()) %||% "pt")
    imap(salvos, \(q, i) list(titulo = input[[paste0("sobre_titulo_", i)]] %||% q$titulo,
                              texto = input[[paste0("sobre_texto_", i)]] %||% q$texto))
  }

  observeEvent(input$salvar_sobre, {
    salvar_sobre(sobre_atual(), idioma_campos() %||% "pt")
    salvar_config_relatorio(config_relatorio_atual())
    showNotification("Textos do “Sobre a pesquisa” salvos.", type = "message")
  })

  # ---- Gerar ---------------------------------------------
  observeEvent(input$gerar_rel, {
    d <- base_rel()
    if (nrow(d) == 0) {
      showNotification("Ainda não há postagens validadas. Valide na aba 2 antes de gerar o relatório.",
                       type = "warning", duration = 8)
      return()
    }
    sem_com <- d %>% group_by(candidato) %>% summarise(n = sum(com_pos + com_neu + com_neg), .groups = "drop") %>%
      filter(n == 0) %>% pull(candidato)
    if (length(sem_com)) {
      showNotification(paste0("Sem comentários classificados: ", paste(nome_completo(sem_com), collapse = ", "),
                              ". As seções de comentários não terão esses candidatos. Na aba 2, use “Aceitar classificação ",
                              "da IA” (classifica e aceita os comentários) e gere de novo."), type = "warning", duration = 15)
    }
    if (str_detect(input$texto_rel, "\\[[^\\]]+\\]")) {
      showNotification("Atenção: o texto ainda tem lembretes entre [colchetes].", type = "warning", duration = 8)
    }
    # Salva o texto do período só se ele mudou (preserva a formatação dos textos antigos)
    texto_atual <- str_trim(input$texto_rel)
    if (nzchar(texto_atual) && !identical(texto_atual, str_trim(texto_periodo_atual() %||% ""))) {
      salvar_texto_atual()
    }
    sobre <- sobre_atual()
    salvar_sobre(sobre, idioma_campos() %||% "pt")
    config_rel <- config_relatorio_atual()
    salvar_config_relatorio(config_rel)
    # % de postagens analisadas: o da rodada mais recente (não histórica)
    recentes <- keep(rodadas(), \(id) !isTRUE(ler_rodada(id)$historico))
    proporcao <- if (length(recentes)) ler_rodada(recentes[1])$proporcao %||% PROPORCAO_TOP_PADRAO else PROPORCAO_TOP_PADRAO
    criterio <- if (length(recentes)) ler_rodada(recentes[1])$criterio %||% "likes" else "likes"
    ok <- tryCatch({
      withProgress(message = "Gerando o relatório…", value = 0.5,
                   gerar_relatorio(d, periodo_inicial = periodo_sel()$tipo, proporcao = proporcao, criterio = criterio,
                                   modelo_rotulo = input$modelo_rotulo, sobre = sobre, config = config_rel))
      TRUE
    }, error = notificar_erro("Erro ao gerar o relatório:"))
    req(ok)
    candidatos_info(ler_candidatos_info())
    versao_rel(versao_rel() + 1)
    showNotification("Relatório gerado!", type = "message")
  })

  output$resultado_rel <- renderUI({
    versao_rel()
    arquivo <- file.path(PASTA_RELATORIO, "index.html")
    if (!file.exists(arquivo)) return(NULL)
    card(
      card_header(class = "ok cabecalho-acoes",
                  span(icon("circle-check"), " Relatório gerado em ", format(file.mtime(arquivo), "%d/%m/%Y %H:%M")),
                  actionLink("excluir_rel", tagList(icon("trash-can"), " Excluir"), class = "small text-danger")),
      card_body(
        div(class = "d-flex gap-2 flex-wrap",
            actionButton("abrir_rel", "Abrir no navegador", icon = icon("up-right-from-square"), class = "btn-sm btn-primary"),
            downloadButton("baixar_rel", "Baixar (.html com as fotos)", class = "btn-sm btn-light"),
            downloadButton("baixar_monit", "Dados (.csv)", class = "btn-sm btn-light")),
        p(class = "dica mt-2 mb-0",
          "A pasta ", code(PASTA_RELATORIO), " (index.html, dados e ", code("assets/img_cand"),
          ") está pronta para publicar, por exemplo no GitHub Pages.")
      )
    )
  })

  output$baixar_rel <- downloadHandler(
    filename = function() "relatorio.html",
    # Arquivo único: as fotos de assets/img_cand vão dentro do HTML
    content = function(file) {
      html <- paste(readLines(file.path(PASTA_RELATORIO, "index.html"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
      writeLines(embutir_imagens(html), file, useBytes = TRUE)
    }
  )
  output$baixar_monit <- downloadHandler(
    filename = function() "monitoramento.csv",
    content = function(file) file.copy(file.path(PASTA_RELATORIO, "dados", "monitoramento.csv"), file)
  )
  observeEvent(input$abrir_rel, browseURL(normalizePath(file.path(PASTA_RELATORIO, "index.html"))))

  observeEvent(input$excluir_rel, {
    showModal(modalDialog(
      title = "Excluir o relatório gerado?",
      p("A pasta ", code(PASTA_RELATORIO), " (relatório, dados e fotos copiadas) será apagada. ",
        "As análises salvas e as validações continuam guardadas; dá para gerar de novo quando quiser."),
      footer = tagList(modalButton("Cancelar"),
                       actionButton("confirmar_excluir_rel", "Excluir relatório", class = "btn-danger")),
      easyClose = TRUE
    ))
  })
  observeEvent(input$confirmar_excluir_rel, {
    excluir_relatorio()
    removeModal()
    versao_rel(versao_rel() + 1)
    showNotification("Relatório excluído.", type = "message")
  })
}

shinyApp(ui, server)
