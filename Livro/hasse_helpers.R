# ---------------------------------------------------------------------------
# Diagramas de Hasse (estrutura do delineamento) — MATD48
# ---------------------------------------------------------------------------
# Compartilhado entre Livro/ (bookdown) e Aulas2026/ (xaringan). Cada arquivo
# que usa diagramas de Hasse deve dar source() neste arquivo no seu chunk de
# setup -- em Livro/: source("hasse_helpers.R"); em Aulas2026/:
# source("../Livro/hasse_helpers.R"). (O bookdown roda cada capitulo em sessao
# R nova -- new_session: yes --, entao nao ha como compartilhar a funcao de
# outra forma.)
#
# DECISOES DE PROJETO (nao alterar sem entender o porque):
#
# 1. O LAYOUT E AUTOMATICO, via Graphviz (`dot`, instalado no sistema). A versao
#    anterior pedia coordenadas x/y digitadas a mao para cada no, o que produzia
#    diagramas torcidos e obrigava a reposicionar tudo a cada no novo.
#
# 2. OS GRAUS DE LIBERDADE SAO CALCULADOS, nao digitados. Informa-se apenas o
#    numero de CLASSES de cada termo; o gl sai da regra padrao do diagrama de
#    Hasse (Oehlert 2010, cap. 12; Bailey 2008, cap. 10):
#
#        gl(v) = classes(v) - soma de gl(u) sobre TODO termo u acima de v
#
#    onde "acima" = todo ancestral no diagrama (fecho transitivo das arestas),
#    nao apenas o pai imediato. Digitar gl a mao foi fonte de erro no material
#    anterior; aqui um gl errado so pode vir de uma estrutura errada, que o
#    proprio diagrama deixa visivel.
#
# 3. A SAIDA E UM ARQUIVO SVG ESTATICO, gravado em caminho fixo e incluido com
#    knitr::include_graphics(). Isso contorna o bug conhecido do bookdown com
#    output_dir: "." (figuras geradas pelo knitr nao sao copiadas para fora de
#    _bookdown_files/ e aparecem quebradas no livro publicado -- ver CLAUDE.md,
#    footgun #2). Arquivo estatico nao passa por esse caminho.
# ---------------------------------------------------------------------------

# Ancestrais de cada no (fecho transitivo das arestas, subindo o diagrama).
.hasse_ancestrais <- function(termos, arestas) {
  pais <- lapply(termos, function(v) as.character(arestas$de[arestas$para == v]))
  names(pais) <- termos
  anc <- vector("list", length(termos))
  names(anc) <- termos
  for (v in termos) {                      # termos vem em ordem topologica
    a <- character(0)
    for (p in pais[[v]]) a <- union(a, c(p, anc[[p]]))
    anc[[v]] <- a
  }
  anc
}

# Ordena os termos topologicamente (todo pai antes de todo filho).
.hasse_ordem_topologica <- function(termos, arestas) {
  restantes <- termos
  ordem <- character(0)
  while (length(restantes)) {
    livres <- restantes[!vapply(restantes, function(v) {
      any(arestas$de %in% restantes & arestas$para == v)
    }, logical(1))]
    if (!length(livres)) {
      stop("Estrutura invalida: ha ciclo nas arestas do diagrama de Hasse.")
    }
    ordem <- c(ordem, livres)
    restantes <- setdiff(restantes, livres)
  }
  ordem
}

#' Graus de liberdade de cada termo, a partir da estrutura
#'
#' @param nos      data.frame/tibble com colunas `termo` e `classes`
#' @param arestas  data.frame/tibble com colunas `de` e `para`
#' @return o mesmo `nos`, com a coluna `gl` calculada
hasse_gl <- function(nos, arestas) {
  nos <- as.data.frame(nos, stringsAsFactors = FALSE)
  arestas <- as.data.frame(arestas, stringsAsFactors = FALSE)
  stopifnot(all(c("de", "para") %in% names(arestas)))

  # Saida para diagramas ESQUEMATICOS: quando um no agrega varios termos
  # ("Interacoes duplas (6 termos)"), nao existe "numero de classes" que gere o
  # gl pela regra do poset, e o gl e informado direto. Usar so nesse caso; o
  # caminho padrao (coluna `classes`) e o que protege contra gl digitado errado.
  if (!"classes" %in% names(nos) && "gl" %in% names(nos)) {
    nos$gl <- as.integer(nos$gl)
    return(nos)
  }
  stopifnot(all(c("termo", "classes") %in% names(nos)))

  soltos <- setdiff(unique(c(arestas$de, arestas$para)), nos$termo)
  if (length(soltos)) {
    stop("Aresta referencia termo inexistente: ", paste(soltos, collapse = ", "))
  }

  ordem <- .hasse_ordem_topologica(nos$termo, arestas)
  anc <- .hasse_ancestrais(ordem, arestas)

  gl <- stats::setNames(rep(NA_real_, nrow(nos)), nos$termo)
  classes <- stats::setNames(nos$classes, nos$termo)
  for (v in ordem) gl[v] <- classes[[v]] - sum(gl[anc[[v]]])

  if (any(gl < 0)) {
    stop("gl negativo em: ", paste(names(gl)[gl < 0], collapse = ", "),
         ". Verifique o numero de classes ou as arestas da estrutura.")
  }
  nos$gl <- as.integer(gl[nos$termo])
  nos
}

# Paleta por PAPEL do termo (nov/2026: o professor achou os diagramas de 2025,
# com nos coloridos, mais legiveis que a versao monocromatica). A cor diz o que
# o termo e na estrutura; o gl continua calculado.
.hasse_paleta <- list(
  media      = c(fundo = "#e9edf2", borda = "#5b6b7f", texto = "#2c3540"),
  tratamento = c(fundo = "#d6e8fa", borda = "#1f6fb2", texto = "#103a5e"),
  bloco      = c(fundo = "#fde6c8", borda = "#c46a00", texto = "#6b3a00"),
  interacao  = c(fundo = "#e7dcf5", borda = "#6a3fa0", texto = "#3a2160"),
  unidade    = c(fundo = "#dff1e2", borda = "#2e8b57", texto = "#174a2d"),
  erro       = c(fundo = "#f9d9d9", borda = "#b03030", texto = "#5e1515")
)

# Papel deduzido do nome quando a coluna `papel` nao e informada: "Média" ->
# media; termo sem filhos -> erro; nome com "×"/"x"/":" -> interacao; nome com
# unidade/parcela/UE -> unidade; bloco/linha/coluna/lote/dia/sujeito/... -> bloco;
# resto -> tratamento. Na duvida, informe `papel` explicitamente.
.hasse_papel <- function(nos, arestas) {
  if ("papel" %in% names(nos)) return(as.character(nos$papel))
  t <- nos$termo
  folha <- !t %in% arestas$de
  vapply(seq_along(t), function(i) {
    x <- tolower(t[i])
    if (grepl("^m[ée]dia", x)) "media"
    else if (folha[i]) "erro"
    else if (grepl("×|:| x ", x)) "interacao"
    else if (grepl("unidade|parcela|^ue\\b|subparcela|animal|vaso|planta", x)) "unidade"
    else if (grepl("bloco|linha|coluna|lote|dia|turno|sujeito|paciente|r[ée]plica|placa|carro|operador|forno|m[áa]quina", x)) "bloco"
    else "tratamento"
  }, character(1))
}

#' Desenha o diagrama de Hasse e devolve o caminho do SVG gerado
#'
#' @param nos      data.frame com `termo`, `classes` e (opcional) `rotulo`,
#'   `papel` (media/tratamento/bloco/interacao/unidade/erro -- define a cor; se
#'   ausente, e deduzido do nome) e `aleatorio` (TRUE desenha a borda tracejada e
#'   o nome sublinhado, convencao usual para efeito aleatorio)
#' @param arestas  data.frame com `de`, `para`
#' @param arquivo  caminho do SVG a gravar
#' @param titulo   titulo opcional desenhado acima do diagrama
#' @param destacar vetor de termos a realcar (borda grossa dourada)
#' @param legenda  TRUE acrescenta uma legenda de cores sob o diagrama
#' @return o caminho do arquivo, para uso em knitr::include_graphics()
#' @param tamanho  vetor c(largura, altura) em POLEGADAS limitando o desenho. O
#'   Graphviz reduz o diagrama proporcionalmente para caber nesse retangulo (nunca
#'   amplia). E o unico jeito confiavel de controlar a ALTURA da figura: em slides
#'   xaringan, `out.width` limita so a largura.
#' @param compacto  TRUE aproxima os niveis verticalmente (ranksep menor), util em
#'   cadeias longas (submuestreo, fatoriais de 3 fatores).
hasse_svg <- function(nos, arestas, arquivo, titulo = NULL, destacar = character(0),
                      tamanho = NULL, compacto = FALSE, legenda = FALSE) {
  nos <- hasse_gl(nos, arestas)
  if (!"rotulo" %in% names(nos)) nos$rotulo <- nos$termo
  # Em rotulo HTML-like do Graphviz, "\n" nao quebra linha -- e preciso <BR/>.
  nos$rotulo <- gsub("\n", "<BR/>", nos$rotulo, fixed = TRUE)
  papel <- .hasse_papel(nos, arestas)
  aleat <- if ("aleatorio" %in% names(nos)) as.logical(nos$aleatorio) else rep(FALSE, nrow(nos))
  aleat[is.na(aleat)] <- FALSE

  dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
  id <- function(x) paste0("n", match(x, nos$termo))

  # Rotulo em tabela HTML do Graphviz: nome em cima, "classes / gl" embaixo.
  linhas_nos <- vapply(seq_len(nrow(nos)), function(i) {
    pal <- .hasse_paleta[[papel[i]]]
    if (is.null(pal)) stop("Papel desconhecido no diagrama de Hasse: ", papel[i])
    dest <- nos$termo[i] %in% destacar
    nome <- if (aleat[i]) sprintf("<U>%s</U>", nos$rotulo[i]) else nos$rotulo[i]
    sprintf(
      '  %s [label=<<TABLE BORDER="0" CELLBORDER="0" CELLSPACING="0">
         <TR><TD><FONT COLOR="%s"><B>%s</B></FONT></TD></TR>
         <TR><TD><FONT POINT-SIZE="10" COLOR="%s">%s%s</FONT></TD></TR>
       </TABLE>>, fillcolor="%s", color="%s", penwidth=%s, style="%s"];',
      id(nos$termo[i]), pal[["texto"]], nome, pal[["texto"]],
      if ("classes" %in% names(nos) && !is.na(nos$classes[i]))
        sprintf(if (nos$classes[i] == 1) "%d classe &#183; " else "%d classes &#183; ", nos$classes[i])
      else "",
      sprintf("%d gl", nos$gl[i]),
      pal[["fundo"]], if (dest) "#b8860b" else pal[["borda"]],
      if (dest) "3.2" else "1.8",
      if (aleat[i]) "rounded,filled,dashed" else "rounded,filled"
    )
  }, character(1))

  # Legenda opcional: so os papeis presentes no diagrama.
  linhas_legenda <- if (isTRUE(legenda)) {
    nomes <- c(media = "Média", tratamento = "Fator de tratamento", bloco = "Bloco / restrição",
               interacao = "Interação", unidade = "Unidade", erro = "Erro (unidade observada)")
    pres <- intersect(names(nomes), unique(papel))
    celulas <- vapply(pres, function(k) sprintf(
      '<TD BGCOLOR="%s" BORDER="1" COLOR="%s"><FONT POINT-SIZE="9" COLOR="%s"> %s </FONT></TD>',
      .hasse_paleta[[k]][["fundo"]], .hasse_paleta[[k]][["borda"]],
      .hasse_paleta[[k]][["texto"]], nomes[[k]]), character(1))
    if (any(aleat)) celulas <- c(celulas,
      '<TD BORDER="0"><FONT POINT-SIZE="9" COLOR="#444444"> tracejado/sublinhado = efeito aleatório </FONT></TD>')
    c(sprintf('  legenda [shape=plaintext, style="", label=<<TABLE BORDER="0" CELLSPACING="4"><TR>%s</TR></TABLE>>];',
              paste(celulas, collapse = "")),
      sprintf('  %s -> legenda [style=invis];', id(nos$termo[!nos$termo %in% arestas$de][1])))
  } else character(0)

  linhas_arestas <- vapply(seq_len(nrow(arestas)), function(i) {
    sprintf("  %s -> %s;", id(arestas$de[i]), id(arestas$para[i]))
  }, character(1))

  dot <- paste(c(
    "digraph hasse {",
    "  rankdir=TB;",
    "  bgcolor=\"transparent\";",
    if (!is.null(tamanho)) sprintf('  size="%s,%s";', tamanho[1], tamanho[2]),
    sprintf("  ranksep=%s; nodesep=%s;", if (compacto) "0.28" else "0.45",
            if (compacto) "0.22" else "0.35"),
    if (!is.null(titulo)) sprintf('  label=<<B>%s</B>>; labelloc="t"; fontsize=14; fontname="Helvetica"; fontcolor="#2c3540";' , titulo),
    "  node [shape=box, style=\"rounded,filled\", fontname=\"Helvetica\", fontsize=12, margin=\"0.16,0.09\"];",
    "  edge [arrowhead=none, color=\"#8a94a3\", penwidth=1.6];",
    linhas_nos,
    linhas_arestas,
    linhas_legenda,
    "}"
  ), collapse = "\n")

  dot_tmp <- tempfile(fileext = ".dot")
  writeLines(dot, dot_tmp)
  st <- system2("dot", c("-Tsvg", shQuote(dot_tmp), "-o", shQuote(arquivo)))
  if (st != 0 || !file.exists(arquivo)) {
    unlink(dot_tmp)
    stop("Falha ao gerar o SVG com o Graphviz (`dot`). Status: ", st)
  }
  # No PDF do livro (LaTeX, scripts/gerar_pdf_livro.R) SVG não entra: devolve um PDF vetorial
  # gerado pelo mesmo Graphviz, com o mesmo desenho.
  if (isTRUE(knitr::is_latex_output())) {
    arquivo_pdf <- sub("\\.svg$", ".pdf", arquivo)
    st <- system2("dot", c("-Tpdf", shQuote(dot_tmp), "-o", shQuote(arquivo_pdf)))
    unlink(dot_tmp)
    if (st != 0 || !file.exists(arquivo_pdf)) stop("Falha ao gerar o PDF do diagrama de Hasse.")
    return(arquivo_pdf)
  }
  unlink(dot_tmp)
  arquivo
}

#' Tabela de fontes de variacao correspondente ao diagrama (para conferencia)
#'
#' Serve para o texto mostrar, ao lado do diagrama, que os gl fecham: a soma
#' dos gl de todos os termos e igual ao numero de observacoes.
hasse_tabela <- function(nos, arestas) {
  nos <- hasse_gl(nos, arestas)
  nos[, intersect(c("termo", "classes", "gl"), names(nos))]
}
