# Executa validacao cruzada temporal com janela expansiva para varios modelos.
# A cada origem, ajusta e gera uma previsao de horizonte h usando somente os
# dados anteriores a essa origem. Retorna os erros por modelo, origem e passo.
#
# Entradas:
#   serie_treino: serie temporal usada na CV, sem o periodo reservado para teste.
#   modelos: data.frame com uma linha por modelo e as respectivas especificacoes.
#   initial: numero de observacoes da serie_treino usadas antes da primeira origem.
#   h: quantidade de passos previstos em cada origem.
#   n_origins: quantidade de pontos usada para distribuir as origens entre
#               initial e o ultimo ponto que ainda permite prever h passos.
#   ajustar_prever: funcao(y, especificacao, h) que ajusta o modelo e devolve
#                   exatamente h valores previstos para a serie y.
#   coluna_nome: nome da coluna de modelos que identifica cada modelo no resultado.
#   preservar_ts: TRUE para criar cada janela com window() e preservar frequencia;
#                 FALSE para selecionar os dados anteriores usando indices.
#
# Saida:
#   Lista com erros (array modelo x origem x horizonte; NA em falhas) e origens
#   (indices das observacoes que encerram cada janela de treino).

executar_cv_temporal <- function(
  serie_treino, 
  modelos, 
  initial, 
  h,
  n_origins, 
  ajustar_prever,
  coluna_nome = "nome",
  preservar_ts = FALSE
) {

  n_treino <- length(serie_treino)

  if (length(initial) != 1 || is.na(initial) || initial < 1 ||
      initial != as.integer(initial)) {
    stop("initial deve ser um inteiro positivo.")
  }
  if (length(h) != 1 || is.na(h) || h < 1 || h != as.integer(h)) {
    stop("h deve ser um inteiro positivo.")
  }
  if (length(n_origins) != 1 || is.na(n_origins) || n_origins < 1 ||
      n_origins != as.integer(n_origins)) {
    stop("n_origins deve ser um inteiro positivo.")
  }
  if (n_treino < initial + h) {
    stop("Serie de treino curta demais para initial e h escolhidos.")
  }
  if (!is.data.frame(modelos) || !nrow(modelos) ||
      !coluna_nome %in% names(modelos)) {
    stop("modelos deve ser um data.frame nao vazio com a coluna de nomes.")
  }
  if (!is.function(ajustar_prever)) {
    stop("ajustar_prever deve ser uma funcao.")
  }

  # Mantem a mesma geracao de origens usada originalmente nos scripts 06 e 08.
  # unique() remove repeticoes que podem surgir apos arredondar a sequencia.
  origens <- unique(round(seq(
    initial,
    n_treino - h,
    length.out = as.integer(n_origins)
  )))
  nomes <- as.character(modelos[[coluna_nome]])
  erros <- array(
    NA_real_,
    dim = c(nrow(modelos), length(origens), as.integer(h)),
    dimnames = list(
      modelo = nomes,
      origem = paste0("origem_", origens),
      horizonte = paste0("h", seq_len(h))
    )
  )

  total_ajustes <- nrow(modelos) * length(origens)
  contador_ajustes <- 0L

  for (m in seq_len(nrow(modelos))) {
    for (i in seq_along(origens)) {
      origem <- origens[i]
      previsao_valida <- FALSE
      treino_origem <- if (preservar_ts) {
        window(serie_treino, end = time(serie_treino)[origem])
      } else {
        serie_treino[seq_len(origem)]
      }
      observado <- as.numeric(
        serie_treino[(origem + 1L):(origem + h)]
      )
      previsto <- tryCatch(
        as.numeric(ajustar_prever(
          treino_origem,
          modelos[m, , drop = FALSE],
          h
        )),
        error = function(e) {
          message(
            "Falha em ", nomes[m], " na origem ", origem, ": ",
            conditionMessage(e)
          )
          NULL
        }
      )

      if (!is.null(previsto) && length(previsto) == h &&
          length(observado) == h) {
        erros[m, i, ] <- observado - previsto
        previsao_valida <- TRUE
      } else if (!is.null(previsto)) {
        message(
          "Previsao invalida para ", nomes[m], " na origem ", origem,
          ": esperado horizonte de ", h, " passos."
        )
      }

      contador_ajustes <- contador_ajustes + 1
      message(
        "Avaliacao ", contador_ajustes, "/", total_ajustes,
        " concluida: ", nomes[m], ", origem ", origem,
        if (previsao_valida) " (previsao valida)." else " (sem previsao valida)."
      )
    }
  }

  list(erros = erros, origens = origens)
}
