# Agrega as visitas diarias para obter o total de visitas por mes.
input_file <- "data/processed/webvisits_filtered.csv"
output_file <- "data/processed/webvisits_monthly_filtered.csv"

if (!file.exists(input_file)) stop("Arquivo tratado nao encontrado: ", input_file)

dados <- read.csv(input_file, stringsAsFactors = FALSE)
colunas_necessarias <- c("date", "y")
faltantes <- setdiff(colunas_necessarias, names(dados))
if (length(faltantes)) {
  stop("Colunas ausentes no arquivo de entrada: ", paste(faltantes, collapse = ", "))
}

datas <- as.Date(dados$date)
valores <- as.numeric(dados$y)
if (!nrow(dados) || anyNA(datas) || anyNA(valores) || any(!is.finite(valores))) {
  stop("O arquivo de entrada contem datas ou valores invalidos.")
}
if (anyDuplicated(datas)) stop("Existem datas duplicadas no arquivo de entrada.")
ordem <- order(datas)
datas <- datas[ordem]
valores <- valores[ordem]
if (length(datas) > 1 && any(as.integer(diff(datas)) != 1L)) {
  stop("A serie de entrada precisa ter uma observacao para cada dia consecutivo.")
}

mes <- format(datas, "%Y-%m")
totais <- aggregate(valores, by = list(mes = mes), FUN = sum)
primeiro_dia_mes <- as.Date(paste0(totais$mes, "-01"))
serie_mensal <- data.frame(date = primeiro_dia_mes, y = totais$x)
serie_mensal <- serie_mensal[order(serie_mensal$date), ]
row.names(serie_mensal) <- NULL

dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
write.csv(serie_mensal, output_file, row.names = FALSE)
message("Serie mensal salva em ", output_file, " (", nrow(serie_mensal), " meses).")
