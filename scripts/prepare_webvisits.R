# Prepara a serie diaria de visitas unicas do arquivo bruto.
input_file <- "data/raw/daily-website-visitors.xls"
output_file <- "data/processed/webvisits_filtered.csv"

if (!file.exists(input_file)) stop("Arquivo bruto nao encontrado: ", input_file)

# Apesar da extensao .xls, o arquivo fornecido esta em formato CSV.
dados <- read.csv(input_file, sep = ",", header = TRUE,
                  stringsAsFactors = FALSE, check.names = FALSE)
colunas_necessarias <- c("Date", "Unique.Visits")
faltantes <- setdiff(colunas_necessarias, names(dados))
if (length(faltantes)) {
  stop("Colunas ausentes no arquivo bruto: ", paste(faltantes, collapse = ", "))
}

visitas <- gsub(",", "", dados[["Unique.Visits"]], fixed = TRUE)
serie <- data.frame(
  date = as.Date(dados$Date, format = "%m/%d/%Y"),
  y = as.numeric(visitas)
)
serie <- serie[complete.cases(serie), ]
serie <- serie[order(serie$date), ]
if (!nrow(serie)) stop("O arquivo nao contem observacoes validas.")
if (anyDuplicated(serie$date)) stop("Existem datas duplicadas no arquivo bruto.")
if (any(as.integer(diff(serie$date)) != 1L)) {
  stop("A serie precisa ter uma observacao para cada dia consecutivo.")
}

dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
write.csv(serie, output_file, row.names = FALSE)
message("Serie tratada salva em ", output_file)
