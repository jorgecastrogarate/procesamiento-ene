# Anexo 8 del libro de códigos de ENE: Descarga automática de bases usando R 
# Descarga una vez toda la base de datos de csv trimestrales, luego descarga solo archivos nuevos

library(data.table)
library(lubridate)

if (!dir.exists("csv")) dir.create("csv")

link <- "https://www.ine.cl/docs/default-source/ocupacion-y-desocupacion/bbdd/"
actual <- year(now())
url <- trim <- ano <- c()

  for (y in 2010:actual){
  for (i in c("01-def","02-efm","03-fma","04-mam","05-amj","06-mjj",
              "07-jja","08-jas","09-aso","10-son","11-ond","12-nde")){
    url <- append(url,(paste0(link,y,"/csv/ene-",y,"-",i,".csv")))
    trim <- append(trim,i)
    ano <- append(ano,y)
  }}
# Devuelve TRUE si la URL responde (archivo publicado) dentro de `t` segundos
valid_url <- function(url_in,t=2){
  con <- url(url_in)
  check <- suppressWarnings(try(open.connection(con,open="rt", timeout=t),
                                silent=TRUE)[1])
  suppressWarnings(try(close.connection(con), silent=TRUE))
  ifelse(is.null(check), TRUE, FALSE)
}

# Tabla de URLs con su validez; se conservan solo las publicadas
true <-
  cbind(cbind(cbind(as.data.table(sapply(url,valid_url)),url),ano),trim)
names(true)[1] <- "valid"

true <- true[!(true$valid=="FALSE"),]
destino <- c(paste0("csv/ene-",true$ano,"-",true$trim,".csv"))

# Descarga a csv/ solo los archivos que aún no existen
for (i in seq_along(true$url)){
  if(!file.exists(destino[i])){
    download.file(url = true$url[i], destfile = destino[i], mode = "wb")
    }
  next
}

# Fecha (yyyy-mm-01) del último csv disponible en csv/
archivos <- list.files("csv", pattern = "^ene-\\d{4}-\\d{2}-.+\\.csv$")

fechas <- as.Date(
  sub("^ene-(\\d{4})-(\\d{2})-.+\\.csv$", "\\1-\\2-01", archivos)
)

ultimo_mes <- max(fechas)   