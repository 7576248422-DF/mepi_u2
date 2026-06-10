library(googlesheets4)

url <- "https://docs.google.com/spreadsheets/d/19Ury6EQIt4b-qQa5V0J9ACZYD4-U2T0ufhuvMsi795k/edit?gid=59105044#gid=59105044"

gs <- as_sheets_id(url)

datos <- range_read(ss = gs, sheet = "datos")

View(datos)
