#primera practica 0.1R
#ejecutar
x <- "Hola"
y <- "UNTRM"
paste(x,y)
#Ayuda: F1+fn, fn o ?
?paste

paste(x,y,sep = " _ " )
paste(x,y)


1X <- "Hello"

X1 <- "Hello"
paste(X1, y)
#Vectores
?c()
notas <- c(15, 16, 18)
mean(notas)

#piper => posit (RStudi)

library(tidyverse)

#%>% (ctrl + shif + m)
c(15, 16, 18) %>% mean() %>% paste("Nota promedio", .)
