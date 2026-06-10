title: ""
author: ""
format:
  html:
  toc: true
toc-expand: true
toc-depth: 4
toc-location: left
number-sections: true
self-contained: true
code-fold: true
output-file: "ESM"
editor_options: 
  chunk_output_type: console
execute: 
  warning: false
message: false
echo: true
---
  
  # Project Setup
  
  {r}
#| label:  setup

source('https://inkaverse.com/setup.r')


# Data import

{r}
gs <- "https://docs.google.com/spreadsheets/d/15r7ZwcZZHbEgltlF6gSFvCTFA-CFzVBWwg3mFlRyKPs/edit?gid=172957346#gid=172957346" %>% 
  as_sheets_id()

fb <- gs %>% 
  range_read(ss = .,sheet = "fb")

#modelo estadistico 
$$lfa = u + bloque + I + G + I*G + e$$
  
  
  #Analisis de varianza
  ´´(r)
modelo <- aov(lfa ~ bloque + riego + geno +riego*geno. data = fb)

anova(modelo)

#Comparacion de medias 
{r}
library(emmeans)

mc <- emmeans(modelo, ~ geno / riego) %>% 
  cld(., adjust = "turkey", letters = letters) %>%
  



mc 

str(mc)
