library(tidyr)
library(syuzhet)
library(tm)
library(RColorBrewer)
library(wordcloud)
library(NLP)
texto_cadena <- scan(file = "https://raw.githubusercontent.com/programminghistorian/jekyll/gh-pages/assets/analisis-de-sentimientos-r/galdos_miau.txt", fileEncoding = "UTF-8", what = character(), sep = "\n", allowEscapes = T)

texto_palabras <- get_tokens(texto_cadena)
head(texto_palabras)
    
length(texto_palabras)

oraciones_vector <- get_sentences(texto_cadena)
length(oraciones_vector)

sentimientos_df <- get_nrc_sentiment(texto_palabras, lang="spanish")

head(sentimientos_df)

summary(sentimientos_df)

barplot(
  colSums(prop.table(sentimientos_df[, 1:8])),
  space = 0.2,
  horiz = FALSE,
  las = 1,
  cex.names = 0.7,
  col = brewer.pal(n = 8, name = "Set3"),
  main = "'Miau' de Benito Pérez Galdós, edición de 1907",
  sub = "Análisis realizado por Tonysé de la Rosa , Ms.C",
  xlab="emociones", ylab = NULL)


 barplot(colSums(prop.table(sentimientos_df[, 1:8])))
 
 palabras_tristeza <- texto_palabras[sentimientos_df$sadness> 0]
 palabras_Alegría <- texto_palabras[sentimientos_df$joy> 0]
 
 palabras_tristeza_orden <- sort(table(unlist(palabras_tristeza)), decreasing = TRUE)
 palabras_alegría_orden <- sort(table(unlist(palabras_Alegría)), decreasing = TRUE)
 
 head(palabras_tristeza_orden, n = 50)
 head(palabras_alegría_orden, n = 50)
 
length(palabras_tristeza_orden)
 nube_emociones_vector <- c(
       paste(texto_palabras[sentimientos_df$sadness> 0], collapse = " "),
       paste(texto_palabras[sentimientos_df$joy > 0], collapse = " "),
       paste(texto_palabras[sentimientos_df$anger > 0], collapse = " "),
       paste(texto_palabras[sentimientos_df$fear > 0], collapse = " "))
 
nube_emociones_vector <- iconv(nube_emociones_vector, "latin1", "UTF-8")
nube_corpus <- Corpus(VectorSource(nube_emociones_vector))
nube_tdm <- TermDocumentMatrix(nube_corpus)
nube_tdm <- as.matrix(nube_tdm)
head(nube_tdm)

colnames(nube_tdm) <- c('tristeza', 'felicidad', 'enfado', 'confianza')
head(nube_tdm)

set.seed(757) # puede ser cualquier número
comparison.cloud(nube_tdm, random.order = FALSE,
                                    colors = c("green", "red", "orange", "blue"),
                                    title.size = 1, max.words = 50, scale = c(2.5, 1), rot.per = 0.4)

sentimientos_valencia <- (sentimientos_df$negative *-1) + sentimientos_df$positive

simple_plot(sentimientos_valencia)

write.csv(sentimientos_df, file = "analisis_sent_miau.csv", row.names = texto_palabras)
