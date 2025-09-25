# Processamento de Linguagem Natural em R
# Extraindo entidades de textos
# https://cran.rstudio.com/web/packages/NLP/NLP.pdf

# ***** Esta é a versão 2.0 deste script, atualizado em 02/07/2017 *****
# ***** Esse script pode ser executado nas versões 3.3.1, 3.3.2, 3.3.3 e 3.4.0 da linguagem R *****
# ***** Recomendamos a utilização da versão 3.4.0 da linguagem R *****

# Setup do Java
# Windows
Sys.setenv(JAVA_HOME='C:\\Program Files\\Java\\jre1.8.0_111')

# Mac
# sudo ln -s $(/usr/libexec/java_home)/jre/lib/server/libjvm.dylib /usr/local/lib
# Sys.setenv(JAVA_HOME = '/Library/Java/JavaVirtualMachines/jdk1.8.0_112.jdk/Contents/Home/jre')
# Sys.getenv("JAVA_HOME")

# Pacotes
install.packages("rJava")
install.packages("magrittr")
install.packages("openNLP")
install.packages("openNLPmodels.pt", repos = "http://datacube.wu.ac.at/", type = "source")
install.packages("openNLPmodels.en", repos = "http://datacube.wu.ac.at/", type = "source")

library(rJava)
library(NLP)
library(openNLP)
library(magrittr)

# Dataset
bio <- readLines("bio.txt")
print(bio)

# Removendo os espaços entre as frases e transformando os vetores de caracteres em apenas um vetor
bio <- paste(bio, collapse = " ")
print(bio)

# Converte para String (necessario para utilizar OpenNLP)
bio <- as.String(bio)

# Annotators marcam o comeco e fim das strings em palavras e frases
word_ann <- Maxent_Word_Token_Annotator()
sent_ann <- Maxent_Sent_Token_Annotator()

# Apos determinar o que sao frases e palavras, unimos tudo em um novo vetor
bio_annotations <- annotate(bio, list(sent_ann, word_ann))
class(bio_annotations)

# Se os indice foram pulados, provalvemente podem "caracteres tipo ponto, virgula entra outas coisas"
head(bio_annotations)

# Criando um pacote NLP
bio_doc <- AnnotatedPlainTextDocument(bio, bio_annotations)

# Visualizando frases e palavras
sents(bio_doc) %>% head(2)
words(bio_doc) %>% head(10)

# Reconhecimento de Entidades
person_ann <- Maxent_Entity_Annotator(kind = "person")
location_ann <- Maxent_Entity_Annotator(kind = "location")
organization_ann <- Maxent_Entity_Annotator(kind = "organization")

# Pipeline para armazenar todos os objetos coletado
pipeline <- list(sent_ann,
                 word_ann,
                 person_ann,
                 location_ann,
                 organization_ann)
bio_annotations <- annotate(bio, pipeline)

# Isso é que o algoritmo usado exatamente aqui
bio_doc <- AnnotatedPlainTextDocument(bio, bio_annotations)


# Extraindo as entidades
entities <- function(doc, kind) {
  s <- doc$content
  a <- annotations(doc)[[1]]
  if(hasArg(kind)) {
    k <- sapply(a$features, `[[`, "kind")
    s[a[k == kind]]
  } else {
    s[a[a$type == "entity"]]
  }
}

# Extraindo as entidades
entities(bio_doc, kind = "person")
entities(bio_doc, kind = "location")
entities(bio_doc, kind = "organization")


