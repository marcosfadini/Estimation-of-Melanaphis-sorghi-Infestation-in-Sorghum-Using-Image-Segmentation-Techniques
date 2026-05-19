--------------------------------------------------------------------------------
#PRELIMINARES
ls()            #requests all objects in R's brain
rm(list=ls())    #we use two functions at once, rm an ls. rm stands for 

getwd()			    #"get working directory", where R in "currently" loonking...
setwd("C:/Users/Fadini/Documents/2. orientações e defesas/2. concluidas/2025_Ms_Antonio Antunes Neto/6. capitulo_ii")
getwd()			    #use getwd to confirm that R is now looking here

detach(data)
rm(data)


#-------------------------------------------------------------------------------
#05.dez.2025

#Conjunto de dados se referente novas imagens coletas por Antonio Antunes Neto
#apos a defesa da dissertacao de mestrado.


#-------------------------------------------------------------------------------
#Entrada de dados e ajuste dos tipos de variaveis
data <- read.table("1. imgens_cap_ii_novas_modificada.csv",h=T,sep=";",dec=",")

data

names(data)

str(data)

data$imagem                    <- as.factor (data$imagem)
data$metodo                    <- as.factor (data$metodo)

data$n_estimado                <-  as.numeric (data$n_estimado)
data$n_real                    <-  as.numeric (data$n_real)

data$diferenca                 <-  as.numeric (data$diferenca)
data$diferenca_absoluta        <-  as.numeric (data$diferenca_absoluta)

data$planta                    <-  as.numeric (data$planta)

data$infestacao_no_olho        <-  as.numeric (data$infestacao_no_olho)
data$injuria_no_olho           <-  as.numeric (data$injuria_no_olho)

str(data)

attach(data)

#
#-------------------------------------------------------------------------------
#Carregamento de pacotes
if(!require(pacman)){install.packages("pacman")}
pacman::p_load(ggplot2, dplyr, scales, ggpubr, grDevices, ggimage,stringr,ggsignif,stringr)


#-------------------------------------------------------------------------------
#05.dez.2025
#Boxplot para imagens NOVAS de UMA PLANTA DE SORGO COLETADAS A TARDE

ggplot(data, aes(y = diferenca, x = metodo,
                 fill = metodo)) +
  
  geom_hline(yintercept=0, linetype="dashed", color = "red", size=0.5) +
  
  geom_errorbar(stat = "boxplot", width = 0.05) +
  
  geom_boxplot(width = 0.3,
               outlier.shape = 1, 
               outlier.size = 2,
               show.legend = FALSE) +
  
  scale_x_discrete(labels = stringr::str_wrap(c("Adaptative Threshold",
                                                "Canny",
                                                "Otsu"), 
                                              width = 15)) +
  
  ggsignif::geom_signif(comparisons = list(c("adaptive_threshold", "canny")), 
                        annotation = "***, p < 0.001", 
                        y_position = 150, 
                        vjust = -0.05, 
                        textsize = 5,
                        tip_length = c(0.1, 0.01))+
  
  ggsignif::geom_signif(comparisons = list(c("canny", "otsu")), 
                        annotation = "***, p < 0.001", 
                        y_position = 140, 
                        vjust = -0.05, 
                        textsize = 5,
                        tip_length = c(0.1, 0.01))+
  
  labs(y = "Difference between actual and estimated aphids", 
       x = "Estimation methods") +
  
  theme_classic() +
  
  theme(legend.position="none",axis.title = element_text(size = 14)) +
  
  #scale_x_discrete(labels = c("Adaptative Threshold","Canny","Otsu")) +
  
  (theme(axis.title.x = element_text(size = 13, face = "bold", margin = margin(t = 20)),  #eixo x
         axis.title.y = element_text(size = 13, face = "bold", margin = margin(r = 20)))) 


ggsave("3. metodos_campo_novas_imagens.tiff", height = 5, width = 5, units = "in", dpi = 600)
ggsave("3. metodos_campo_novas_imagens.jpg",  height = 5, width = 5, units = "in", dpi = 300)


#-------------------------------------------------------------------------------
#05.ago.2025

#Kruskal-Wallis test para avaliar diferencas entre contados e estimados  -------- 
kruskal.test(data$diferenca ~ data$metodo)   #chi-squared= 192.94, df= 2, p= 2.2e-16 = <0.001


#Teste  posteriori, Teste de Dunn com ajuste de P "bonferroni"-------------------
library(rstatix)

print(dunn_test(diferenca ~ metodo, 
                data= data, 
                p.adjust.method = "bonferroni"), n=25)     #print mostra todas as linhas


#-------------------------------------------------------------------------------
#-------------------------------------------------------------------------------
#05.dez.2025

#Pensando entao em comparar os valores reais e os estimados pelo metodo das 
#imagens e pelo metodo "no olho" podemos utilizar um teste de correlacao. 

#Acredito que mais adequado, neste caso, seria a correlacao de Spearman.


#-------------------------------------------------------------------------------
#Correlacao de Spearman’

plot(data$n_real ~ data$n_estimado)

plot(n_real[metodo=="adaptive_threshold"], n_estimado[metodo=="adaptive_threshold"])
plot(n_real[metodo=="canny"]             , n_estimado[metodo=="canny"])
plot(n_real[metodo=="otsu"]              , n_estimado[metodo=="otsu"]) 


cor.test(n_real[metodo=="adaptive_threshold"], n_estimado[metodo=="adaptive_threshold"]) # cor= 0.38, df= 55, p= 0.004 **
cor.test(n_real[metodo=="canny"]             , n_estimado[metodo=="canny"])              # cor= 0.24, df= 55, p= 0.074 ns
cor.test(n_real[metodo=="otsu"]              , n_estimado[metodo=="otsu"])               # cor= 0.31, df= 55, p= 0.018 *


#-------------------------------------------------------------------------------
#Graficos de dispersao por metodo

ggplot(data, aes(x = n_real, 
                 y = n_estimado,
                 colour = metodo)) +
  
  geom_point() +
  
  labs(y = "Aphids stimated number", 
       x = "Aphids actual number") +
  
  theme_bw() +
  
  facet_wrap(~ metodo,               #fazer graficos por metodo de estimativa
             ncol = 3,               #duas colunas
             scales = "free",
             labeller = labeller(metodo = 
                                   c("adaptive_threshold" = "Adaptive threshold",
                                     "canny" = "Canny",
                                     "otsu" = "Otsu"))) +       #
  
  
  theme(legend.position="none",axis.title = element_text(size = 14)) +
  
  (theme(axis.title.x = element_text(size = 12, face = "bold", margin = margin(t = 20)),  #eixo x
         axis.title.y = element_text(size = 12, face = "bold", margin = margin(r = 20))))

ggsave("3. metodos_dispersao_novas_imagens.tiff", height = 3, width = 7, units = "in", dpi = 600)
ggsave("3. metodos_dispersao_novas_imagens.jpg" , height = 3, width = 7, units = "in", dpi = 300)


#-------------------------------------------------------------------------------


