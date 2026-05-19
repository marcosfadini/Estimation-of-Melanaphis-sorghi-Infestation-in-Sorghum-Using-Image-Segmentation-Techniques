#------------------------------------------------------------------------------------------------------
#PRELIMINARES
ls()            #requests all objects in R's brain
rm(list=ls())    #we use two functions at once, rm an ls. rm stands for 

getwd()			    #"get working directory", where R in "currently" loonking...
setwd("C:/Users/Fadini/Documents/2. orientações e defesas/1. em andamento/2023_Ms_Antonio Nunes Neto/3. Qualificacao/0. R_analises")
getwd()			    #use getwd to confirm that R is now looking here

detach(data)
rm(data)


#------------------------------------------------------------------------------------------------------
#18.fev.2025
#Conjunto de dados referente a qualificacao de Antonio Nunes Neto. Neste trabalho, Antonio avaliou 
#tres metodos de "leitura" de imagens (i.e. fotos tiradas do celular) as quais estimavam o numero de pulgoes
#sobre as folhas de sorgo. Concomitante a isso, Antonio contou o numero de pulgoes na referida "imagem",
#para o turno da manha e da tarde

#O objetivo do estudo e avaliar qual metodo de "leitura" de imagem mais se aproxima o número real de
#pulgoes e comparar tais esses metodos com o metodo de estimativa "no olho".


#------------------------------------------------------------------------------------------------------
#Entrada de dados e ajuste dos tipos de variaveis
data <- read.table("1. qualificacao.csv",h=T,sep=";",dec=",")

data

names(data)

str(data)

data$imagem          <- as.factor (data$imagem)
data$metodo          <- as.factor (data$metodo)
data$turno           <- as.factor (data$turno)

data$n_estimado                <-  as.numeric (data$n_estimado)
data$n_real                    <-  as.numeric (data$n_real)

data$diferenca                 <-  as.numeric (data$diferenca)
data$diferenca_absoluta        <-  as.numeric (data$diferenca_absoluta)

data$infestacao_no_olho        <-  as.numeric (data$infestacao_no_olho)
data$injuria_no_olho           <-  as.numeric (data$injuria_no_olho)

str(data)

attach(data)


#------------------------------------------------------------------------------------------------------
#Carregamento de pacotes
if(!require(pacman)){install.packages("pacman")}
pacman::p_load(ggplot2, dplyr, scales, ggpubr, grDevices, ggimage,stringr,ggsignif)


#------------------------------------------------------------------------------------------------------
#26.fev.2025

#Teste de normalidade, homogeneidade de variancia e pontos discrepantes


#------------------------------------------------------------------------------------------------------
#25.fev.2025
#O box-plot abaixo compara os metodos de estimativas entre si. Quanto mais proximo a mediana se
#aproximar de zero melhor a estimativa. Ou seja, o valor estimado pelo método se aproxima do valor
#o qual Antonio contou o numero de pulgoes sobre a folha. Pois, a diferenca, neste caso dente a zero,
#caso o valor estimado se aproxime do real.


#------------------------------------------------------------------------------------------------------
#26.fev.2025
#Boxplot para imagens coletadas turno da manha

(data_manha <- data[turno == "manha",])   #seleciona dados para manha

ggplot(data_manha, aes(y = diferenca, x = metodo,
                       fill = metodo)) +
  
  geom_hline(yintercept=0, linetype="dashed", color = "red", size=0.5) +
  
  geom_errorbar(stat = "boxplot", width = 0.05) +
  
  geom_boxplot(width = 0.3,
               outlier.shape = 1, 
               outlier.size = 2,
               show.legend = FALSE) +
  
  ggsignif::geom_signif(comparisons = list(c("adaptive_threshold", "canny")), 
                        annotation = "***, p < 0.001", 
                        y_position = 200, 
                        vjust = -0.05, 
                        textsize = 5,
                        tip_length = c(0.1, 0.01))+
  
  ggsignif::geom_signif(comparisons = list(c("canny", "otsu")), 
                        annotation = "ns, p = 0.602", 
                        y_position = 180, 
                        vjust = -0.05, 
                        textsize = 5,
                        tip_length = c(0.1, 0.01))+
  
  ggtitle("A) Morning") +
  
  labs(y = "Difference between actual and estimated aphids", 
       x = "Estimation methods") +
  
  theme_classic() +
  
  theme(legend.position="none",axis.title = element_text(size = 14)) +
  
  scale_x_discrete(labels = c("Adaptative Threshold","Canny","Otsu")) +
  
  (theme(axis.title.x = element_text(size = 13, face = "bold", margin = margin(t = 20)),  #eixo x
         axis.title.y = element_text(size = 13, face = "bold", margin = margin(r = 20)))) 


ggsave("3. metodos_manha.tiff", height = 5, width = 5, units = "in", dpi = 600)
ggsave("3. metodos_manha.jpg", height = 5, width = 5, units = "in", dpi = 300)


#------------------------------------------------------------------------------------------------------
#26.fev.2025

#Kruskal-Wallis test para avaliar diferencas entre contados e estimados  ------------------------------- 
  kruskal.test(diferenca~metodo, 
               data = data_manha)     #Kruskal-Wallis chi-squared = 62.6, df = 2, p = 2.2e-16 = <0.001

#Teste  posteriori, Teste de Dunn com ajuste de P "bonferroni"-----------------------------------------
library(rstatix)
print(dunn_test(diferenca~metodo, 
                data= data_manha, 
                p.adjust.method = "bonferroni"), n=25)     #print mostra todas as linhas


#------------------------------------------------------------------------------------------------------
#26.fev.2025
#Boxplot para imagens coletadas no turno da tarde

(data_tarde <- data[turno == "tarde",])    #seleciona dados para tarde

ggplot(data_tarde, aes(y = diferenca, x = metodo,
                       fill = metodo)) +
  
  geom_hline(yintercept=0, linetype="dashed", color = "red", size=0.5) +
  
  geom_errorbar(stat = "boxplot", width = 0.05) +
  
  geom_boxplot(width = 0.3,
               outlier.shape = 1, 
               outlier.size = 2,
               show.legend = FALSE) +
  
  ggsignif::geom_signif(comparisons = list(c("adaptive_threshold", "canny")), 
                        annotation = "***, p < 0.001", 
                        y_position = 150, 
                        vjust = -0.05, 
                        textsize = 5,
                        tip_length = c(0.1, 0.01))+
  
    ggsignif::geom_signif(comparisons = list(c("canny", "otsu")), 
                         annotation = "ns, p = 0.112", 
                         y_position = 125, 
                         vjust = -0.05, 
                         textsize = 5,
                         tip_length = c(0.1, 0.01))+
  
  ggtitle("B) Afternoon") +
  
  labs(y = "Difference between actual and estimated aphids", 
       x = "Estimation methods") +
  
  theme_classic() +
  
  theme(legend.position="none",axis.title = element_text(size = 14)) +
  
  scale_x_discrete(labels = c("Adaptative Threshold","Canny","Otsu")) +
  
  (theme(axis.title.x = element_text(size = 13, face = "bold", margin = margin(t = 20)),  #eixo x
         axis.title.y = element_text(size = 13, face = "bold", margin = margin(r = 20))))  

ggsave("3. metodos_tarde.tiff", height = 5, width = 5, units = "in", dpi = 600)
ggsave("3. metodos_tarde.jpg", height = 5, width = 5, units = "in", dpi = 300)


#------------------------------------------------------------------------------------------------------
#26.fev.2025

#Kruskal-Wallis test para avaliar diferencas entre contados e estimados  ------------------------------- 
kruskal.test(diferenca~metodo, 
             data = data_tarde)     #Kruskal-Wallis chi-squared = 87.2, df = 2, p = 2.2e-16 = <0.001

#Teste  posteriori, Teste de Dunn com ajuste de P "bonferroni"-----------------------------------------
library(rstatix)
print(dunn_test(diferenca~metodo, 
                data= data_tarde, 
                p.adjust.method = "bonferroni"), n=25)     #print mostra todas as linhas


#------------------------------------------------------------------------------------------------------
#25.fev.2025

#Pensando entao em comparar os valores reais e os estimados pelo metodo das imagens e pelo metodo
#"no olho" podemos utilizar um teste de correlacao. Acredito que mais adequado, neste caso, seria
#a correlacao de Spearman.

#IMPORTANTE: a imagem, contagem direta na folha e a estimatimativa "no olho" foram realizadas 
#no dia 24.ago.2025

#IMPORTANTE: a imagem, contagem direta na folha e a estimatimativa "no olho" foram realizadas 
#no dia 30.ago.2025, PARA O TURNO DA TARDE


#------------------------------------------------------------------------------------------------------
#Correlacao de Spearman’ para o turno da manha

(data_manha <- data[turno == "manha",])

cor.test(data_manha$n_real, data_manha$infestacao_no_olho)      #*** p<0.001


cor.test(data_manha$n_real[metodo=="adaptive_threshold"], data_manha$n_estimado[metodo=="adaptive_threshold"])  # *
cor.test(data_manha$n_real[metodo=="canny"]             , data_manha$n_estimado[metodo=="canny"])               # ***
cor.test(data_manha$n_real[metodo=="otsu"]              , data_manha$n_estimado[metodo=="otsu"])                # ns


#------------------------------------------------------------------------------------------------------
#Correlacao de Spearman’ para o turno da tarde

(data_manha <- data[turno == "tarde",])

cor.test(data_tarde$n_real, data_tarde$infestacao_no_olho)      #ns


cor.test(data_tarde$n_real[metodo=="adaptive_threshold"], data_tarde$n_estimado[metodo=="adaptive_threshold"])  # ns
cor.test(data_tarde$n_real[metodo=="canny"]             , data_tarde$n_estimado[metodo=="canny"])               # ns
cor.test(data_tarde$n_real[metodo=="otsu"]              , data_tarde$n_estimado[metodo=="otsu"])                # ns


#------------------------------------------------------------------------------------------------------
#25.fev.2025
#Nos graficos abaixo, estamos relacionando o numero real (contado diretamente sobre a folha de sorgo)
#os estimados pelas imagens/metodos de estimativa e pelo metodo convencional "no olho"

#IMPORTANTE: a imagem, contagem direta na folha e a estimatimativa "no olho" foram realizadas 
#no dia 24.ago.2025, PARA O TURNO DA MANHA

#IMPORTANTE: a imagem, contagem direta na folha e a estimatimativa "no olho" foram realizadas 
#no dia 30.ago.2025, PARA O TURNO DA TARDE


#------------------------------------------------------------------------------------------------------
#Graficos de dispersao para o turno da manha 

(data_manha <- data[turno == "manha",])


ggplot(data_manha, aes(x = n_real, 
                       y = n_estimado,
                       colour = metodo)) +
  
  geom_point() +
  
  ggtitle("A) Morning") +
  
  labs(y = "Aphids stimated number", 
       x = "Aphids actual number") +
  
  theme_bw() +
  
  facet_wrap(~ metodo,               #fazer graficos por metodo de estimativa
             ncol = 3,               #duas colunas
             scales = "free",
             labeller = labeller(metodo = 
                                   c("adaptive_threshold" = "Adaptive threshold",
                                     "canny" = "Canny",
                                     "otsu" = "Otsu"))) +       #escala livre, mesma escala todas companhias
  
  
  theme(legend.position="none",axis.title = element_text(size = 14)) +
  
  (theme(axis.title.x = element_text(size = 12, face = "bold", margin = margin(t = 20)),  #eixo x
         axis.title.y = element_text(size = 12, face = "bold", margin = margin(r = 20))))

ggsave("3. metodos_real_manha.tiff", height = 3, width = 7, units = "in", dpi = 600)
ggsave("3. metodos_real_manha.jpg", height = 3, width = 7, units = "in", dpi = 300)


#------------------------------------------------------------------------------------------------------
#26.fev.2025
#Graficos de dispersao para o turno da tarde 

(data_tarde <- data[turno == "tarde",])

ggplot(data_tarde, aes(x = n_real, 
                       y = n_estimado,
                       colour = metodo)) +
  
  geom_point() +
  ggtitle("B) Afternoon") +
  
  labs(y = "Aphids stimated number", 
       x = "Aphids actual number") +
  
  theme_bw() +
  
  facet_wrap(~ metodo,               #fazer graficos por metodo de estimativa
             ncol = 3,               #duas colunas
             scales = "free",
             labeller = labeller(metodo = 
                                   c("adaptive_threshold" = "Adaptive threshold",
                                     "canny" = "Canny",
                                     "otsu" = "Otsu"))) +       #escala livre, mesma escala todas companhias
  
  
  theme(legend.position="none",axis.title = element_text(size = 14)) +
  
  (theme(axis.title.x = element_text(size = 12, face = "bold", margin = margin(t = 20)),  #eixo x
         axis.title.y = element_text(size = 12, face = "bold", margin = margin(r = 20))))


ggsave("3. metodos_real_tarde.tiff", height = 3, width = 7, units = "in", dpi = 600)
ggsave("3. metodos_real_tarde.jpg", height = 3, width = 7, units = "in", dpi = 300)


#------------------------------------------------------------------------------------------------------
#26.fev.2025
#Graficos de dispersao para o turno da manhã e tarde - "no olho" vs numero real 

ggplot(data, aes(x = n_real, 
                 y = infestacao_no_olho,
                 colour = turno)) +
  
  geom_point() +
  
  scale_colour_manual(values = c ("darkblue","darkorange")) +
 
  labs(y = "Visulally estimated aphids infestation", 
       x = "Aphids actual number") +
  
  theme_bw() +
  
  facet_wrap(~ turno,               #fazer graficos por metodo de estimativa
             ncol = 2,               #duas colunas
             scales = "free",
             labeller = labeller(turno = 
                                   c("manha" = "Morning",
                                     "tarde" = "Afternoon"))) +       #escala livre, mesma escala todas companhias
  
  
  theme(legend.position="none",axis.title = element_text(size = 14)) +
  
  (theme(axis.title.x = element_text(size = 12, face = "bold", margin = margin(t = 20)),  #eixo x
         axis.title.y = element_text(size = 12, face = "bold", margin = margin(r = 20))))


ggsave("3. metodos_real_visual.tiff", height = 4, width = 7, units = "in", dpi = 600)
ggsave("3. metodos_real_visual.jpg", height = 4, width = 7, units = "in", dpi = 300)


#------------------------------------------------------------------------------------------------------
#26.fev.2025
#Pelos resultados obtidos acima podemos concluir que o metodo canny com imagens obtidas pela mais se
#aproxima da infestacao real.



