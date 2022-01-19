Welcome to the codigos_exemplos wiki!



# filter(Saldo, Regiao=="Sul")

rm(list=ls())


Migracao <- fread(input = "C:/Users/William/Documents/Dados_PNAD/Migra/Salario_Minimo/Base_Modelo_stata/Dados_FinalAnual_teste_precV2.csv")

#Importando os migrantes sem discriminação de renda V2
files <- list.files('C:/Users/William/Documents/Dados_PNAD/Migra/Salario_Minimo/Dados_V2', 
                    full.names = T, recursive = F, pattern = ".csv")

# Criando um loop para abrir os arquivos dentro de arquivo U
U <- list()
for(i in 1:length(files)){
  U[[i]] <- fread(files[[i]])
}


Migracao <- plyr::ldply(U, rbind) # Junta os data frames um embaixo do outro (unir os objetos por linhas)

Migracao$id <- as.numeric(paste0(Migracao$uf_atual, Migracao$uf_anterior))

Migracao$Ano <- as.numeric(Migracao$ano)

# Criando os id's'
Migracao$id.i <- Migracao$uf_atual
Migracao$id.j <- Migracao$uf_anterior

Migracao$uf_atual <- NULL
Migracao$uf_anterior <- NULL

# Criando as silgas
siglas <- readxl::read_excel("C:/Users/William/Documents/Dados_PNAD/Dados/siglas.xls") 
siglas$id.i <- siglas$UF
siglas$id.j <- siglas$UF

Migracao <- left_join(Migracao , siglas %>% select(id.i, uf_atual))

Migracao <- left_join(Migracao , siglas %>% select(id.j, uf_anterior))

# Criar sigla destino e origem
Migracao$Dest.Orig <- paste(Migracao$uf_atual, Migracao$uf_anterior, sep = "")

# Remover a variável "ano"
Migracao$ano <- NULL

# Criando as Regiões
Regioes <- data.frame(UF = c("RO", "AC", "AM", "RR", "PA", "AP", "TO", "MA", "PI", "CE", "RN", "PB", 
                             "PE", "AL", "SE", "BA", "MG", "ES", "RJ", "SP", "PR", "SC", "RS", "MS", "MT", "GO", "DF"),
                      Regiao = c("Norte", "Norte", "Norte", "Norte", "Norte", "Norte", "Norte", "Nordeste",
                                 "Nordeste", "Nordeste", "Nordeste", "Nordeste", "Nordeste", "Nordeste", "Nordeste", 
                                 "Nordeste", "Sudeste", "Sudeste", "Sudeste", "Sudeste", "Sul", "Sul","Sul",
                                 "Centro-Oeste", "Centro-Oeste", "Centro-Oeste", "Centro-Oeste")
)





# Para Destinos
MigrantesUF <-
  Migracao %>% filter(Ano>1999)%>%                         # Filtra somente após o ano de 1999
  filter(uf_atual != uf_anterior) %>%                      # Filtra somente origem diferente de destino
  group_by(UF = uf_atual ) %>%                             # Agrupa por destino
  summarise(Destinos = sum(Migracao)       ) %>%           # Soma o total de migrantes
  inner_join(                                              # Unindo com a tabela anterior a próxima tabela
    # Para Origens
    Migracao %>% filter(Ano>1999)%>%                       # Filtra somente após o ano de 1999
      filter(uf_atual != uf_anterior) %>%                  # Filtra somente origem diferente de destino
      group_by(UF = uf_anterior ) %>%                      # Agrupa por origem
      summarise(Origens = sum(Migracao) ) ) %>%            # Soma o total de migrantes
  mutate(Saldo = Destinos - Origens) %>%                   # Criando os saldos por UF
  left_join(. , Regioes %>% select(Regiao = Regiao, UF)) %>%   # Incluindo a região
  mutate(
    uf = as.character(UF),
    UF =  factor(UF,                                       # Criando a variável da classe "factor" para UF
                 levels = c( "RO" , "AC" , "AM" , 
                             "RR" , "PA" , "AP" , "TO" , 
                             "MA" , "PI" , "CE" , "RN" , 
                             "PB" , "PE" , "AL" , "SE" , 
                             "BA" , "MG" , "ES" , 
                             "RJ" , "SP" , "PR" , 
                             "SC" , "RS" , 
                             "MS" , "MT" , "GO" , "DF"  ))) %>%
  left_join(.,
            data.frame(id = c(12,27,13,16,29,23,53,32,52,21,31,50,51,15,25,26,22,41,33,24,11,14,43,42,28,35,17), 
                       uf = c('AC','AL','AM','AP','BA','CE','DF','ES','GO','MA','MG','MS','MT','PA','PB','PE','PI','PR','RJ','RN','RO','RR','RS','SC','SE','SP','TO') ),
            by='uf'
            
  ) %>%
  select(-uf)


### FIGURA 2 
## Obtendo o gráfico para os saldos 

ggplot(data=MigrantesUF,
       aes(x=UF,y=Saldo/1000, fill= Regiao  ))+
  geom_bar(stat="identity", position = "dodge", color="Black", size=0.4) +
  theme_classic(base_size = 9,base_family = "Times")+
  scale_fill_brewer(type = "seq", palette = 1)+ 
  #scale_fill_manual(values= UU ) +
  scale_y_continuous(breaks =  c(-600,-500,-400,-300,-200,-100,0,100,200,300,400),
                     expand = c(0,0), limits = c(-600, 450 ))+ coord_flip()+
  theme(plot.background = element_rect(#fill = "black",
    colour="black", size=.3,linetype='solid'),
    panel.background = element_rect(fill = "gray97", colour = "white",
                                    size = 0.5, linetype = "solid"),
    panel.grid.major.y = element_line(size = 0.5, linetype = 'solid',
                                      colour = "white"),
    panel.grid.major.x = element_line(size = 0.2, linetype = 'dashed',
                                      colour = "gray40"),
    plot.margin = unit(c(0.22, .5, 0.1, 0.5), "cm"),
    legend.title = element_text(size=7.5, color="black", face="bold", family="Times"),
    legend.text = element_text(size=7, color="black", face="bold", family="Times"),
    legend.box.margin=margin(t = -1,r = -10,b = -2,l = -10), # t = define o espaço entre a legenda e o eixo x
    legend.position="bottom",                   # Posição da legenda para baixo do gráfico
    #legend.box = "horizontal",                 # Deixa vertical a legenda
    legend.spacing.x =  unit(.2, 'cm'),        # Define o espaço entre o item da legenda e o texto
    #legend.key.size = unit(.7,"line"),          # Define o tamanho do item
    axis.text.x = element_text(color="black", size=8, face="bold", #angle = 60,
                               vjust= .4, family="Times"), # Formata o texto do eixo x
    axis.text.y = element_text(color="black", size=8, family="Times"),
    axis.line.y = element_line(color = "black",size = .2), # Define a largura do eixo y
    axis.line.x = element_line(color = "black",size = .2),  # Define a largura do eixo x
    axis.title.x =  element_text(color="black", size=8, face="bold", #angle = 60,
                                 vjust= -2.5, family="Times",hjust = 1) # Formata a label do eixo y
  ) + # Formata o texto do eixo y
  labs(subtitle=NULL, y='Net migration (1000)', x= NULL)+
  guides(fill=guide_legend(ncol=5,       # Define o número de colunas na legenda
                           keywidth=.7, # Define a largura da item na legenda
                           keyheight=.7, #Define a altura da item na legenda
                           legend.key.size = unit(.2,"line"),title = 'Region'
  )) +
  geom_hline(yintercept = 0, colour = "black",size=0.1)

ggsave('C:/Users/William/Desktop/Tese/Artigo1/Mapas e Gráficos/Saldo.tiff',
       width = 16, height = 9, dpi = 900, units = "cm")



rm(list=ls())

Dados <- fread("C:/Users/William/Documents/Dados_PNAD/Migra/Salario_Minimo/Base_Modelo_stata/Dados_MigraClasse_Renda.csv") %>%
  select(id.i,id.j, Ano, Migracao.classe1,  Migracao.classe2,  Migracao.classe3, 
         Migracao.classe4,  Migracao.classe5,  Migracao.classe6,  Migracao.classe7,
         Migracao.classe8, Migracao.classe9,  Migracao.classe10) %>%
  filter(Ano>=2001)

# Criando as silgas
siglas <- readxl::read_excel("C:/Users/William/Documents/Dados_PNAD/Dados/siglas.xls") 
siglas$id.i <- siglas$UF
siglas$id.j <- siglas$UF

Dados <- left_join(Dados, siglas %>% select(id.i, uf_atual))
Dados <- left_join(Dados, siglas %>% select(id.j, uf_anterior))


# Criando as Regiões
Regioes <- data.frame(UF = c("RO", "AC", "AM", "RR", "PA", "AP", "TO", "MA", "PI", "CE", "RN", "PB", 
                             "PE", "AL", "SE", "BA", "MG", "ES", "RJ", "SP", "PR", "SC", "RS", "MS", "MT", "GO", "DF"),
                      Regiao = c("Norte", "Norte", "Norte", "Norte", "Norte", "Norte", "Norte", "Nordeste",
                                 "Nordeste", "Nordeste", "Nordeste", "Nordeste", "Nordeste", "Nordeste", "Nordeste", 
                                 "Nordeste", "Sudeste", "Sudeste", "Sudeste", "Sudeste", "Sul", "Sul","Sul",
                                 "Centro-Oeste", "Centro-Oeste", "Centro-Oeste", "Centro-Oeste")
)


# Obtendo o somatório de migrantes por UF de destino e ano
Destino <-
  Dados %>% 
  group_by(UF = uf_atual) %>%
  left_join(.,Regioes %>% select(Regiao,UF)) %>%
  group_by(Regiao) %>%
  summarise_at(c(4:13), sum) %>% 
  melt(., value.name='Destino', variable.name='OCC')

Origem <- 
  Dados %>% 
  group_by(UF = uf_anterior) %>%
  left_join(.,Regioes %>% select(Regiao,UF)) %>%
  group_by(Regiao) %>%
  summarise_at(c(4:13), sum) %>% 
  melt(., value.name='Origem', variable.name='OCC')

Saldo <- 
  left_join(Destino, Origem %>% select(Regiao,OCC, Origem)) %>%
  mutate(
    Saldo = (Destino - Origem) ,
    OCC = factor(OCC,
                 levels  = c('Migracao_v2', 'Migracao.classe1','Migracao.classe2','Migracao.classe3','Migracao.classe4',
                             'Migracao.classe5','Migracao.classe6','Migracao.classe7','Migracao.classe8','Migracao.classe9','Migracao.classe10'),
                 labels =  c('Migração', 'Classe 1','Classe 2','Classe 3','Classe 4','Classe 5',
                             'Classe 6','Classe 7','Classe 8','Classe 9','Classe 10'),ordered = T)
  )







# Figrua 3 - 
ggplot(data =  Saldo,
       mapping = aes(x = OCC, y = Saldo/1000, fill = Regiao)) +
  geom_bar(stat="identity", position = "dodge", color="Black", size=.1)+
  scale_fill_brewer(palette = 'Blues')+
  facet_wrap(~ Regiao,scales = 'free',strip.position = 'right',ncol = 1)+
  #  scale_fill_manual(values=c(dd)) +
  #  scale_colour_manual(values=c(dd)) + 
  scale_y_continuous(#labels = percent_format(accuracy = 1L), # Arredondar o percentual da legenda 
    #   breaks =  seq(0,7,.75),  limits = c(0, 7)
    expand = c(0,0)  )+
  theme(plot.background = element_rect(#fill = "black",
    colour="black", size=.3,linetype='solid'),
    panel.background = element_rect(fill = "gray98", colour = "white",
                                    size = 0.5, linetype = "solid"),
    panel.grid.major.y = element_line(size = 0.21, linetype = 'dashed',  colour = "gray75"),
    panel.grid.minor.y = element_line(size = 0.21, linetype = 'dashed', colour = "gray98"),
    panel.grid.major.x = element_line(size = 0.21, linetype = 'dashed', colour = "gray75"),
    plot.margin = unit(c(0.22, .5, 0.1, 0.5), "cm"), # Formata as margens do gráfico
    legend.title = element_text(size=7.5, color="black", face="bold", family="Times"),
    legend.text = element_text(size=7, color="black", face="bold", family="Times"), # Formata o texto das legendas
    legend.box.margin=margin(t = -1,r = -10,b = -2,l = -10), # t = define o espaço entre a legenda e o eixo x
    legend.position="bottom",                   # Posição da legenda para baixo do gráfico
    #legend.box = "horizontal",                 # Deixa vertical a legenda
    legend.spacing.x =  unit(.1, 'cm'),        # Define o espaço entre o item da legenda e o texto
    #legend.key.size = unit(.7,"line"),          # Define o tamanho do item
    axis.text.x = element_text(color="black", size=7, face="bold", #angle = 60,
                               vjust= .4, family="Times"), # Formata o texto do eixo x
    axis.text.y = element_text(color="black",face="bold", size=6, family="Times"),
    axis.line.y = element_line(color = "black",size = .2), # Define a largura do eixo y
    axis.line.x = element_line(color = "black",size = .2),  # Define a largura do eixo x
    axis.title.x =  element_text(color="black", size=6, face="bold", #angle = 60,
                                 vjust= -2.5, family="Times",hjust = 1), # Formata a label do eixo x
    axis.title.y =  element_text(color="black", size=6.5, face="bold", #angle = 60,
                                 vjust= 2.9, family="Times",hjust = 1), # Formata a label do eixo y
    strip.text = element_text(face = "bold", size = 6,family="Times",angle = 90), # Formatar o texto do label do facet
    strip.background = element_rect(fill = "gray90", colour = "black", size = .3), # Formatar a cor de preenchimento do facet
    strip.text.y = element_text(margin = margin(0, l=0, 0, r=0, "cm"),angle = 0)  ) + # Formata a margem do facet
  labs(subtitle=NULL, y='Net migration (1000)', x= NULL)+
  guides(fill=guide_legend(ncol=10,       # Define o número de colunas na legenda
                           keywidth=.4, # Define a largura da item na legenda
                           keyheight=.3, #Define a altura da item na legenda
                           legend.key.size = unit(.1,"line"),
                           title = 'Region'
  ))+
  geom_hline(yintercept = 0, colour = "black",size=0.1)


ggsave('C:/Users/William/Desktop/Tese/Artigo1/Mapas e Gráficos/Saldo_Mig_Regiao.png', 
       width = 16, height = 9, dpi = 900, units = "cm")




















#######################

library(dplyr)
library(janeaustenr)
library(tidytext)
library(data.table)

austen_books() %>%
  unnest_tokens(output = word,input =  text) %>% 
  count(book, word, sort = T)


DD = austen_books()



setwd('C:/Users/William/Desktop/Vaga')


Messages = fread('DadosBrutosMessages (1).csv',encoding = 'UTF-8')

dados_brutos = fread('DadosBrutosEventTracks (3).csv',encoding = 'Latin-1')


UU = Messages %>%
  tidyr::separate(FromIdentity, c("id", "Mail"),  sep = "@") %>%
  filter(id != 'carnabelo') %>%
  select(-Mail)

# Removendo os caracteres especiais como "ç"

UU$texto = iconv(UU$Message, from = 'UTF-8',to = 'ASCII//TRANSLIT')

# Removendo os emoticons
textos = UU %>%
  count(Message, sort = T)

fwrite(textos,'texto.csv')


#################################################################################################
###                                Primeiro objetivo                                          ###
#################################################################################################

# De acordo com as mensagens, os usários buscavam:
## principalmente, informações sobre eventos no carnaval, especificamente, sobre programação.

# Objetivamente, pode-se observar que os dados indicaram que:

# A principal mensagem enviada foi "MenuHoje", com 892 mensagens;
# Houve um total de 1071 mensagens enviadas pelos usuários que continham a palavra "hoje";
# A mensagem "Agenda" teve o total de 875 envios. Para o "MenuAgenda" foi 716, sendo que o total de 1669 mensagens continham a palavra "agenda"
# Verfica-se também um total de 919 mensagens com as datas "10/02/2018", "11/02/2018" e "12/02/2018", o que também pode ser um indicativo de busca de informações sobre eventos naquele dia.


#---- novo slide

# Outra mensagem mais enviada foi "Começar", sendo que houve 573 mensagens que continham alguma intenção em saber se já começou ou com a intenção de começar algum evento durante o carnaval.

# Também pode-se obervar que os usuários enviaram 345 mensagens com a intenção de "dançar"

# Outro ponto a ser observado é a frequência de palavras relacionadas à localização/proximidade. 
# No total, foi observadas 522 mensagens sobre localização ou proximidade onde os usuários estavam interessados em participar


Grafico = data.frame(Palavras = c("Dançar","Começar","Localização/Proximidade","Agenda","Hoje","Dias 10, 11 e 12/02/2018",'Outros'),
                     Total = c(345,573,522,1669,1071,919,5923)) %>%
  arrange(desc(Total)) %>%
  mutate(Palavras1 = factor(Total,
                            levels = c(5923,1669, 1071 , 919,  573,  522,345),
                            labels = c("Outros","Agenda", "Hoje","Dias 10, 11 e 12/02/2018","Começar","Localização/Proximidade","Dançar"),
                            ordered = F))






library(ggplot2)


ggplot(subset(Grafico, Total != 5923)  , aes(x=Palavras1, y=Total, fill=Palavras1)) +
  geom_bar(stat="identity", width=.95, color='black')+
  # Convertendo em um gráfico de pizza
  #  coord_polar("y", start=0)+ #+ geom_text(aes(label = paste0(round(Euro$Percent.Export), "%")), position = position_stack(vjust = 0.5))
  # Adicionando cores nas escalas
  scale_fill_manual(values=c("#55DDE0", "#33658A", "#2F4858", "#F6AE2D", "#F26419", "#999999")) +
  theme_classic(base_size = 9,base_family = "")+
  scale_y_continuous(breaks =  c(0,100,200,300,400,500,600,700,800,900,1000,1100,1200,1300,1400,1500,1600,1700),
                     expand = c(0,0.5), limits = c(0, 1700 ))+
  theme(plot.background = element_rect(#fill = "black",
    colour="black", size=1,linetype='solid'),
    panel.background = element_rect(fill = "gray99", colour = "white",
                                    size = 0.5, linetype = "solid"),
    panel.grid.major.y = element_line(size = 0.3, linetype = 'solid',
                                      colour = "gray8"),
    plot.margin = unit(c(0.22, 0.22, 0.22, 0.22), "cm"),
    legend.title = element_blank(), 
    legend.text = element_text(size=9, color="black", face="bold"),
    legend.position="bottom", legend.box = "horizontal",  legend.key.size = unit(.9,"line"),
    axis.text.x = element_text(color="black",size=9,face="bold"), 
    axis.text.y = element_text(color="black",size=9)) +
  guides(fill=F)+labs(#subtitle="Destinos das Migrações (mil)",
    y="Total de Mensagens", x="Conteúdo das Mensagens")

ggsave('Total.png', 
       width = 25, height = 12, dpi = 900, units = "cm")

####################
# Primeiro insigth #
####################
# Ou seja, os usuários estão interessados em buscar informações sobre a programação ou o que está acontecendo na cidade naquele dia.

####################
# Segundo insigth  #
####################
# Os usuários estão interessados em buscar informações sobre o início dos eventos

####################
# Terceiro insigth  #
####################
# Os usuários estão interessados em compartilhar local ou buscar eventos mais próximos de sua localização.

523-1

(1071/nrow(UU))*100
(1669/nrow(UU))*100


textos %>% filter(grepl("\\bagenda\\b", tolower(Message)))


textos %>% filter(! grepl("[0-9]",Message)) %>% 
  # filter(grepl("\\bagenda\\b|\\bAgenda\\b", Message ))
  # filter(grepl("\\bagenda\\b.*|\\bAgenda\\b.*", Message )) # ja deu boa
  #filter(grepl("\\<agenda\\>|\\<Agenda\\>", Message ))
  filter(grepl(".*agenda\\s*|.*Agenda\\s*", Message ))





# Sobre começar o envento

textos %>% 
  filter(! grepl("[0-9]",Message)) %>%
  mutate(Message = tolower(Message)) %>%
  filter(grepl(".*comec\\s*|.*começ\\s*", Message )) %>%
  summarise(Soma = sum(n,na.rm=T))


# Dançar
textos %>% 
  filter(! grepl("[0-9]",Message)) %>%
  mutate(Message = tolower(Message)) %>%
  filter(grepl(".*danc\\s*|.*danç\\s*", Message )) %>%
  summarise(Soma = sum(n,na.rm=T))



# Sobre a licalização ou proximidade
textos %>% 
  filter(! grepl("[0-9]",Message)) %>%
  mutate(Message = tolower(Message)) %>%
  filter(grepl(".*local\\s*|.*próx\\s*", Message )) %>%
  summarise(Soma = sum(n,na.rm=T))




# Blocos
textos %>% 
  filter(! grepl("[0-9]",Message)) %>%
  mutate(Message = tolower(Message)) %>%
  filter(grepl(".*bloco\\s*|.*Bloco\\s*", Message )) %>%
  summarise(Soma = sum(n,na.rm=T))


###########################################################

Messages = fread('DadosBrutosMessages (1).csv',encoding = 'UTF-8')

boot = Messages %>%
  tidyr::separate(FromIdentity, c("id", "Mail"),  sep = "@") %>%
  filter(id == 'carnabelo') %>%
  select(-Mail)

(nrow(boot)/nrow(Messages))*100
nrow(UU)/nrow(Messages)*100

# 67,36% das mensagens são boots
# 32,64% são dos usuários

# Dos 32,64% mensagens dos usuários, 46,26 giram em torno dos 6 itens levantados

(sum(Grafico$Total)/sum(textos$n))*100

sum(textos$n) - sum(Grafico$Total)


Grafico1 = Grafico %>% 
  mutate(
    Percentual = (Total / sum(Total))*100
  )

#Criando um gráfico de barras básico
ggplot(Grafico1 , aes(x='', y=Percentual,fill=Palavras1)) +
  geom_bar(stat="identity", width = 1)+
  # Convertendo em um gráfico de pizza
  coord_polar('y',start = 0)+ 
  geom_text(aes(label = paste0(round(Grafico1$Percentual), "%")), position = position_stack(vjust = 0.5))+
  # Adicionando cores nas escalas
  scale_fill_manual(values=c('Blue',"#55DDE0", "#33658A", "#2F4858", "#F6AE2D", "#F26419", "#999999")) +
  theme(plot.background = element_rect(#fill = "black",
    colour="black", size=1,linetype='solid'),
    panel.background = element_rect(fill = "gray99", colour = "white",
                                    size = 0.5, linetype = "solid"),
    panel.grid.major.y = element_line(size = 0.3, linetype = 'solid',
                                      colour = "gray8"),
    # plot.margin = unit(c(0.22, 0.22, 0.22, 0.22), "cm"),
    legend.title = element_blank(), 
    legend.text = element_text(size=9, color="black", face="bold"),
    legend.position="left", legend.box = "horizontal",  legend.key.size = unit(.9,"line"),
    axis.text.x = element_blank(), 
    legend.spacing.y =  unit(-.1, 'cm'),        # Define o espaço entre o item da legenda e o texto
    axis.text.y = element_text(color="black",size=9)) +
  labs(#subtitle="Destinos das Migrações (mil)",
    y=NULL, x=NULL)

ggsave('Percentual.png', 
       width = 50, height = 20, dpi = 900, units = "cm")



nrow(Messages)

#


 











################################################################################################
#####                           Artigo sobre produtividade                                 #####
################################################################################################
library(urca) # Para Teste de raís unitária
library(tseries) # Trabalhar com séries temporais
library(forecast) # Estimação dos modelos
library(fUnitRoots) # Para testes de raíz unitária
library(readxl) # Importar Excel
library(ggplot2) # Para Plotar gráficos
library(gridExtra) # Colocar gráficos em duas colunas
library(vars) # Seleção do VAR
library(astsa) #Testes e correlograma de sérires temporais
library(BETS) # Testar a significância dos parâmetros estimados no ARIMA
library(dplyr) # Manipulação da base de dados
library(strucchange) # Testes de quebras estruturais
library(stats) # Criar defasagens

setwd("C:/Users/William/Desktop/Produtividade") # Indica a pasta de trabalho

Produ <- read_excel("Produtividade2.xls") # Importa a base dados
capital<- data.table::fread("Capital_Fixo.csv", sep = "auto")
# Pequenos ajustes na base de dados:

Produ <- data.frame(Ano= seq(1950,2010,1), 
                    log.Produtividade = log(Produ$Produtividade), 
                    Produtividade = (Produ$Produtividade))

# Indicar que as variáveis são séries temporais:

Produ$log.Produtividade <- ts(Produ[,2], start=c(1950,1), frequency = 1)
Produ$Produtividade <- ts(Produ[,3], start=c(1950,1), frequency = 1)

# Visualização da série em Nível


Grafico_Nivel <- 
  ggplot(Produ, aes(x= Ano, y= Produtividade)) + 
  theme_classic(base_size = 9,base_family = "")+
  scale_fill_brewer(type = "qual", palette = "Dark2")+
  theme(plot.background = element_rect(colour="black", size=1,linetype='solid'), 
        plot.margin = unit(c(0.22, 0.1, 0.22, 0.1), "cm"),
        legend.title = element_text(size=11, color="black", face="bold"),
        legend.text = element_text(size=10, color="black", face="bold"),
        legend.position="bottom", legend.box = "horizontal",  legend.key.size = unit(.9,"line"),
        axis.text.x = element_text(color="black", size = 10), 
        axis.text.y = element_text(color="black", size = 10), 
        panel.background = element_rect(fill = "gray99", colour = "white",
                                        size = 0.5, linetype = "solid"),
        panel.grid.major.y = element_line(size = 0.3, linetype = 'solid',
                                          colour = "gray8"),
        panel.grid.minor = element_line(size = .9, linetype = 'dotted',
                                        colour = "gray95"))+
  geom_line(size=1.3, linetype = "solid", colour="blue1") +
  # geom_hline(yintercept = 0, colour = "red") +
  labs(y=NULL, x=NULL) + guides(fill=guide_legend(ncol=.9))+
  theme(axis.text.x = element_text(angle = 60, vjust=.5)) +  #Para ajustar horizontal, hjust = 0
  scale_y_continuous(breaks =  seq(2,9,0.5),expand=c(0,0), limits = c(2,9))+
  scale_x_continuous(breaks =  seq(1950,2010,1),expand=c(0,.9)) +
  geom_point(colour="darkblue",size = 1.5)
#Labor factor Productivity

ggsave('DecomposicaoV2.png', 
       width = 25, height = 12, dpi = 900, units = "cm")

#**********************#
#**       KPSS       **#
#**********************#

kpss.trend <- ur.kpss(diff(Produ$Produtividade), type = "tau", lags = "short", use.lag = NULL)

kpss.cte <- ur.kpss(diff(Produ$Produtividade), type = "mu", lags = "short", use.lag = NULL)

summary(kpss.trend)

summary(kpss.cte)

# Em ambos testes, com constante e tendência: Rejeita-se a hip nula de série estacionária em nível I(0)!


#**********************#
#*        DF-GLS      *#
#**********************#


df.GLS.trend <- ur.ers((Produ$Produtividade), type = "DF-GLS", model = "trend", lag.max = trunc((length(Produ$log.Produtividade)-1)^(1/3)))

df.GLS.cte <- ur.ers((Produ$Produtividade), type = "DF-GLS", model = "constant", lag.max = trunc((length(Produ$log.Produtividade)-1)^(1/3)))


summary(df.GLS.trend)@teststat
summary(df.GLS.trend)@cval

summary(df.GLS.cte)@teststat
summary(df.GLS.cte)@cval

# OBS: Com ou sem tendência não é possível rejeitar a hipótese nula de raíz unitária.

###############################
##          Para FBKF        ##
###############################

# EM NÍVEL

kpss.trend <-ur.kpss((capital$Tx.capital_fixo), type = "tau", lags = "short")
kpss.cte <- ur.kpss((capital$Tx.capital_fixo), type = "mu", lags = "short")

# EM PRIMEIRA DIFERENÇA

kpss.trend <-ur.kpss(diff(capital$Tx.capital_fixo), type = "tau", lags = "short")
kpss.cte <- ur.kpss(diff(capital$Tx.capital_fixo), type = "mu", lags = "short")

summary(kpss.trend)

summary(kpss.cte)
###########
# DF-GLS  #
###########

df.GLS.trend <- ur.ers(diff(capital$Tx.capital_fixo), type = c("DF-GLS", "P-test"), model = "trend", lag.max = trunc((length(capital$Tx.capital_fixo)-1)^(1/3)))

df.GLS.cte <- ur.ers(diff(capital$Tx.capital_fixo), type = c("DF-GLS", "P-test"), model = "constant", lag.max = trunc((length(capital$Tx.capital_fixo)-1)^(1/3)))


summary(df.GLS.trend)@teststat
summary(df.GLS.trend)@cval

summary(df.GLS.cte)@teststat
summary(df.GLS.cte)@cval

AIC(eval(attributes(df.GLS.cte)$testreg))



#**************************#
#*  QUEBRA ESTRUTURAL     *#
#**************************#
# Zivot-Andrews para teste


#Produtividade <- ts(Dados_Produtividade$`Pordutividade Por Hora Trabalhada`, start = c(1950,1), freq=1)


zivot.trend = ur.za(Produ$Produtividade, model="trend",    lag=0)
zivot.cte =   ur.za(Produ$Produtividade, model="intercept",lag=0)
zivot.both =  ur.za(Produ$Produtividade, model="both",     lag=0)

AIC(eval(attributes(zivot.trend)$testreg))
AIC(eval(attributes(zivot.cte)$testreg))
AIC(eval(attributes(zivot.both)$testreg))

summary(zivot.trend)

summary(zivot.cte)

summary(zivot.both)

plot(zivot.trend)
plot(zivot.cte)
plot(zivot.both)

# Não rejeita H0 de raiz unitária

zivot.trend = ur.za(diff(Produ$Produtividade), model="trend",    lag=0)
zivot.cte =   ur.za(diff(Produ$Produtividade), model="intercept",lag=0)


##############################################################################
###       Teste-F (chow)   Indica uma quebra na OBS 30                     ###
##############################################################################
#  Zeileis et al. (2002)
#z <- as.ts(Produ[,3], start=1950,end=2010)

#z <- ts(Produ[,2], start = 1950, end = 2010)
z <- ts(Produ[,3], start = 1950, end = 2010)

#z <- diff(z)

zz <- ts.intersect(Ano = seq(1951,2010,1), Produtividade = z, 
                   Produtividade_1 = stats::lag(z,k=-1), time = (seq(1,60,1)))


Ar.1 <- Produtividade ~ Produtividade_1+time

fs_test <- Fstats(Ar.1,from = 0.1, to = NULL, data = zz)
#fs_test <- Fstats(Ar.1,from = c(1978,1), to = c(2008,1), data = zz)
sctest(fs_test )
plot(fs_test)


#teste <- (fs_test$Fstats)

#autoplot(teste,boundary = T)

#plot(fs_test, boundary = T)


#library("dynlm")


################################################################################################
###                                 Bai e Perron (2003)                                      ###
################################################################################################
breakpoint <- breakpoints(Produtividade ~ Produtividade_1 + time, data= zz, h=.1)

coef(breakpoint, breaks = 2)
plot(breakpoint, legend = T, main = "")

plot(z) # plota a série de dados,
axis(side = 1, at=seq(1950,2010,5))

lines(fitted(breakpoint, breaks = 2), col = 4)
lines(confint(breakpoint, breaks = 2))


# Par aobter o intervalo de confiança das quebras:
confint(breakpoint, breaks = 2)
z
























########################################################################################
###                         Estimar o modelo com 1 defasagem                         ###
########################################################################################


Acf((Produ$Produtividade), lag.max =  50)
Pacf((Produ$Produtividade), lag.max =  50)



# Decaimento exponencial na ACF e Truncada na primeira defasagem na PACF
#####################
##      AR(p,1,0)  ##
#####################


# Todas as combinações possíveis de p=0 até p=max e q=0 até q=max. Aqui, 
# temos uma série temporal estacionária. Assim, precisamos fixar diff = 0
pars = expand.grid(ar = 0:5, diff = 1, ma = 0:5)
# Excluir combinação p=0 e q=0, ou seja, modelar apenas a constante
pars = pars[-1,]
# Local onde os resultados de cada modelo será armazenado
modelo = list()
# Estimação de cada modelo usando a série temporal em estudo
for (i in 1:nrow(pars)) {
  tryCatch({
    modelo[[i]] = Arima(Produ$Produtividade, order = unlist(pars[i, 1:3]), include.drift = T, method = "ML", transform.pars = FALSE)},
    error = function(e) NULL)
}
# Testar se houve convergência em todos os modelos 
teste = rep(0,length(modelo))
for (i in 1:length(modelo)) {
  teste[i] = is.null(modelo[[i]])
}
# Verossimilhança
log_verossimilhanca = list()
for (i in 1:length(modelo)) {
  log_verossimilhanca[[i]] = modelo[[i]]$loglik
}

#log_verossimilhanca <- list(97.01938, 101.92601,  -2.07447, 100.17825, NA  ,29.94764, 101.99448, 103.64147)

#log_verossimilhanca[[13]] <- 0
#log_verossimilhanca[[19]] <- 0
#log_verossimilhanca[[21]] <- 0
#23 19 13
# AIC
aicarma = list()
for (i in 1:length(modelo)) {
  aicarma[[i]] = modelo[[i]]$aic
}

#aicarma[[13]] <- 0
#aicarma[[19]] <- 0
#aicarma[[23]] <- 0
#23 19 13

#aicarma <- list(-188.03876, -195.85203, 10.14894, -192.35650, NA , -51.89528, -193.98895, -195.28294)


# Dados dos modelos
especificacao = paste0("ARIMA",pars$ar,pars$diff,pars$ma)
quant_paramentros = pars$ar+pars$ma
tamanho_amostra = rep(length(Produ$Produtividade), length(modelo))
# Data frame com resultados da estimação
resultado = data.frame(especificacao,log_verossimilhanca = unlist(log_verossimilhanca),quant_paramentros, aic = unlist(aicarma))
# Gerar uma tabela que será visualizada no documento. Mais detalhes em http://haozhu233.github.io/kableExtra/
knitr::kable(resultado, format = "pandoc", digits = c(0,2,0,0,2), align = 'c')

Resultados <- as.data.frame(resultado)


coeftest(modelo[[14]])






Modelos_Possiveis <- c(19,14,13,6,1) # Em nível

Modelos_Possiveis1 <- c(1,7,6,2,8) # Em log
# Check nos modelos possíveis

coeftest(modelo[[19]]) # Dist. Normal e sem correlação serial
coeftest(modelo[[14]]) # Dist. Normal e sem correlação
coeftest(modelo[[13]]) # Dist. Normal e sem correlação
coeftest(modelo[[6]]) # Dist. Normal e sem correlação
coeftest(modelo[[1]])

checkresiduals(modelo[[19]], test = FALSE, main = "Resíduos do modelo ARIMA (1,1,3)") # Resíduos Normais e Sem correlação serial
checkresiduals(modelo[[14]], test = FALSE, main = "Resíduos do modelo ARIMA (2,1,2)") # Sem correlação serial
checkresiduals(modelo[[13]], test = FALSE, main = "Resíduos do modelo ARIMA (1,1,2)") # Sem correlação serial
checkresiduals(modelo[[6]], test = FALSE, main = "Resíduos do modelo ARIMA (0,1,1)")  # Sem correlação serial
checkresiduals(modelo[[1]], test = FALSE, main = "Resíduos do modelo ARIMA (1,1,0)")


###############################################################################################
##                              Diagnóstico dos resíduos                                     ##
###############################################################################################

# Inicialmente, procedeu-se a remoção de regressores não significativos do MA (segunda defasagem)
U= Arima(Produ$Produtividade, order =c(1,1,3), include.drift = T, method = "ML", transform.pars = FALSE,
       fixed=c(NA,NA,0,NA,NA))


coeftest(modelo[[14]])

autoplot(U)

# Salvando so resíduos dessa regressão para comparação.
Dados_Final1 <- data.frame(Ano = seq(1950,2010,1))
Dados_Final1$Produtividade <- Produ$Produtividade
Dados_Final1$red <- U$residuals
data.table::fwrite(Dados_Final1, "dados_Teste.csv")


shapiro.test(U$residuals)

jarque.bera.test(U$residuals)

Box.test(resid(U), lag = 10, type = "Ljung-Box",fitdf = 5) 

normtest::jb.norm.test(resid(U),nrepl = 200000)

normtest::ajb.norm.test(Dados_Final1$Residuals212, nrepl = 200000)


Dados_Final1 <- data.frame(Ano = seq(1950,2010,1))
Dados_Final1$Produtividade <- Produ$Produtividade
Dados_Final1$Log.Produtividade <- log(Produ$Produtividade)

#Dados_Final1$Residuals113 <-  as.numeric(modelo[[19]]$residuals)
#Dados_Final1$Residuals212 <-  as.numeric(modelo[[14]]$residuals)
#Dados_Final1$Residuals112 <-  as.numeric(modelo[[13]]$residuals)


capital<- data.table::fread("Capital_Fixo.csv", sep = "auto")

#colnames(capital)[7:8] <- c("Pt", "Ct")
colnames(capital)[4:5] <- c("Pt", "Ct")


Grafico_Decomposicao <- reshape2::melt(capital[,c(1,4:5)],id = c("Ano"))

colnames(Grafico_Decomposicao) <- c("Ano", "Variable","Decomposicao")


ggplot(Grafico_Decomposicao, aes(x= Ano, y= Decomposicao)) +# geom_line(aes(color = Variavel))+
  theme_classic(base_size = 9,base_family = "")+
  scale_fill_brewer(type = "qual", palette = "Dark2")+
  theme(plot.background = element_rect(colour="black", size=1,linetype='solid'), 
        plot.margin = unit(c(0.22, 0.1, 0.12, 0.1), "cm"),
        legend.title = element_text(size=11, color="black", face="bold"),
        legend.text = element_text(size=10, color="black", face="bold"),
        legend.position="bottom", legend.box = "horizontal",  legend.key.size = unit(.9,"line"),
        legend.box.spacing = unit(.1,"line"),
        axis.text.x = element_text(color="black", size = 10), 
        axis.text.y = element_text(color="black", size = 10), 
        panel.background = element_rect(fill = "gray99", colour = "white",
                                        size = 0.5, linetype = "solid"),
        panel.grid.major.y = element_line(size = 0.3, linetype = 'solid',
                                          colour = "gray8"),
        panel.grid.minor = element_line(size = .9, linetype = 'dotted',
                                        colour = "gray92"))+
  geom_line(aes(color = Variable), size=1.3, linetype = "solid") +
  # geom_hline(yintercept = 0, colour = "red") +
  labs(y=NULL, x=NULL) + guides(fill=guide_legend(ncol=.9))+
  theme(axis.text.x = element_text(angle = 60, vjust=.5)) +  #Para ajustar horizontal, hjust = 0
  scale_y_continuous(breaks =  seq(0,7,0.5),expand=c(0,0), limits = c(0,7))+
  scale_x_continuous(breaks =  seq(1950,2010,1),expand=c(0,.9)) +
  geom_point(aes(color = Variable),size = 1.5)

# ggsave('DecomposicaoV2.png', 
#        width = 25, height = 12, dpi = 900, units = "cm")

##########################################################################################
##                                    Gráfico do capital                                ##
##########################################################################################
capital<- data.table::fread("Capital_Fixo.csv", sep = "auto")

capital <- capital[-c(1,60,61),-c(6:7)]

capital$pt = NULL
capital$ct = NULL
capital$ct = NULL

ggplot(capital, aes(x= Ano, y= Tx.capital_fixo)) +# geom_line(aes(color = Variavel))+
  theme_classic(base_size = 9,base_family = "")+
  scale_fill_brewer(type = "qual", palette = "Dark2")+
  theme(plot.background = element_rect(colour="black", size=1,linetype='solid'), 
        plot.margin = unit(c(0.22, 0.1, 0.12, 0.1), "cm"),
        legend.title = element_text(size=11, color="black", face="bold"),
        legend.text = element_text(size=10, color="black", face="bold"),
        legend.position="bottom", legend.box = "horizontal",  legend.key.size = unit(.9,"line"),
        legend.box.spacing = unit(.1,"line"),
        axis.text.x = element_text(color="black", size = 10), 
        axis.text.y = element_text(color="black", size = 10), 
        panel.background = element_rect(fill = "gray99", colour = "white",
                                        size = 0.5, linetype = "solid"),
        panel.grid.major.y = element_line(size = 0.3, linetype = 'solid',
                                          colour = "gray8"),
        panel.grid.minor = element_line(size = .9, linetype = 'dotted',
                                        colour = "gray92"))+
  geom_line(color = "blue", size=1.2, linetype = "solid") +
  # geom_hline(yintercept = 0, colour = "red") +
  labs(y="Percentage Change", x=NULL) + guides(fill=guide_legend(ncol=.9))+
  theme(axis.text.x = element_text(angle = 60, vjust=.5)) +  #Para ajustar horizontal, hjust = 0
  scale_y_continuous(breaks =  seq(1,14,0.5),expand=c(0,0), limits = c(1,14))+
  scale_x_continuous(breaks =  seq(1951,2008,1),expand=c(0,.9)) +
  geom_point(color = "darkblue",size = 1.5)

geom_point(colour="darkblue",size = 1.5)

ggsave('FBKFV2.png', 
       width = 25, height = 12, dpi = 900, units = "cm")

###############################################################################################




capital<- data.table::fread("Capital_Fixo.csv", sep = "auto")

capital <- capital[,-c(7:8)]

Dados_Final1 <- left_join(Dados_Final1 , capital %>% 
                            select(Ano, capital_fixo,Tx.capital_fixo, pt, ct))
#Dados_Final1 <- Dados_Final1[-(60:61),]

plot(as.ts(Dados_Final1$Tx.capital_fixo)) # Visualizando os Gráfico da taxa de crescimento do Capital Fixo


###############################
##  Teste de Raíz unitária   ##
###############################

kpss.trend <-ur.kpss((Dados_Final1$pt), type = "tau", lags = "short")
kpss.cte <- ur.kpss((Dados_Final1$pt), type = "mu", lags = "short")


kpss.trend <-ur.kpss(diff(Dados_Final1$Tx.capital_fixo), type = "tau", lags = "short")
kpss.cte <- ur.kpss(diff(Dados_Final1$Tx.capital_fixo), type = "mu", lags = "short")

summary(kpss.trend)

summary(kpss.cte)


##################################################################################
###                     Teste de Causalidade de Granger-Causa                  ###
##################################################################################
# criar novo data.frame com as observações de 1951 a 2008
dados.FBKF.CT <- data.frame( Tx.Capital.Fixo= (Dados_Final1[-c(1,60,61), 5]),
                              #pt = (Dados_Final1[-c(1,60,61), 6]),
                              ct = (Dados_Final1[-c(1,60,61), 7]))

dados.FBKF.PT <- data.frame( Tx.Capital.Fixo= (Dados_Final1[-c(1,60,61), 5]),
                              pt = (Dados_Final1[-c(1,60,61), 6]))#,
                              #ct = (Dados_Final1[-c(1,60,61), 7]))

dados.PT.CT <- data.frame(   pt = (Dados_Final1[-c(1,60,61), 6]),
                             ct = (Dados_Final1[-c(1,60,61), 7]))

# Considerar a partir de 1980
dados.FBKF.CT <- dados.FBKF.CT[-c(1:29),]
dados.FBKF.PT <- dados.FBKF.PT[-c(1:29),]
dados.PT.CT <-   dados.PT.CT[-c(1:29),]

# Indicando que se trata de uma série temporal e diferenciando-a para remover a raíz unitária
dados.FBKF.CT <- ts.intersect(ts(dados.FBKF.CT, start = 1980))
dados.FBKF.PT <- ts.intersect(ts(dados.FBKF.PT, start = 1980))
dados.PT.CT   <- ts.intersect(ts(dados.PT.CT, start = 1980))

# Tirando a primeira diferença
dados.FBKF.CT <- diff(dados.FBKF.CT)
dados.FBKF.PT <- diff(dados.FBKF.PT)
dados.PT.CT <- diff(dados.PT.CT)

#---------------------------------------------------------------#
#-        Criando tabela para os critérios de defasagens      --#
#---------------------------------------------------------------#

Lags.Var <- data.frame(t(Lags.Var$criteria)) # Salvando em uma Tabela

Lags.Var$FPE.n. <- NULL # Removendo critério
Lags.Var <- Lags.Var[1:4,] # Selecionando somente as quatro primeiras defasagens
Lags.Var$Lag <- seq(1,4,1) # Criando o número de defasagem na tabela




############################
##     Seleção de lags    ##
############################

VARselect(dados.FBKF.CT, lag.max = 5, type = "none", season = NULL, exogen = NULL)
VARselect(dados.FBKF.CT, lag.max = 5, type = "const", season = NULL, exogen = NULL)
VARselect(dados.FBKF.CT, lag.max = 5, type = "trend", season = NULL, exogen = NULL)
VARselect(dados.FBKF.CT, lag.max = 5, type = "both", season = NULL, exogen = NULL)


VARselect(dados.FBKF.PT, lag.max = 5, type = "none", season = NULL, exogen = NULL)
VARselect(dados.FBKF.PT, lag.max = 5, type = "const", season = NULL, exogen = NULL)
VARselect(dados.FBKF.PT, lag.max = 5, type = "trend", season = NULL, exogen = NULL)
VARselect(dados.FBKF.PT, lag.max = 5, type = "both", season = NULL, exogen = NULL)


VARselect(dados.PT.CT , lag.max = 5, type = "none", season = NULL, exogen = NULL)
VARselect(dados.PT.CT , lag.max = 5, type = "const", season = NULL, exogen = NULL)
VARselect(dados.PT.CT , lag.max = 5, type = "trend", season = NULL, exogen = NULL)
VARselect(dados.PT.CT , lag.max = 5, type = "both", season = NULL, exogen = NULL)



U = VAR(dados.FBKF.CT, p=1, type="none") # sem termos determinísticos
U = VAR(dados.FBKF.CT, p=1, type="const") # Com constante
U = VAR(dados.FBKF.CT, p=3, type="trend") # Com tendência
U = VAR(dados.FBKF.CT, p=2, type="both") # Com ambos termos determinísticos

# Tx.Capital não granger causa em Ct
causality(U, cause = "Tx.Capital.Fixo")$Granger

# Ct não granger causa em Tx.Capital
causality(U, cause = "ct")$Granger


U = VAR(dados.FBKF.PT, p=1, type="none") # sem termos determinísticos
U = VAR(dados.FBKF.PT, p=1, type="const") # Com constante
U = VAR(dados.FBKF.PT, p=1, type="trend") # Com tendência
U = VAR(dados.FBKF.PT, p=1, type="both") # Com ambos termos determinísticos


# Tx.Capital não granger causa em Pt
causality(U, cause = "Tx.Capital.Fixo")$Granger

# Pt não granger causa em Tx.Capital
causality(U, cause = "pt")$Granger



U = VAR(dados.PT.CT, p=5, type="none") # sem termos determinísticos
U = VAR(dados.PT.CT, p=3, type="const") # Com constante
U = VAR(dados.PT.CT, p=3, type="trend") # Com tendência
U = VAR(dados.PT.CT, p=5, type="both") # Com ambos termos determinísticos

# Pt não granger causa em Ct
causality(U, cause = "pt")$Granger


causality(U, cause = "ct")$Granger



serial.test(U, type = "BG")
arch.test(U, multivariate.only = F)






z
summary(ur.kpss(diff(dados.Granger2$Tx.Capital.Fixo), type = "mu", lags = "short"))
summary(ur.kpss(diff(dados.Granger2$Tx.Capital.Fixo), type = "tau", lags = "short"))

z







autoplot(forecast(modelo[[19]], h=15), main = "Previsão do modelo ARIMA(2,0,2)")

Dados_Final <- data.frame(Ano = seq(1950,2010,1))
Dados_Final$Produtividade <- Produ$Produtividade
Dados_Final$Log.Produtividade <- Produ$log.Produtividade

Dados_Final$Residuals2000 <-  as.numeric(modelo[[2]]$residuals)
Dados_Final$Residuals2002 <-  as.numeric(modelo[[8]]$residuals)


Arima2000 <- modelo[[2]]
Arima202 <- modelo[[8]]

Arima202$coef[1] # Phi1
Arima202$coef[2] # Phi2
Arima202$coef[3] # Theta1
Arima202$coef[4] # Theta2
Arima202$coef[5] # Drift

data.table::fwrite(Dados_Final, "Dados_Final.csv")


coeftest(modelo[[14]])
c(19,14,13)



data.table::fwrite(Dados_Final1, "Dados_Final_Nivel.csv")


#stata
var  txcapital_fixo pt ct, lag(4)
vargranger

EnvStats::serialCorrelationTest(modelo[[14]]$residuals)





tsDyn::lags.select(dados.PT.CT, lag.max = 5 , include = "const")
tsDyn::lags.select(dados.PT.CT, lag.max = 5 , include = "trend")
tsDyn::lags.select(dados.PT.CT, lag.max = 5 , include = "both")
tsDyn::lags.select(dados.PT.CT, lag.max = 5 , include = "none")


