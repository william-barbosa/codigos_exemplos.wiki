
# Executando a rotina
#source('C:/Users/Aluno/Documents/Dissolver_Biomas/Dissolver_Biomas.R', print.eval = T,echo = T)

# Criar um data frame com os nomes de cada categoria
Categoria <- data.frame( FNM =double(), FM = double(),  FSec = double(),	Ref = double(),	  CS= double(),	  GNM= double(),	  GM= double(),	 
                         GSec= double(), AP= double(), AC= double(), S= double(),  A= double(),	Res= double(), O= double(), NO= double(),  
                         stringsAsFactors=FALSE)

#-----------------#
#--      Área   --#
#-----------------#
###
# Gerando a tabela de uso da terra por UF de 1994-2002
Uso1994_2002 = Dados %>% 
  group_by(uf, cagr_1994, cagr_2002) %>% 
  summarise(
    Area_hec = sum(areameters)/10000
  ) %>% reshape2::melt(value.name = 'Area_hec', varnames=c('uf','cagr_1994', 'cagr_2002')) %>% select(-variable) %>% 
  tibble::rowid_to_column("id") %>% reshape2::dcast(uf+cagr_1994~cagr_2002) %>%
  bind_rows( Categoria %>% filter(F) ) %>%
  select(everything()) %>%
  mutate_all(funs(replace(., is.na(.), 0)))  %>%
  select(uf, cagr_1994, FNM,	FM,	FSec,	Ref,	CS,	GNM,	GM,	GSec,	AP,	AC,	S,	A,	Res,	O,	NO)

# Gerando a tabela de uso da terra por UF de 2002-2010
Uso2002_2010 = Dados %>% 
  group_by(uf, cagr_2002, cagr_2010) %>% 
  summarise(
    Area_hec = sum(areameters)/10000
  ) %>% reshape2::melt(value.name = 'Area_hec', varnames=c('uf','cagr_2002', 'cagr_2010')) %>% select(-variable) %>% 
  tibble::rowid_to_column("id") %>% reshape2::dcast(uf+cagr_2002~cagr_2010) %>%
  bind_rows( Categoria %>% filter(F) ) %>%
  select(everything()) %>%
  mutate_all(funs(replace(., is.na(.), 0)))  %>%
  select(uf, cagr_2002, FNM,	FM,	FSec,	Ref,	CS,	GNM,	GM,	GSec,	AP,	AC,	S,	A,	Res,	O,	NO)

sum(Uso2002_2010[3:ncol(Uso2002_2010)], na.rm = T)


sum(tapply(Dados$areameters, list(Dados$cagr_1994, Dados$cagr_2002), sum)/10000, na.rm=T)
sum(tapply(Dados$areameters, list(Dados$cagr_2002, Dados$cagr_2010), sum)/10000, na.rm = T)

soma = round(tapply(Dados$areameters, list(Dados$cagr_2002, Dados$cagr_2010), sum)/10000,2)
View(soma)


#-----------------#
#--      CO2    --#
#-----------------#

# Gerando a tabela de Emissão de CO2 por UF de 1994-2002
CO2_1994_2002 = Dados %>% 
  group_by(uf, cagr_1994, cagr_2002) %>% 
  summarise(
    CO2 = sum(co2_9402)
  ) %>% reshape2::melt(value.name = 'CO2', varnames=c('uf','cagr_1994', 'cagr_2002')) %>% select(-variable) %>% 
  tibble::rowid_to_column("id") %>% reshape2::dcast(uf+cagr_1994~cagr_2002) %>%
  bind_rows( Categoria %>% filter(F) ) %>%
  select(everything()) %>%
  mutate_all(funs(replace(., is.na(.), 0)))  %>%
  select(uf, cagr_1994, FNM,	FM,	FSec,	Ref,	CS,	GNM,	GM,	GSec,	AP,	AC,	S,	A,	Res,	O,	NO)

# Conferindo com a soma da tabela 3.82
sum(CO2_1994_2002[,3:ncol(CO2_1994_2002)], na.rm = T)


# 2002-2005
DadosCO2_0205 =  Dados %>%
  select(uf, cagr_1994, cagr_2002, cagr_2005, cagr_2010, co2_9402, co2_0510, co2_0205) %>%
  group_by(uf, cagr_2002, cagr_2005) %>%
    summarise(
    CO2 = sum(co2_0205)
  ) %>% reshape2::melt(value.name = 'CO2', varnames=c('uf','cagr_2002', 'cagr_2005')) %>% select(-variable) %>% 
  tibble::rowid_to_column("id") %>% reshape2::dcast(uf+cagr_2002~cagr_2005) %>%
  bind_rows( Categoria %>% filter(F) ) %>%
  select(everything()) %>%
  mutate_all(funs(replace(., is.na(.), 0)))  %>%
  select(uf, cagr_2002, FNM,	FM,	FSec,	Ref,	CS,	GNM,	GM,	GSec,	AP,	AC,	S,	A,	Res,	O,	NO)
