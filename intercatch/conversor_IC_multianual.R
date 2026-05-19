## Landings para WGCEPH2024

# Entre mudanças de base de dados, inclusao de esforço no IC e reconstrução de séries desde 2007,
# que grande coboiada que praqui vai.

# Em 2026 o processamento foi local
#TODO upload data and update links to nextcloud

options(scipen=999)
library(dplyr)
library(ggplot2)
# source('C://repos/path.R'); path('remote')
# land = read.csv('https://nextcloud.ipma.pt/index.php/s/TXemdnQdt5QokSe/download',
#                 sep = ",", dec = ".") %>% 
#   mutate(CODFAO = gsub(" ", "", CODFAO))
         # EARTE = case_when(EARTE == 3 ~ 'OTB',
         #                   EARTE == 5 ~ 'PS',
         #                   EARTE == 13 ~ 'MIS_MIS'))
# land_ceph = read.csv(paste0(dados, 'desembarques//desemb_pescart_cephs.csv'),
#                 sep = ",", dec = ".") %>% 
#   mutate(CODFAO = gsub(" ", "", CODFAO),
#          EARTE = case_when(EARTE == 3 ~ 'OTB',
#                            EARTE == 5 ~ 'PS',
#                            EARTE == 13 ~ 'MIS_MIS'))

land = read.csv('inputs/desembarques_2025.csv',
                sep = ',',
                dec = '.') %>% 
  mutate(CODFAO = gsub(" ", "", CODFAO),
         EARTE = case_when(egrupart == 3 ~ 'OTB',
                           egrupart == 5 ~ 'PS',
                           egrupart == 13 ~ 'MIS_MIS'))

# slv = read.csv(paste0(dados, 'especies_slv/slv.csv'))
load(url('https://nextcloud.ipma.pt/index.php/s/89K28nXGgQEGmZt/download')); slv = especies_slv; rm(especies_slv)
# load(url('https://nextcloud.ipma.pt/index.php/s/49xXg9b2jFYJECP/download'))

# portos = read.csv('https://nextcloud.ipma.pt/index.php/s/44KBJpnBQyc74dB/download')
# portos[182,] = c(40950, "CAIS DO BICO", "csbic", "NW","AVEIRO", "PTCDB", "CDB",NA,NA)


# acrescenta codigos fao da tabela SLV 
# land = merge(land,slv[,c("ESPECIE_SLV","COD_FAO","FAMILIA")],all.x=T,all.y=F,
#              by.x = 'IESPECIE',
#              by.y ="ESPECIE_SLV")

# land = merge(land,slv[,c("IESPECIE","CODFAO","COD_FAMILIA")],all.x=T,all.y=F,
#              by.x = 'IESPECIE',
#              by.y ="IESPECIE")


# acrescenta portos slv
# land = merge(land,portos[,c("codporto","nome","zona")],
#       all.x = T,
#       all.y = F,
#       by.x = "IPORTO",
#       by.y = "codporto")

# restringe desembarques a codigos fao tirados do ASFIS
## no dia 26.04 foi acrescentado o SQU, que foi alterado para OMZ
fao = c("SQC","OCT","OMZ","CTC",
        "OCC","EOI","SQF","OFJ",
        "OUL","OUW","SQI","SQR",
        "OUM","OCM","OCZ","SQE",
        "SQM","YHT","OQD","SQZ",
        "CTL","TDQ","EDT","SQA",
        "OJJ","SQL","CTR","SQU")

# land_acores = readxl::read_xlsx('intercatch/2023_27.10.a.2_Landings Quantity.xlsx')


ano = c(2017:2025)

# transforma tabela
land_export =
land %>%
  select(regiao, CODFAO, IANO, IMES, egrupart, desemb_kg) %>%
  filter(IANO %in% ano) %>%
  # remove artes espanholas
  # filter(egrupart %in% unique(land$egrupart)[!grepl("SP_", unique(land$egrupart))]) %>%
  filter(CODFAO %in% fao) %>%
  mutate(zona = factor(case_when(regiao == "NW" ~ "27.9.a.c.n",
                                 regiao == "SW" ~ "27.9.a.c.s",
                                 regiao == 'Sul' ~ "27.9.a.s.a",
                                 # regiao == 'ACORES' ~ '27.10',
                                 T ~ 'O')),
         # Acerta niveis com formato intercatch
         EARTE = factor(case_when(egrupart == 3 ~ "OTB",
                                  egrupart == 5 ~ 'PS_SPF_0_0_0',
                                    T ~ 'MIS_MIS_0_0_0'))) %>%
  group_by(CODFAO, zona, IANO, IMES, EARTE) %>%
  # desembarques à zona, em kg
  summarise(QESTIMADA = sum(desemb_kg, na.rm = T)) %>% 
  filter(zona != 'O')



# Quando desembarques se obtiverem a partir das vendas-dia:
# land_export =
#   get(paste0('vd_', ano)) %>% 
#   mutate(EESPECIE = case_when(EESPECIE %in% fao ~ EESPECIE,
#                               T ~ 'OTH')) %>% 
#   group_by(year_sale, zona, EESPECIE, month_sale, EGRUPART) %>% 
#   summarise(QVENDA = sum(QVENDA))
# 
# effort = 
#   get(paste0('vd_', ano)) %>% 
#   group_by(year_sale, zona, month_sale, EGRUPART, PORTO, IDATVEND, IEMBARCA) %>% 
#   summarise(kw_day = unique(Power.Main))
# Fim do troço vendas-dia


# land_export = land %>% filter(COD_FAO %in% fao)

# altera 'SQU' para 'OMZ' para ficar de acordo com o nome do stock do ICES
land_export[land_export$CODFAO %in% c('SQU', 'OFJ'),]$CODFAO = 'OMZ'
land_export$zona = as.character(land_export$zona)

# save(land, file="C://Google Drive//Polvices//WGCEPH 2020//desemb_mes_2019.Rdata")
# write.csv(land, file = 'intercatch_2024_raw.csv')

effort_25 = read.csv('inputs/landings_effortByPolygon_ports_2025.csv') %>% 
  group_by(ANO, MES, SEGMTO, POLYGON_NAME) %>% 
    summarise(
      landings = sum(landings, na.rm = TRUE),
      nrDas    = sum(nrDas, na.rm = TRUE),
      diasKW   = sum(diasKW, na.rm = TRUE),
      KW       = sum(diasKW, na.rm = TRUE) / sum(nrDas, na.rm = TRUE))
  
  
effort = bind_rows(
               read.csv('inputs/landings_effortByPolygon_2017_v6.csv'),
               read.csv('inputs/landings_effortByPolygon_2018_v6.csv'),
               read.csv('inputs/landings_effortByPolygon_2019_v6.csv'),
               read.csv('inputs/landings_effortByPolygon_2020_v6.csv'),
               read.csv('inputs/landings_effortByPolygon_2021_v6.csv'),
               read.csv('inputs/landings_effortByPolygon_2022_v6.csv'),
               read.csv('inputs/landings_effortByPolygon_2023_v6.csv'),
               read.csv('inputs/landings_effortByPolygon_2024_v6.csv'),
               effort_25) %>% 
  filter(POLYGON_NAME %in% c('9ACN', '9ACS', '9ASA') &
           SEGMTO %in% c('MIS','OTB','PS')) %>% 
  group_by(ANO, MES, SEGMTO, POLYGON_NAME) %>% 
  summarise(dias = sum(nrDas, na.rm = T),
            sumKW = sum(KW, na.rm = T),
            diasKW = sum(nrDas * KW)) %>% 
  mutate(zona = case_when(POLYGON_NAME == '9ACN' ~ '27.9.a.c.n',
                          POLYGON_NAME == '9ACS' ~ '27.9.a.c.s',
                          POLYGON_NAME == '9ASA' ~ '27.9.a.s.a'),
         EARTE = case_when(SEGMTO == 'MIS' ~ 'MIS_MIS_0_0_0',
                           SEGMTO == 'OTB' ~ 'OTB',
                           SEGMTO == 'PS' ~ 'PS_SPF_0_0_0'))
land_export =
land_export %>% 
  left_join(.,
            effort %>% 
              ungroup() %>% 
              select(ANO, MES, zona, EARTE, diasKW) ,
            by = c('IANO' = 'ANO',
                   'IMES' = 'MES',
                   'zona' = 'zona',
                   'EARTE' = 'EARTE'))

#cria ficheiro IC
for(k in 2017:2025){
  temp = land_export %>% 
    filter(IANO == k)
for(j in unique(temp$CODFAO)){
  teste_9 = data.frame()
  teste_10 = data.frame()
  occ = temp[temp$CODFAO == j,]
  for(i in 1:nrow(occ)){
    linha =
      paste("HI,","PT,",k,",","Month,",
        occ$IMES[i],",",
        occ$EARTE[i],",",
        ifelse(occ$zona[i] == '27.10',"SubArea,","AreaUnit,"),
        occ$zona[i],",",
        "NA,","kWd,",occ$diasKW[i],",NA", #variavel do esforco entra no '-9'
        "\n",
        "SI,","PT,",k,",","Month,",
        occ$IMES[i],",",
        occ$EARTE[i],",",
        ifelse(occ$zona[i] == '27.10',"SubArea,","AreaUnit,"),
        occ$zona[i],",",
        "NA,",
        occ$CODFAO[i],",",
        "NA,","L,","R,","NA,","H,","U,","NA,","kg,",
        occ$QESTIMADA[i] %>% trunc,",",
        occ$QESTIMADA[i] %>% trunc,",",
        "-9,",",,",
        sep="")
    if(occ$zona[i] != '27.10'){teste_9[nrow(teste_9)+1,1] = linha}
    else if(occ$zona[i] == '27.10'){teste_10[nrow(teste_10)+1,1] = linha}
  }

  
if(nrow(teste_9>0)){  
write.table(teste_9,
            file=paste('Intercatch/',k+1, " DC WGCEPH ",j,
                       ".27.9 PT landings.dat",sep=""),
            sep="", row.names = F,col.names = F,quote=F)}

if(nrow(teste_10>0)){  
write.table(teste_10,
            file=paste('Intercatch/',k+1, " DC WGCEPH ",j,
                       ".27.10 PT landings.dat",sep=""),
            sep="", row.names = F,col.names = F,quote=F)}
}}

# tabela para atrasados mentais do WGCEPH que nao servem para nada a 
# não ser mamar nas enormes pirocas e usam a merda do excel

export_ic =
  land_export %>% 
  filter(CODFAO %in% c('OMZ',
         'SQE',
         'SQI')) %>% ungroup() %>% 
  transmute(Country = 'Portugal',
            Season = IMES,
            `Season type` = 'Month',
            Year = IANO,
            Stock = paste0(CODFAO,
                           '.27.nea'),
            Area = zona,
            Fleets = EARTE,
            Effort = diasKW,
            UnitEffort = 'kWd',
            `Catch.kg` = trunc(QESTIMADA),
            `Catch Cat.` = 'Landings',
            `Report Cat.` = 'R-Reported',
            `Discards Imported or Raised` = 'Imported')
write.csv(export_ic, file = 'omma_export_ic.csv')            


