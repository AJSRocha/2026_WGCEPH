library(tidyverse)

load('inputs/cephs_comp_2025.Rdata')

# target format: 
# Sample_No,	Division/Subdivision,	ICES_rectangle,	No_trips_sampled,	length (cm),	sex	date,	month,	year,	Metier,	CephNumber,	Species,

res = cephs_comps %>% 
  filter(cod_fao %in% c('CTC', 'SQR')) %>% 
  group_by(zona, cod_fao, ano, mes, data_venda,classe_comp) %>%
  summarise(n = sum(n_nao_observados),
            trips = n_distinct(id_viagem)) %>% 
  mutate(Sample_No = as.numeric(factor(data_venda))) %>% 
  ungroup() %>% 
  transmute(Sample_No = Sample_No,
            `Division/Subdivision` = case_when(
              zona == 'NW' ~ '27.9.a.c.n.',
              zona == 'SW' ~ '27.9.a.c.s.',
              zona == 'Sul' ~ '27.9.a.s.a.',
              T ~ 'O'),
            ICES_rectangle = NA,
            N0_trips_sampled = trips,
            `length cm` = classe_comp,
            sex = 'unknown',
            date = data_venda,
            month = mes,
            year = 2025,
            Metier = NA,
            CephNumber = n,
            Species = cod_fao)

write.csv(res, file = "DC4/dc4.csv")

