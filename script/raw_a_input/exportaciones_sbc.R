# Balanza de pagos: Exportaciones y balance

# Se descarga de https://www.indec.gob.ar/ftp/cuadros/economia/BOP.xml
# 1) Se abre la URL y se espera que cargue 
# 2) Se guarda el XML en la carpeta 
# 3) Se corre el código

# librerias
library(tidyverse)
library(XML)

# Rutas
instub <- 'newsletter_argendata/raw'
outstub <- 'newsletter_argendata/input'

# Cargar XML 
data <- xmlParse(file.path(instub,'BOP.xml'))
xml_data <- xmlToList(data)

# Armar dataframes 
xml_data <- xml_data$DataSet
data <- tibble()
for(i in 1:(length(xml_data)-1)){
  tmp_attr <- data.frame(xml_data[[i]]$.attrs)
  tmp_attr <- rownames_to_column(tmp_attr)
  tmp_attr <- tmp_attr %>% 
    pivot_wider(names_from=rowname,values_from=xml_data..i....attrs)
  # Serie de tiempo
  tmp1 <- xml_data[[i]]
  tmp_final <- tibble()
  for(j in 1:(length(tmp1)-1)){
    tmp2 <- tmp1[j]$Obs
    tmp_final <- bind_rows(tmp_final,tmp2)
  }
  tmp_final <- cbind(tmp_final,tmp_attr)
  data <- bind_rows(data,tmp_final)
  print(i)
}

data <- data %>% 
  mutate(sdmx = paste(FREQ,ADJUSTMENT,REF_AREA,COUNTERPART_AREA,REF_SECTOR,COUNTERPART_SECTOR,FLOW_STOCK_ENTRY,ACCOUNTING_ENTRY,INT_ACC_ITEM,FUNCTIONAL_CAT,INSTR_ASSET,MATURITY,UNIT_MEASURE,CURRENCY_DENOM,VALUATION,COMP_METHOD,sep='.'))

# Dato anual 
data <- data %>%
  mutate(anio = str_extract(TIME_PERIOD,'[0-9]+'),
         OBS_VALUE = as.double(OBS_VALUE)) %>% 
  group_by(sdmx,anio) %>% 
  summarize(OBS_VALUE = sum(OBS_VALUE))

# Filtrar 2023
data <- data %>% 
  filter(anio != '2026')

# Filtrar por datos 
data <- data %>% 
  mutate(sdmx_desc = case_when(sdmx== 'Q.N.AR.W1.S1.S1.T.B.G._Z._Z._Z.USD._T._X.N' ~ 'Bienes - BC',
                               sdmx == 'Q.N.AR.W1.S1.S1.T.C.G._Z._Z._Z.USD._T._X.N' ~ 'Bienes - Expo',
                               sdmx == 'Q.N.AR.W1.S1.S1.T.B.S._Z._Z._Z.USD._T._X.N' ~ 'Servicios - BC',
                               sdmx == 'Q.N.AR.W1.S1.S1.T.C.S._Z._Z._Z.USD._T._X.N' ~ 'Servicios - Expo',
                               sdmx == 'Q.N.AR.W1.S1.S1.T.C.SH._Z._Z._Z.USD._T._X.N' ~ 'Propiedad intelectual - Expo',
                               sdmx == 'Q.N.AR.W1.S1.S1.T.B.SH._Z._Z._Z.USD._T._X.N' ~ 'Propiedad intelectual - BC',
                               sdmx == 'Q.N.AR.W1.S1.S1.T.C.SI2._Z._Z._Z.USD._T._X.N' ~ 'SSI - Expo',
                               sdmx == 'Q.N.AR.W1.S1.S1.T.B.SI2._Z._Z._Z.USD._T._X.N' ~ 'SSI - BC',
                               sdmx == 'Q.N.AR.W1.S1.S1.T.C.SJ1._Z._Z._Z.USD._T._X.N' ~ 'I+D - Expo',
                               sdmx == 'Q.N.AR.W1.S1.S1.T.B.SJ1._Z._Z._Z.USD._T._X.N' ~ 'I+D - BC',
                               sdmx == 'Q.N.AR.W1.S1.S1.T.B.SJ2._Z._Z._Z.USD._T._X.N' ~ 'Servicios profesionales - BC',
                               sdmx == 'Q.N.AR.W1.S1.S1.T.C.SJ2._Z._Z._Z.USD._T._X.N' ~ 'Servicios profesionales - Expo',
                               sdmx == 'Q.N.AR.W1.S1.S1.T.C.SJ3._Z._Z._Z.USD._T._X.N' ~ 'Ss. arquitectura, ingeniería y otros - Expo',
                               sdmx == 'Q.N.AR.W1.S1.S1.T.B.SJ3._Z._Z._Z.USD._T._X.N' ~ 'Ss. arquitectura, ingeniería y otros - BC',
                               sdmx == 'Q.N.AR.W1.S1.S1.T.C.SK1._Z._Z._Z.USD._T._X.N' ~ 'Ss. audiovisuales - Expo',
                               sdmx == 'Q.N.AR.W1.S1.S1.T.B.SK1._Z._Z._Z.USD._T._X.N' ~ 'Ss. audiovisuales - BC',
                               TRUE ~ 'Otras'))
data <- data %>% 
  filter(sdmx_desc != 'Otras')


# Separar Balanza comercial de expo
data <- data %>% 
  mutate(tipo_dato = if_else(str_detect(sdmx_desc,'Expo$'),'Exportaciones','Balanza'),
         descripcion = str_remove(sdmx_desc,' - .*'))
data <- data %>% 
  ungroup() %>% 
  select(-c(sdmx_desc,sdmx)) %>% 
  distinct() %>% 
  pivot_wider(names_from=tipo_dato,values_from=OBS_VALUE)

data <- data %>% 
  mutate(importaciones = Exportaciones - Balanza)
data <- janitor::clean_names(data)

# Separar bienes y servicios 
data_aux1 <- data %>% 
  filter(descripcion %in% c('Bienes'))
data_aux2 <- data %>% 
  filter(descripcion %in% c('Servicios'))
data <- data %>% 
  filter(! descripcion %in% c('Bienes','Servicios'))

# Armar total SBC
data_aux <- data %>% 
  group_by(anio) %>% 
  summarize(balanza_sbc = sum(balanza),
            exportaciones_sbc = sum(exportaciones),
            importaciones_sbc = sum(importaciones)) %>% 
  ungroup()
data <- data %>% 
  left_join(data_aux)

# Agregar bienes y servicios
data_aux1 <- data_aux1 %>% 
  rename(balanza_bienes=balanza,exportaciones_bienes=exportaciones,importaciones_bienes=importaciones) %>% 
  select(-c(descripcion))
data_aux2 <- data_aux2 %>% 
  rename(balanza_servicios=balanza,exportaciones_servicios=exportaciones,importaciones_servicios=importaciones) %>% 
  select(-c(descripcion))

data <- data %>% 
  left_join(data_aux1)
data <- data %>% 
  left_join(data_aux2)

# Calcular total y share 
data <- data %>% 
  ungroup() %>% 
  mutate(balanza_total = balanza_bienes + balanza_servicios,
         exportaciones_total = exportaciones_bienes + exportaciones_servicios,
         importaciones_total = importaciones_bienes + importaciones_servicios) %>% 
  mutate(prop_expo_sbc_servicios = exportaciones_sbc / exportaciones_servicios,
         prop_impo_sbc_servicios = importaciones_sbc / importaciones_servicios,
         prop_expo_sbc_total = exportaciones_sbc / exportaciones_total,
         prop_impo_sbc_total = importaciones_sbc / importaciones_total)

# Calcular proporcion de cada SBC sobre servicios y SBC 
data <- data %>% 
  mutate(prop_sobre_sbc_expo = exportaciones / exportaciones_sbc,
         prop_sobre_sbc_impo = importaciones / importaciones_sbc,
         prop_sobre_serv_expo = exportaciones / exportaciones_servicios,
         prop_sobre_serv_impo = importaciones / importaciones_servicios)

# Seleccionar variables 
data <- data %>% 
  select(anio,descripcion,exportaciones)

# Guardar 
write_csv(data,file.path(outstub,'exportacion_sbc.csv'))
