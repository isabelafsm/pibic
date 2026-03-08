
# Carregamento dos pacotes ------------------------------------------------
library(sidrar)
library(tidyverse)


# Obtendo os dados --------------------------------------------------------

api <- "/t/6715/n2/all/v/1204/p/all/c339/47558,47559/c12190/8012,103539,103540,103554,103561,103562,103569,103574,103585,103598,103611,103618,103622/d/v1204%201"

dados <- get_sidra(api = api) |> 
   janitor::clean_names()

dados_nordeste <- dados |> 
   filter(grande_regiao == "Nordeste")
   select(classes_de_rendimento_total_e_variacao_patrimonial_mensal_familiar, tipos_de_despesa, )