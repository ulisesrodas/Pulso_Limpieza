# Activar al inicio: Carga de librerías necesarias
library(tidyverse)
library(readxl)
library(writexl)
library(here)
library(janitor) # Normalizar nombres

# LIMPIAR NOMBRES Y TELÉFONO 1 Y 2
df_final <- read_excel("Egresados_Ingenieria.xlsx", sheet = "Egresados FCI") |>
  mutate(
    NOMBRE = str_to_title(NOMBRE), 
    across(.cols = c("TELEFONO 1", "TELEFONO 2"), .fns = list(
      status = ~ {
        n <- str_replace_all(.x, "[^0-9]", "")
        
        # Definimos el patrón de códigos de provincia (sin el 1 de Lima)
        cod_prov <- c("41","43","83","54","66","76","84","67","62","56","64","44","74","65","82","53","63","73","51","42","52","72","61")
        patron_prov <- paste0("^(0?(", paste(cod_prov, collapse = "|"), "))")
        
        case_when(
          is.na(.x) | .x == "" ~ "Vacío",
          
          # Celulares: 9 dígitos y empiezan con 9
          nchar(n) == 9 & str_starts(n, "9") ~ "Celular",
          
          # Fijo Lima: 7 dígitos O (8 dígitos que empiezan con 1)
          nchar(n) == 7 | (nchar(n) == 8 & str_starts(n, "1")) ~ "Fijo (Lima)",
          
          # Fijo Provincias: 6 dígitos O que empiecen por códigos de provincia (8 o 9 dígitos)
          nchar(n) == 6 | (str_detect(n, patron_prov) & nchar(n) %in% c(8, 9)) ~ "Fijo (Provincias)",
          
          TRUE ~ "Formato Inválido"
        )
      },
      limpio = ~ {
        n <- str_replace_all(.x, "[^0-9]", "")
        # Ahora aceptamos desde 6 hasta 9 dígitos según las nuevas reglas
        valido <- nchar(n) %in% 6:9
        if_else(valido & !is.na(n), n, NA_character_)
      }
    ), .names = "{.col}_{.fn}")
  ) |>
  # Reorganización de columnas para tenerlas juntas
  relocate(`TELEFONO 1_limpio`, `TELEFONO 1_status`, .after = `TELEFONO 1`) |>
  relocate(`TELEFONO 2_limpio`, `TELEFONO 2_status`, .after = `TELEFONO 2`)

write_xlsx(df_final, "Egresados_Ingenieria_Limpio.xlsx")
# View (df_final)

frecuencia_total <- df_final %>%
  select(ends_with("_status")) %>%
  pivot_longer(everything(), names_to = "Origen", values_to = "Categoria") %>%
  count(Categoria) %>%
  mutate(Porcentaje = round(n / sum(n) * 100, 2))

print(frecuencia_total)

# ESPECIALIDAD
# Tabla de frecuencias de Especialidades
resumen_especialidades <- df_final %>%
  count(ESPECIALIDAD, sort = TRUE) %>%
  mutate(
    Porcentaje = round(n / sum(n) * 100, 1),
    Acumulado = cumsum(Porcentaje)
  )

# Ver
print(resumen_especialidades)

# TABLAS CRUZADAS
# Ingeniería Geológica x Año de Egreso
tabla_geologica <- df_final %>%
  # Filtramos por la especialidad exacta (usando regex para evitar temas de tildes o mayúsculas)
  filter(str_detect(str_to_upper(ESPECIALIDAD), "GEOLÓGICA|GEOLOGICA")) %>%
  # Agrupamos por ciclo o año de egreso
  count(ESPECIALIDAD, `CICLO DE EGRESO`) %>%
  # Calculamos el porcentaje dentro de la misma especialidad
  mutate(Porcentaje = round(n / sum(n) * 100, 1)) %>%
  adorn_totals(where = "row", name = "TOTAL GENERAL")

# 2. Ver el resultado
print(tabla_geologica)

