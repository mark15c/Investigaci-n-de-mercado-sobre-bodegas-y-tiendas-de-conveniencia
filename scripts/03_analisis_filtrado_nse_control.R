# ==============================================================================
# MASTER SCRIPT: INVESTIGACIÓN DE MERCADOS (BLOQUES A & B)
# Metodología: Matriz APEIM (Estimada) + Control de Calidad Estricto
# Target: NSE B, C y D
# ==============================================================================

# 1. CARGA DE LIBRERÍAS
library(tidyverse)
library(readxl)
library(stringr)

# 2. CARGA DE DATOS
# Ruta relativa del dataset (funciona si ejecutas desde la carpeta raíz o desde /scripts)
ruta_archivo <- if (file.exists("data/IM_TF_simulados.xlsx")) {
  "data/IM_TF_simulados.xlsx"
} else {
  "../data/IM_TF_simulados.xlsx"
}
dataset <- read_excel(ruta_archivo)

cat("\n--- INICIO DEL PROCESO: EMBUDO DE DEPURACIÓN ---\n")
cat("1. Base Total Recibida:", nrow(dataset), "encuestas\n")

# ==============================================================================
# ETAPA 1: CLASIFICACIÓN Y FILTRO POR NSE (TARGET B, C, D)
# ==============================================================================

# Función de Clasificación (Lógica validada)
calcular_nse <- function(educacion, situacion) {
  # Puntaje Educación (K4)
  s_edu <- case_when(
    str_detect(educacion, "Postgrado") ~ 5,
    str_detect(educacion, "Universitario") ~ 4,
    str_detect(educacion, "Técnico") ~ 3,
    str_detect(educacion, "Secundaria") ~ 2,
    TRUE ~ 1
  )
  # Puntaje Situación (K5)
  s_sit <- case_when(
    str_detect(situacion, "Vivimos cómodamente") ~ 5,
    str_detect(situacion, "darnos algunos gustos") ~ 4,
    str_detect(situacion, "justo para lo básico") ~ 2,
    str_detect(situacion, "No nos alcanza") ~ 1,
    TRUE ~ 0
  )
  
  total <- s_edu + s_sit
  
  # Asignación de Nivel
  case_when(
    total >= 9 ~ "NSE A",
    total >= 7 ~ "NSE B",
    total >= 5 ~ "NSE C",
    total >= 3 ~ "NSE D",
    TRUE ~ "NSE E"
  )
}

# Aplicar clasificación
col_k4 <- names(dataset)[str_detect(names(dataset), "K4")]
col_k5 <- names(dataset)[str_detect(names(dataset), "K5")]

dataset_nse <- dataset %>%
  mutate(NSE_Calculado = calcular_nse(get(col_k4), get(col_k5)))

# FILTRO DE TARGET MODIFICADO: Solo NSE B, C y D
# Excluimos NSE A (Alto) y NSE E (Extrema Pobreza)
dataset_target <- dataset_nse %>%
  filter(NSE_Calculado %in% c("NSE B", "NSE C", "NSE D"))

cat("2. Base Target (NSE B, C, D):", nrow(dataset_target), 
    "(Se eliminaron", nrow(dataset) - nrow(dataset_target), "por perfil)\n")

# ==============================================================================
# ETAPA 2: CONTROL DE CALIDAD (FILTRO DE ATENCIÓN)
# ==============================================================================

col_control <- names(dataset)[str_detect(names(dataset), "Control")]

# Aplicar Filtro: Solo quienes marcaron "1"
dataset_validado <- dataset_target %>%
  filter(str_detect(get(col_control), "^1"))

cat("3. Base Final Válida:", nrow(dataset_validado), 
    "(Se eliminaron", nrow(dataset_target) - nrow(dataset_validado), "por mala calidad)\n")
cat("----------------------------------------------------------\n")

# ==============================================================================
# ETAPA 3: PREPARACIÓN DE BLOQUES A y B (LIMPIEZA)
# ==============================================================================

mis_bloques_clean <- dataset_validado %>%
  mutate(ID_Encuestado = row_number()) %>%
  select(ID_Encuestado, NSE_Calculado, starts_with("A"), starts_with("B")) %>%
  # Limpieza numérica de escalas (1-5)
  mutate(across(contains("Importancia"), ~as.numeric(str_extract(., "^\\d"))))

# ==============================================================================
# ETAPA 4: ANÁLISIS BLOQUE A (HÁBITOS)
# ==============================================================================

analisis_A1 <- mis_bloques_clean %>%
  select(ID_Encuestado, Respuesta_A1 = contains("A1")) %>%
  separate_rows(Respuesta_A1, sep = ",\\s*") %>%
  mutate(Lugar_Compra = str_trim(Respuesta_A1)) %>%
  count(Lugar_Compra, sort = TRUE) %>%
  mutate(Porcentaje = n / nrow(dataset_validado) * 100)

# Gráfico A
g1 <- ggplot(analisis_A1, aes(x = reorder(Lugar_Compra, n), y = n)) +
  geom_col(fill = "#2c7bb6") +
  geom_text(aes(label = paste0(round(Porcentaje, 0), "%")), hjust = -0.1) +
  coord_flip() +
  labs(title = "Penetración de Canales de Compra (NSE B, C, D)",
       subtitle = paste0("Base Válida: ", nrow(dataset_validado), " casos"),
       x = NULL, y = "Menciones") +
  theme_minimal()
print(g1)

# ==============================================================================
# ETAPA 5: ANÁLISIS BLOQUE B (RANKING DE IMPORTANCIA)
# ==============================================================================

ranking <- mis_bloques_clean %>%
  select(contains("Importancia")) %>%
  pivot_longer(everything(), names_to = "Pregunta", values_to = "Score") %>%
  mutate(Atributo = str_extract(Pregunta, "(?<=\\[).+?(?=\\])")) %>%
  filter(!str_detect(Pregunta, "Control")) %>%
  group_by(Atributo) %>%
  summarise(Media = mean(Score, na.rm = TRUE)) %>%
  arrange(desc(Media))

# Gráfico B
g2 <- ggplot(ranking, aes(x = reorder(Atributo, Media), y = Media)) +
  geom_col(fill = "#d7191c") +
  coord_flip() +
  geom_text(aes(label = round(Media, 2)), hjust = -0.2) +
  scale_y_continuous(limits = c(0, 5.5)) +
  labs(title = "Ranking de Atributos (Drivers de Compra)",
       subtitle = "Promedio (Escala 1-5)", x = NULL, y = "Importancia") +
  theme_minimal()
print(g2)

# ==============================================================================
# ETAPA 6: CRUCE BIVARIADO (CANAL X IMPORTANCIA)
# ==============================================================================

data_cruce <- mis_bloques_clean %>%
  select(ID_Encuestado, Respuesta_A1 = contains("A1"), contains("Importancia")) %>%
  separate_rows(Respuesta_A1, sep = ",\\s*") %>%
  mutate(Canal = str_trim(Respuesta_A1)) %>%
  add_count(Canal, name = "Base_Canal") %>%
  filter(Base_Canal >= 10) %>% # Filtro de seguridad n min
  mutate(Canal_Label = paste0(Canal, "\n(n=", Base_Canal, ")"))

heatmap_data <- data_cruce %>%
  pivot_longer(contains("Importancia"), names_to = "P", values_to = "S") %>%
  mutate(Atributo = str_extract(P, "(?<=\\[).+?(?=\\])")) %>%
  filter(!str_detect(P, "Control")) %>%
  group_by(Canal_Label, Atributo) %>%
  summarise(Media = mean(S, na.rm = TRUE), .groups = "drop")

# Gráfico C (Heatmap)
g3 <- ggplot(heatmap_data, aes(x = Canal_Label, y = Atributo, fill = Media)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "red", mid = "yellow", high = "green", midpoint = 4) +
  geom_text(aes(label = round(Media, 1)), size = 3) +
  labs(title = "Matriz de Motivaciones", subtitle = "Cruce por Canal", x = NULL, y = NULL) +
  theme_minimal()
print(g3)
