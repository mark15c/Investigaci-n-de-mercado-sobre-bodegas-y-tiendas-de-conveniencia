# ==============================================================================
# PROYECTO: ANÁLISIS DE MERCADO - BLOQUES A (HÁBITOS) Y B (IMPORTANCIA)
# AUTOR: Equipo de Investigación
# VERSIÓN: Final (Con Filtro de Calidad y Cruce Bivariado)
# ==============================================================================

# 1. CARGA DE LIBRERÍAS
if(!require(tidyverse)) install.packages("tidyverse")
if(!require(readxl)) install.packages("readxl")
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

# ==============================================================================
# ETAPA 1: VALIDACIÓN DE CALIDAD Y FILTRADO
# ==============================================================================
cat("\n--- INICIO DEL PROCESO DE DEPURACIÓN ---\n")

# 1.1 Identificar columna de control
col_control <- names(dataset)[str_detect(names(dataset), "Control")]

# 1.2 Aplicar Filtro: Quedarse solo con quienes marcaron "1" al inicio
dataset_validado <- dataset %>%
  filter(str_detect(get(col_control), "^1"))

# Reporte de Calidad
total_original <- nrow(dataset)
total_validos <- nrow(dataset_validado)
eliminados <- total_original - total_validos

cat("Total de encuestas recibidas:", total_original, "\n")
cat("Encuestas eliminadas (Speeders/Error):", eliminados, "\n")
cat("BASE FINAL PARA ANÁLISIS:", total_validos, "\n")
cat("----------------------------------------\n")

# 1.3 Selección y Limpieza de Escalas
# Función para extraer el número de "5 Muy importante"
extraer_numero <- function(x) as.numeric(str_extract(x, "^\\d"))

mis_bloques_clean <- dataset_validado %>%
  mutate(ID_Encuestado = row_number()) %>%
  select(ID_Encuestado, starts_with("A"), starts_with("B")) %>%
  # Convertir todas las columnas de 'Importancia' a números
  mutate(across(contains("Importancia"), extraer_numero))

# ==============================================================================
# ETAPA 2: ANÁLISIS BLOQUE A (HÁBITOS DE COMPRA)
# ==============================================================================

analisis_A1 <- mis_bloques_clean %>%
  select(ID_Encuestado, Respuesta_A1 = contains("A1")) %>%
  separate_rows(Respuesta_A1, sep = ",\\s*") %>% # Separar respuestas múltiples
  mutate(Lugar_Compra = str_trim(Respuesta_A1)) %>%
  count(Lugar_Compra, sort = TRUE) %>%
  mutate(Porcentaje = n / total_validos * 100) # % sobre base válida

print("\n--- [BLOQUE A] Frecuencia de Compra ---")
print(analisis_A1)

# GRÁFICO 1: PENETRACIÓN DE CANALES
g1 <- ggplot(analisis_A1, aes(x = reorder(Lugar_Compra, n), y = n)) +
  geom_col(fill = "#2c7bb6") + # Azul acero
  geom_text(aes(label = paste0(round(Porcentaje, 1), "%")), hjust = -0.1, size = 3.5) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
  labs(title = "Penetración de Canales de Compra",
       subtitle = paste0("Base Total: ", total_validos, " encuestados"),
       x = NULL, y = "Cantidad de Menciones") +
  theme_minimal()

print(g1)

# ==============================================================================
# ETAPA 3: ANÁLISIS BLOQUE B (RANKING DE IMPORTANCIA)
# ==============================================================================

ranking_importancia <- mis_bloques_clean %>%
  select(contains("Importancia")) %>%
  pivot_longer(cols = everything(), names_to = "Pregunta_Larga", values_to = "Puntaje") %>%
  # Extraer nombre limpio del atributo (lo que está entre corchetes)
  mutate(Atributo = str_extract(Pregunta_Larga, "(?<=\\[).+?(?=\\])")) %>%
  # ELIMINAR la pregunta de control del gráfico
  filter(!str_detect(Pregunta_Larga, "Control")) %>%
  group_by(Atributo) %>%
  summarise(
    Media = mean(Puntaje, na.rm = TRUE),
    Top2Box = mean(Puntaje >= 4, na.rm = TRUE) * 100 # % Importante + Muy Importante
  ) %>%
  arrange(desc(Media))

print("\n--- [BLOQUE B] Ranking de Drivers ---")
print(ranking_importancia)

# GRÁFICO 2: RANKING DE IMPORTANCIA
g2 <- ggplot(ranking_importancia, aes(x = reorder(Atributo, Media), y = Media)) +
  geom_col(fill = "#d7191c") + # Rojo corporativo
  coord_flip() +
  geom_text(aes(label = round(Media, 2)), hjust = -0.2, fontface = "bold") +
  scale_y_continuous(limits = c(0, 5.5)) +
  labs(title = "Ranking de Atributos Valorados",
       subtitle = "Escala de Importancia (1 al 5) | Promedio",
       x = NULL, y = "Importancia Promedio") +
  theme_minimal()

print(g2)

# ==============================================================================
# ETAPA 4: ANÁLISIS CRUZADO (INSIGHT BIVARIADO)
# ==============================================================================

# 4.1 Preparación de la data cruzada
data_cruce <- mis_bloques_clean %>%
  select(ID_Encuestado, Respuesta_A1 = contains("A1"), contains("Importancia")) %>%
  separate_rows(Respuesta_A1, sep = ",\\s*") %>%
  mutate(Canal = str_trim(Respuesta_A1)) %>%
  # Contar base por canal para filtrar
  add_count(Canal, name = "Base_Canal") %>% 
  # FILTRO DE SEGURIDAD: Solo canales con n >= 10
  filter(Base_Canal >= 10) %>% 
  mutate(Canal_Label = paste0(Canal, "\n(n=", Base_Canal, ")"))

# 4.2 Cálculo de Medias por Canal
heatmap_data <- data_cruce %>%
  pivot_longer(cols = contains("Importancia"), names_to = "Pregunta", values_to = "Score") %>%
  mutate(Atributo = str_extract(Pregunta, "(?<=\\[).+?(?=\\])")) %>%
  filter(!str_detect(Pregunta, "Control")) %>% 
  group_by(Canal_Label, Atributo) %>%
  summarise(Media_Atributo = mean(Score, na.rm = TRUE), .groups = "drop")

# GRÁFICO 3: HEATMAP (MATRIZ DE MOTIVACIONES)
g3 <- ggplot(heatmap_data, aes(x = Canal_Label, y = Atributo, fill = Media_Atributo)) +
  geom_tile(color = "white") +
  # Escala de color: Rojo (Bajo) -> Amarillo (Medio) -> Verde (Alto)
  scale_fill_gradient2(low = "#d73027", mid = "#ffffbf", high = "#1a9850", 
                       midpoint = 4.0, limits = c(1, 5)) +
  geom_text(aes(label = round(Media_Atributo, 1)), size = 3.5, color = "black") +
  labs(title = "Matriz Cruzada: ¿Qué valora cada cliente?",
       subtitle = "Cruce: Lugar de Compra vs. Importancia Atributo",
       x = "Canal (Base de usuarios)", 
       y = NULL,
       fill = "Media") +
  theme_minimal() +
  theme(
    axis.text.x = element_text(face = "bold"),
    panel.grid = element_blank()
  )

print(g3)

cat("\n--- ANÁLISIS COMPLETADO EXITOSAMENTE ---\n")













library(tidyverse)
library(stringr)

# 1. Definir columna de control
col_control <- names(dataset)[str_detect(names(dataset), "Control")]

# 2. Calcular Medias SIN FILTRO (Data Sucia)
medias_sucias <- dataset %>%
  mutate(across(contains("Importancia"), ~as.numeric(str_extract(., "^\\d")))) %>%
  summarise(across(contains("Importancia"), \(x) mean(x, na.rm = TRUE))) %>%
  pivot_longer(everything(), names_to = "Atributo", values_to = "Media_Sucia")

# 3. Calcular Medias CON FILTRO (Data Limpia)
medias_limpias <- dataset %>%
  filter(str_detect(get(col_control), "^1")) %>% # EL FILTRO MÁGICO
  mutate(across(contains("Importancia"), ~as.numeric(str_extract(., "^\\d")))) %>%
  summarise(across(contains("Importancia"), \(x) mean(x, na.rm = TRUE))) %>%
  pivot_longer(everything(), names_to = "Atributo", values_to = "Media_Limpia")

# 4. Unir y Comparar
comparativo <- left_join(medias_sucias, medias_limpias, by = "Atributo") %>%
  mutate(
    Atributo_Corto = str_extract(Atributo, "(?<=\\[).+?(?=\\])"),
    Diferencia = Media_Limpia - Media_Sucia,
    # Etiqueta para ver si el dato sucio inflaba o desinflaba
    Efecto = case_when(
      Diferencia > 0.1 ~ "El filtro subió la valoración",
      Diferencia < -0.1 ~ "El filtro bajó la valoración",
      TRUE ~ "Sin cambios significativos"
    )
  ) %>%
  filter(!str_detect(Atributo, "Control")) # Sacamos la pregunta de control

# 5. Gráfico de Impacto
ggplot(comparativo, aes(y = reorder(Atributo_Corto, abs(Diferencia)))) +
  geom_segment(aes(x = Media_Sucia, xend = Media_Limpia, yend = Atributo_Corto), color = "grey") +
  geom_point(aes(x = Media_Sucia, color = "Sin Filtro (Sucio)"), size = 3) +
  geom_point(aes(x = Media_Limpia, color = "Con Filtro (Limpio)"), size = 3) +
  labs(title = "Impacto del Control de Calidad en los Resultados",
       subtitle = "Diferencia entre incluir o no a los encuestados distraídos",
       x = "Puntaje Promedio (Media)", y = NULL, color = "Dataset") +
  theme_minimal() +
  scale_color_manual(values = c("Sin Filtro (Sucio)" = "red", "Con Filtro (Limpio)" = "blue"))








