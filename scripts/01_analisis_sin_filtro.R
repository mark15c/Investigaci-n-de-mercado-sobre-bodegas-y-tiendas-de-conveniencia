# =========================================================
# SCRIPT DE ANÁLISIS: BLOQUES A Y B (MUESTRA TOTAL)
# MÉTRICA: TOP-TWO BOX (T2B)
# =========================================================

# 1. Cargar librerías
library(readxl)
library(tidyverse)
library(stringr)

# 2. Cargar datos
# Ruta relativa del dataset (funciona si ejecutas desde la carpeta raíz o desde /scripts)
ruta_archivo <- if (file.exists("data/IM_TF_simulados.xlsx")) {
  "data/IM_TF_simulados.xlsx"
} else {
  "../data/IM_TF_simulados.xlsx"
}
dataset <- read_excel(ruta_archivo)

# ---------------------------------------------------------
# ETAPA 1: LIMPIEZA INICIAL (SIN FILTROS DE CALIDAD/NSE)
# ---------------------------------------------------------

mis_bloques_clean <- dataset %>%
  mutate(ID_Encuestado = row_number()) %>%
  select(ID_Encuestado, starts_with("A"), starts_with("B")) %>%
  # Limpieza de escalas: Extraer el primer dígito y convertir a numérico
  mutate(across(contains("Importancia"), ~as.numeric(str_extract(., "^\\d"))))

# ---------------------------------------------------------
# ETAPA 2: ANÁLISIS BLOQUE A (PENETRACIÓN DE CANAL)
# ---------------------------------------------------------
# Nota: A1 es multirespuesta, se analiza por % de penetración sobre el total

analisis_A1 <- mis_bloques_clean %>%
  select(ID_Encuestado, Respuesta_A1 = contains("A1")) %>%
  separate_rows(Respuesta_A1, sep = ",\\s*") %>%
  mutate(Lugar_Compra = str_trim(Respuesta_A1)) %>%
  count(Lugar_Compra, sort = TRUE) %>%
  mutate(Porcentaje = n / nrow(dataset) * 100)

print("--- Penetración de Canales (A1) ---")
print(analisis_A1)

ggplot(analisis_A1, aes(x = reorder(Lugar_Compra, n), y = Porcentaje)) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = paste0(round(Porcentaje, 1), "%")), hjust = -0.2) +
  coord_flip() +
  labs(title = "Penetración de Canales de Compra",
       subtitle = "Basado en la muestra n = 213",
       x = NULL, y = "% de Penetración") +
  theme_minimal()

# ---------------------------------------------------------
# ETAPA 3: RANKING DE IMPORTANCIA (TOP-TWO BOX)
# ---------------------------------------------------------

ranking_t2b <- mis_bloques_clean %>%
  select(contains("Importancia")) %>%
  pivot_longer(cols = everything(), names_to = "Pregunta", values_to = "Puntaje") %>%
  mutate(Atributo = str_extract(Pregunta, "(?<=\\[).+?(?=\\])")) %>%
  # Excluimos la columna de control para que no ensucie el ranking
  filter(!str_detect(Pregunta, "Control")) %>%
  group_by(Atributo) %>%
  summarise(
    T2B = mean(Puntaje >= 4, na.rm = TRUE) * 100 # % que marcó 4 o 5
  ) %>%
  arrange(desc(T2B))

print("--- Ranking de Atributos (Métrica T2B) ---")
print(ranking_t2b)

ggplot(ranking_t2b, aes(x = reorder(Atributo, T2B), y = T2B)) +
  geom_col(fill = "firebrick") +
  geom_text(aes(label = paste0(round(T2B, 1), "%")), hjust = -0.2) +
  scale_y_continuous(limits = c(0, 110)) +
  labs(title = "Ranking de Importancia: Top-Two Box",
       subtitle = "% de usuarios que marcan 4 (Importante) o 5 (Muy Importante)",
       x = NULL, y = "% T2B") +
  theme_minimal() +
  coord_flip()

# ---------------------------------------------------------
# ETAPA 4: MATRIZ CRUZADA (T2B POR CANAL)
# ---------------------------------------------------------

heatmap_t2b <- mis_bloques_clean %>%
  select(ID_Encuestado, Respuesta_A1 = contains("A1"), contains("Importancia")) %>%
  separate_rows(Respuesta_A1, sep = ",\\s*") %>%
  mutate(Canal = str_trim(Respuesta_A1)) %>%
  # Filtro de seguridad para bases mínimas por canal
  add_count(Canal, name = "n_canal") %>%
  filter(n_canal >= 10) %>%
  pivot_longer(cols = contains("Importancia"), names_to = "Pregunta", values_to = "Score") %>%
  mutate(Atributo = str_extract(Pregunta, "(?<=\\[).+?(?=\\])")) %>%
  filter(!str_detect(Pregunta, "Control")) %>%
  group_by(Canal, Atributo) %>%
  summarise(T2B = mean(Score >= 4, na.rm = TRUE) * 100, .groups = "drop")

ggplot(heatmap_t2b, aes(x = Canal, y = Atributo, fill = T2B)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "#fee5d9", high = "#a50f15") +
  geom_text(aes(label = round(T2B, 0)), size = 3.5) +
  labs(title = "Matriz de Motivaciones por Canal (T2B)",
       subtitle = "% que valora el atributo como Importante o Muy Importante",
       x = "Canal de Compra", y = NULL, fill = "% T2B") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
