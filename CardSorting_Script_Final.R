library(dplyr)
library(readr)
library(tidyr)
library(stringdist)
library(cluster)
library(ggplot2)

p1_raw <- read_csv("CS_P1.csv", show_col_types = FALSE)
idade_raw <- read_csv("CS_Idade.csv", show_col_types = FALSE)
genero_raw <- read_csv("CS_Genero.csv", show_col_types = FALSE)
dific_raw <- read_csv("CS_Dificuldade.csv", show_col_types = FALSE)
coment_raw <- read_csv("CS_comentario.csv", show_col_types = FALSE)

# limpar cartoes
limpar_cartao <- function(x) {
  y <- ifelse(is.na(x), "", as.character(x))
  trimws(gsub("\\s+", " ", gsub("[\r\n\t]+", " ", y)))
}

p1_raw <- p1_raw %>%
  mutate(id_part = as.character(`Tester ID`),
         cartao = limpar_cartao(Card))

if (nrow(p1_raw) == 0 || any(p1_raw$cartao == "")) {
  stop("CS_P1.csv não tem cartões ou contém nomes de cartões vazios.")
}

duplicados_cartoes <- p1_raw %>%
  count(id_part, cartao) %>%
  filter(n > 1)
if (nrow(duplicados_cartoes) > 0) {
  stop("Há cartões repetidos para o mesmo participante em CS_P1.csv.")
}

cartoes_por_part <- split(p1_raw$cartao, p1_raw$id_part)
chaves_cartoes <- vapply(cartoes_por_part, function(x) {
  paste(sort(unique(x)), collapse = "\r")
}, character(1))
freq_conjuntos <- sort(table(chaves_cartoes), decreasing = TRUE)
if (length(freq_conjuntos) == 0 ||
    sum(freq_conjuntos == max(freq_conjuntos)) != 1 ||
    max(freq_conjuntos) < 2) {
  stop("Não foi possível identificar um conjunto de cartões consistente ",
       "entre os participantes.")
}

chave_esperada <- names(freq_conjuntos)[1]
id_base_cartoes <- names(chaves_cartoes)[which(chaves_cartoes == chave_esperada)[1]]
cartoes_esperados <- sort(unique(cartoes_por_part[[id_base_cartoes]]))
n_cartoes_total <- length(cartoes_esperados)

# limpar respostas
parse_idade <- function(x) {
  if (is.na(x) || trimws(as.character(x)) == "") return(NA_real_)
  numeros <- regmatches(as.character(x), gregexpr("[0-9]+", as.character(x)))[[1]]
  if (length(numeros) != 1) return(NA_real_)
  idade <- suppressWarnings(as.numeric(numeros[1]))
  if (is.na(idade) || idade > 100) NA_real_ else idade
}

idades <- idade_raw %>%
  transmute(id_part = as.character(`Tester ID`),
            idade = vapply(Answer, parse_idade, numeric(1)))

generos <- genero_raw %>%
  transmute(id_part = as.character(`Tester ID`),
            genero = na_if(trimws(gsub("[\r\n]+", " ", ifelse(is.na(Value), "", Value))), ""))

dificuldades <- dific_raw %>%
  transmute(id_part = as.character(`Tester ID`),
            dificuldade = na_if(trimws(gsub("[\r\n]+", " ", ifelse(is.na(Answer), "", Answer))), ""),
            sent_dif = na_if(trimws(ifelse(is.na(Sentiment), "", Sentiment)), ""))

comentarios <- coment_raw %>%
  transmute(id_part = as.character(`Tester ID`),
            comentario = na_if(trimws(gsub("[\r\n]+", " ", ifelse(is.na(Answer), "", Answer))), ""),
            sent_com = na_if(trimws(ifelse(is.na(Sentiment), "", Sentiment)), ""))

# juntar participantes
todos_ids <- unique(c(p1_raw$id_part, as.character(idade_raw$`Tester ID`),
                      as.character(genero_raw$`Tester ID`),
                      as.character(dific_raw$`Tester ID`),
                      as.character(coment_raw$`Tester ID`)))
todos_ids <- todos_ids[!is.na(todos_ids)]

resumo_p1 <- p1_raw %>%
  group_by(id_part) %>%
  summarise(n_cartoes = n_distinct(cartao),
            conjunto_cartoes = paste(sort(unique(cartao)), collapse = "\r"),
            duracao = {
              valores <- unique(na.omit(as.numeric(`Study duration (seconds)`)))
              if (length(valores) > 1) {
                stop("Durações inconsistentes para um participante em CS_P1.csv.")
              }
              if (length(valores) == 0) NA_real_ else valores[1]
            },
            fim = {
              valores <- unique(na.omit(as.character(`Completed at`)))
              valores <- valores[trimws(valores) != ""]
              if (length(valores) > 1) {
                stop("Datas de conclusão inconsistentes para um participante em CS_P1.csv.")
              }
              if (length(valores) == 0) NA_character_ else valores[1]
            },
            .groups = "drop")

participantes <- data.frame(id_part = todos_ids, stringsAsFactors = FALSE) %>%
  left_join(resumo_p1, by = "id_part") %>%
  mutate(n_cartoes = ifelse(is.na(n_cartoes), 0L, n_cartoes),
         completo = !is.na(conjunto_cartoes) &
           conjunto_cartoes == chave_esperada & !is.na(fim)) %>%
  left_join(idades, by = "id_part") %>%
  left_join(generos, by = "id_part") %>%
  left_join(dificuldades, by = "id_part") %>%
  left_join(comentarios, by = "id_part") %>%
  mutate(estado_tempo = case_when(n_cartoes == 0 ~ "sem_card_sort",
                                  !completo ~ "incompleto",
                                  is.na(duracao) ~ "sem_duracao",
                                  duracao > 3600 ~ "tempo_muito_alto",
                                  duracao < 45 ~ "muito_rapido",
                                  TRUE ~ "ok"),
         usar = completo,
         motivo_exclusao = case_when(usar ~ NA_character_,
                                     n_cartoes == 0 ~ "nao realizou/registou cartoes no card sort",
                                     is.na(fim) ~ sprintf("incompleto (%d/%d cartoes e sem data de conclusao)", n_cartoes, n_cartoes_total),
                                     !is.na(conjunto_cartoes) & conjunto_cartoes != chave_esperada ~ "conjunto de cartoes diferente do esperado",
                                     TRUE ~ sprintf("incompleto (%d/%d cartoes)", n_cartoes, n_cartoes_total)))

# resumir participantes
excluidos <- participantes %>%
  filter(!usar) %>%
  select(id_part, n_cartoes, fim, duracao, estado_tempo, idade, genero, motivo_exclusao)

excluidos %>%
  count(motivo_exclusao, name = "n") %>%
  print()

feedback_qual <- participantes %>%
  select(id_part, completo, duracao, estado_tempo, idade, genero,
         dificuldade, sent_dif, comentario, sent_com)

part_efetivos <- participantes %>% filter(usar)

cat("N efetivos:", nrow(part_efetivos), "\n")
cat("Idade (media e DP):",
    round(mean(part_efetivos$idade, na.rm = TRUE), 2),
    "+/-",
    round(sd(part_efetivos$idade, na.rm = TRUE), 2), "\n")

part_efetivos %>%
  count(genero) %>%
  mutate(pct = round(100 * n / sum(n), 1)) %>%
  print()

# limpar categorias
limpar_texto <- function(x) {
  x_sem_na <- ifelse(is.na(x), "", x)
  y <- gsub("[\r\n\t]+", " ", x_sem_na)
  y <- trimws(gsub("\\s+", " ", tolower(y)))
  ifelse(y == "", "sem_rotulo", y)
}

base_cartoes <- p1_raw %>%
  transmute(id_part = id_part,
            cartao = cartao,
            cat_raw = ifelse(!is.na(`Participant typed`) & trimws(`Participant typed`) != "",
                             `Participant typed`, `Grouped category`),
            cat_limpa = limpar_texto(cat_raw)) %>%
  inner_join(participantes %>% filter(usar) %>% select(id_part, duracao, estado_tempo),
             by = "id_part") %>%
  mutate(cat_limpa = ifelse(nchar(cat_limpa) > 45, "indefinido_texto_longo", cat_limpa),
         tipo_cat = case_when(cat_limpa %in% c("outros", "outro") ~ "outros",
                              cat_limpa %in% c("indefinido", "indefinido_texto_longo", "sem_rotulo") ~ "residual",
                              TRUE ~ "tematica"))

n_validos <- n_distinct(base_cartoes$id_part)
if (n_validos < 2) {
  stop("São necessários pelo menos dois participantes completos para a análise.")
}


# juntar categorias parecidas
simplificar_rotulo <- function(x) {
  x_sem_na <- ifelse(is.na(x), "", x)
  z <- suppressWarnings(iconv(x_sem_na, from = "UTF-8", to = "ASCII//TRANSLIT"))
  z[is.na(z)] <- x_sem_na[is.na(z)]
  z <- tolower(gsub("[^a-z0-9 ]", " ", z))
  z <- gsub("\\b(de|da|do|das|dos|e|a|o|as|os|um|uma|num|numa|para|com|no|na|nos|nas|em)\\b", " ", z)
  z <- gsub("\\b([a-z]{4,})s\\b", "\\1", z)
  trimws(gsub("\\s+", " ", z))
}

cats_tema <- sort(unique(base_cartoes$cat_limpa[base_cartoes$tipo_cat == "tematica"]))
cont_cats <- base_cartoes %>%
  filter(tipo_cat == "tematica") %>%
  count(cat_limpa, name = "n_vezes")

if (length(cats_tema) > 1) {
  cats_simp <- simplificar_rotulo(cats_tema)
  sim_txt <- 1 - stringdistmatrix(cats_simp, cats_simp, method = "jw")
  rownames(sim_txt) <- colnames(sim_txt) <- cats_tema
  
  tab_cc <- table(base_cartoes$cartao[base_cartoes$tipo_cat == "tematica"],
                  base_cartoes$cat_limpa[base_cartoes$tipo_cat == "tematica"])
  mat_cc <- t(as.matrix(tab_cc))[cats_tema, , drop = FALSE]
  normas <- sqrt(rowSums(mat_cc^2))
  sim_card <- (mat_cc %*% t(mat_cc)) / outer(normas, normas, "*")
  sim_card[is.na(sim_card) | is.nan(sim_card)] <- 0
  diag(sim_card) <- 1
  
  pares_idx <- which(upper.tri(sim_txt) &
                       (sim_txt >= 0.88 |
                          (sim_txt >= 0.78 & sim_card >= 0.60)),
                     arr.ind = TRUE)
  pares <- lapply(seq_len(nrow(pares_idx)), function(i) {
    cats_tema[pares_idx[i, ]]
  })
  
  grupos <- as.list(cats_tema)
  names(grupos) <- cats_tema
  
  if (length(pares) > 0) {
    for (p in pares) {
      ga <- which(sapply(grupos, function(v) p[1] %in% v))
      gb <- which(sapply(grupos, function(v) p[2] %in% v))
      if (length(ga) == 1 && length(gb) == 1 && ga != gb) {
        uniao <- union(grupos[[ga]], grupos[[gb]])
        sub_m <- sim_txt[uniao, uniao, drop = FALSE]
        if (min(sub_m[lower.tri(sub_m)]) >= 0.75) {
          grupos[[ga]] <- uniao
          grupos[[gb]] <- NULL
        }
      }
    }
  }
  
  tab_mapa <- bind_rows(lapply(grupos, function(membros) {
    df_g <- data.frame(cat_limpa = membros, stringsAsFactors = FALSE) %>%
      left_join(cont_cats, by = "cat_limpa") %>%
      arrange(desc(n_vezes), nchar(cat_limpa))
    df_g$cat_final_tema <- df_g$cat_limpa[1]
    df_g
  }))
} else if (length(cats_tema) == 1) {
  tab_mapa <- data.frame(cat_limpa = cats_tema,
                         cat_final_tema = cats_tema,
                         stringsAsFactors = FALSE)
} else {
  tab_mapa <- data.frame(cat_limpa = character(),
                         cat_final_tema = character(),
                         stringsAsFactors = FALSE)
}

base_cartoes <- base_cartoes %>%
  left_join(tab_mapa %>% select(cat_limpa, cat_final_tema), by = "cat_limpa") %>%
  mutate(cat_final_tema = coalesce(cat_final_tema, cat_limpa),
         cat_final = ifelse(tipo_cat == "tematica", cat_final_tema, cat_limpa))

# calcular coocorrencias
cartoes <- sort(unique(base_cartoes$cartao))
n_c <- length(cartoes)
if (n_c < 3) {
  stop("São necessários pelo menos três cartões para avaliar clusters por silhouette.")
}
cooc <- matrix(0, nrow = n_c, ncol = n_c, dimnames = list(cartoes, cartoes))

ids_validos <- sort(unique(base_cartoes$id_part))
grupos_por_participante <- vector("list", length(ids_validos))

for (pos in seq_along(ids_validos)) {
  id <- ids_validos[pos]
  sub_p <- base_cartoes[base_cartoes$id_part == id, ]
  grupos_idx <- lapply(split(sub_p$cartao, sub_p$cat_final), function(g_c) {
    match(g_c, cartoes)
  })
  grupos_por_participante[[pos]] <- grupos_idx
  for (idx in grupos_idx) {
    cooc[idx, idx] <- cooc[idx, idx] + 1
  }
}

prop_cooc <- cooc / n_validos
dist_euclid <- sqrt(2 * pmax(1 - prop_cooc, 0))
diag(dist_euclid) <- 0
dist_cartoes <- as.dist(dist_euclid)

# escolher grupos
metodos <- c("ward.D2", "average", "complete")
max_k_possivel <- min(10, n_c - 1)
lista_sil <- list()

for (m in metodos) {
  hc_tmp <- hclust(dist_cartoes, method = m)
  for (k_val in seq.int(2, max_k_possivel)) {
    cl_tmp <- cutree(hc_tmp, k = k_val)
    sil_tmp <- silhouette(cl_tmp, dist_cartoes)
    sil_media <- mean(sil_tmp[, "sil_width"])
    if (is.finite(sil_media)) {
      lista_sil[[length(lista_sil) + 1]] <- data.frame(
        metodo = m, k = k_val, sil_media = sil_media,
        stringsAsFactors = FALSE)
    }
  }
}

df_sil <- bind_rows(lista_sil)
if (nrow(df_sil) == 0) {
  stop("Não foi possível calcular uma silhouette")
}

df_sil <- df_sil %>%
  arrange(desc(sil_media), metodo, k) %>%
  mutate(escolhido = row_number() == 1)
melhor_m <- df_sil$metodo[1]
k_escolhido <- df_sil$k[1]
write_csv(df_sil, "resultados_clustering.csv")
cat("Solução sugerida:", melhor_m, "com", k_escolhido,
    "grupos (silhouette", round(df_sil$sil_media[1], 3), ")\n")
cat("Alternativas mais próximas:\n")
print(head(df_sil, 5))

hc_final <- hclust(dist_cartoes, method = melhor_m)
grupos_base <- cutree(hc_final, k = k_escolhido)

# medir estabilidade
set.seed(67) # não consegui resistir ao brainrot, talvez por serem neste momento 2h39
n_boot <- 200
soma_boot <- matrix(0, nrow = n_c, ncol = n_c, dimnames = list(cartoes, cartoes))

for (b in seq_len(n_boot)) {
  amostra <- sample.int(n_validos, size = n_validos, replace = TRUE)
  frequencias <- tabulate(amostra, nbins = n_validos)
  mat_b <- matrix(0, nrow = n_c, ncol = n_c, dimnames = list(cartoes, cartoes))
  for (pos in which(frequencias > 0)) {
    for (idx in grupos_por_participante[[pos]]) {
      mat_b[idx, idx] <- mat_b[idx, idx] + frequencias[pos]
    }
  }
  dist_b_mat <- sqrt(2 * pmax(1 - (mat_b / n_validos), 0))
  diag(dist_b_mat) <- 0
  dist_b <- as.dist(dist_b_mat)
  cl_b <- cutree(hclust(dist_b, method = melhor_m), k = k_escolhido)
  soma_boot <- soma_boot + (outer(cl_b, cl_b, "==") * 1)
}

prob_boot <- soma_boot / n_boot

grupos_ids <- sort(unique(as.integer(grupos_base)))
estabilidade_grupo <- vapply(grupos_ids, function(g) {
  membros <- names(grupos_base[grupos_base == g])
  if (length(membros) <= 1) return(NA_real_)
  m_sub <- prob_boot[membros, membros, drop = FALSE]
  mean(m_sub[upper.tri(m_sub)])
}, numeric(1))
names(estabilidade_grupo) <- as.character(grupos_ids)
# sugerir rotulos
resumo_cartao_rotulo <- base_cartoes %>%
  count(cartao, cat_final, name = "n") %>%
  arrange(cartao, desc(n), cat_final) %>%
  group_by(cartao) %>%
  slice(1) %>%
  ungroup()
cat_por_cartao <- setNames(resumo_cartao_rotulo$cat_final,
                           resumo_cartao_rotulo$cartao)
n_por_cartao <- setNames(resumo_cartao_rotulo$n,
                         resumo_cartao_rotulo$cartao)

cartao_grupo <- data.frame(cartao = names(grupos_base),
                           grupo_id = as.integer(grupos_base),
                           stringsAsFactors = FALSE)
resumo_grupo_rotulo <- base_cartoes %>%
  filter(tipo_cat == "tematica") %>%
  inner_join(cartao_grupo, by = "cartao") %>%
  count(grupo_id, cat_final, name = "n") %>%
  arrange(grupo_id, desc(n), cat_final)

nomes_base <- vapply(sort(unique(grupos_base)), function(g) {
  top_r <- resumo_grupo_rotulo %>%
    filter(grupo_id == g) %>%
    slice(1) %>%
    pull(cat_final)
  top_r
}, character(1))
names(nomes_base) <- as.character(sort(unique(grupos_base)))

rotulo_repetido <- duplicated(unname(nomes_base)) |
  duplicated(unname(nomes_base), fromLast = TRUE)
names(rotulo_repetido) <- names(nomes_base)
n_cartoes_grupo <- table(grupos_base)

coesao <- sapply(cartoes, function(c_item) {
  g_item <- grupos_base[c_item]
  outros_c <- setdiff(names(grupos_base[grupos_base == g_item]), c_item)
  if (length(outros_c) == 0) return(NA_real_)
  mean(prop_cooc[c_item, outros_c])
})

mais_comum <- vapply(cartoes, function(c_item) {
  sprintf("%s (%d/%d)", cat_por_cartao[c_item], n_por_cartao[c_item], n_validos)
}, character(1))

grupo_por_cartao <- as.character(grupos_base[cartoes])
arvore_tree_test <- data.frame(
  cartao = cartoes,
  grupo_id = as.integer(grupos_base[cartoes]),
  n_cartoes_grupo = as.integer(n_cartoes_grupo[grupo_por_cartao]),
  no_tree_test = unname(nomes_base[grupo_por_cartao]),
  rever_rotulo = unname(rotulo_repetido[grupo_por_cartao]),
  coesao = round(coesao[cartoes], 3),
  estabilidade_grupo = round(estabilidade_grupo[grupo_por_cartao], 3),
  rotulo_frequente = unname(mais_comum[cartoes]),
  stringsAsFactors = FALSE) %>%
  mutate(tipo_item = case_when(
    grepl("cookies|privacidade|legal|acessibilidade|mapa do site|contacta",
          tolower(cartao)) ~ "utilitario_ou_rodape",
    TRUE ~ "navegacao")) %>%
  arrange(grupo_id, desc(coesao), cartao)

# guardar resultados
write_csv(arvore_tree_test, "arvore_proposta_tree_test.csv")
write_csv(feedback_qual, "feedback_qualitativo_card_sort.csv")

# graficos
graf_sil <- ggplot(df_sil, aes(x = k, y = sil_media, group = metodo, color = metodo)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = 2:max_k_possivel) +
  theme_classic() +
  labs(title = "Silhouette media por numero de grupos",
       x = "Numero de grupos",
       y = "Silhouette media",
       color = "Metodo")
ggsave("silhouette_clusters.png", plot = graf_sil,
       width = 9, height = 6, dpi = 300)
if (interactive()) print(graf_sil)

ordem_c <- hc_final$labels[hc_final$order]
df_hm <- as.data.frame(prop_cooc) %>%
  mutate(y_c = rownames(prop_cooc)) %>%
  pivot_longer(-y_c, names_to = "x_c", values_to = "valor") %>%
  mutate(y_c = factor(y_c, levels = rev(ordem_c)),
         x_c = factor(x_c, levels = ordem_c))

graf_hm <- ggplot(df_hm, aes(x = x_c, y = y_c, fill = valor)) +
  geom_tile(color = "white", linewidth = 0.25, show.legend = FALSE) +
  theme_classic() +
  theme(axis.text.x = element_text(size = 9, angle = 65, hjust = 1, vjust = 1),
        axis.text.y = element_text(size = 9),
        plot.margin = margin(t = 10, r = 10, b = 30, l = 30)) +
  labs(title = "Co-ocorrencia entre cartoes",
       x = "Cartoes",
       y = "Cartoes")
dim_graf_hm <- max(9, min(22, n_c * 0.35))
ggsave("coocorrencia_cartoes.png", plot = graf_hm,
       width = dim_graf_hm, height = dim_graf_hm, dpi = 200)
if (interactive()) print(graf_hm)

# desenhar dendrograma
hc_rotulos <- hc_final
hc_rotulos$labels <- paste0(hc_final$labels, " [", unname(cat_por_cartao[hc_final$labels]), "]")

altura_corte <- mean(hc_final$height[(n_c - k_escolhido):(n_c - k_escolhido + 1)])
topo_graf <- max(altura_corte, max(hc_final$height))
if (!is.finite(topo_graf) || topo_graf <= 0) topo_graf <- 1
topo_graf <- topo_graf * 1.18

desenhar_dendrograma <- function() {
  par(mar = c(15, 4.5, 4, 2), bg = "white")
  plot(hc_rotulos, main = "Dendrograma de agrupamento dos cartoes",
       xlab = "Cartoes e categoria mais sugerida", ylab = "Distancia",
       sub = "", cex = 0.72, hang = -1, ylim = c(0, topo_graf))
  rect.hclust(hc_rotulos, k = k_escolhido, border = "red")

  ordem_folhas <- hc_final$labels[hc_final$order]
  grupos_ordenados <- grupos_base[ordem_folhas]
  for (g in sort(unique(grupos_base))) {
    pos_x <- which(grupos_ordenados == g)
    nome_g <- nomes_base[as.character(g)]
    y_texto <- altura_corte + (topo_graf - altura_corte) * 0.25
    text(x = mean(pos_x), y = y_texto,
         labels = nome_g, col = "darkblue", font = 2, cex = 0.85, xpd = TRUE)
  }
}

guardar_dendrograma <- function() {
  png("dendrograma_clusters.png", width = 2400, height = 1800, res = 200)
  on.exit(dev.off(), add = TRUE)
  desenhar_dendrograma()
}
guardar_dendrograma()
if (interactive()) desenhar_dendrograma()
