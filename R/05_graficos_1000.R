# ==============================================================================
# R/05_graficos_1000.R  —  figuras da rodada com o historico inteiro das 2 revistas
# Uso (da pasta do projeto):  Rscript R/05_graficos_1000.R
# Saida: figuras_1000/figN_*.png (300 dpi) + .pdf (vetorial) + tabela_resumo.csv
#        e os graficos da apresentacao em apresentacao_1000/figs/
# Cada figura responde UMA pergunta; o subtitulo diz o teste e o n.
# ==============================================================================
suppressPackageStartupMessages({
  library(tidyverse); library(scales); library(patchwork); library(ggrepel)
})

base <- Sys.getenv("BASE_PIPELINE", ".")
setwd(base)
dir_fig <- Sys.getenv("DIR_FIG", "figuras_1000")
dir.create(dir_fig, showWarnings = FALSE)

# ---------------------------------------------------------------- dados ------
artigos    <- read.csv("dados/artigos_selecionados.csv", stringsAsFactors = FALSE)
mencoes    <- read.csv("saida/mencoes_pdb.csv", stringsAsFactors = FALSE)
estruturas <- read.csv("saida/estruturas.csv", stringsAsFactors = FALSE)
entidades  <- read.csv("saida/entidades.csv", colClasses = "character")
nao_achou  <- if (file.exists("saida/codigos_nao_encontrados.csv"))
  read.csv("saida/codigos_nao_encontrados.csv") else tibble(codigo_pdb = character())
anot <- if (file.exists("saida/anotacoes_epmc.csv")) read.csv("saida/anotacoes_epmc.csv") else NULL
universo <- if (file.exists("saida/universo_busca.csv")) read.csv("saida/universo_busca.csv") else NULL

rot_rev <- c("IUCrJ" = "IUCrJ (experimental)",
             "PLoS Comput Biol" = "PLoS Comput. Biol. (computacional)")
cores_rev <- setNames(c("#257de0", "#f47230"), rot_rev)          # slots 1-2 da paleta
cores_met <- c("Difração de raios X" = "#00b894",                # slots 3, 7, 4
               "Criomicroscopia eletrônica" = "#6a4ce2",
               "RMN" = "#f2a600", "Outros" = "#9e9e9e")

artigos <- artigos %>%
  mutate(revista_r = factor(rot_rev[revista], levels = rot_rev),
         data_publicacao = as.Date(data_publicacao),
         ano_pub = as.integer(format(data_publicacao, "%Y")))

estruturas <- estruturas %>%
  mutate(data_deposito = as.Date(data_deposito),
         ano_dep = as.integer(format(data_deposito, "%Y")),
         metodo_s = case_when(
           str_detect(metodo, "X-RAY") ~ "Difração de raios X",
           str_detect(metodo, "ELECTRON MICROSCOPY") ~ "Criomicroscopia eletrônica",
           str_detect(metodo, "NMR") ~ "RMN",
           !is.na(metodo) & metodo != "" ~ "Outros",
           TRUE ~ NA_character_),
         metodo_s = factor(metodo_s, levels = names(cores_met)))

encontradas <- estruturas %>% filter(!is.na(metodo_s)) %>% pull(codigo_pdb)

# uma linha por par (artigo, estrutura) — a unidade de analise das figuras de citacao
df <- mencoes %>%
  inner_join(artigos %>% select(pmcid, revista, revista_r, doi_art = doi, data_publicacao, ano_pub),
             by = "pmcid") %>%
  left_join(estruturas, by = "codigo_pdb") %>%
  mutate(encontrada = codigo_pdb %in% encontradas,
         propria = encontrada & !is.na(doi_estrutura) & doi_estrutura != "" &
           tolower(doi_estrutura) == tolower(doi_art),
         idade = as.numeric(data_publicacao - data_deposito) / 365.25)
dfe <- df %>% filter(encontrada)

n_art <- n_distinct(df$pmcid)
fonte <- sprintf("Fonte: Europe PMC (seleção e texto completo) e RCSB PDB (metadados); coleta em %s.",
                 format(as.Date(file.info("saida/estruturas.csv")$mtime), "%d/%m/%Y"))

cap <- function(...) str_wrap(paste(...), 170)

# intervalo de Wilson 95% para proporcao
wilson <- function(x, n, z = 1.96) {
  p <- x / n; d <- 1 + z^2 / n
  c <- (p + z^2 / (2 * n)) / d; h <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / d
  tibble(p = p, lo = pmax(0, c - h), hi = pmin(1, c + h))
}
fmt_p <- function(p) ifelse(p < 1e-4, "p < 0,0001", paste0("p = ", formatC(p, format = "g", digits = 2, decimal.mark = ",")))
dec <- function(x, d = 1) formatC(x, format = "f", digits = d, decimal.mark = ",")
num <- function(x) format(x, big.mark = ".", decimal.mark = ",", trim = TRUE)

tema <- function(base_size = 11) {
  theme_classic(base_size = base_size) +
    theme(plot.title = element_text(face = "bold", size = rel(1.12)),
          plot.subtitle = element_text(color = "#444444", size = rel(0.88), margin = margin(b = 8)),
          plot.caption = element_text(color = "#666666", size = rel(0.72), hjust = 0, margin = margin(t = 8)),
          plot.caption.position = "plot", plot.title.position = "plot",
          axis.title = element_text(size = rel(0.92)),
          axis.text = element_text(color = "#333333"),
          axis.line = element_line(color = "#555555", linewidth = 0.35),
          axis.ticks = element_line(color = "#555555", linewidth = 0.35),
          panel.grid.major.y = element_line(color = "#ececec", linewidth = 0.35),
          legend.position = "top", legend.justification = "left",
          legend.title = element_text(size = rel(0.85), face = "bold"),
          legend.key.size = unit(0.9, "lines"),
          strip.background = element_blank(),
          strip.text = element_text(face = "bold", hjust = 0, size = rel(0.95)),
          plot.tag = element_text(face = "bold"))
}
salva <- function(p, nome, w = 8, h = 5) {
  ggsave(file.path(dir_fig, paste0(nome, ".png")), p, width = w, height = h, dpi = 300, device = ragg::agg_png, bg = "white")
  ggsave(file.path(dir_fig, paste0(nome, ".pdf")), p, width = w, height = h, device = cairo_pdf)
  message("ok: ", nome)
}

# ======================================================= F1: funil ===========
# Quanto se perde em cada etapa do pipeline, por revista
funil <- bind_rows(
  if (!is.null(universo)) universo %>% transmute(revista, etapa = "Artigos OA com código PDB (busca)", n = n_universo),
  artigos %>% count(revista, name = "n") %>% mutate(etapa = "Selecionados (≥ 3 códigos na Europe PMC)"),
  df %>% distinct(revista, pmcid) %>% count(revista, name = "n") %>% mutate(etapa = "Com ≥ 1 código extraído do PDF"),
  df %>% count(revista, name = "n") %>% mutate(etapa = "Citações artigo–estrutura"),
  df %>% distinct(revista, codigo_pdb) %>% count(revista, name = "n") %>% mutate(etapa = "Códigos PDB distintos"),
  dfe %>% distinct(revista, codigo_pdb) %>% count(revista, name = "n") %>% mutate(etapa = "Estruturas válidas no RCSB")
) %>% mutate(revista_r = factor(rot_rev[revista], levels = rot_rev),
             etapa = fct_rev(fct_inorder(etapa)))
f1 <- ggplot(funil, aes(n, etapa, fill = revista_r)) +
  geom_col(position = position_dodge(0.78), width = 0.72, color = "white", linewidth = 0.5) +
  geom_text(aes(label = num(n)), position = position_dodge(0.78),
            hjust = -0.15, size = 3, color = "#222222") +
  scale_x_continuous(expand = expansion(c(0, 0.14)), labels = label_number(big.mark = ".", decimal.mark = ",")) +
  scale_fill_manual(values = cores_rev, name = NULL) +
  labs(title = "Fig. 1 — Rendimento de cada etapa do pipeline",
       subtitle = "Contagens absolutas por revista. As três primeiras linhas contam artigos; as três últimas, citações e estruturas.",
       x = "Contagem", y = NULL, caption = cap(fonte)) +
  tema() + theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(color = "#ececec"))
salva(f1, "fig1_funil_pipeline", 8.5, 4.6)

# ======================================= F2: concordancia do extrator ========
if (!is.null(anot)) {
  ref <- anot %>% filter(!is.na(codigo_pdb)) %>% distinct(pmcid, codigo_pdb) %>% mutate(ref = TRUE)
  ext <- mencoes %>% distinct(pmcid, codigo_pdb) %>% mutate(ext = TRUE)
  cmp <- full_join(ref, ext, by = c("pmcid", "codigo_pdb")) %>%
    # so artigos cujo pdf foi baixado: sem pdf o extrator nem teve chance (nao e erro dele)
    filter(pmcid %in% artigos$pmcid, pmcid %in% str_extract(list.files("pdfs"), "PMC\\d+")) %>%
    mutate(across(c(ref, ext), ~ replace_na(.x, FALSE))) %>%
    left_join(artigos %>% select(pmcid, revista_r), by = "pmcid")
  met <- cmp %>% group_by(revista_r) %>%
    summarise(vp = sum(ref & ext), fp = sum(ext & !ref), fn = sum(ref & !ext)) %>%
    rowwise() %>%
    mutate(prec = list(wilson(vp, vp + fp)), sens = list(wilson(vp, vp + fn))) %>% ungroup()
  met_l <- bind_rows(
    met %>% transmute(revista_r, metrica = "Precisão\nVP / (VP + FP)", x = vp, n = vp + fp, d = map(prec, identity)),
    met %>% transmute(revista_r, metrica = "Sensibilidade\nVP / (VP + FN)", x = vp, n = vp + fn, d = map(sens, identity))) %>%
    unnest(d)
  f2a <- ggplot(met_l, aes(revista_r, p, color = revista_r)) +
    geom_pointrange(aes(ymin = lo, ymax = hi), size = 0.5, linewidth = 0.8) +
    geom_text(aes(label = sprintf("%s%%\n(%s/%s)", dec(100 * p, 1), num(x), num(n))),
              nudge_x = 0.3, size = 2.8, color = "#222222", lineheight = 0.9) +
    facet_wrap(~ metrica) +
    scale_y_continuous(labels = label_percent(), limits = c(0.5, 1), breaks = seq(0.5, 1, .1)) +
    scale_x_discrete(labels = c("IUCrJ", "PLoS CB"), expand = expansion(add = c(0.5, 0.9))) +
    scale_color_manual(values = cores_rev, guide = "none") +
    labs(tag = "A", x = NULL, y = "Proporção (IC 95% de Wilson)") + tema()
  por_art <- cmp %>% group_by(pmcid, revista_r) %>% summarise(n_ref = sum(ref), n_ext = sum(ext), .groups = "drop")
  rho <- cor.test(por_art$n_ref, por_art$n_ext, method = "spearman", exact = FALSE)
  lim <- c(0, max(c(por_art$n_ref, por_art$n_ext)))
  f2b <- ggplot(por_art, aes(n_ref, n_ext, color = revista_r)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#888888", linewidth = 0.4) +
    geom_jitter(width = 0.12, height = 0.12, alpha = 0.55, size = 1.6, stroke = 0) +
    scale_x_continuous(trans = "log1p", breaks = c(0, 1, 3, 10, 30, 100, 300), limits = lim) +
    scale_y_continuous(trans = "log1p", breaks = c(0, 1, 3, 10, 30, 100, 300), limits = lim) +
    scale_color_manual(values = cores_rev, name = NULL) +
    annotate("text", x = lim[2], y = 0, hjust = 1, vjust = 0, size = 3,
             label = sprintf("ρ de Spearman = %s\nn = %d artigos", dec(rho$estimate, 2), nrow(por_art))) +
    guides(color = guide_legend(override.aes = list(alpha = 1, size = 3))) +
    labs(tag = "B", x = "Códigos por artigo — Europe PMC (referência)",
         y = "Códigos por artigo — extrator regex (script 02)") +
    coord_equal() + tema() + theme(panel.grid.major.x = element_line(color = "#ececec"))
  f2 <- (f2a | f2b) + plot_layout(widths = c(1, 1.25), guides = "collect") +
    plot_annotation(
      title = "Fig. 2 — Concordância do extrator de códigos PDB com a mineração de texto da Europe PMC",
      subtitle = "(A) Pares artigo–código (eixo y começa em 50%): VP = achado pelos dois; FP = só pelo regex; FN = só pela Europe PMC.\n(B) Cada ponto é um artigo; linha tracejada = concordância perfeita (eixos em log(1+x)).",
      caption = cap("Só artigos com PDF obtido. A Europe PMC não é padrão-ouro: um 'FP' pode ser código real que ela não anotou.", fonte),
      theme = tema()) & theme(legend.position = "top")
  salva(f2, "fig2_concordancia_extrator", 10, 5.4)
}

# =========================================== F3: origem (deposito proprio) ==
o_tot <- dfe %>% group_by(revista_r) %>% summarise(x = sum(propria), n = n()) %>%
  mutate(d = map2(x, n, wilson)) %>% unnest(d)
fis <- fisher.test(table(dfe$revista_r == rot_rev[1], dfe$propria)[2:1, 2:1])  # OR = chance IUCrJ / chance PLoS
o_ano <- dfe %>% filter(!is.na(ano_pub)) %>% group_by(revista_r, ano_pub) %>%
  summarise(x = sum(propria), n = n(), .groups = "drop") %>% filter(n >= 10) %>%
  mutate(d = map2(x, n, wilson)) %>% unnest(d)
f3a <- ggplot(o_tot, aes(revista_r, p, fill = revista_r)) +
  geom_col(width = 0.55) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.15, linewidth = 0.5) +
  geom_text(aes(y = hi, label = sprintf("%s%%\n(%s/%s)", dec(100 * p), num(x), num(n))),
            vjust = -0.25, size = 3, lineheight = 0.9) +
  scale_y_continuous(labels = label_percent(), expand = expansion(c(0, 0.18))) +
  scale_x_discrete(labels = function(x) str_replace(x, " \\(", "\n(")) +
  scale_fill_manual(values = cores_rev, guide = "none") +
  labs(tag = "A", x = NULL, y = "Citações a estrutura depositada\npelo próprio artigo (%)",
       subtitle = "Todos os anos (IC 95% de Wilson)") + tema()
f3b <- ggplot(o_ano, aes(ano_pub, p, color = revista_r, fill = revista_r)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.15, color = NA) +
  geom_line(linewidth = 0.8) + geom_point(aes(size = n), shape = 21, color = "white", stroke = 0.6) +
  scale_size_area(max_size = 4, guide = "none") +
  scale_y_continuous(labels = label_percent(), limits = c(0, 1)) +
  scale_x_continuous(breaks = breaks_pretty(), labels = function(x) sprintf("%d", as.integer(x))) +
  scale_color_manual(values = cores_rev, name = NULL) + scale_fill_manual(values = cores_rev, name = NULL) +
  labs(tag = "B", x = "Ano de publicação do artigo", y = "Proporção (IC 95% de Wilson)",
       subtitle = "Por ano (anos com ≥ 10 citações; área do ponto ∝ nº de citações)") + tema()
f3 <- (f3a | f3b) + plot_layout(widths = c(0.8, 1.4)) +
  plot_annotation(title = "Fig. 3 — Quanto cada revista gera dado estrutural novo × reaproveita o existente",
                  subtitle = sprintf("'Depositada pelo próprio artigo' = DOI da publicação primária da entrada no RCSB igual ao DOI do artigo que a cita.\nTeste exato de Fisher: OR (IUCrJ/PLoS) = %s [IC 95%% %s–%s]; %s.", dec(fis$estimate), dec(fis$conf.int[1]), dec(fis$conf.int[2]), fmt_p(fis$p.value)),
                  caption = cap("Unidade: par artigo–estrutura (estruturas válidas no RCSB).", fonte), theme = tema())
salva(f3, "fig3_origem_estruturas", 10, 4.9)

# ============================================== F4: idade das estruturas ====
# ECDF: mostra a distribuicao inteira, nao so a mediana; so estruturas reaproveitadas
# (as depositadas pelo proprio artigo tem idade ~0 por definicao e confundem a comparacao)
id <- dfe %>% filter(!propria, !is.na(idade), idade >= 0)
wx <- wilcox.test(idade ~ revista_r, data = id)
med <- id %>% group_by(revista_r) %>% summarise(m = median(idade), n = n(),
                                                q1 = quantile(idade, .25), q3 = quantile(idade, .75))
f4 <- ggplot(id, aes(idade, color = revista_r)) +
  stat_ecdf(linewidth = 0.9, pad = FALSE) +
  geom_vline(data = med, aes(xintercept = m, color = revista_r), linetype = "dashed", linewidth = 0.45, show.legend = FALSE) +
  geom_label(data = med, aes(x = m, y = 0.05 + 0.1 * as.integer(revista_r),
                             label = sprintf("mediana %s anos\n(IIQ %s–%s; n = %s)", dec(m), dec(q1), dec(q3), num(n))),
             hjust = -0.05, size = 2.8, linewidth = 0, fill = alpha("white", 0.85), lineheight = 0.9, show.legend = FALSE) +
  scale_x_continuous(breaks = seq(0, 50, 5), expand = expansion(c(0.01, 0.02))) +
  scale_y_continuous(labels = label_percent(), breaks = seq(0, 1, .25)) +
  scale_color_manual(values = cores_rev, name = NULL) +
  labs(title = "Fig. 4 — Idade das estruturas reaproveitadas no momento da citação",
       subtitle = sprintf("Função de distribuição acumulada empírica. Mann–Whitney (Wilcoxon) bicaudal: %s. Tracejado = mediana.", fmt_p(wx$p.value)),
       x = "Idade da estrutura (anos entre o depósito no PDB e a publicação do artigo)",
       y = "Fração acumulada das citações",
       caption = cap("Exclui estruturas depositadas pelo próprio artigo que as cita.", fonte)) +
  tema() + theme(panel.grid.major.x = element_line(color = "#ececec"))
salva(f4, "fig4_idade_estruturas_ecdf", 8.5, 5)

# ===================================== F5: metodo por ano de deposito ======
# estruturas distintas (cada codigo conta uma vez por revista), por ano de deposito
m_ano <- dfe %>% distinct(revista_r, codigo_pdb, ano_dep, metodo_s) %>%
  filter(!is.na(ano_dep), ano_dep >= 2000) %>%
  count(revista_r, ano_dep, metodo_s) %>% group_by(revista_r, ano_dep) %>%
  mutate(tot = sum(n), frac = n / tot) %>% ungroup()
n_ano <- m_ano %>% distinct(revista_r, ano_dep, tot)
f5 <- ggplot(m_ano, aes(ano_dep, frac, fill = metodo_s)) +
  geom_col(aes(alpha = tot >= 10), width = 0.85, color = "white", linewidth = 0.3) +
  scale_alpha_manual(values = c(`TRUE` = 1, `FALSE` = 0.35), guide = "none") +
  geom_text(data = n_ano, aes(ano_dep, 1.02, label = tot), inherit.aes = FALSE, size = 2.1, vjust = 0, color = "#555555") +
  facet_wrap(~ revista_r, ncol = 1) +
  scale_y_continuous(labels = label_percent(), breaks = seq(0, 1, .25), expand = expansion(c(0, 0.08))) +
  scale_x_continuous(breaks = seq(2000, 2026, 2)) +
  scale_fill_manual(values = cores_met, name = "Método experimental", drop = FALSE) +
  labs(title = "Fig. 5 — Método experimental das estruturas citadas, por ano de depósito",
       subtitle = "Composição percentual entre estruturas distintas; o número acima de cada barra é o n do ano; barras claras = n < 10 (pouco confiáveis). Depósitos a partir de 2000.",
       x = "Ano de depósito no PDB", y = "Fração das estruturas",
       caption = cap(fonte)) +
  tema() + theme(panel.grid.major.y = element_blank())
salva(f5, "fig5_metodo_por_ano", 9, 6)

# ======================================== F6: resolucao x ano, por metodo ===
res <- dfe %>% distinct(revista_r, codigo_pdb, ano_dep, metodo_s, resolucao) %>%
  filter(metodo_s %in% c("Difração de raios X", "Criomicroscopia eletrônica"),
         !is.na(resolucao), !is.na(ano_dep), ano_dep >= 2000, resolucao <= 10)
tend <- res %>% group_by(metodo_s) %>%
  summarise(rho = cor(ano_dep, resolucao, method = "spearman"),
            p = cor.test(ano_dep, resolucao, method = "spearman", exact = FALSE)$p.value, n = n()) %>%
  mutate(lab = sprintf("ρ(ano, resolução) = %s; %s; n = %s", dec(rho, 2), fmt_p(p), num(n)))
med_ano <- res %>% group_by(metodo_s, revista_r, ano_dep) %>% filter(n() >= 3) %>%
  summarise(med = median(resolucao), .groups = "drop")
f6 <- ggplot(res, aes(ano_dep, resolucao, color = revista_r)) +
  geom_jitter(width = 0.25, height = 0, alpha = 0.35, size = 1.2, stroke = 0) +
  geom_line(data = med_ano, aes(y = med), linewidth = 0.8) +
  facet_wrap(~ metodo_s, scales = "free_y",
             labeller = as_labeller(setNames(paste0(tend$metodo_s, "\n", tend$lab), tend$metodo_s))) +
  scale_y_reverse() +
  scale_x_continuous(breaks = seq(2000, 2026, 5)) +
  scale_color_manual(values = cores_rev, name = NULL) +
  labs(title = "Fig. 6 — Resolução das estruturas citadas ao longo do tempo",
       subtitle = "Pontos = estruturas distintas; linha = mediana anual (anos com ≥ 3 estruturas). Eixo invertido: para cima = melhor resolução; ρ < 0 = resolução melhora com o tempo.",
       x = "Ano de depósito no PDB", y = "Resolução (Å)",
       caption = cap("Exclui resolução > 10 Å.", fonte)) +
  tema() + theme(panel.grid.major.x = element_line(color = "#ececec"))
salva(f6, "fig6_resolucao_por_ano", 10, 5)

# ===================================== F7: reuso e concentracao ============
# (A) quantos artigos citam cada estrutura; (B) curva de concentracao por proteina (UniProt)
reuso <- dfe %>% group_by(codigo_pdb) %>% summarise(n_art = n_distinct(pmcid))
dist_reuso <- reuso %>% count(n_art) %>% mutate(frac = n / sum(n))
f7a <- ggplot(dist_reuso, aes(n_art, n)) +
  geom_col(width = 0.75, fill = "#257de0") +
  geom_text(aes(label = num(n)), vjust = -0.4, size = 2.7) +
  scale_y_continuous(trans = "log10", expand = expansion(c(0, 0.15)), labels = label_number(big.mark = ".", decimal.mark = ",")) +
  scale_x_continuous(breaks = 1:30) +
  labs(tag = "A", x = "Nº de artigos distintos que citam a estrutura", y = "Nº de estruturas (escala log)",
       subtitle = sprintf("%s%% das estruturas são citadas por um único artigo",
                          dec(100 * dist_reuso$frac[dist_reuso$n_art == 1]))) + tema()
uni <- dfe %>% distinct(pmcid, revista_r, codigo_pdb) %>%
  inner_join(entidades %>% filter(!is.na(uniprot), uniprot != "") %>% separate_rows(uniprot, sep = ";") %>%
               distinct(codigo_pdb, uniprot), by = "codigo_pdb", relationship = "many-to-many") %>%
  distinct(revista_r, pmcid, uniprot)
conc <- uni %>% count(revista_r, uniprot, name = "n") %>% group_by(revista_r) %>%
  arrange(desc(n), .by_group = TRUE) %>%
  mutate(frac_prot = row_number() / n(), frac_cit = cumsum(n) / sum(n)) %>% ungroup()
top10 <- conc %>% group_by(revista_r) %>% summarise(v = frac_cit[which.min(abs(frac_prot - 0.10))])
f7b <- ggplot(conc, aes(frac_prot, frac_cit, color = revista_r)) +
  geom_abline(linetype = "dashed", color = "#888888", linewidth = 0.4) +
  geom_step(linewidth = 0.9, direction = "hv") +
  geom_point(data = top10, aes(0.10, v), size = 2.4) +
  geom_text(data = top10, aes(0.10, v, label = sprintf("10%% das proteínas → %s%% das citações", dec(100 * v, 0))),
            hjust = -0.08, vjust = ifelse(as.integer(top10$revista_r) == 1, 2.6, -1.6), size = 2.7, show.legend = FALSE) +
  scale_x_continuous(labels = label_percent()) + scale_y_continuous(labels = label_percent()) +
  scale_color_manual(values = cores_rev, name = NULL) +
  coord_equal() +
  labs(tag = "B", x = "Fração acumulada das proteínas (UniProt), da mais à menos citada",
       y = "Fração acumulada das citações artigo–proteína",
       subtitle = "Curva de concentração; diagonal = citações uniformes") + tema()
f7 <- (f7a | f7b) + plot_layout(widths = c(1, 1.1)) +
  plot_annotation(title = "Fig. 7 — Reuso das estruturas e concentração da atenção em poucas proteínas",
                  caption = cap("UniProt via entidades proteicas de cada entrada; estruturas sem proteína (RNA/DNA) e anticorpos sem UniProt não entram em (B).", fonte),
                  theme = tema()) & theme(legend.position = "top")
salva(f7, "fig7_reuso_concentracao", 10.5, 5.4)

# ============================ F8: proteinas mais citadas (por artigo) ======
# nome e organismo pela entidade NAO quimerica (1 UniProt so): senao a T4L e o BRIL,
# parceiros de fusao usados para cristalizar GPCRs, herdam o nome/organismo do receptor
nome_prot <- entidades %>% filter(!is.na(uniprot), uniprot != "") %>%
  mutate(quimera = str_detect(uniprot, ";")) %>% separate_rows(uniprot, sep = ";") %>%
  group_by(uniprot) %>% filter(!quimera | all(quimera)) %>%
  summarise(mol = names(sort(table(molecula), decreasing = TRUE))[1],
            org = names(sort(table(organismo), decreasing = TRUE))[1]) %>%
  # BRIL so aparece fundido a receptor (nao ha entidade nao quimerica para pegar o nome)
  mutate(mol = ifelse(uniprot == "P0ABE7", "Cytochrome b562 (BRIL)", mol),
         org = ifelse(uniprot == "P0ABE7", "Escherichia coli", org))
top_prot <- uni %>% count(uniprot, revista_r, name = "n_art") %>%
  group_by(uniprot) %>% mutate(tot = sum(n_art)) %>% ungroup()
top15 <- top_prot %>% distinct(uniprot, tot) %>% arrange(desc(tot), uniprot) %>% slice_head(n = 15) %>% pull(uniprot)
top_prot <- top_prot %>% filter(uniprot %in% top15) %>%
  left_join(nome_prot, by = "uniprot") %>%
  mutate(rot = sprintf("%s — %s (%s)", str_trunc(str_to_sentence(mol), 34), str_trunc(org, 22), uniprot),
         rot = fct_reorder(rot, tot + rank(uniprot) * 1e-6))
f8 <- ggplot(top_prot, aes(n_art, rot, fill = revista_r)) +
  geom_col(width = 0.7, color = "white", linewidth = 0.4) +
  scale_fill_manual(values = cores_rev, name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.05)), breaks = function(l) unique(floor(pretty(l)))) +
  labs(title = "Fig. 8 — As 15 proteínas citadas pelo maior número de artigos",
       subtitle = "Barras empilhadas: artigos distintos que citam ≥ 1 estrutura da proteína (identificada pelo UniProt), por revista.\nLisozima T4 e citocromo b562 (BRIL) entram também como parceiros de fusão usados para cristalizar receptores (GPCRs).",
       x = "Nº de artigos distintos", y = NULL, caption = cap(fonte)) +
  tema() + theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(color = "#ececec"),
                 axis.text.y = element_text(size = 8))
salva(f8, "fig8_top_proteinas", 9.5, 6)

# ======================== F9: perfil tematico (classificacao + organismo) ===
perfil <- function(col, k = 12) {
  d <- dfe %>% distinct(revista_r, codigo_pdb, .keep_all = TRUE) %>%
    mutate(v = str_to_sentence(str_trim(str_split_i(.data[[col]], ",", 1))),
           # organismo: junta cepas (E. coli K-12 = E. coli); virus mantem o nome inteiro
           v = if (col == "organismo") ifelse(str_detect(v, "virus|phage") | !str_detect(v, " "), v, word(v, 1, 2)) else v) %>%
    filter(!is.na(v), v != "") %>% count(revista_r, v) %>%
    group_by(revista_r) %>% mutate(frac = n / sum(n)) %>% ungroup()
  topv <- d %>% group_by(v) %>% summarise(m = mean(frac)) %>% slice_max(m, n = k, with_ties = FALSE) %>% pull(v)
  d %>% filter(v %in% topv) %>% complete(revista_r, v, fill = list(n = 0, frac = 0)) %>%
    mutate(v = fct_reorder(v, frac, .fun = max))
}
dumb <- function(d, tag, xl) {
  ggplot(d, aes(frac, v)) +
    geom_line(aes(group = v), color = "#cccccc", linewidth = 1.6) +
    geom_point(aes(color = revista_r), size = 2.8) +
    scale_x_continuous(labels = label_percent(), limits = c(0, NA), expand = expansion(c(0.01, 0.06))) +
    scale_color_manual(values = cores_rev, name = NULL) +
    labs(tag = tag, x = xl, y = NULL) +
    tema() + theme(panel.grid.major.y = element_line(color = "#f2f2f2"), axis.text.y = element_text(size = 8))
}
f9 <- (dumb(perfil("classificacao"), "A", "% das estruturas (classificação RCSB)") |
       dumb(perfil("organismo"), "B", "% das estruturas (organismo de origem)")) +
  plot_layout(guides = "collect") +
  plot_annotation(title = "Fig. 9 — Perfil temático das estruturas citadas: o que cada comunidade estuda",
                  subtitle = "As 12 categorias mais frequentes em cada atributo; cada ponto é a fração dentro da revista (somas < 100% pelas categorias fora do top 12).",
                  caption = cap("Organismo = primeiro organismo listado no cabeçalho da entrada.", fonte), theme = tema()) &
  theme(legend.position = "top")
salva(f9, "fig9_perfil_tematico", 11, 5.6)

# ================================================ tabela-resumo ============
resumo <- df %>% group_by(revista) %>%
  summarise(artigos = n_distinct(pmcid), citacoes = n(), codigos_distintos = n_distinct(codigo_pdb),
            validas_rcsb = n_distinct(codigo_pdb[encontrada]),
            pct_propria = mean(propria[encontrada]),
            idade_mediana_reaprov = median(idade[encontrada & !propria], na.rm = TRUE),
            pct_raiox = mean(metodo_s[encontrada] == "Difração de raios X", na.rm = TRUE),
            pct_crioem = mean(metodo_s[encontrada] == "Criomicroscopia eletrônica", na.rm = TRUE),
            res_mediana_raiox = median(resolucao[metodo_s %in% "Difração de raios X"], na.rm = TRUE),
            ano_pub_min = min(ano_pub), ano_pub_max = max(ano_pub))
write_csv(resumo, file.path(dir_fig, "tabela_resumo.csv"))
print(resumo, width = Inf)

# ============================================ figuras da apresentacao =======
# graficos simplificados para os slides (apresentacao_1000/figs/), no tamanho da area util
# do slide 16:9; le os csv de novo para nao herdar as colunas transformadas acima
local({
  dir_fig <- "apresentacao_1000/figs"
  dir.create(dir_fig, showWarnings = FALSE, recursive = TRUE)

  artigos    <- read.csv("dados/artigos_selecionados.csv")
  mencoes    <- read.csv("saida/mencoes_pdb.csv")
  estruturas <- read.csv("saida/estruturas.csv")
  entidades  <- read.csv("saida/entidades.csv", colClasses = "character")

  # cores da apresentacao
  tinta  <- "#1d2b36"
  cinza  <- "#8a96a3"
  teal   <- "#0b6e79"
  coral  <- "#e07a5f"
  ambar  <- "#e9b44c"
  claro  <- "#c9d3db"
  cores_rev <- c("IUCrJ" = teal, "PLoS Comput. Biol." = coral)

  # fonte dos slides (Source Sans Pro, licenca OFL, em fontes/) para os graficos combinarem com o LaTeX
  ff <- "fontes"
  fonte <- if (file.exists(file.path(ff, "SourceSansPro-Regular.otf"))) {
    systemfonts::register_font("Source Sans", plain = file.path(ff, "SourceSansPro-Regular.otf"),
                               bold = file.path(ff, "SourceSansPro-Semibold.otf"),
                               italic = file.path(ff, "SourceSansPro-RegularIt.otf"),
                               bolditalic = file.path(ff, "SourceSansPro-SemiboldIt.otf"))
    "Source Sans"
  } else "Noto Sans"
  eixo <- "#5b6875"    # texto de eixo
  base <- "#9aa5b1"    # linha de base

  tema <- function() {
    theme_minimal(base_size = 19, base_family = fonte) +
      theme(text = element_text(color = tinta),
            axis.text = element_text(color = eixo, size = rel(0.82)),
            axis.title = element_text(color = cinza, size = rel(0.74)),
            axis.title.x = element_text(margin = margin(t = 8), hjust = 0),
            axis.ticks = element_blank(),
            panel.grid = element_blank(),
            legend.position = "top", legend.justification = "left", legend.location = "plot",
            legend.title = element_blank(), legend.text = element_text(size = rel(0.8), color = eixo,
                                                                       margin = margin(r = 14, l = 4)),
            legend.key.size = unit(0.75, "lines"), legend.margin = margin(0, 0, 6, 0),
            plot.margin = margin(6, 18, 6, 6))
  }
  # rotulos de valor e textos dentro do grafico
  rotulo <- function(..., size = 5.4) geom_text(..., family = fonte, color = tinta, size = size, fontface = "bold")
  salva <- function(p, nome, w, h) {
    ggsave(file.path(dir_fig, paste0(nome, ".png")), p, width = w, height = h, dpi = 300,
           device = ragg::agg_png, bg = "white")
    message("ok: ", nome)
  }
  br <- function(x) format(x, big.mark = ".", decimal.mark = ",", trim = TRUE)

  # ---------------------------------------------------------------- dados ---
  validas <- estruturas %>% filter(!is.na(metodo), metodo != "")
  cit <- mencoes %>%
    inner_join(artigos %>% select(pmcid, revista), by = "pmcid") %>%
    filter(codigo_pdb %in% validas$codigo_pdb) %>%
    mutate(revista = recode(revista, "PLoS Comput Biol" = "PLoS Comput. Biol."))

  uni <- entidades %>% filter(!is.na(uniprot), uniprot != "") %>%
    separate_rows(uniprot, sep = ";") %>% distinct(codigo_pdb, uniprot)
  cit_prot <- cit %>% distinct(pmcid, revista, codigo_pdb) %>%
    inner_join(uni, by = "codigo_pdb", relationship = "many-to-many")

  prot <- cit_prot %>% group_by(uniprot) %>%
    summarise(artigos = n_distinct(pmcid), entradas = n_distinct(codigo_pdb))

  nomes <- c(P00720 = "Lisozima do fago T4", P00698 = "Lisozima da clara de ovo",
             P0ABE7 = "Citocromo b562 (BRIL)", P61769 = "β2-microglobulina",
             P04637 = "p53", P0DTC2 = "Spike (SARS-CoV-2)",
             P29274 = "Receptor de adenosina A2A", P0CG48 = "Ubiquitina",
             P01112 = "HRas", P0DTD1 = "Poliproteína 1ab (SARS-CoV-2)",
             P00918 = "Anidrase carbônica II", P04439 = "HLA-A (MHC classe I)",
             P01857 = "IgG1 (região constante)", P01848 = "Receptor de célula T (cadeia α)",
             P00533 = "EGFR", P0DP23 = "Calmodulina", A0A0S2GKZ1 = "AA9 (fungo)",
             P25006 = "Nitrito redutase", P06873 = "Proteinase K", P02883 = "Taumatina")

  # --------------------------------------- 1. proteinas citadas em mais artigos ---
  top <- prot %>% filter(artigos >= 15) %>% pull(uniprot)
  d1 <- cit_prot %>% filter(uniprot %in% top) %>%
    distinct(uniprot, revista, pmcid) %>% count(uniprot, revista) %>%
    group_by(uniprot) %>% mutate(tot = sum(n)) %>% ungroup() %>%
    mutate(nome = fct_reorder(nomes[uniprot], tot),
           revista = factor(revista, levels = rev(names(cores_rev))))
  p1 <- ggplot(d1, aes(n, nome, fill = revista)) +
    geom_col(width = 0.62, color = "white", linewidth = 0.5) +
    geom_vline(xintercept = 0, color = base, linewidth = 0.6) +
    rotulo(data = distinct(d1, nome, tot), aes(tot, nome, label = tot), inherit.aes = FALSE, hjust = -0.35) +
    scale_fill_manual(values = cores_rev, breaks = names(cores_rev)) +
    scale_x_continuous(expand = expansion(c(0, 0.07))) +
    labs(x = NULL, y = NULL) +
    tema() + theme(axis.text.x = element_blank())
  salva(p1, "g1_proteinas_mais_citadas", 8.4, 4.1)

  # --------------------------------------- 3. quantos artigos citam cada proteina ---
  d3 <- prot %>%
    mutate(faixa = cut(artigos, c(0, 1, 2, 4, 9, Inf),
                       labels = c("1 artigo", "2", "3 a 4", "5 a 9", "10 ou mais"))) %>%
    count(faixa) %>% mutate(p = n / sum(n), destaque = faixa == "1 artigo")
  p3 <- ggplot(d3, aes(faixa, n)) +
    geom_col(aes(fill = destaque), width = 0.62) +
    geom_hline(yintercept = 0, color = base, linewidth = 0.6) +
    rotulo(aes(label = percent(p, 1)), vjust = -1.55) +
    geom_text(aes(label = br(n)), vjust = -0.45, size = 4.3, color = cinza, family = fonte) +
    scale_fill_manual(values = c(`TRUE` = teal, `FALSE` = claro), guide = "none") +
    scale_y_continuous(expand = expansion(c(0, 0.3))) +
    labs(x = "Número de artigos que citam a proteína", y = NULL) +
    tema() + theme(axis.text.y = element_blank())
  salva(p3, "g3_cauda_longa", 5.4, 4.0)

  # ------------------------------------------------ 4. organismo de origem ---
  pt_org <- c("Homo sapiens" = "Humano", "Mus musculus" = "Camundongo",
              "Escherichia coli" = "E. coli", "Severe acute respiratory syndrome coronavirus 2" = "SARS-CoV-2",
              "Bos taurus" = "Boi", "Gallus gallus" = "Galinha", "Saccharomyces cerevisiae" = "Levedura",
              "Human immunodeficiency virus 1" = "HIV-1", "Rattus norvegicus" = "Rato",
              "Oryctolagus cuniculus" = "Coelho", "Sus scrofa" = "Porco",
              "Mycobacterium tuberculosis" = "M. tuberculosis")
  d4 <- validas %>%
    mutate(o = str_trim(str_split_i(organismo, ",", 1)),
           o = ifelse(str_detect(o, "virus|phage") | !str_detect(o, " "), o, word(o, 1, 2))) %>%
    filter(!is.na(o), o != "", o != "synthetic construct") %>%
    count(o) %>% mutate(p = n / sum(n)) %>% slice_max(n, n = 10) %>%
    mutate(nome = fct_reorder(ifelse(o %in% names(pt_org), pt_org[o], o), n),
           virus = str_detect(o, "virus"))
  p4 <- ggplot(d4, aes(p, nome, fill = virus)) +
    geom_col(width = 0.62) +
    geom_vline(xintercept = 0, color = base, linewidth = 0.6) +
    rotulo(aes(label = percent(p, 0.1, decimal.mark = ",")), hjust = -0.2) +
    scale_fill_manual(values = c(`FALSE` = teal, `TRUE` = coral), labels = c("Célula / organismo", "Vírus")) +
    scale_x_continuous(expand = expansion(c(0, 0.18))) +
    labs(x = NULL, y = NULL) +
    tema() + theme(axis.text.x = element_blank())
  salva(p4, "g4_organismos", 7.6, 4.0)

  # ------------------------------------- 5. metodo experimental por periodo ---
  d5 <- validas %>%
    mutate(ano = as.integer(substr(data_deposito, 1, 4)),
           periodo = cut(ano, c(-Inf, 2000, 2005, 2010, 2015, 2020, Inf),
                         labels = c("Até 2000", "2001–05", "2006–10", "2011–15", "2016–20", "2021–26")),
           metodo = case_when(str_detect(metodo, "X-RAY") ~ "Raio X",
                              str_detect(metodo, "ELECTRON MICROSCOPY") ~ "Crio-ME",
                              str_detect(metodo, "NMR") ~ "RMN", TRUE ~ "Outros"),
           metodo = factor(metodo, levels = c("Outros", "RMN", "Crio-ME", "Raio X"))) %>%
    filter(!is.na(periodo)) %>% count(periodo, metodo) %>%
    group_by(periodo) %>% mutate(p = n / sum(n), tot = sum(n)) %>% ungroup()
  p5 <- ggplot(d5, aes(p, fct_rev(periodo), fill = metodo)) +
    geom_col(width = 0.62, color = "white", linewidth = 0.8) +
    rotulo(data = filter(d5, metodo == "Crio-ME"),
           aes(x = 1.02, y = fct_rev(periodo), label = percent(p, 1)), inherit.aes = FALSE, hjust = 0) +
    annotate("text", x = 1.02, y = 6.75, label = "Crio-ME", hjust = 0, size = 4.3, color = coral,
             family = fonte, fontface = "bold") +
    scale_fill_manual(values = c("Raio X" = teal, "Crio-ME" = coral, "RMN" = ambar, "Outros" = claro),
                      breaks = c("Raio X", "Crio-ME", "RMN", "Outros")) +
    scale_x_continuous(labels = label_percent(), breaks = c(0, .25, .5, .75, 1), limits = c(0, 1.12),
                       expand = expansion(c(0, 0))) +
    coord_cartesian(clip = "off") +
    labs(x = "Ano de depósito da estrutura no PDB (fração das estruturas citadas)", y = NULL) +
    tema()
  salva(p5, "g5_metodos_por_periodo", 8.2, 3.7)

  # ------------------------------------- 6. top proteinas de cada revista ---
  d6 <- cit_prot %>% distinct(revista, pmcid, uniprot) %>% count(revista, uniprot) %>%
    group_by(revista) %>% slice_max(n, n = 10, with_ties = FALSE) %>% ungroup() %>%
    mutate(nome = ifelse(uniprot %in% names(nomes), nomes[uniprot], uniprot))
  for (rv in names(cores_rev)) {
    d <- d6 %>% filter(revista == rv) %>% mutate(nome = fct_reorder(nome, n))
    p6 <- ggplot(d, aes(n, nome)) +
      geom_col(width = 0.62, fill = cores_rev[[rv]]) +
      geom_vline(xintercept = 0, color = base, linewidth = 0.6) +
      rotulo(aes(label = n), hjust = -0.3, size = 5) +
      scale_x_continuous(limits = c(0, 48), expand = expansion(c(0, 0))) +
      coord_cartesian(clip = "off") +
      labs(x = NULL, y = NULL) +
      tema() + theme(axis.text.x = element_blank(), plot.margin = margin(6, 26, 6, 6))
    salva(p6, paste0("g6_top_", ifelse(rv == "IUCrJ", "iucrj", "plos")), 4.7, 3.9)
  }

  # ----------------------------- 7. SARS-CoV-2 por ano de publicacao (linha) ---
  sars <- estruturas$codigo_pdb[str_detect(coalesce(estruturas$organismo, ""), "coronavirus 2")]
  d7 <- artigos %>%
    mutate(ano = as.integer(substr(data_publicacao, 1, 4)),
           sars = pmcid %in% mencoes$pmcid[mencoes$codigo_pdb %in% sars]) %>%
    filter(ano >= 2014) %>% group_by(ano) %>% summarise(n = sum(sars))
  p7 <- ggplot(d7, aes(ano, n)) +
    # pandemia ate 2022 (a OMS encerrou a emergencia em maio de 2023); pos-pandemia de 2023 em diante
    annotate("rect", xmin = 2019.5, xmax = 2022.5, ymin = -Inf, ymax = Inf, fill = coral, alpha = 0.09) +
    annotate("rect", xmin = 2022.5, xmax = 2026.5, ymin = -Inf, ymax = Inf, fill = claro, alpha = 0.25) +
    annotate("text", x = 2021, y = 9.6, label = "PANDEMIA", color = coral, size = 4.3,
             family = fonte, fontface = "bold") +
    annotate("text", x = 2024.5, y = 9.6, label = "PÓS-PANDEMIA", color = cinza, size = 4.3,
             family = fonte, fontface = "bold") +
    geom_hline(yintercept = 0, color = base, linewidth = 0.6) +
    geom_area(fill = coral, alpha = 0.16) +
    geom_line(color = coral, linewidth = 1.3) +
    geom_point(data = filter(d7, n > 0), color = coral, fill = "white", shape = 21, size = 3.6, stroke = 1.6) +
    rotulo(data = filter(d7, n > 0), aes(label = n), vjust = -1.2) +
    scale_x_continuous(breaks = 2014:2026, expand = expansion(c(0.035, 0.01))) +
    scale_y_continuous(limits = c(0, 10.3), expand = expansion(c(0, 0))) +
    labs(x = "Ano de publicação do artigo", y = NULL) +
    tema() + theme(axis.text.y = element_blank())
  salva(p7, "g7_sars_cov_2_por_ano", 8.2, 3.6)

  # ------------------------------ 8. idade da estrutura reaproveitada ---
  d8 <- cit %>%
    inner_join(artigos %>% select(pmcid, doi, data_publicacao), by = "pmcid") %>%
    inner_join(validas %>% select(codigo_pdb, doi_estrutura, data_deposito), by = "codigo_pdb") %>%
    filter(is.na(doi_estrutura) | tolower(doi_estrutura) != tolower(doi)) %>%   # so as reaproveitadas
    mutate(idade = as.numeric(as.Date(data_publicacao) - as.Date(data_deposito)) / 365.25,
           faixa = cut(idade, c(-Inf, 2, 5, 10, 20, Inf),
                       labels = c("Até 2 anos", "3 a 5 anos", "6 a 10 anos", "11 a 20 anos", "Mais de 20"))) %>%
    filter(!is.na(faixa)) %>% count(revista, faixa) %>%
    group_by(revista) %>% mutate(p = n / sum(n)) %>% ungroup()
  p8 <- ggplot(d8, aes(faixa, p, fill = revista)) +
    geom_col(position = position_dodge(width = 0.72), width = 0.66) +
    geom_hline(yintercept = 0, color = base, linewidth = 0.6) +
    rotulo(aes(label = percent(p, 1)), position = position_dodge(width = 0.72), vjust = -0.45, size = 4.8) +
    scale_fill_manual(values = cores_rev) +
    scale_y_continuous(expand = expansion(c(0, 0.15))) +
    labs(x = "Idade da estrutura quando foi citada", y = NULL) +
    tema() + theme(axis.text.y = element_blank())
  salva(p8, "g8_idade_estruturas", 8.2, 4.3)
})
