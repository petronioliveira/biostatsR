# =====================================================================
# Preparo dos dados para o capítulo de RLB (desfecho: PIG, INTERGROWTH-21st)
# Uso: source("preparo_dados.R") cria o objeto `dadosRLB`.
# Caminho do arquivo: relativo ao diretório de execução do Quarto.
# =====================================================================
library(dplyr)
library(gigs)

# 1. Fonte dos dados ---------------------------------------------------
dados <- rio::import("dados/dadosMater.xlsx")

# 2. Seleção e transformação -------------------------------------------
dadosRLB <- dados |>
  dplyr::select(id, idade_mae, altura, peso, ganho_peso, anos_est,
                estado_civil, renda, prenatal, fumo, droga, para, ig,
                tipo_parto, itu, diabetes, hipertensao, inf_cong,
                sexo, peso_rn) |>
  dplyr::mutate(

    # ---- Insumos do INTERGROWTH-21st ------------------------------------
    ig_dias = ig * 7,                                  # ig em semanas completas (+0 dias)
    sexo_ig = dplyr::if_else(sexo == 1, "M", "F"),     # 1 = masculino
    peso_kg = peso_rn / 1000,                          # gigs usa kg

    # ---- Escore Z e percentil do peso para IG e sexo --------------------
    # Cobertura do padrão: 168 a 300 dias (24+0 a 42+6 semanas); fora = NA
    z_peso = gigs::value2zscore(y = peso_kg, x = ig_dias, sex = sexo_ig,
                                family = "ig_nbs", acronym = "wfga"),
    p_peso = 100 * gigs::value2centile(y = peso_kg, x = ig_dias, sex = sexo_ig,
                                       family = "ig_nbs", acronym = "wfga"),

    # ---- Desfecho: PIG (< p10) ------------------------------------------
    pig = factor(dplyr::if_else(p_peso < 10, 1, 0),
                 levels = c(0, 1), labels = c("Não", "Sim")),
    baixo_peso = factor(dplyr::if_else(peso_rn < 2500, 1, 0),
                        levels = c(0, 1), labels = c("Não", "Sim")),

    # ---- Fatores de risco (referência = categoria de menor risco) -------
    fumo_cat      = factor(dplyr::if_else(fumo == 1, "Sim", "Não"),
                           levels = c("Não", "Sim")),
    droga_cat     = factor(dplyr::if_else(droga == 1, "Sim", "Não"),
                           levels = c("Não", "Sim")),
    prenatal_cat  = factor(dplyr::if_else(prenatal == 2, "Insuficiente", "Adequado"),
                           levels = c("Adequado", "Insuficiente")),
    renda_cat     = factor(dplyr::if_else(renda < 3, "<3 SM", ">=3 SM"),
                           levels = c(">=3 SM", "<3 SM")),
    eCivil_cat    = factor(dplyr::if_else(estado_civil == 1, "Mãe solo", "Companheiro"),
                           levels = c("Companheiro", "Mãe solo")),
    escolaridade  = factor(dplyr::if_else(anos_est < 4, "<4 anos", ">=4 anos"),
                           levels = c(">=4 anos", "<4 anos")),
    idade_cat     = factor(dplyr::if_else(idade_mae < 20, "<20 anos", ">=20 anos"),
                           levels = c(">=20 anos", "<20 anos")),
    estatura_cat  = factor(dplyr::if_else(altura < 1.50, "<150 cm", ">=150 cm"),
                           levels = c(">=150 cm", "<150 cm")),
    ganhoPeso_cat = factor(dplyr::if_else(ganho_peso < 10, "<10 kg", ">=10 kg"),
                           levels = c(">=10 kg", "<10 kg")),
    paridade      = factor(dplyr::if_else(para == 0, "Primípara", "Multípara"),
                           levels = c("Multípara", "Primípara")),
    itu_cat       = factor(dplyr::if_else(itu == 1, "sim", "não"),
                           levels = c("não", "sim")),
    diabetes_cat  = factor(dplyr::if_else(diabetes == 1, "sim", "não"),
                           levels = c("não", "sim")),
    hipert_cat    = factor(dplyr::if_else(hipertensao == 1, "sim", "não"),
                           levels = c("não", "sim")),
    infcong_cat   = factor(dplyr::if_else(inf_cong == 1, "sim", "não"),
                           levels = c("não", "sim")),

    # ---- IMC pré-gestacional --------------------------------------------
    imc = peso / altura^2,
    imc_cat = dplyr::case_when(
      imc < 18.5 ~ "inadequado",
      imc < 25   ~ "adequado",
      imc < 30   ~ "sobrepeso",
      TRUE       ~ "obesidade"),
    # SEM ordered = TRUE: ordenado vira contraste polinomial no glm
    imc_cat = factor(imc_cat,
                     levels = c("adequado", "inadequado", "sobrepeso", "obesidade")),

    # Apenas descritivo (a IG já está "dentro" do escore Z)
    ig_cat = factor(dplyr::case_when(
      ig < 37  ~ "pré-termo",
      ig < 42  ~ "termo",
      TRUE     ~ "pós-termo"),
      levels = c("termo", "pré-termo", "pós-termo"))
  )
