# Pacotes
pacotes <- c("readxl", "sandwich", "lmtest")
faltam <- setdiff(pacotes, rownames(installed.packages()))
if (length(faltam) > 0) {
  install.packages(faltam, repos = "https://cloud.r-project.org")
}

library(readxl)
library(sandwich)
dir.create("resultados", showWarnings = FALSE)
salvar <- function(tabela, nome) {
  write.csv2(tabela, file.path("resultados", paste0(nome, ".csv")),
             row.names = FALSE, fileEncoding = "UTF-8")
}

# Importação dos dados
base <- read_excel('C:/Users/pecam/OneDrive/Documentos/base_econo.xlsx', skip = 3, na = c("", "-"),
                   col_types = "text", .name_repair = "minimal")
names(base) <- trimws(sub("[\r\n].*", "", names(base)))
colunas <- c("Nome", "Setor NAICS", "Valor Mercado", "Patrim Liq", "Div Tt Bruta",
             "Ativo Tot", "Imobil", "EBIT")
stopifnot(all(colunas %in% names(base)), !anyDuplicated(names(base)))
base <- as.data.frame(base[colunas])
names(base) <- c("empresa", "setor", "VM", "PL", "divida", "ativo", "imob", "EBIT")
stopifnot(!anyNA(base$empresa), !anyDuplicated(base$empresa), !anyNA(base$setor))
for (campo in names(base)[3:8]) {
  valores <- as.numeric(base[[campo]])
  stopifnot(all(is.finite(valores) | is.na(base[[campo]])))
  base[[campo]] <- valores
}

# Seleção da amostra
excluir <- c("Bancos", "Seguradora", "Seguradora e corretora de seguros",
             "Corretora de seguros", "Corretora de títulos e commodities",
             "Outras atividades relacionadas a investimentos financeiros",
             "Bolsa de valores e commodities",
             "Instituição de intermediação de crédito e atividades relacionadas",
             "Atividades relacionadas à intermediação de crédito",
             "Administração de empresas e empreendimentos", "Serviços de locação e leasing")
elegiveis <- subset(base, !tolower(trimws(setor)) %in% tolower(excluir))
com_dados <- subset(elegiveis, complete.cases(elegiveis) & VM > 0 & ativo > 0)
amostra <- subset(com_dados, PL > 0)
funil <- data.frame(etapa = c("Base inicial", "Setor elegível", "Dados completos e VM e ativo positivos",
                              "Amostra com PL positivo"),
                    empresas = c(nrow(base), nrow(elegiveis), nrow(com_dados), nrow(amostra)))
funil$excluidas <- c(NA, -diff(funil$empresas))
salvar(funil, "amostra")

# Grupos setoriais
limpa_txt <- function(texto) {
  x <- tolower(trimws(texto))
  x <- chartr("áàâãäéèêëíìîïóòôõöúùûüçñÁÀÂÃÄÉÈÊËÍÌÎÏÓÒÔÕÖÚÙÛÜÇÑ",
              "aaaaaeeeeiiiiooooouuuucnaaaaaeeeeiiiiooooouuuucn", x)
  x
}

minimo_por_grupo <- 12
grupos <- list(
  "Utilities (energia, água e gás)" = c(
    "geracao, transmissao e distribuicao de energia eletrica",
    "empresa de eletricidade, gas e agua", "agua, esgoto e outros sistemas",
    "distribuicao de gas natural"),
  "Construção e imobiliário" = c(
    "construcao de edificios residenciais", "construcao",
    "outras construcoes pesadas e de engenharia civil", "locadora de imoveis",
    "atividades relacionadas a imoveis", "servicos de engenharia e arquitetura"),
  "Agro e alimentos" = c(
    "agricultura", "atividades auxiliares a agricultura", "abatedouros",
    "outras industrias de alimentos", "moinho de graos", "industria de bebidas",
    "industria de fertilizantes e pesticidas"),
  "Commodities e insumos básicos" = c(
    "mineracao de metais",
    "mineracao, exploracao de pedreiras e extracao de petroleo e gas",
    "extracao de petroleo e gas",
    "comercio atacadista de petroleo e produtos de petroleo",
    "industria de produtos de petroleo e carvao",
    "transformacao de aco em produtos de aco", "fundicao",
    "industria de papel, celulose e papelao", "industria de produtos de papel e papelao",
    "industria quimica", "industria de produtos de plastico",
    "industria de outros produtos de minerais nao metalicos",
    "industria de produtos de ceramica e refratarios",
    "industria de produtos de madeira compensada e afins"),
  "Indústria de transformação e de consumo" = c(
    "industria de motores, turbinas e transmissores de energia",
    "industria de maquinas agricolas, de construcao e mineracao",
    "industria de outros tipos de maquinas", "industria de maquinas industriais",
    "industria de equipamentos aeroespacias", "industria de equipamentos aeroespaciais",
    "industria de outros equipamentos de transporte", "industria de autopecas",
    "industria de carrocerias e trailers", "estaleiros",
    "industria de equipamentos de comunicacao", "industria de computadores e perifericos",
    "industria de equipamentos de refrigeracao", "industria de eletrodomesticos",
    "industria de moveis e afins", "industria de ferragens",
    "industria de ferramentas de metal nao motorizadas e cutelaria",
    "industria de estruturas metalicas", "outras industrias de produtos de metal",
    "forjarias e estamparias", "impressao e atividades auxiliares",
    "outras industrias", "outras outras industrias",
    "industria de calcados", "tecelagens", "industria de roupas de tecido",
    "industria de artigos de limpeza"),
  "Varejo e comércio" = c(
    "loja de utensilios eletronicos", "loja de departamentos", "loja de roupas",
    "vendas por correio ou meio eletronico", "comercio eletronico e corretores",
    "loja de artigos para saude e cuidados pessoais",
    "loja de artigos esportivos e instrumentos musicais",
    "loja de mercadorias variadas", "outras lojas de mercadorias variadas",
    "loja de joias, malas e artigos de couro", "loja de comida e bebida",
    "comercio atacadista de maquinas, equipamentos e acessorios",
    "comercio atacadista de bens nao duraveis variados",
    "comercio atacadista de bens duraveis", "comercio atacadista de remedios",
    "concessionarias de outros veiculos motorizados"),
  "Saúde e educação" = c(
    "laboratorio de exames medicos", "hospital", "servicos ambulatoriais de saude",
    "outros servicos ambulatoriais de saude", "consultorio odontologico",
    "industria de remedios", "industria de equipamentos e materiais para uso medico",
    "pesquisa cientifica", "escola de ensino superior", "outros tipos de escolas",
    "servicos de apoio a educacao", "educacao"),
  "Transporte e logística" = c(
    "transporte aereo regular", "transporte rodoviario", "transporte ferroviario",
    "transporte fluvial", "transporte turistico", "atividades auxiliares ao transporte",
    "atividades auxiliares ao transporte rodoviario", "locadora de automoveis",
    "locacao de equipamentos para industria e comercio"),
  "Tecnologia, telecom e serviços" = c(
    "telecomunicacoes", "operadoras de telecomunicacoes a cabo", "editoras de software",
    "servicos de processamento de dados, hospedagem e outros servicos relacionados",
    "outros servicos de informacao", "servicos de apoio a empresas",
    "outros servicos de apoio", "consultoria administrativa, cientifica e tecnica",
    "hotel, motel ou similar", "restaurantes e outros lugares para comer",
    "outras industrias da recreacao"))

chaves <- unlist(grupos, use.names = FALSE)
stopifnot(!any(duplicated(chaves)))
mapa_grupos <- setNames(rep(names(grupos), times = lengths(grupos)), chaves)

amostra$setor_n <- limpa_txt(amostra$setor)
amostra$grupo   <- unname(mapa_grupos[amostra$setor_n])

sem_grupo <- unique(amostra$setor[is.na(amostra$grupo)])
if (length(sem_grupo) > 0) {
  stop("Setores sem grupo (adicione-os à lista `grupos`): ",
       paste(sem_grupo, collapse = " | "))
}

tamanho_grupos <- table(amostra$grupo)
pequenos <- names(tamanho_grupos)[tamanho_grupos < minimo_por_grupo]
if (length(pequenos) > 0) {
  message("Grupos com menos de ", minimo_por_grupo,
          " empresas agrupados em 'Outros': ", paste(pequenos, collapse = "; "))
  amostra$grupo[amostra$grupo %in% pequenos] <- "Outros"
}

ref <- names(which.max(table(amostra$grupo)))
amostra$grupo <- relevel(factor(amostra$grupo), ref = ref)
cat("\n--- Empresas por grupo (referência:", ref, ") ---\n")
print(table(amostra$grupo))

tabela_grupos <- as.data.frame(table(grupo = amostra$grupo, setor = amostra$setor))
salvar(tabela_grupos, "apendice_mapa_setores")

# Estatísticas descritivas
amostra <- transform(amostra, MB = VM / PL, ln_MB = log(VM / PL), DA = divida / ativo,
                     ln_AT = log(ativo), RO = EBIT / ativo, TAN = imob / ativo)
variaveis <- amostra[c("MB", "ln_MB", "DA", "ln_AT", "RO", "TAN")]
descrever <- function(x) {
  c(media = mean(x), mediana = median(x), desvio = sd(x),
    minimo = min(x), maximo = max(x),
    P25 = quantile(x, 0.25, names = FALSE), P75 = quantile(x, 0.75, names = FALSE))
}
descritivas <- t(sapply(variaveis, descrever))
salvar(data.frame(variavel = names(variaveis), descritivas), "descritivas")
contagem <- as.data.frame(table(amostra$grupo))
names(contagem) <- c("grupo", "empresas")
medianas <- aggregate(cbind(DA, MB) ~ grupo, amostra, median)
perfil_setorial <- merge(contagem, medianas, by = "grupo")
perfil_setorial$DA <- 100 * perfil_setorial$DA
names(perfil_setorial)[3:4] <- c("DA_mediana_pct", "MB_mediano")
salvar(perfil_setorial, "perfil_setorial")
com_dados$PL_positivo <- com_dados$PL > 0
com_dados$DA <- com_dados$divida / com_dados$ativo
salvar(aggregate(DA ~ PL_positivo, com_dados, median), "medianas_selecao")

# Modelos de regressão
m1 <- lm(ln_MB ~ DA, data = amostra)
m2 <- lm(ln_MB ~ DA + ln_AT + RO + TAN, data = amostra)
m3 <- lm(ln_MB ~ DA + ln_AT + RO + TAN + grupo, data = amostra)
modelos <- list(simples = m1, controles = m2, principal = m3)

# Coeficientes e intervalos de confiança
resultados <- function(modelo) {
  beta <- coef(modelo)
  ep <- sqrt(diag(vcovHC(modelo, type = "HC1")))
  gl <- df.residual(modelo)
  margem <- qt(0.975, gl) * ep
  data.frame(termo = names(beta), beta = beta, ep_classico = sqrt(diag(vcov(modelo))),
             ep_HC1 = ep, p = 2 * pt(-abs(beta / ep), gl),
             inferior = beta - margem, superior = beta + margem, row.names = NULL)
}
tabela <- data.frame()
for (nome in names(modelos)) {
  modelo <- modelos[[nome]]
  linha <- data.frame(modelo = nome, resultados(modelo), N = nobs(modelo),
                      R2 = summary(modelo)$r.squared, R2_ajustado = summary(modelo)$adj.r.squared)
  tabela <- rbind(tabela, linha)
}
salvar(tabela, "regressoes")

# Testes conjuntos dos controles
comparar_blocos <- function(restrito, completo, bloco) {
  cov_robusta <- vcovHC(completo, type = "HC1")
  teste <- lmtest::waldtest(restrito, completo, vcov = cov_robusta, test = "F")
  r2_antes <- summary(restrito)$r.squared
  r2_depois <- summary(completo)$r.squared
  
  data.frame(bloco = bloco, R2_antes = r2_antes, R2_depois = r2_depois,
             ganho_pp = 100 * (r2_depois - r2_antes),
             F = teste$F[2], gl_numerador = teste$Df[2],
             gl_denominador = df.residual(completo), p = teste[["Pr(>F)"]][2])
}
testes <- rbind(comparar_blocos(m1, m2, "Porte, RO e TAN"),
                comparar_blocos(m2, m3, "Grupos setoriais"))
salvar(testes, "testes_conjuntos")

# Interpretação econômica
variacao_percentual <- function(coeficiente, diferenca) {
  100 * expm1(coeficiente * diferenca)
}
da <- subset(tabela, termo == "DA")
for (campo in c("beta", "inferior", "superior")) {
  da[[paste0(campo, "_10pp_pct")]] <- variacao_percentual(da[[campo]], 0.10)
}
salvar(da, "alavancagem_10pp")

controles <- subset(tabela, modelo == "principal" & termo %in% c("ln_AT", "RO", "TAN"))
passos <- c(ln_AT = log(2), RO = 0.10, TAN = 0.10)
for (campo in c("beta", "inferior", "superior")) {
  controles[[paste0(campo, "_pct")]] <- variacao_percentual(controles[[campo]], passos[controles$termo])
}
salvar(controles, "efeitos_controles")

amplitude_DA <- IQR(amostra$DA)
principal_DA <- subset(da, modelo == "principal")
por_quartis <- data.frame(P25 = quantile(amostra$DA, 0.25, names = FALSE),
                          P75 = quantile(amostra$DA, 0.75, names = FALSE),
                          diferenca_pct = variacao_percentual(principal_DA$beta, amplitude_DA),
                          inferior_pct = variacao_percentual(principal_DA$inferior, amplitude_DA),
                          superior_pct = variacao_percentual(principal_DA$superior, amplitude_DA))
salvar(por_quartis, "comparacao_entre_quartis")

# Observações e sensibilidade
ajustes <- data.frame(empresa = amostra$empresa, grupo = amostra$grupo,
                      DA = amostra$DA, RO = amostra$RO, MB = amostra$MB,
                      ajustado = fitted(m3), residuo = resid(m3))
salvar(ajustes[order(ajustes$ajustado), ], "diagnostico_empresas")
stopifnot(sum(amostra$empresa == "Arandu") == 1)
sem_arandu <- update(m3, data = subset(amostra, empresa != "Arandu"))
sensibilidade <- rbind(completa = subset(resultados(m3), termo == "DA"),
                       sem_arandu = subset(resultados(sem_arandu), termo == "DA"))
sensibilidade$amostra <- rownames(sensibilidade)
sensibilidade$empresas <- c(nobs(m3), nobs(sem_arandu))
sensibilidade$diferenca_10pp_pct <- variacao_percentual(sensibilidade$beta, 0.10)
salvar(sensibilidade, "sensibilidade_arandu")

# Figura 1
figura_1 <- function() {
  parametros <- par(no.readonly = TRUE)
  on.exit(par(parametros))
  par(mfrow = c(1, 2), mar = c(4.5, 4.5, 2.5, 1))
  hist(amostra$ln_MB, breaks = "FD", col = "#517B89", border = "white",
       main = "Distribuição do múltiplo", xlab = "ln(Market-to-Book)", ylab = "Empresas")
  plot(amostra$DA, amostra$ln_MB, pch = 16, col = "#345B7880", main = "Associação bruta",
       xlab = "Dívida bruta / ativo", ylab = "ln(Market-to-Book)")
  abline(m1, col = "#953F28", lwd = 2)
}

# Figura 2
figura_2 <- function() {
  parametros <- par(no.readonly = TRUE)
  on.exit(par(parametros))
  layout(matrix(1:2, nrow = 1), widths = c(1, 1.2))
  par(mar = c(4.5, 4.1, 2.8, 0.7), cex = 0.87, las = 1)
  plot(ajustes$ajustado, ajustes$residuo, pch = 16, col = "#345B7880",
       main = "A. Resíduos do modelo principal",
       xlab = "ln(Market-to-Book) ajustado", ylab = "Resíduo")
  abline(h = 0, col = "#953F28", lwd = 1.5)
  arandu <- subset(ajustes, empresa == "Arandu")
  points(arandu$ajustado, arandu$residuo, pch = 1, cex = 1.4)
  text(arandu$ajustado, arandu$residuo, "Arandu", pos = 4, cex = 0.85)
  
  par(mar = c(4.5, 7.9, 2.8, 0.7))
  posicao <- c(3, 2, 1)
  limites <- range(c(da$inferior_10pp_pct, da$superior_10pp_pct))
  plot(da$beta_10pp_pct, posicao, type = "n", xlim = limites, ylim = c(0.6, 3.6),
       yaxt = "n", ylab = "", xlab = "Diferença no múltiplo (%)",
       main = "B. Aumento de 10 p.p. em dívida/ativo")
  axis(2, at = posicao, labels = c("Simples", "Controles da firma", "Firma e setor"),
       tick = FALSE, cex.axis = 0.85)
  abline(v = 0, lty = 2, col = "gray45")
  segments(da$inferior_10pp_pct, posicao, da$superior_10pp_pct, posicao,
           lwd = 2.5, col = "#345B78")
  points(da$beta_10pp_pct, posicao, pch = 19, col = "#345B78")
  rotulos <- formatC(da$beta_10pp_pct, format = "f", digits = 2, decimal.mark = ",")
  text(da$beta_10pp_pct, posicao, paste0(rotulos, "%"), pos = 3, cex = 0.85)
  legend("bottomright", legend = "IC de 95% (HC1)", bty = "n", cex = 0.74)
}

# Gráficos no painel Plots do RStudio
figura_1()
figura_2()

# Indicadores citados no texto
variaveis_texto <- c("ln_MB", "ln_AT", "RO", "TAN")
correlacoes <- cor(amostra$DA, amostra[variaveis_texto])
salvar(data.frame(variavel = variaveis_texto, correlacao_com_DA = as.numeric(correlacoes)),
       "correlacoes_com_divida")

resumo <- data.frame(empresas = nrow(amostra), sem_divida = sum(amostra$divida == 0),
                     MB_acima_de_um = sum(amostra$MB > 1),
                     p_classico_RO = coef(summary(m3))["RO", "Pr(>|t|)"])
salvar(resumo, "indicadores_do_texto")

print(funil, row.names = FALSE)
print(testes, row.names = FALSE)