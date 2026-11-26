# na primeira vez, tirar o # da linha abaixo para instalar os pacotes
# install.packages(c("data.table", "lmtest", "sandwich", "car", "stargazer"))
library(data.table)
library(lmtest)
library(sandwich)
library(car)
library(stargazer)

# Base

# se a base reduzida ainda não existe, ela é montada a partir do csv do INEP
# (MICRODADOS_ENEM_2023.csv, que precisa estar na mesma pasta)
if (!file.exists("enem_reduzido.rds")) {

  # lê só as colunas que vamos usar
  colunas <- c("TP_FAIXA_ETARIA","TP_SEXO","TP_COR_RACA","TP_ST_CONCLUSAO","TP_ESCOLA",
               "IN_TREINEIRO","TP_DEPENDENCIA_ADM_ESC","SG_UF_PROVA","TP_PRESENCA_CN",
               "TP_PRESENCA_CH","TP_PRESENCA_LC","TP_PRESENCA_MT","NU_NOTA_CN","NU_NOTA_CH",
               "NU_NOTA_LC","NU_NOTA_MT","TP_STATUS_REDACAO","NU_NOTA_REDACAO",
               "Q001","Q002","Q005","Q006","Q024","Q025")
  enem <- as.data.frame(fread("MICRODADOS_ENEM_2023.csv", select = colunas))
  # total de inscritos e situação de conclusão do ensino médio
  print(nrow(enem))
  print(table(enem$TP_ST_CONCLUSAO, enem$IN_TREINEIRO))
  # ficamos só com quem conclui o ensino médio em 2023
  enem <- subset(enem, TP_ST_CONCLUSAO == 2)
  print(nrow(enem))
  # salva a base reduzida para as próximas vezes
  saveRDS(enem, "enem_reduzido.rds")
}

# carrega a base reduzida
base <- as.data.frame(readRDS("enem_reduzido.rds"))
nrow(base)
str(base)

# primeira olhada: situação da redação, tipo de escola e notas
table(base$TP_STATUS_REDACAO, useNA = "ifany")
table(base$TP_ESCOLA, useNA = "ifany")
summary(base[, c("NU_NOTA_CN", "NU_NOTA_CH", "NU_NOTA_LC", "NU_NOTA_MT", "NU_NOTA_REDACAO")])

# presente = compareceu às quatro provas objetivas
base$presente <- as.numeric(base$TP_PRESENCA_CN == 1 & base$TP_PRESENCA_CH == 1 &
                              base$TP_PRESENCA_LC == 1 & base$TP_PRESENCA_MT == 1)
# taxa de presença geral, por faixa de renda e por tipo de escola
mean(base$presente)
round(tapply(base$presente, base$Q006, mean), 3)
round(tapply(base$presente, base$TP_ESCOLA, mean), 3)

# Variáveis

# nota = média simples das cinco provas
base$nota <- (base$NU_NOTA_CN + base$NU_NOTA_CH + base$NU_NOTA_LC +
                base$NU_NOTA_MT + base$NU_NOTA_REDACAO) / 5

# ponto médio de cada faixa da Q006, em salários mínimos de 2023
# a faixa A (nenhuma renda) fica como NA, porque não existe log de zero
sal_min <- 1320
ponto_medio <- c(A = NA, B = 0.5, C = 1.25, D = 1.75, E = 2.25, F = 2.75, G = 3.5, H = 4.5,
                 I = 5.5, J = 6.5, K = 7.5, L = 8.5, M = 9.5, N = 11, O = 13.5, P = 17.5, Q = 25)
# renda familiar em reais e renda por morador
base$renda <- ponto_medio[base$Q006] * sal_min
base$renda_pc <- base$renda / base$Q005

# a mesma renda como categoria, usada na seção das faixas
base$faixa <- factor(base$Q006)
nomes_faixa <- c("Nenhuma", "Até 1", "1 a 1,5", "1,5 a 2", "2 a 2,5", "2,5 a 3", "3 a 4",
                 "4 a 5", "5 a 6", "6 a 7", "7 a 8", "8 a 9", "9 a 10", "10 a 12",
                 "12 a 15", "15 a 20", "Mais de 20")

# controles: sexo, cor e idade
base$mulher <- as.numeric(base$TP_SEXO == "F")
base$cor <- factor(base$TP_COR_RACA, levels = c(1, 2, 3, 4, 5, 0),
                   labels = c("Branca", "Preta", "Parda", "Amarela", "Indigena", "Nao declarada"))
base$idade <- cut(base$TP_FAIXA_ETARIA, breaks = c(0, 2, 3, 4, 20),
                  labels = c("Até 17", "18", "19", "20 ou mais"))

# escolaridade dos pais agrupada em cinco níveis
nivel <- c(A = "Fund. incompleto", B = "Fund. incompleto", C = "Fund. incompleto",
           D = "Fund. completo", E = "Medio completo", F = "Superior completo",
           G = "Superior completo", H = "Nao sabe")
ordem <- c("Fund. incompleto", "Fund. completo", "Medio completo", "Superior completo", "Nao sabe")
base$esc_pai <- factor(nivel[base$Q001], levels = ordem)
base$esc_mae <- factor(nivel[base$Q002], levels = ordem)

# escola privada, computador e internet em casa
base$privada <- as.numeric(base$TP_ESCOLA == 3)
base$computador <- as.numeric(base$Q024 != "A")
base$internet <- as.numeric(base$Q025 == "B")

# UF e região de onde o aluno fez a prova
base$uf <- factor(base$SG_UF_PROVA)
base$regiao <- "Nordeste"
base$regiao[base$uf %in% c("AC", "AM", "AP", "PA", "RO", "RR", "TO")] <- "Norte"
base$regiao[base$uf %in% c("ES", "MG", "RJ", "SP")] <- "Sudeste"
base$regiao[base$uf %in% c("PR", "RS", "SC")] <- "Sul"
base$regiao[base$uf %in% c("DF", "GO", "MS", "MT")] <- "Centro-Oeste"
base$regiao <- relevel(factor(base$regiao), ref = "Sudeste")

# rede da escola pela dependência administrativa (falta para parte da base)
base$dep <- factor(base$TP_DEPENDENCIA_ADM_ESC, levels = c(2, 1, 3, 4),
                   labels = c("Estadual", "Federal", "Municipal", "Privada"))

# Presença na prova

# antes de ficar só com quem fez a prova: a presença depende da renda?
# a faixa sem renda (Q006 = A) não tem log da renda e fica fora destes modelos
sum(base$Q006 == "A")
# modelo de probabilidade linear, sem e com os controles
pres_lin1 <- lm(presente ~ log(renda_pc), data = base)
pres_lin2 <- lm(presente ~ log(renda_pc) + mulher + cor + idade + regiao + esc_pai + esc_mae +
                  privada + computador + internet, data = base)

# probit com os mesmos controles
pres_probit <- glm(presente ~ log(renda_pc) + mulher + cor + idade + regiao + esc_pai + esc_mae +
                     privada + computador + internet,
                   family = binomial(link = "probit"), data = base)

rob_se_pres <- list(sqrt(diag(vcovHC(pres_lin1, type = "HC1"))),
                    sqrt(diag(vcovHC(pres_lin2, type = "HC1"))),
                    sqrt(diag(vcovHC(pres_probit, type = "HC1"))))

stargazer(pres_lin1, pres_lin2, pres_probit, type = "text", out = "tab_presenca.tex",
          se = rob_se_pres, header = FALSE,
          title = "Renda e presença nas quatro provas",
          no.space = TRUE, font.size = "small",
          decimal.mark = ",", digit.separator = ".",
          keep = c("renda_pc", "privada", "computador", "internet"),
          covariate.labels = c("Log da renda per capita", "Escola privada",
                               "Computador em casa", "Internet em casa"),
          add.lines = list(c("Demais controles", "Não", "Sim", "Sim")),
          dep.var.caption = "Variável dependente:",
          dep.var.labels = "Presente nas quatro provas",
          notes = "Erros-padrão robustos (HC1) entre parênteses.", notes.label = "Nota:",
          keep.stat = c("n", "adj.rsq"), digits = 3)

# o mesmo aluno com quatro rendas per capita diferentes
aluno <- data.frame(renda_pc = c(250, 500, 2000, 4000), mulher = 1, cor = "Parda",
                    idade = "18", regiao = "Sudeste", esc_pai = "Medio completo",
                    esc_mae = "Medio completo", privada = 0, computador = 0, internet = 1)

# probabilidade de presença prevista pelo probit
prob <- predict(pres_probit, newdata = aluno, type = "response")
prob
# quanto ela muda quando a renda dobra, de 250 para 500 e de 2000 para 4000
prob[2] - prob[1]
prob[4] - prob[3]

# libera memória
rm(pres_lin1, pres_lin2, pres_probit)

# Amostra final

# mantém só quem fez as quatro provas
base <- subset(base, presente == 1)
nrow(base)

# tira quem zerou alguma prova objetiva, deixou a redação em branco ou não informou a escola
base <- subset(base, NU_NOTA_CN > 0 & NU_NOTA_CH > 0 & NU_NOTA_LC > 0 & NU_NOTA_MT > 0 &
                 TP_STATUS_REDACAO != 4 & TP_ESCOLA != 1)
nrow(base)

# confere as respostas do questionário e os valores ausentes
table(base$Q006, useNA = "ifany")
table(base$Q005, useNA = "ifany")
table(base$Q024, useNA = "ifany")
table(base$Q025, useNA = "ifany")
table(base$TP_DEPENDENCIA_ADM_ESC, useNA = "ifany")
colSums(is.na(base))

# conferência da base final: resumo, ausentes e se as recodificações bateram
variaveis <- c("nota", "renda", "renda_pc", "Q005", "mulher", "cor", "idade", "regiao",
               "esc_pai", "esc_mae", "privada", "computador", "internet")
summary(base[, variaveis])
colSums(is.na(base[, variaveis]))
table(base$Q006, is.na(base$renda))
table(base$Q001, base$esc_pai)
table(base$TP_FAIXA_ETARIA, base$idade)
table(base$uf, base$regiao)
table(base$privada, base$dep, useNA = "ifany")

# amostra dos modelos em log: sai a faixa sem renda
amostra <- subset(base, Q006 != "A")
# log da renda centrado na média, usado só no modelo com interação
amostra$log_renda_c <- log(amostra$renda_pc) - mean(log(amostra$renda_pc))
nrow(amostra)
colSums(is.na(amostra[, variaveis]))

# Estatísticas descritivas

# tabela de estatísticas descritivas
descritivas <- amostra[, c("nota", "NU_NOTA_MT", "NU_NOTA_REDACAO", "renda", "renda_pc", "Q005",
                           "mulher", "privada", "computador", "internet")]
stargazer(descritivas, type = "text", median = TRUE, digits = 2, header = FALSE,
          title = "Estatísticas descritivas", font.size = "small",
          decimal.mark = ",", digit.separator = ".",
          covariate.labels = c("Nota média", "Nota de Matemática", "Nota de Redação",
                               "Renda familiar (reais)", "Renda per capita (reais)",
                               "Moradores no domicílio", "Mulher", "Escola privada",
                               "Computador em casa", "Internet em casa"),
          out = "tab_descritivas.tex")

# proporções das variáveis categóricas
prop.table(table(amostra$cor))
prop.table(table(amostra$idade))
prop.table(table(amostra$esc_mae))
prop.table(table(amostra$esc_pai))

# nota média em cada faixa de renda
medias <- tapply(base$nota, base$faixa, mean)
medias
table(base$faixa)

# gráfico da nota média por faixa
png("fig_nota_por_faixa.png", width = 7, height = 4.5, units = "in", res = 300)
par(mar = c(7, 4, 1, 1))
plot(medias,
     type = "b",
     pch = 20,
     col = "steelblue",
     xaxt = "n",
     xlab = "",
     ylab = "Nota média no ENEM")
axis(1, at = 1:17, labels = nomes_faixa, las = 2)
mtext("Renda familiar mensal (salários mínimos)", side = 1, line = 5.5)
dev.off()

# correlação entre a nota e o log da renda per capita
cor(amostra$nota, log(amostra$renda_pc))

# Regressões

# quatro especificações, acrescentando controles aos poucos
spec1 <- lm(nota ~ log(renda_pc), data = amostra)
spec2 <- lm(nota ~ log(renda_pc) + mulher + cor + idade + regiao, data = amostra)
spec3 <- lm(nota ~ log(renda_pc) + mulher + cor + idade + regiao + esc_pai + esc_mae,
            data = amostra)
spec4 <- lm(nota ~ log(renda_pc) + mulher + cor + idade + regiao + esc_pai + esc_mae +
              privada + computador + internet, data = amostra)

# matriz de variância robusta (HC1) do modelo completo, guardada para não calcular de novo
vcov_spec4 <- vcovHC(spec4, type = "HC1")

# erros-padrão robustos à heterocedasticidade (HC1)
rob_se <- list(sqrt(diag(vcovHC(spec1, type = "HC1"))),
               sqrt(diag(vcovHC(spec2, type = "HC1"))),
               sqrt(diag(vcovHC(spec3, type = "HC1"))),
               sqrt(diag(vcov_spec4)))

# coeficientes do modelo completo com os erros robustos
coeftest(spec4, vcov. = vcov_spec4)

# tabela com as quatro especificações
stargazer(spec1, spec2, spec3, spec4, type = "text", out = "tab_regressoes.tex",
          se = rob_se, header = FALSE,
          title = "Renda per capita e nota no ENEM",
          no.space = TRUE, font.size = "footnotesize",
          decimal.mark = ",", digit.separator = ".",
          omit = "regiao", add.lines = list(c("Dummies de região", "Não", "Sim", "Sim", "Sim")),
          covariate.labels = c("Log da renda per capita", "Mulher", "Preta", "Parda", "Amarela",
                               "Indígena", "Cor não declarada", "18 anos", "19 anos",
                               "20 anos ou mais", "Pai: fundamental completo",
                               "Pai: médio completo", "Pai: superior completo", "Pai: não sabe",
                               "Mãe: fundamental completo", "Mãe: médio completo",
                               "Mãe: superior completo", "Mãe: não sabe", "Escola privada",
                               "Computador em casa", "Internet em casa", "Constante"),
          dep.var.caption = "Variável dependente:",
          dep.var.labels = "Nota média no ENEM",
          notes = "Erros-padrão robustos (HC1) entre parênteses.", notes.label = "Nota:",
          keep.stat = c("n", "adj.rsq"), digits = 2)

# efeito de dobrar a renda per capita, em pontos e em desvios-padrão da nota
beta_renda <- c(coef(spec1)["log(renda_pc)"], coef(spec2)["log(renda_pc)"],
                coef(spec3)["log(renda_pc)"], coef(spec4)["log(renda_pc)"])
beta_renda * log(2)
beta_renda * log(2) / sd(amostra$nota)

# libera memória: esses modelos não são mais usados
rm(spec1, spec2, spec3)

# Testes

# teste F robusto: as dummies de cor são conjuntamente zero?
linearHypothesis(spec4,
                 c("corPreta", "corParda", "corAmarela", "corIndigena", "corNao declarada"),
                 vcov. = vcov_spec4)

# o mesmo para a escolaridade do pai e da mãe
linearHypothesis(spec4,
                 c("esc_paiFund. completo", "esc_paiMedio completo",
                   "esc_paiSuperior completo", "esc_paiNao sabe",
                   "esc_maeFund. completo", "esc_maeMedio completo",
                   "esc_maeSuperior completo", "esc_maeNao sabe"),
                 vcov. = vcov_spec4)

# e para escola privada, computador e internet
linearHypothesis(spec4,
                 c("privada = 0", "computador = 0", "internet = 0"),
                 vcov. = vcov_spec4)

# erro-padrão agrupado por UF, para comparar com o HC1
sqrt(diag(vcovCL(spec4, cluster = amostra$uf, type = "HC1")))["log(renda_pc)"]
rob_se[[4]]["log(renda_pc)"]

# teste de Breusch-Pagan (H0: homocedasticidade)
bptest(spec4)

# resíduos contra valores ajustados, em uma amostra de 20 mil pontos
set.seed(123)
sorteio <- sample(length(resid(spec4)), 20000)

png("fig_residuos.png", width = 7, height = 4.5, units = "in", res = 300)
par(mar = c(4, 4, 1, 1))
plot(fitted(spec4)[sorteio], resid(spec4)[sorteio],
     pch = 20,
     cex = 0.3,
     col = "steelblue",
     xlab = "Nota ajustada",
     ylab = "Resíduos")
abline(h = 0, col = "red")
dev.off()

# Renda em faixas

# renda em 16 dummies de faixa, sem e com controles (referência: nenhuma renda)
faixa_spec1 <- lm(nota ~ faixa, data = base)
faixa_spec4 <- lm(nota ~ faixa + mulher + cor + idade + regiao + esc_pai + esc_mae +
                    privada + computador + internet, data = base)

# erros-padrão robustos
vcov_faixa4 <- vcovHC(faixa_spec4, type = "HC1")
se_faixa1 <- sqrt(diag(vcovHC(faixa_spec1, type = "HC1")))
se_faixa4 <- sqrt(diag(vcov_faixa4))

# coeficientes do modelo com controles
coeftest(faixa_spec4, vcov. = vcov_faixa4)

# teste conjunto das 16 dummies de faixa
dummies_faixa <- c("faixaB", "faixaC", "faixaD", "faixaE", "faixaF", "faixaG", "faixaH",
                   "faixaI", "faixaJ", "faixaK", "faixaL", "faixaM", "faixaN", "faixaO",
                   "faixaP", "faixaQ")
linearHypothesis(faixa_spec4, dummies_faixa, vcov. = vcov_faixa4)

# tabela das faixas, sem e com controles
stargazer(faixa_spec1, faixa_spec4, type = "text", out = "tab_faixas.tex",
          se = list(se_faixa1, se_faixa4), header = FALSE,
          title = "Diferença de nota por faixa de renda familiar",
          no.space = TRUE, font.size = "small",
          decimal.mark = ",", digit.separator = ".",
          keep = "faixa",
          covariate.labels = nomes_faixa[-1],
          add.lines = list(c("Controles", "Não", "Sim")),
          dep.var.caption = "Variável dependente:",
          dep.var.labels = "Nota média no ENEM",
          notes = c("Erros-padrão robustos (HC1) entre parênteses.",
                    "Faixas em salários mínimos; referência: nenhuma renda."),
          notes.label = "Nota:",
          keep.stat = c("n", "adj.rsq"), digits = 2)

# coeficientes e erros-padrão das faixas para o gráfico
# as 16 dummies de faixa são os coeficientes 2 a 17 dos dois modelos
dif_sem <- coef(faixa_spec1)[2:17]
dif_com <- coef(faixa_spec4)[2:17]
ep_sem <- se_faixa1[2:17]
ep_com <- se_faixa4[2:17]

# diferença de nota em relação a quem não tem renda, com intervalo de 95%
png("fig_faixas.png", width = 7, height = 4.5, units = "in", res = 300)
par(mar = c(7, 4, 1, 1))
plot(dif_sem,
     type = "b",
     pch = 20,
     col = "steelblue",
     ylim = c(0, 190),
     xaxt = "n",
     xlab = "",
     ylab = "Diferença vs. nenhuma renda (pontos)")
lines(dif_com, type = "b", pch = 20, col = "red")
arrows(1:16, dif_sem - 1.96 * ep_sem, 1:16, dif_sem + 1.96 * ep_sem,
       angle = 90, code = 3, length = 0.03, col = "steelblue")
arrows(1:16, dif_com - 1.96 * ep_com, 1:16, dif_com + 1.96 * ep_com,
       angle = 90, code = 3, length = 0.03, col = "red")
axis(1, at = 1:16, labels = nomes_faixa[-1], las = 2)
mtext("Renda familiar mensal (salários mínimos)", side = 1, line = 5.5)
legend("topleft",
       legend = c("Sem controles", "Com controles"),
       col = c("steelblue", "red"),
       pch = 20,
       lty = 1)
dev.off()

# libera memória
rm(faixa_spec1, faixa_spec4)

# Robustez

# dummies de UF no lugar das de região
spec_uf <- lm(nota ~ log(renda_pc) + mulher + cor + idade + uf + esc_pai + esc_mae +
                privada + computador + internet, data = amostra)

# outras variáveis dependentes: Matemática e Redação
spec_mat <- lm(NU_NOTA_MT ~ log(renda_pc) + mulher + cor + idade + regiao + esc_pai + esc_mae +
                 privada + computador + internet, data = amostra)

spec_red <- lm(NU_NOTA_REDACAO ~ log(renda_pc) + mulher + cor + idade + regiao + esc_pai +
                 esc_mae + privada + computador + internet, data = amostra)

# erros robustos de cada coluna (a primeira é o modelo completo)
rob_se_robustez <- list(rob_se[[4]],
                        sqrt(diag(vcovHC(spec_uf, type = "HC1"))),
                        sqrt(diag(vcovHC(spec_mat, type = "HC1"))),
                        sqrt(diag(vcovHC(spec_red, type = "HC1"))))

# tabela de robustez
stargazer(spec4, spec_uf, spec_mat, spec_red, type = "text", out = "tab_robustez.tex",
          se = rob_se_robustez, header = FALSE,
          title = "Robustez: dummies de UF e outras notas",
          no.space = TRUE, font.size = "small",
          decimal.mark = ",", digit.separator = ".",
          keep = c("renda_pc", "privada"),
          covariate.labels = c("Log da renda per capita", "Escola privada"),
          add.lines = list(c("Controles", "Sim", "Sim", "Sim", "Sim"),
                           c("Dummies de", "Região", "UF", "Região", "Região")),
          dep.var.caption = "Variável dependente:",
          dep.var.labels = c("Nota média", "Matemática", "Redação"),
          notes = "Erros-padrão robustos (HC1) entre parênteses.", notes.label = "Nota:",
          keep.stat = c("n", "adj.rsq"), digits = 2)

# libera memória
rm(spec_uf, spec_mat, spec_red)

# Sensibilidade a escolhas da amostra e das variáveis

# faixa B (até 1 salário mínimo) com ponto médio 0,75 em vez de 0,5
ponto_medio_alt <- ponto_medio
ponto_medio_alt["B"] <- 0.75
amostra_alt <- amostra
amostra_alt$renda_pc <- ponto_medio_alt[amostra_alt$Q006] * sal_min / amostra_alt$Q005

spec_faixab <- lm(nota ~ log(renda_pc) + mulher + cor + idade + regiao + esc_pai + esc_mae +
                    privada + computador + internet, data = amostra_alt)

# faixa Q (mais de 20 salários mínimos) com 40 em vez de 25
ponto_medio_alt2 <- ponto_medio
ponto_medio_alt2["Q"] <- 40
amostra_alt2 <- amostra
amostra_alt2$renda_pc <- ponto_medio_alt2[amostra_alt2$Q006] * sal_min / amostra_alt2$Q005

spec_q40 <- lm(nota ~ log(renda_pc) + mulher + cor + idade + regiao + esc_pai + esc_mae +
                    privada + computador + internet, data = amostra_alt2)

# redações zeradas por anulação, cópia, fuga ao tema etc., no total e por faixa
table(amostra$TP_STATUS_REDACAO)
round(tapply(amostra$TP_STATUS_REDACAO != 1, amostra$Q006, mean), 3)

# modelo só com redações sem problema
spec_redok <- lm(nota ~ log(renda_pc) + mulher + cor + idade + regiao + esc_pai + esc_mae +
                   privada + computador + internet,
                 data = subset(amostra, TP_STATUS_REDACAO == 1))

# só alunos com a dependência administrativa da escola informada
amostra_dep <- subset(amostra, !is.na(dep))
nrow(amostra_dep)
aggregate(nota ~ dep, data = amostra_dep, FUN = mean)

# primeiro com a dummy de escola privada, depois separando federal, municipal e privada
spec_dep1 <- lm(nota ~ log(renda_pc) + mulher + cor + idade + regiao + esc_pai + esc_mae +
                  privada + computador + internet, data = amostra_dep)

spec_dep2 <- lm(nota ~ log(renda_pc) + mulher + cor + idade + regiao + esc_pai + esc_mae +
                  dep + computador + internet, data = amostra_dep)

# erros robustos de cada coluna
rob_se_sens <- list(rob_se[[4]],
                    sqrt(diag(vcovHC(spec_faixab, type = "HC1"))),
                    sqrt(diag(vcovHC(spec_q40, type = "HC1"))),
                    sqrt(diag(vcovHC(spec_redok, type = "HC1"))),
                    sqrt(diag(vcovHC(spec_dep1, type = "HC1"))),
                    sqrt(diag(vcovHC(spec_dep2, type = "HC1"))))

# tabela de sensibilidade
stargazer(spec4, spec_faixab, spec_q40, spec_redok, spec_dep1, spec_dep2, type = "text",
          out = "tab_sensibilidade.tex",
          se = rob_se_sens, header = FALSE,
          title = "Sensibilidade a escolhas da amostra e das variáveis",
          no.space = TRUE, font.size = "footnotesize", column.sep.width = "0pt",
          decimal.mark = ",", digit.separator = ".",
          keep = c("renda_pc", "privada", "^dep"),
          covariate.labels = c("Log da renda per capita", "Escola privada", "Escola federal",
                               "Escola municipal", "Escola privada (dep. adm.)"),
          column.labels = c("Base", "Faixa B", "Faixa Q", "Sem zeros", "Dep. adm.", "Dep. adm."),
          add.lines = list(c("Controles", "Sim", "Sim", "Sim", "Sim", "Sim", "Sim")),
          dep.var.caption = "Variável dependente:",
          dep.var.labels = "Nota média no ENEM",
          notes = c("Erros-padrão robustos (HC1) entre parênteses.",
                    "(2) faixa B com ponto médio 0,75 SM; (3) faixa Q com 40 SM;",
                    "(4) sem redações zeradas;",
                    "(5) e (6) só alunos com dependência administrativa informada."),
          notes.label = "Nota:",
          keep.stat = c("n", "adj.rsq"), digits = 2)

# libera memória
rm(spec_faixab, spec_q40, spec_redok, spec_dep1, spec_dep2, amostra_alt, amostra_alt2,
   amostra_dep)

# Forma funcional

# o log supõe que dobrar a renda vale os mesmos pontos para pobres e ricos
# o termo ao quadrado testa se isso é verdade
spec_quad <- lm(nota ~ log(renda_pc) + I(log(renda_pc)^2) + mulher + cor + idade + regiao +
                  esc_pai + esc_mae + privada + computador + internet, data = amostra)
coeftest(spec_quad, vcov. = vcovHC, type = "HC1")

# nota prevista para o mesmo aluno com as quatro rendas
nota_prev <- predict(spec_quad, newdata = aluno)
nota_prev
# ganho ao dobrar a renda, de 250 para 500 e de 2000 para 4000
nota_prev[2] - nota_prev[1]
nota_prev[4] - nota_prev[3]

# libera memória
rm(spec_quad)

# Interação entre renda e escola privada

# renda per capita no ponto em que o log centrado vale zero
exp(mean(log(amostra$renda_pc)))

# o efeito da renda pode ser diferente na escola privada
spec_inter <- lm(nota ~ log_renda_c * privada + mulher + cor + idade + regiao + esc_pai +
                   esc_mae + computador + internet, data = amostra)

# coeficientes com erros robustos
vcov_inter <- vcovHC(spec_inter, type = "HC1")
coeftest(spec_inter, vcov. = vcov_inter)

# inclinação da renda para quem estudou em escola privada
coef(spec_inter)["log_renda_c"] + coef(spec_inter)["log_renda_c:privada"]

# tabela da interação
stargazer(spec_inter, type = "text", out = "tab_interacao.tex",
          se = list(sqrt(diag(vcov_inter))), header = FALSE,
          title = "Interação entre renda e escola privada",
          no.space = TRUE, font.size = "small",
          decimal.mark = ",", digit.separator = ".",
          keep = c("log_renda_c", "privada"),
          covariate.labels = c("Log da renda per capita (centrado)", "Escola privada",
                               "Log da renda (centrado) x escola privada"),
          add.lines = list(c("Controles", "Sim"), c("Dummies de região", "Sim")),
          dep.var.caption = "Variável dependente:",
          dep.var.labels = "Nota média no ENEM",
          notes = "Erros-padrão robustos (HC1) entre parênteses.", notes.label = "Nota:",
          keep.stat = c("n", "adj.rsq"), digits = 2)

# Escola privada, computador e internet

# nota média de quem tem e de quem não tem cada um
tapply(amostra$nota, amostra$privada, mean)
tapply(amostra$nota, amostra$computador, mean)
tapply(amostra$nota, amostra$internet, mean)

# a renda aumenta a chance de estudar em escola privada e de ter computador e internet?
canal_priv <- lm(privada ~ log(renda_pc) + mulher + cor + idade + regiao + esc_pai + esc_mae,
                 data = amostra)
canal_comp <- lm(computador ~ log(renda_pc) + mulher + cor + idade + regiao + esc_pai + esc_mae,
                 data = amostra)
canal_net <- lm(internet ~ log(renda_pc) + mulher + cor + idade + regiao + esc_pai + esc_mae,
                data = amostra)

rob_se_canal <- list(sqrt(diag(vcovHC(canal_priv, type = "HC1"))),
                     sqrt(diag(vcovHC(canal_comp, type = "HC1"))),
                     sqrt(diag(vcovHC(canal_net, type = "HC1"))))

stargazer(canal_priv, canal_comp, canal_net, type = "text", out = "tab_canais.tex",
          se = rob_se_canal, header = FALSE,
          title = "Renda, escola privada, computador e internet",
          no.space = TRUE, font.size = "small",
          decimal.mark = ",", digit.separator = ".",
          keep = "renda_pc",
          covariate.labels = "Log da renda per capita",
          add.lines = list(c("Controles", "Sim", "Sim", "Sim")),
          dep.var.caption = "Variável dependente:",
          dep.var.labels = c("Escola privada", "Computador", "Internet"),
          notes = "Erros-padrão robustos (HC1) entre parênteses.", notes.label = "Nota:",
          keep.stat = c("n", "adj.rsq"), digits = 3)

# libera memória
rm(canal_priv, canal_comp, canal_net)

# cada um dos três entrando sozinho no modelo, para ver quanto o coeficiente da renda cai
spec_priv <- lm(nota ~ log(renda_pc) + mulher + cor + idade + regiao + esc_pai + esc_mae +
                  privada, data = amostra)
spec_comp <- lm(nota ~ log(renda_pc) + mulher + cor + idade + regiao + esc_pai + esc_mae +
                  computador, data = amostra)
spec_net <- lm(nota ~ log(renda_pc) + mulher + cor + idade + regiao + esc_pai + esc_mae +
                 internet, data = amostra)

rob_se_um <- list(sqrt(diag(vcovHC(spec_priv, type = "HC1"))),
                  sqrt(diag(vcovHC(spec_comp, type = "HC1"))),
                  sqrt(diag(vcovHC(spec_net, type = "HC1"))),
                  rob_se[[4]])

# a última coluna é o modelo completo; sem nenhum dos três o coeficiente é o beta_renda[3]
beta_renda[3]

stargazer(spec_priv, spec_comp, spec_net, spec4, type = "text", out = "tab_um_a_um.tex",
          se = rob_se_um, header = FALSE,
          title = "Coeficiente da renda com cada controle entrando sozinho",
          no.space = TRUE, font.size = "small",
          decimal.mark = ",", digit.separator = ".",
          keep = c("renda_pc", "privada", "computador", "internet"),
          covariate.labels = c("Log da renda per capita", "Escola privada",
                               "Computador em casa", "Internet em casa"),
          add.lines = list(c("Demais controles", "Sim", "Sim", "Sim", "Sim")),
          dep.var.caption = "Variável dependente:",
          dep.var.labels = "Nota média no ENEM",
          notes = "Erros-padrão robustos (HC1) entre parênteses.", notes.label = "Nota:",
          keep.stat = c("n", "adj.rsq"), digits = 2)
