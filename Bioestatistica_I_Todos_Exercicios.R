# BIOESTATÍSTICA I — CÓDIGO DOS EXERCÍCIOS RESOLVIDOS
# Abra este ficheiro no editor de scripts. Execute por secções.
# Cada read_excel(file.choose()) pede o Excel identificado imediatamente acima.
# Não execute tudo de uma vez sem selecionar os ficheiros pela ordem indicada.
# Os resultados aparecem na consola; as atribuições <- guardam objetos.
# Não copie >, +, [1] ou tabelas de resultados para a consola.
# Os nomes e as maiúsculas das colunas devem ser respeitados.

# ============================================================
# 0. PREPARAÇÃO — PACOTES E UTILIZAÇÃO
# ============================================================
# Instalar apenas se necessário; retire o # para executar uma linha.
# install.packages("readxl")
# install.packages("tidyverse")
# install.packages("car")
# install.packages("effectsize")

library(readxl)
library(tidyverse)
# car e effectsize são carregados apenas nas secções que os utilizam.
# na.rm = TRUE ignora omissos num cálculo; não elimina linhas dos dados.

# ============================================================
# 1. CARDIOLOGY — ESTATÍSTICA DESCRITIVA E GESTÃO DE DADOS
# ============================================================
# Selecionar 1_cardiology.xlsx ou cardiology.xlsx.
cardiology <- read_excel(file.choose())
head(cardiology)
str(cardiology)

# 1.1. Exercício 1 — Distribuição e descrição da frequência cardíaca
hist(cardiology$HR)
cardiology %>% summarise(
  media = mean(HR, na.rm = TRUE),
  desv_pad = sd(HR, na.rm = TRUE),
  variancia = var(HR, na.rm = TRUE)
)

# 1.2. Exercício 2 — Frequência cardíaca por sexo
cardiology %>% group_by(sex) %>% summarise(
  media = mean(HR, na.rm = TRUE),
  desv_pad = sd(HR, na.rm = TRUE),
  variancia = var(HR, na.rm = TRUE)
)

# 1.3. Exercício 3 — Distribuição e descrição do QRS
hist(cardiology$QRS)
median(cardiology$QRS, na.rm = TRUE)
IQR(cardiology$QRS, na.rm = TRUE)
range(cardiology$QRS, na.rm = TRUE)
diff(range(cardiology$QRS, na.rm = TRUE))
quantile(cardiology$QRS, c(0.25, 0.75), na.rm = TRUE)

# 1.4. Exercício 4 — Boxplot e contagem de outliers
box_qrs <- boxplot(cardiology$QRS)
box_qrs
box_qrs$out
length(box_qrs$out)

# 1.5. Exercício 5 — Mulheres, peso <50 ou >80 e QRS >120
cardiology %>%
  filter((weight < 50 | weight > 80) & QRS > 120 & sex == "female") %>%
  summarise(numero = n())

# Ver as observações selecionadas.
cardiology %>%
  filter((weight < 50 | weight > 80) & QRS > 120 & sex == "female") %>%
  select(sex, weight, QRS)

# 1.6. Exercício 6 — Calcular e classificar o IMC
# Neste ficheiro: peso em kg e altura em cm.
cardiology <- cardiology %>% mutate(bmi = weight / (height / 100)^2)
cardiology <- cardiology %>% mutate(
  bmi_cat = ifelse(bmi < 18.5, "underweight",
    ifelse(bmi < 25, "normal", ifelse(bmi < 30, "overweight", "obesity")))
)
cardiology$bmi_cat <- factor(cardiology$bmi_cat,
  levels = c("underweight", "normal", "overweight", "obesity"))
table(cardiology$bmi_cat, useNA = "ifany")
prop.table(table(cardiology$bmi_cat))
100 * prop.table(table(cardiology$bmi_cat))
# A tabela acima exclui categorias omissas; o resumo abaixo usa n total.
cardiology %>% group_by(bmi_cat) %>% summarise(
  numero = n(), proporcao = n() / nrow(cardiology)
)

# 1.7. Exercício 7 — Gráficos de barras
barplot(table(cardiology$bmi_cat), main = "Categorias de IMC", ylab = "Número")
barplot(prop.table(table(cardiology$bmi_cat)),
  main = "Categorias de IMC", ylab = "Proporção")

# 1.8. Exercício 8 — Tempo de internamento por categoria de IMC
cardiology %>% group_by(bmi_cat) %>% summarise(
  q1 = quantile(LOS, 0.25, na.rm = TRUE),
  mediana = median(LOS, na.rm = TRUE),
  q3 = quantile(LOS, 0.75, na.rm = TRUE),
  iqr = IQR(LOS, na.rm = TRUE)
)

# ============================================================
# 2. COVID — PROPORÇÕES E INTERVALOS DE CONFIANÇA
# ============================================================
# Selecionar covid.xlsx.
covid <- read_excel(file.choose())
table(covid$vaccine, covid$covid19)

# 2.1. Alínea a) — Proporção e IC nos vacinados
vacinados <- subset(covid, vaccine == 1)
# Contar participantes com resposta conhecida, para coincidir com o numerador.
n_vacinados <- sum(!is.na(vacinados$covid19))
x_vacinados <- sum(vacinados$covid19 == 1, na.rm = TRUE)
100 * x_vacinados / n_vacinados
resultado_vacinados <- prop.test(x_vacinados, n_vacinados)
resultado_vacinados
100 * resultado_vacinados$conf.int

# 2.2. Alínea b) — Proporção e IC nos não vacinados
nao_vacinados <- subset(covid, vaccine == 0)
n_nao_vacinados <- sum(!is.na(nao_vacinados$covid19))
x_nao_vacinados <- sum(nao_vacinados$covid19 == 1, na.rm = TRUE)
100 * x_nao_vacinados / n_nao_vacinados
resultado_nao_vacinados <- prop.test(x_nao_vacinados, n_nao_vacinados)
resultado_nao_vacinados
100 * resultado_nao_vacinados$conf.int

# 2.3. Comparação direta das duas proporções — ordem vacinados - não vacinados
comparacao_covid <- prop.test(
  c(x_vacinados, x_nao_vacinados), c(n_vacinados, n_nao_vacinados))
comparacao_covid
comparacao_covid$p.value
100 * comparacao_covid$conf.int
# Os p dos testes isolados comparam cada proporção com 0.5 por defeito.
# O p da comparação dos grupos é o de comparacao_covid.

# ============================================================
# 3. SLEEP — MÉDIAS, IC E COMPARAÇÃO DE DOIS GRUPOS
# ============================================================
# Selecionar sleep.xlsx. Usar sono evita confusão com sleep do R base.
sono <- read_excel(file.choose())
dormebem <- subset(sono, sleepswell == 1)
dormemenos <- subset(sono, sleepswell == 0)

# 3.1. Alínea a) — Sono >=8 horas/dia
nrow(dormebem)
mean(dormebem$weight, na.rm = TRUE)
sd(dormebem$weight, na.rm = TRUE)
resultado_dormebem <- t.test(dormebem$weight)
resultado_dormebem
resultado_dormebem$conf.int

# 3.2. Alínea b) — Sono <8 horas/dia
nrow(dormemenos)
mean(dormemenos$weight, na.rm = TRUE)
sd(dormemenos$weight, na.rm = TRUE)
resultado_dormemenos <- t.test(dormemenos$weight)
resultado_dormemenos
resultado_dormemenos$conf.int

# 3.3. Alínea c) — Welch; diferença >=8h menos <8h
t.test(dormebem$weight, dormemenos$weight)

# ============================================================
# 4. HEALTH — GESTÃO DE DADOS E AUTOAVALIAÇÕES
# ============================================================
# Selecionar health.xlsx.
health <- read_excel(file.choose())

# 4.1. Impacto dos sintomas alérgicos — soma das três escalas
# Se falta uma componente, o total permanece NA.
health$impacto_total <- health$vas_eye + health$vas_nose + health$vas_asthma

# a) Mediana nos indivíduos com alergias
com_alergias <- subset(health, allergies == "Y")
median(com_alergias$impacto_total, na.rm = TRUE)
# b) Número de indivíduos com impacto >30, na tabela completa
sum(health$impacto_total > 30, na.rm = TRUE)
# c) Número de outliers, na tabela completa
box_impacto <- boxplot(health$impacto_total)
length(box_impacto$out)

# 4.2. Adultos que fumaram no passado OU consumiram drogas
adultos <- subset(health, age >= 18 & (smoke_pre == "Y" | drugs == "Y"))
# a) Número selecionado
nrow(adultos)
# b) Peso médio
round(mean(adultos$weight, na.rm = TRUE), 2)
# c) Outliers do peso superiores à mediana, apenas nos selecionados
mediana_peso <- median(adultos$weight, na.rm = TRUE)
box_peso <- boxplot(adultos$weight)
sum(box_peso$out > mediana_peso)

# 4.3. Horas de exercício e nível de depressão — Kruskal-Wallis
# a) Mediana no grupo sem depressão
sem_depressao <- subset(health, depression == "none")
median(sem_depressao$exercise_hours, na.rm = TRUE)
# b) e c) Estatística e p: comparar todos os níveis na tabela completa
kruskal.test(exercise_hours ~ depression, data = health)

# 4.4. Horas de exercício e sexo — Mann-Whitney
# a) Mediana nos homens
homens_health <- subset(health, sex == "male")
median(homens_health$exercise_hours, na.rm = TRUE)
# b) e c) Estatística W e p: usar os dois sexos
# exact=FALSE mantém a aproximação usada na resposta da autoavaliação.
wilcox.test(exercise_hours ~ sex, data = health, exact = FALSE)

# 4.5. Frequência respiratória e etnia — ANOVA de Welch
# a) Média nos caucasianos
caucasianos <- subset(health, ethnicity == "white")
round(mean(caucasianos$rr, na.rm = TRUE), 1)
# Verificação das variâncias: p ~0.012, pelo que se usa Welch.
library(car)
health$ethnicity <- factor(health$ethnicity)
leveneTest(rr ~ ethnicity, data = health, center = mean)
# b) Estatística F de Welch (var.equal=FALSE é o padrão)
teste_rr <- oneway.test(rr ~ ethnicity, data = health)
teste_rr
# c) Magnitude de efeito, como na resolução dos professores
library(effectsize)
effectsize(teste_rr)

# 4.6. Risco cardiovascular médio superior a 8% — teste t unilateral
# A variável está em percentagem: referência 8, não 0.08.
teste_risco <- t.test(health$cv_risk, mu = 8, alternative = "greater")
teste_risco
# d de Cohen para uma amostra
(mean(health$cv_risk, na.rm = TRUE) - 8) / sd(health$cv_risk, na.rm = TRUE)

# 4.7. Altura e prática de exercício — Student independente
nao_exercicio <- subset(health, exercises == "N")
sim_exercicio <- subset(health, exercises == "Y")
# a) DP da altura em N
round(sd(nao_exercicio$height, na.rm = TRUE), 1)
health$exercises <- factor(health$exercises)
leveneTest(height ~ exercises, data = health, center = mean)
# b) e c) Diferença N - Y: IC e p. Levene p ~0.468.
teste_altura <- t.test(nao_exercicio$height, sim_exercicio$height, var.equal = TRUE)
teste_altura
teste_altura$conf.int
teste_altura$conf.int[2]
teste_altura$p.value

# ============================================================
# 5. BIRTH_WEIGHTS — TESTE T DE UMA AMOSTRA
# ============================================================
# Selecionar birth_weights.xlsx.
birth_weights <- read_excel(file.choose())
# 5.1. Hipóteses: H0 média <=3250 g; H1 média >3250 g.
# 5.2. Normalidade
hist(birth_weights$weight)
qqnorm(birth_weights$weight)
qqline(birth_weights$weight, col = "red")
shapiro.test(birth_weights$weight)
# 5.3. Descrição
mean(birth_weights$weight, na.rm = TRUE)
sd(birth_weights$weight, na.rm = TRUE)
sum(!is.na(birth_weights$weight))
# 5.4. Teste unilateral e d de Cohen
teste_nascimento <- t.test(birth_weights$weight, mu = 3250, alternative = "greater")
teste_nascimento
(mean(birth_weights$weight, na.rm = TRUE) - 3250) /
  sd(birth_weights$weight, na.rm = TRUE)

# ============================================================
# 6. ANOREXIA — VARIAÇÃO, TESTES EMPARELHADOS E INDEPENDENTES
# ============================================================
# Selecionar anorexial.xlsx ou anorexia.xlsx.
anorexia <- read_excel(file.choose())
str(anorexia)
# Corrigir Pre e Post caso tenham sido importadas como texto.
# Não usar as.numeric diretamente em fatores sem as.character.
anorexia$Pre <- as.numeric(gsub(",", ".", trimws(as.character(anorexia$Pre)), fixed = TRUE))
anorexia$Post <- as.numeric(gsub(",", ".", trimws(as.character(anorexia$Post)), fixed = TRUE))
# Se surgir aviso de novos NA, investigar o conteúdo antes de continuar.
anorexia$variacao <- anorexia$Post - anorexia$Pre
anorexia$Treat <- factor(anorexia$Treat)
ft <- subset(anorexia, Treat == "FT")
cbt <- subset(anorexia, Treat == "CBT")

# 6.1. Normalidade e descrição das diferenças em cada grupo
hist(ft$variacao)
qqnorm(ft$variacao)
qqline(ft$variacao)
shapiro.test(ft$variacao)
hist(cbt$variacao)
qqnorm(cbt$variacao)
qqline(cbt$variacao)
shapiro.test(cbt$variacao)
anorexia %>% group_by(Treat) %>% summarise(
  numero = n(), media = mean(variacao), desv_pad = sd(variacao))

# 6.2. Antes/depois nas mesmas pessoas e d de Cohen dz
t.test(ft$Post, ft$Pre, paired = TRUE)
mean(ft$variacao) / sd(ft$variacao)
t.test(cbt$Post, cbt$Pre, paired = TRUE)
mean(cbt$variacao) / sd(cbt$variacao)
# Alternativa equivalente: t.test(ft$variacao, mu = 0).

# 6.3. Comparar ganhos de peso entre FT e CBT
library(car)
leveneTest(variacao ~ Treat, data = anorexia, center = mean)
# Levene p ~0.540: versão com variâncias iguais, como nos professores.
t.test(variacao ~ Treat, data = anorexia, var.equal = TRUE)
# Na fórmula, NÃO acrescentar paired=FALSE: produz erro.
# Para a diferença FT-CBT explicitamente:
t.test(ft$variacao, cbt$variacao, var.equal = TRUE)

# ============================================================
# 7. HEART_RATE_LONGITUDINAL — TESTES NÃO PARAMÉTRICOS
# ============================================================
# Selecionar heart_rate_longitudinal.xlsx.
dados <- read_excel(file.choose())
dados$diferenca <- dados$sist_m1 - dados$sist_m0

# 7.1. Momento 0 versus 1 — mesmas pessoas
hist(dados$diferenca)
qqnorm(dados$diferenca)
qqline(dados$diferenca)
shapiro.test(dados$diferenca)
wilcox.test(dados$sist_m0, dados$sist_m1, paired = TRUE)
median(dados$diferenca)

# 7.2. Momentos 0 e 1 apenas em estado nutricional adequado
adequado <- subset(dados, nutritional_state == "not_poor")
hist(adequado$diferenca)
shapiro.test(adequado$diferenca)
wilcox.test(adequado$sist_m0, adequado$sist_m1, paired = TRUE)

# 7.3. Sexo no momento 0 — grupos independentes
mulheres <- subset(dados, sex == "female")
homens <- subset(dados, sex == "male")
hist(mulheres$sist_m0)
hist(homens$sist_m0)
shapiro.test(mulheres$sist_m0)
shapiro.test(homens$sist_m0)
wilcox.test(sist_m0 ~ sex, data = dados)

# 7.4. Sexo no momento 1 — grupos independentes
hist(mulheres$sist_m1)
hist(homens$sist_m1)
shapiro.test(mulheres$sist_m1)
shapiro.test(homens$sist_m1)
wilcox.test(sist_m1 ~ sex, data = dados)
# Se se pretende reproduzir exatamente os p aproximados da explicação:
# acrescentar exact=FALSE aos comandos wilcox.test anteriores.
# Nas comparações por sexo, Shapiro não rejeita normalidade neste ficheiro;
# a escolha não paramétrica acompanha a avaliação gráfica dos professores.

# ============================================================
# 8. ICU — TRÊS GRUPOS INDEPENDENTES
# ============================================================
# Selecionar icu.xlsx.
icu <- read_excel(file.choose())
icu$previous <- factor(icu$previous)

# 8.1. Distribuição global e em cada grupo
hist(icu$icu_days)
hist(icu$age)
saudaveis <- subset(icu, previous == "healthy")
nao_incapacitante <- subset(icu, previous == "chronic_disease_without_disability")
incapacitante <- subset(icu, previous == "chronic_disease_with_disability")
hist(saudaveis$icu_days)
hist(nao_incapacitante$icu_days)
hist(incapacitante$icu_days)
hist(saudaveis$age)
hist(nao_incapacitante$age)
hist(incapacitante$age)
shapiro.test(icu$age)
shapiro.test(icu$icu_days)
by(icu$age, icu$previous, shapiro.test)
by(icu$icu_days, icu$previous, shapiro.test)

# 8.2. Descrição por estado prévio
icu %>% group_by(previous) %>% summarise(
  numero = n(),
  media_idade = mean(age, na.rm = TRUE),
  dp_idade = sd(age, na.rm = TRUE),
  mediana_dias = median(icu_days, na.rm = TRUE),
  iqr_dias = IQR(icu_days, na.rm = TRUE))

# 8.3. Internamento não normal — Kruskal-Wallis
kruskal.test(icu_days ~ previous, data = icu)
# Idade: assumir normalidade nos grupos, como determina o enunciado.
library(car)
leveneTest(age ~ previous, data = icu)
summary(aov(age ~ previous, data = icu))
pairwise.t.test(icu$age, icu$previous, p.adjust.method = "holm")

# ============================================================
# 9. ALCOHOL — TABELAS, QUI-QUADRADO E FISHER
# ============================================================
# Selecionar alcohol.xlsx (não o ficheiro SAV).
alcohol <- read_excel(file.choose())

# 9.1. Tabagismo antes da gravidez e sexo do recém-nascido
tabela1 <- table(alcohol$cigb4, alcohol$sex)
tabela1
addmargins(tabela1)
# 1.1. Proporção de fumadoras entre mães de meninos (colunas)
100 * prop.table(tabela1, 2)
tabela1["Yes", "Male"] / sum(tabela1[, "Male"])
# 1.2. Contagem observada: meninas e não fumadoras
tabela1["No", "Female"]
# 1.3. Contagens esperadas sob independência
chisq.test(tabela1)$expected
# 1.4. Pearson sem correção: p ~0.631
chisq.test(tabela1, correct = FALSE)
# Apenas chisq.test(tabela1) usa Yates por defeito: p ~0.716.

# 9.2. Tabagismo no parto e escolaridade
tabela2 <- table(alcohol$typeduc, alcohol$cignow)
tabela2
100 * prop.table(tabela2, 1)
chisq.test(tabela2)$expected
# Há esperados pequenos: usar Fisher, p ~0.0180.
fisher.test(tabela2)

# Alternativa dos professores: CrossTable, que mostra vários resultados.
# Instalar gmodels apenas se optar por esta alternativa.
# install.packages("gmodels")
# library(gmodels)
# CrossTable(alcohol$cigb4, alcohol$sex, expected=TRUE, chisq=TRUE, fisher=TRUE)
# CrossTable(alcohol$typeduc, alcohol$cignow, expected=TRUE, chisq=TRUE, fisher=TRUE)

# ============================================================
# 10. ENFERMEIROS — CORRELAÇÃO E REGRESSÃO LINEAR
# ============================================================
# Selecionar enfermeiros.xlsx. Altura em METROS neste ficheiro.
enfermeiros <- read_excel(file.choose())

# 10.1. Exercício 1.1 — Diagrama de dispersão
plot(peso ~ altura, data = enfermeiros)
# 10.2. Exercício 1.2 — Distribuições das variáveis
shapiro.test(enfermeiros$peso)
shapiro.test(enfermeiros$altura)
# 10.3. Exercício 1.3 — Pearson e IC95% por defeito
cor.test(enfermeiros$peso, enfermeiros$altura)
# 10.4. Exercício 1.4 — Coeficiente de determinação
cor(enfermeiros$peso, enfermeiros$altura)^2
# 10.5. Exercício 1.5 — Peso e idade: Spearman
plot(peso ~ idade, data = enfermeiros)
shapiro.test(enfermeiros$idade)
cor.test(enfermeiros$peso, enfermeiros$idade, method = "spearman")

# 10.6. Exercício 2.1 — Ajustar o modelo e consultar os coeficientes
modelo <- lm(peso ~ altura, data = enfermeiros)
summary(modelo)
coef(modelo)
# 10.7. Exercício 2.2 — IC98% dos coeficientes
confint(modelo, level = 0.98)
# 10.8. Exercício 2.3 — R quadrado
summary(modelo)$r.squared
# 10.9. Exercício 2.4 — ANOVA e R2 pelas somas de quadrados
anova(modelo)
4939.599791 / (4939.599791 + 397.025209)
# 10.10. Exercício 2.5 — Pressupostos: resíduos e influência
par(mfrow = c(2, 2))
plot(modelo)
par(mfrow = c(1, 1))
shapiro.test(residuals(modelo))
plot(modelo, which = 4)

# ============================================================
# 11. EXAME MODELO ORIGINAL — CONTAS POSSÍVEIS SEM DADOS INDIVIDUAIS
# ============================================================
# As bases individuais do exame teórico não foram fornecidas.
# Estes comandos usam apenas as contagens e parâmetros do enunciado.

# 11.1. Questão 1 — Confirmar p do F global (difere ligeiramente do impresso)
pf(8.120, 2, 72, lower.tail = FALSE)
# Para ANOVA e Tukey com dados reais seriam necessários os dados individuais.

# 11.2. Questão 3 — Tabela adoção x literacia e percentagens
tabela_exame <- matrix(c(25, 55, 35, 35), nrow = 2, byrow = TRUE)
dimnames(tabela_exame) <- list(
  adocao = c("Adotou", "Recusou"), literacia = c("Baixa", "Alta"))
tabela_exame
100 * prop.table(tabela_exame, 2)
chisq.test(tabela_exame)
# O p recalculado (~0.0299) não coincide com o p impresso (~0.037).

# 11.3. Questão 6 — Proporção 260/400 e IC95%
prop.test(260, 400)
260 / 400
# O output real não tem o p incorretamente impresso no PDF.

# 11.4. Questão 8 — r=-0.80: R2=0.64
(-0.80)^2
# 11.5. Questão 9 — R2 pelas somas dos quadrados
(200 + 250 + 150) / (200 + 250 + 150 + 400)
# 11.6. Questão 10 — Exemplo de previsão para 60 anos e IMC 25
82 + 0.5 * 60 + 1.2 * 25
82 + 0.5 * 60 + 1.2 * 25 + 6

# ============================================================
# 12. EXAMES DE TREINO A E B — CÁLCULOS COM OS VALORES DOS ENUNCIADOS
# ============================================================
# São exercícios fictícios de treino; não usam ficheiros Excel.
# A, Q1: F e p global; B-A e C-A, Tukey pelos parâmetros apresentados.
pf(6, 2, 57, lower.tail = FALSE)
ptukey(3 / sqrt(30 / 20), 3, 57, lower.tail = FALSE)
ptukey(6 / sqrt(30 / 20), 3, 57, lower.tail = FALSE)
# A, Q3: tabela formação x adoção; esperado e Pearson.
tabela_a <- matrix(c(42, 18, 28, 32), nrow = 2, byrow = TRUE)
chisq.test(tabela_a, correct = FALSE)
chisq.test(tabela_a)$expected
# A, Q6: erro-padrão e IC95% da média.
10 / sqrt(25)
170 + c(-1, 1) * qt(0.975, 24) * 2
# A, Q8 e Q9: R2.
0.70^2
(180 + 220) / (180 + 220 + 400)
# A, Q11: d de Cohen.
(104 - 100) / 8
# B, Q1: teste emparelhado a partir das diferenças resumidas.
2 / (4 / sqrt(25))
2 * pt(-abs(2 / (4 / sqrt(25))), 24)
2 + c(-1, 1) * qt(0.975, 24) * (4 / sqrt(25))
2 / 4
# B, Q3: Fisher.
tabela_b <- matrix(c(1, 9, 7, 3), nrow = 2, byrow = TRUE)
fisher.test(tabela_b)
# B, Q6: Bernoulli, variância, DP e erro-padrão da proporção.
0.20 * 0.80
sqrt(0.20 * 0.80)
sqrt(0.20 * 0.80 / 100)
# B, Q9: R2 e r, sabendo que o declive é negativo.
720 / (720 + 1280)
-sqrt(720 / (720 + 1280))
# B, Q10: IC98% dos coeficientes, com 48 graus de liberdade.
-60 + c(-1, 1) * qt(0.99, 48) * 15
0.8 + c(-1, 1) * qt(0.99, 48) * 0.1
# B, Q11: IQR e limite superior dos outliers.
18 - 10
18 + 1.5 * (18 - 10)

# ============================================================
# 13. GUARDAR RESULTADOS E GRÁFICOS — EXEMPLOS OPCIONAIS
# ============================================================
# O código guarda-se no editor: Ficheiro > Guardar como > nome.R.
# Para consultar a pasta atual: getwd().
# Para um PDF, executar as três linhas em conjunto, com cardiology carregado.
# O PDF é gravado na pasta atual; mudar o nome para evitar substituir outro.
# pdf("Graficos_cardiology.pdf")
# hist(cardiology$HR)
# hist(cardiology$QRS)
# boxplot(cardiology$QRS)
# dev.off()
# dev.off() termina a gravação: não omitir.
# Para guardar a tabela modificada e recuperá-la sem recalcular as colunas:
# saveRDS(cardiology, "cardiology_com_IMC.rds")
# cardiology <- readRDS("cardiology_com_IMC.rds")

# FIM — Execute apenas as secções necessárias para o exercício em curso.
