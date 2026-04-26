##################
### Introdução ###
##################

### lendo a tabela ###

mb = read.table("tabela_mb.csv", head=TRUE, sep=";", dec=".")

### extraindo vetores ###

civil = mb$civil

instru = mb$instrucao

### Tabulando dados ###

table(civil)

table(instrucao)

### Graficos de Barras e Colunas
barplot(civil)

### Grafico de Setores
pie(civil)

### Grafico de pontos
plot(salario)

### Histogramas
hist(salario)

########################
### Medidas Centrais ###
########################

vetor = c(16, 22, 23, 28, 29, 29, 30, 30, 30, 31, 35, 37, 40, 43, 55)

### Media
mean(vetor)

### Mediana
median(vetor)

### "Moda"
table(vetor)

## Exemplo 4 - Média ponderada ##

empregados = c(30, 50, 40)
salario = c(1000, 1300, 1700)

med_pond = sum(empregados*salario)/sum(empregados); med_pond



## Exemplo 5 - Média para dados agrupados ##

bounds = c(40, 50, 60, 70, 80, 90, 100, 110)
freq = c(1, 3, 5, 20, 11, 8, 2)

ponto_medio = (bounds[-length(bounds)]+ bounds[-1])/2

med_group = sum(ponto_medio*freq)/sum(freq); med_group

### Medidas de Dispersão ###

vec06 = c(60, 62, 65, 65, 66, 68, 70, 70, 72, 73, 74, 74, 74, 75, 76, 77, 77, 77, 
          80, 80, 81, 81, 81, 81, 83, 85, 86, 86, 86, 87, 87, 88, 89, 89, 89, 89, 
          89, 90, 90, 91, 91, 91, 91, 91, 93, 93, 95, 96, 96, 98, 98, 100, 101, 
          101, 102, 103, 103, 105, 107, 108, 110, 111, 113 )


summary(vec06)

median(vec06)
mean(vec06)
var(vec06)
sd(vec06)

max(vec06)
min(vec06)
quantile(vec06)

Amp = max(vec06) - min(vec06); Amp

## Amplitude Interquartilica
DI = quantile(vec06)[4] - quantile(vec06)[2]; DI

## Coeficiente de Variação
CV = sd(vec06)/mean(vec06); CV


## histograma
hist(vec06, main="Histograma - Exemplo 06")

## histograma com media e mediana destacadas
hist(vec06, main="Histograma - Exemplo 06")
abline(v=mean(vec06), col="red")         
abline(v=median(vec06), col="blue") 
legend("topright", lty=c(1,1), legend=c("Média", "Mediana"),
       col=c("red", "blue"),box.lty=0, cex=1)

#################################################
## Boxplots, Histogramas, Assimetria e Curtose ##
#################################################

# 1. DADOS (Organizados em objetos claros)
tarde = c(12,19,24,25,26,26,26,26,29,30,32,32,33,33,40,40,40,40,40,41,42,42,42,42,43,43,43,43,43,44,45,47,47,48,48,48,50,50,50,52,52,53,53,60,60,60,60,60,60,60,60,61,61,64,68,72,72,72,75,75,80,95)
noite = c(05,18,18,22,22,23,30,32,40,40,40,41,41,42,42,43,45,45,45,45,47,47,48,48,51,52,52,53,53,60,60,60,60,60,60,60,60,62,62,62,63,63,63,64,65,65,66,68,70,70,70,70,72,72,72,72,74,75,75,80,80,82,83,85,88,95)

# 2. RESUMO ESTATÍSTICO (O essencial)
summary(tarde)
summary(noite)

# Coeficiente de Variação (CV) - Quanto maior, mais dispersos os dados
cv_tarde = sd(tarde)/mean(tarde); cv_tarde
cv_noite = sd(noite)/mean(noite); cv_noite

# 3. VISUALIZAÇÃO COMPARATIVA (Boxplot)
# Comparar os dois grupos lado a lado é a melhor forma de estudar dispersão
boxplot(tarde, noite, names=c("Tarde", "Noite"), col=c("lightblue", "lightgreen"), main="Comparação de Turnos")
points(c(mean(tarde), mean(noite)), pch=18, col="red", cex=1.5) # Adiciona a média como um diamante vermelho

# 4. HISTOGRAMA COMPLETO (Função de estudo)
# Em vez de repetir código, vamos criar uma lógica padrão para o histograma
plot_hist <- function(dados, titulo) {
  hist(dados, prob=TRUE, main=titulo, xlab="Valores", ylab="Densidade", col="gray90")
  lines(density(dados), col="purple", lwd=2)      # Curva de densidade
  abline(v=mean(dados), col="red", lwd=2)         # Linha da Média
  abline(v=median(dados), col="blue", lwd=2, lty=2) # Linha da Mediana (tracejada)
  legend("topright", legend=c("Média", "Mediana"), col=c("red", "blue"), lty=1:2, bty="n")
}

plot_hist(tarde, "Distribuição - Tarde")
plot_hist(noite, "Distribuição - Noite")

# 5. ASSIMETRIA E CURTOSE (Usando pacotes especializados)
# Para fins de estudo, é melhor usar o pacote 'moments' do que calcular na mão
if(!require(moments)) install.packages("moments")
library(moments)

#Assimetria
skewness(tarde) # > 0 (Direita/Positiva), < 0 (Esquerda/Negativa)

#Curtose
kurtosis(tarde) # > 3 (Leptocúrtica/Pontiaguda), < 3 (Platicúrtica/Achatada)

################################################
### Análise de dados bivariado QUALI X QUALI ###
################################################

# 1. CRIAÇÃO DOS DADOS
# Exemplo 1: Economia e Administração
curso1 = c(rep("Economia", 120), rep("Administração", 80))
sexo1  = c(rep("Masculino", 85), rep("Feminino", 35), rep("Masculino", 55), rep("Feminino", 25))
dados1 = data.frame(Curso = curso1, Sexo = sexo1)

# 2. ANÁLISE DESCRITIVA (Tabelas e Proporções)
# Tabela de Contingência (Frequência Absoluta)
tab1 = table(dados1$Curso, dados1$Sexo)
print(tab1)

# Proporções por Gênero (Frequência Relativa por Coluna)
# margin=2 indica que queremos que cada coluna (Sexo) some 100%
prop_tab1 = prop.table(tab1, margin = 2)
print(prop_tab1)

# 3. VISUALIZAÇÃO ESTATÍSTICA
# Função simplificada para gerar o gráfico de barras empilhadas
plot_associacao <- function(tabela, titulo) {
  par(mar=c(5, 4, 4, 8)) # Ajusta margem para a legenda caber fora
  barplot(tabela, 
          main = titulo, 
          col = c("steelblue", "coral"),
          legend.text = TRUE,
          args.legend = list(x = "right", inset = c(-0.35, 0), bty = "n"))
}

plot_associacao(prop_tab1, "Distribuição: Curso x Gênero")

# 4. MEDIDAS DE ASSOCIAÇÃO (O jeito inteligente)
# Em vez de calcular desvios um por um, usamos o teste Qui-quadrado direto
res_teste = chisq.test(tab1)

# Extraindo os valores principais
qui2 = as.numeric(res_teste$statistic) # O valor do Qui-Quadrado (X²)
p_valor = res_teste$p.value             # Se < 0.05, existe associação
observados = res_teste$observed         # Valores reais
esperados = res_teste$expected          # Valores que ocorreriam se não houvesse associação

# Coeficiente de Contingência C (Mede a força da associação)
C = sqrt(qui2 / (qui2 + sum(tab1)))
cat("Qui-quadrado:", qui2, "\nCoeficiente C:", C, "\nP-valor:", p_valor)

## Qui-quadrado: Mede a discrepância total entre o que você observou e o que seria esperado caso não houvesse nenhuma associação (quanto mais próximo de zero, menor a diferença).
## Coeficiente C: Quantifica a força da relação entre as variáveis em uma escala de 0 a 1; aqui, o valor próximo a zero indica uma associação extremamente fraca ou inexistente.
## P-valor: Indica a probabilidade de os resultados serem fruto do acaso; como é alto (0,87), você conclui que não há evidência estatística de associação entre as variáveis.

#################################################
### Análise de dados bivariado QUALI X QUANTI ###
#################################################
## Exemplo 1 do Slide

tab = read.table("tabela_mb.csv", head=TRUE, sep=";", dec=".")
salario = tab$salario
instrucao = tab$instrucao

# a função tapply ajuda a calcular para a variavel quantitativa
# qualquer função sobre as categorias da qualitativa
# O uso é: tapply(Quantitativa, Qualitativa, Nome da função do R)

tapply(salario, instrucao, summary)

tapply(salario, instrucao, sd)

## Boxplot comparativo

boxplot(salario ~ instrucao)

## Medida de associação
var_i = tapply(salario, instrucao, var)
var_i

n_i = tapply(salario, instrucao, length)
n_i

var_bar = sum(var_i*n_i)/sum(n_i)
var_bar

var(salario)

R2 = 1 - var_bar/var(salario)
R2

##################################################
### Análise de dados bivariado QUANTI X QUANTI ###
##################################################
### Conjunto A - correlação positiva forte
x=c(1:10)
y=c(2,0,6,3,9,4,10,8,12,8)

plot(x,y, main="Diagrama de Dispersão - Conjunto A")

cor(x,y)

# para plotar a tal "reta imaginária"
lm(y~x)
abline(lm(y~x), col="red")



### Conjunto B - correlação negativa forte
x=c(1:10)
y=c(8,12,8,10,4,9,3,6,0,2)

plot(x,y, main="Diagrama de Dispersão - Conjunto B")

cor(x,y)

lm(y~x)
abline(lm(y~x), col="red")



### Conjunto C- correlação nula
x=c(1:10)
y=c(3,1,6,4,3,2,6,4,3,2)

plot(x,y, main="Diagrama de Dispersão - Conjunto C")

cor(x,y)

lm(y~x)
abline(lm(y~x), col="red")



### Conjunto D - correlação positiva fraca
x=c(1:10)
y=c(6,3,5,7,2,11,9,3,6,8)

plot(x,y, main="Diagrama de Dispersão - Conjunto D")

cor(x,y)

lm(y~x)
abline(lm(y~x), col="red")



### Conjunto E - correlação positiva forte
x=c(1:10)
y=c(2,6,5,8,6,9,10,8,12,10)

plot(x,y, main="Diagrama de Dispersão - Conjunto E")

cor(x,y)

lm(y~x)
abline(lm(y~x), col="red")



### Conjunto F - correlação positiva perfeita
x=c(1:10)
y=c(3:12)

plot(x,y, main="Diagrama de Dispersão - Conjunto F")

cor(x,y)

lm(y~x)
abline(lm(y~x), col="red")


