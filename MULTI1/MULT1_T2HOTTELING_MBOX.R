##Teste de m?dias com vari?ncia conhecida
## Matriz de dados importada do excel

setwd("C:/Users/Labes/OneDrive/Área de Trabalho/DIRETORIO/MULTI1")
library(readxl)
T2Ex2 <- read_excel("T2Ex2.xlsx")

X = T2Ex2
print(X)
sigma1 = matrix(c(20,100,100,1000),nrow = 2,ncol=2 )
sigma1

## Inversa de sigma1
invsigma1=solve(sigma1) 
invsigma1

## Vetor de m?dias amostrais
xbarra=colMeans(X)
xbarra

##Vetor a ser testado mi_zero
mu = c(70,170)

##Transforma??o em matrizes para o c?lculo 
mu=matrix(mu)
dim(mu)
dim(xbarra)

##Diferen?a entre a m?dia e o vetor mi_zero
dif=xbarra-mu
dif

##C?lculo da estat?stica Z2
Z2 = 20*(crossprod(dif,invsigma)%*%dif)
Z2

## ou
Z2 = 20*((t(dif)%*%invsigma)%*%dif)
Z2

## p-valor
pvalor = pchisq(Z2,2)
pvalor

## Teste de m?dias com vari?ncia desconhecida

## Matriz de covari?ncias
sigma2 = var(X)

## Inversa de sigma2
invsigma2=solve(sigma2) 
invsigma2

##C?lculo da estat?stica T2
T2 = 20*(crossprod(dif,invsigma2)%*%dif)

## ou
T2 = 20*((t(dif)%*%invsigma2)%*%dif)
T2

## Calculo do valor de comparacao: n*{(n-1)*p/(n-p)}*F(0.95,p,n-p)
estat = 20*qf(0.05,2,1)
estat

## Calculo com o pacote DescTools - o resultado da o valor do F
library(DescTools)
HotellingsT2Test(X, mu = mu )

HotellingsT2Test
## Calculo com o pacote MVTests - da o resultado do T2 e do F
library(MVTests)
restest=OneSampleHT2(X, mu, alpha = 0.05)
print(restest)

#--------------------- TESTES T2 E MBOX --------------------

#O TESTE T2 SO É VALIDO SE AS MATRIZES DE COVARIANCIA SÃO IGUAIS, PARA ISSO USA-SE O TESTE M DE BOX (BOXM)

#setwd("C:/Users/Labes/OneDrive/Área de Trabalho/DIRETORIO/MULTI1") MUDAR WD

library(readxl)
Milho <- read_excel("Milho.xlsx") #COLOQUE O BANCO DE DADOS MILHO NO DIRETÓRIO

dados <- Milho[,1:2]
G <- Milho$G

#TESTE DE HOTTELING P/ DUAS AMOSTRAS
TS <- TwoSamplesHT2(dados, G ,alpha = 0.05, Homogenity = TRUE)
summary(TS)

# TESTE M DE BOX
box <- BoxM(dados, G)
summary(box)

