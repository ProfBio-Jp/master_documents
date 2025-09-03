setwd("C:\\Users\\jpgtb\\Dropbox\\MESTRADO\\Disserta��o Jp\\Article 1 - fire\\Estatistica\\R")
library(MASS)
install.packages("MASS")
install.packages("ggplot2")
install.packages("Rcpp")
library(ggplot2)
dados <- read.table("Pt.csv", h=T, sep=";")
dados
dados <- read.table("clusters.txt", h=T)
summary(dados)
head(dados)
dados
plot(occ_v5~tsf, data=dados, xlab="TsF", ylab="Count", type="h", lend=2, lwd=15)
plot(dados)
barplot(occ_v5, )

xmod1 <- lm(occ_v5~tsf, data=dados, xlab="TsF", ylab="Count", lend=2)

#histograma de contagem
p<- read.table("Pt.csv", h=T, sep=";")

p<- within(p, {
  occ_v5<- factor(occ_v5)
  tsf<- factor(tsf)
})
p
p$bird<- 1
p$bird<- as.factor(p$bird)
p$occ_v5<- as.factor(p$occ_v5)
head(p)
summary(p)

#n�o est� dando certo

ggplot(p, aes(tsf, fill=bird) + geom_histogram(binwidth=1, stat = "count"))


#deu certo
ggplot(data=p, mapping = aes(occ_v5, fill="tsf"))+ geom_bar(stat = "count")  #espero


### comando para dividir a tela em 2 colunas e duas inhas 
par(mfrow=c(2,2))

# agora usaremos um glm com o tipo de distribuição poasson ja que a distribuição dos erroa não é normal como observado no grafico 2 anterior 

mod2 <- glm(occ_v5~tsf, family=poisson, data=dados)
plot(mod2, which=c(1,2))

# coparando os plots do modelo 1 com o modelo 2 percebemos que o modelo 2 esta mais ajudatado bem em cima da linha pontilhada no normal Q-Q. Aceitamos assim o modelo 2
summary(mod2)
anova(mod2, test="F")

#como o modelo é poasson o teste mais adequado é um chi quadrado e não o teste F O R da um sinal de alerta 
anova(mod2, test="Chi")

## o parametro de dispersão deve ser 1. Nesse caso temos uma função guarda em forma de scrip ( importante ter esses tipo de função guardads) então so chamamos a função e rodar no R "overdisp_glm.R é uma função ja salva como escript chamamos essa função para analizar se temos sobre dispersão. 
source("overdisp_glm.R")

overdisp(mod2)

### houve uma subredisperção podemos corrigir isso usando uma distribuição diferente. no caso. A quasipoisson ira estimar os valores estimados dos seus proprios dados = ele calcula o parametro de disprsão pros seus dados e utiliza ele para calcular a curva. o calculo dos parametros de disperção não gasta GL pois não entra diretamente no modelo 

mod2.q <- glm(occ_v5~tsf, family=quasipoisson, data=dados)
plot(mod2.q, which=c(1,2))
summary(mod2.q)

### quando usamos o quasipoasson esticamos a curva e ela se parece mais como uma curva normal do que uma binomial assim usamos o teste F para quasi poasson e não o Chi - Chi usamos so para binomial.
anova(mod2.q, test="F")
overdisp(mod2.q)

  ###Nao foi significativo, deveria parar por aqui. Vamos entretanto plotar o grafico para voces verem como fica.
## esse plot cerve para qualquer grafico de GLM
par(mfrow=c(1,1))

plot(occ_v5~tsf, data=dados, pch=16, bty="l", las=1, xlab= "TSF", ylab="Occurence")

C <- coef(mod2)
C

curve(C[1]+C[2]*x, add=T, col="red", lwd=2)
mod2.q$family$linkinv

#invFunc vai trazer de volta a função para a mesma escala anterior dos meus dados- o inverso da função de ligação é dada pelo comando linkinv. assim estraio ele do meu modelo e uso para fazer a curva.

#linkinv disfaz o que a função de ligação faz 
#mod2.q$family$linkinv . Dentro de mod2.q tem varias coisas uma delas é o family dentro de family tem varias coisas um delas é o linkinv que é função inversa da função usada no GLM assim não precisamos saber exatamente como faz a função inversa esse cmando ja faz.
invFunc <- mod2$family$linkinv

curve(invFunc(C[1]+C[2]*x), add=T, lwd=2, col="red")

AIC()

par(mfrow=c(1,1))

###Binomial negativa  ##USEI ELA
library(MASS)

dado1<- data.frame( 
  tsf= seq(from=min(dados$tsf), to= max(dados$tsf)))

range(dados$tsf)

mod.bn<- glm.nb(occ_v5~tsf, link=log, data=dados)
mod.bn


xweight<- seq(0,32, 1)
yweight<- predict(mod.bn, list(tsf=xweight), type="response")

plot(dados$tsf, dados$occ_v5, pch=16, xlab="TSF (years)", ylab= "Probabbility of occurrence")
lines(xweight, yweight)

dado1

ICmod.bn<- predict(mod.bn, newdata=dados, type="link", se=T)
Fmod.bn<- exp(ICmod.bn$fit)
Fupmod.bn<- exp(ICmod.bn$fit +1.96 * ICmod.bn$fit)
Flowmod.bn<- exp(ICmod.bn$fit -1.96 * ICmod.bn$fit)
plot(dados$tsf, dados$occ_v5, xlab="TSF", ylab="Occurence")
lines(dados$tsf, Fmod.bn, lty=1, col="red")
lines(dados$tsf, Fupmod.bn, lty=2, col="red")
lines(dados$tsf, Flowmod.bn, lty=2, col="red")



dado1
dados
Fupmod.bn

library(ggplot2)

ggplot(dados, aes(tsf, occ_v5)) +
  geom_ribbon(aes(ymin= Flowmod.bn, ymax= Fupmod.bn, fill="red"), alpha=.25)+
  geom_line(aes(colour="red"), size=2)+
  labs(x= "TSF (years)", y="Predicted occurence")


overdisp(mod.bn)

plot(occ_v5~tsf, data=dados, pch=16, bty="l", las=1, xlab= "TSF", ylab="Occurence")
Cmod.bn<- coef(mod.bn)
Cmod.bn
curve(Cmod.bn[1]+Cmod.bn[2]*x, add=T, col="red", lwd=2)
mod.bn$family$linkinv
invFunmod.bn <- mod.bn$family$linkinv
curve(invFunmod.bn(Cmod.bn[1]+Cmod.bn[2]*x), add=T, lwd=2, col="red")

summary(mod.bn)

anova(mod.bn, test="Chi")

AIC(mod.bn)

drop1(mod.bn, test="Chisq")

###---------------------------------------------------------------------
### Binomial negativa com probabilidade
###---------------------------------------------------------------------

dat<- read.table("Pt.csv", h=T, sep=";")
library(foreign)
library(ggplot2)
library(MASS)
dat
dat$Bicho<- 1
dat$bird<-1
dat$Bicho<- as.numeric(dat$Bicho)
dat

dat


attach(dat)

dat$Bicho<- factor(dat$Bicho)
is.factor(dat$Bicho)


dat<- within(dat, {
  Bicho< - as.factor(Bicho, levels = 1, labels= "Geo")
  id<- factor(id)
   })

summary(dat)
dat$bird<- as.factor(dat$Bicho)

class(dat$Bird)
class(dat$id)


#dat1<- read.dta("http://www.ats.ucla.edu/stat/stata/dae/nb_data.dta")
#dat1
#dat1 <- within(dat1, {
  #prog <- factor(prog, levels = 1:3, labels = c("General", "Academic", "Vocational"))
  #id <- factor(id)
#})

#ggplot(dat1, aes(daysabs, fill = prog)) +
  #geom_histogram(binwidth=1) +
  #facet_grid(prog ~ ., margins=TRUE, scales="free")

ggplot(dat, aes(tsf, fill= Bicho)) +
  geom_histogram(binwidth = 1) +
  facet_grid(Bicho~., margins=T, scales="free")


with(dat, tapply(tsf, Bicho, function(x) {
 sprintf("M (SD) = %1.2f (%1.2f)", mean(x), sd(x))
}))


dat


m1<- glm.nb(occ_v5~tsf, data=dat)
summary(m1)

m3<- glm(occ_v5~tsf, family="poisson", data=dat)

X2<- 2* (logLik(m1)- logLik(m3))
X2

pchisq(X2, df=1, lower.tail = F)

est<- cbind(Estimate= coef(m1), confint(m1))
est

exp(est)




newdata1<-read.csv("Pt.csv", sep=";")

newdata1$occ<- dados$occ_v5
 
names(newdata1)[2]<- "Bird"
newdata1$Bird<- "G. poeciloptera"

newdata1$Bird<- factor(newdata1$Bird)
is.factor(newdata1$Bird)

newdata1

###################################
### Aqui que est� certo!!##########
###################################
setwd("C:\\Users\\jpgtb\\Dropbox\\MESTRADO\\Disserta��o Jp\\Article 1 - fire\\Estatistica\\R")

dados <- read.table("Pt.csv", h=T, sep=";")

library(foreign)
library(ggplot2)
library(MASS)


newdata1<-read.csv("Pt.csv", sep=";")
newdata1$occ<- dados$occ_v5
names(newdata1)[2]<- "Bird"
newdata1$Bird<- "G. poeciloptera"
newdata1$Bird<- factor(newdata1$Bird)
is.factor(newdata1$Bird)
head(newdata1)

dat<- read.table("Pt.csv", h=T, sep=";")
dat$G.poeciloptera<- 1
dat$G.poeciloptera<- as.numeric(dat$G.poeciloptera)
head(dat)
attach(dat)
dat$G.poeciloptera<- factor(dat$G.poeciloptera)
is.factor(dat$G.poeciloptera)

dados <- read.table("Pt.csv", h=T, sep=";")
dados1 <- read.table("Pt_sem20.csv", h=T, sep=";")  ##COrre��o
dados1

mod.bn<- glm.nb(occ_v5~tsf, link=log, data=dados1)
mod.bn2<- glm.nb(occ_v5~tsf, area, link=log, data=dados1) ##Corre��o
mod.bn3<- glm.nb(occ_v5~area, tsf, link=log, data=dados1)
mod.bn4<- glm.nb(occ_v5~area + tsf, link=log, data=dados1)
mod.bn5<- glm.nb(occ_v5~tsf + area, link=log, data=dados1)

summary(mod.bn2)
summary(mod.bn)
summary(mod.bn3)
summary(mod.bn4)
summary(mod.bn5)

newdata2<- dat<- data.frame(
  tsf= seq(from=min(dat$tsf), to=max(dat$tsf)),
  G.poeciloptera= dat$G.poeciloptera)


newdata2<- newdata1<- cbind(newdata1, predict(mod.bn, newdata1, type="link", se.fit=T))
newdata2<- newdata1<- within(newdata1,{
  occ<- exp(fit)
  LL<- exp(fit - 1.96* se.fit)
  UL<- exp(fit + 1.96* se.fit)
})


head(newdata1)
ggplot(newdata1, aes(tsf, occ)) +
  geom_ribbon(aes (ymin=LL, ymax=UL, fill=Bird), alpha=.25) +
  geom_line(aes(colour = Bird), size=2) +
  labs(x="TSF (years)", y="Predicted Occurrence")


##CORRE��O###############

newdata2<- cbind(newdata1, predict(mod.bn2, newdata2, type="link", se.fit=T))
newdata2<- within(newdata1,{
  occ<- exp(fit)
  LL<- exp(fit - 1.96* se.fit)
  UL<- exp(fit + 1.96* se.fit)
})

newdata2
ggplot(newdata2, aes(tsf, occ)) +
  geom_ribbon(aes (ymin=LL, ymax=UL, fill=Bird), alpha=.25) +
  geom_line(aes(colour = Bird), size=2) +
  labs(x="TSF (years)", y="Predicted Occurrence")

########################

## OUTRA FORMA 
ggplot(newdata1, aes(tsf, occ)) +
  geom_ribbon(aes (ymin=LL, ymax=UL), alpha=.25) +
  geom_line() +
  labs(x="TSF (years)", y="Predicted Occurrence")

na.omit(newdata1)




###-------------------
###AJUDA DIOGAO

library(ggplot2)  
install.packages(repmis)

library(repmis)
library(mgcv)

med<- sum(dados$occ_v5_p)/119

dados$occ_v5_p = dados$occ_v5/sum(dados$occ_v5)

g0<- ggplot(dados, aes(x=tsf, y=occ_v5_p))
g0 
 glmd<-g0+geom_point()+geom_smooth(method="glm", method.args=list(family="poisson"), se=TRUE) +ggtitle("Poisson")
glmd

##histograma

dados$occ_v5<- as.factor(dados$occ_v5)
class(dados$occ_v5)

g0<- ggplot(data=dados, aes(x=tsf))
g0

g1<- g0+ geom_histogram(fill=occ_v5 colour="black",) +theme_bw() + labs(x="TSF (years)", y= "Count")
g1

g_sites<- g1+facet_wrap(~tsf)
g_sites

g2<- g0+geom_density(fill="grey", colour="black")
g2

g_sites1<- g2+facet_wrap(~tsf)
g_sites1

g_group<- ggplot(dados, aes(occ_v5, group=tsf)) + geom_density()
g_group

g_group1<- ggplot(dados, aes(occ_v5, colour= tsf, fill=tsf)) + geom_density(alpha=0.2)
g_group1

dados

g0 + geom_histogram()
g_sites<- g0
g1<-g0 +geom_histogram(fill="grey",colour="black",binwidth=1) + theme_bw()
g1
dados
g00<- ggplot(data=dados, aes(y=occ_v5, x = tsf)) +
          geom_histogram(aes(y=..density..)) 
g00
      stat_function( fun=dpois, args = list(lambda = med))    
g1
warnings()  



###-------------------------------------------------------------------
### Generalized Additive Mixed Model
###-------------------------------------------------------------------

install.packages("mgcv")

###-------------------------------------------------------------------
### Zero-inflated negative binomial
###-------------------------------------------------------------------

install.packages("pscl")

library(pscl)
library(ggplot2)
dad<- read.csv("Pt.csv", sep=";", header= T)
dad<- within(dad, {
  occ_v5<- factor(occ_v5)
  tsf<- factor(tsf)
})

summary(dad)
t stat
tstat

## histogram with x axis in log10 scale  --> NAO CONSEGUI
ggplot(zinb, aes(count, fill = camper)) +
  geom_histogram() +
  scale_x_log10() +
  facet_grid(camper ~ ., margins=TRUE, scales="free_y")


m1<- zeroinfl(occ_v5~tsf | tsf, data=dad, dist="negbin", y=T) # <- n�o consegui



####################### 
####RESUMO CORRE��O####
#######################
###TIRANDO TSF = 20####

setwd("C:\\Users\\jpgtb\\Dropbox\\MESTRADO\\Disserta��o Jp\\Article 1 - fire\\Estatistica\\R")

library(foreign)
library(ggplot2)
library(MASS)

dados1 <- read.table("Pt_sem20.csv", h=T, sep=";")  ##COrre��o
names(dados1)[4]<- "Bird"
head(dados1)

mod.bn2<- glm.nb(occ_v5~tsf, area, link=log, data=dados1) ##Corre��o_�rea
mod.bn22<- glm.nb(occ_v5~tsf, link=log, data=dados1)

summary(mod.bn2)
summary(mod.bn22)

newdata2<- dados1<- cbind(dados1, predict(mod.bn2,dados1,type="link",se.fit=T))
newdata2<- dados1<- within(dados1,{
  occ<- exp(fit)
  LL<- exp(fit - 1.96* se.fit)
  UL<- exp(fit + 1.96* se.fit)
})

ggplot(newdata2, aes(tsf, occ)) +
  geom_ribbon(aes (ymin=LL, ymax=UL, fill=Bird), alpha=.25) +
  geom_line(aes(colour = Bird), size=2) +
  labs(x="TSF (years)", y="Predicted Occurrence")

###sem �rea##
newdata22<- dados1<-cbind(dados1, predict(mod.bn22,dados1,type="link",se.fit=T))
newdata22<- dados1<- within(dados1,{   #n�o entendi o erro#
  occ<- exp(fit)
  LL<- exp(fit - 1.96* se.fit)
  UL<- exp(fit + 1.96* se.fit)
})


ggplot(newdata22, aes(tsf, occ)) +
  geom_ribbon(aes (ymin=LL, ymax=UL, fill=Bird), alpha=.25) + ##n�o mudou nada
  geom_line(aes(colour = Bird), size=2) +
  labs(x="TSF (years)", y="Predicted Occurrence")

##outra forma
ggplot(newdata2, aes(tsf, occ)) +
  geom_ribbon(aes (ymin=LL, ymax=UL), alpha=.25) +
  geom_line() +
  labs(x="TSF (years)", y="Predicted Occurrence")

#################
####com TSF=20###
dados <- read.table("Pt.csv", h=T, sep=";")
head(dados)
mod.bn<- glm.nb(occ_v5~tsf, area, link=log, data=dados)
mod.bnn<-glm.nb(occ_v5~tsf, link=log, data=dados)

newdata1<- dados<- cbind(dados, predict(mod.bn,dados,type="link",se.fit = T))
newdata1<- dados<- within(dados,{
  occ<- exp(fit)
  LL<- exp(fit - 1.96* se.fit)
  UL<- exp(fit + 1.96* se.fit)
})

ggplot(newdata1, aes(tsf, occ)) +
  geom_ribbon(aes (ymin=LL, ymax=UL, fill=Bird), alpha=.25) +
  geom_line(aes(colour = Bird), size=2) +
  labs(x="TSF (years)", y="Predicted Occurrence")

newdata11<- dados<- cbind(dados, predict(mod.bnn,dados,type="link",se.fit = T))
newdata11<- dados<- within(dados,{
  occ<- exp(fit)
  LL<- exp(fit - 1.96* se.fit)
  UL<- exp(fit + 1.96* se.fit)
})

ggplot(newdata11, aes(tsf, occ)) +
  geom_ribbon(aes (ymin=LL, ymax=UL, fill=Bird), alpha=.25) +
  geom_line(aes(colour = Bird), size=2) +
  labs(x="TSF (years)", y="Predicted Occurrence")


dados
dados1
