
setwd("C:\\Users\\Windows\\Dropbox\\Dissertação Jp\\Article 2 - testosterone\\Results")



dados<-read.table("Season_male.csv", h=T, sep=";")
head(dados)
dados$Season[dados$Season==1]<- "B"
dados$Season[dados$Season==0]<- "NB"
dados
par(mfrow=c(1,2))

b<- boxplot(Dosagem~Season, data=dados, xlab="Season", ylab="Testosterone (ng/ml)",
            col="lightgray")
boxplot(Dosagem~Season, data=dados, xlab="Season", ylab="Testosterone (ng/ml)", col="lightgray")
text(1:length(b$n), b$stats[5,]+1, paste("n=", b$n)) # n amostral
means <- tapply(dados$Dosagem, dados$Season, mean) #add média
points(means, col="black", pch=18, cex=2) #add média

tapply(dados$Dosagem, dados$Season, mean)
tapply(dados$Dosagem, dados$Season, sd)
tapply(dados$Dosagem, dados$Season, var)
tapply(dados$Dosagem, dados$Season, FUN = length) 

var.test(Dosagem~Season, data=dados)

t.test(Dosagem~Season, data=dados, var.equal=F, alternative="g")



######################################################################
###SEXO
######################################################################

dados1 <- read.table("sex.csv", h=T, sep=";")
head(dados1)

b1<- boxplot(Dosagem~sexo, data=dados1, xlab= "Sex", ylab="Testosterone (ng/ml)", col="lightgrey")
boxplot(Dosagem~sexo, data=dados1, xlab= "Sex", ylab="Testosterone (ng/ml")
means1 <- tapply(dados1$Dosagem, dados1$sexo, mean) #add média
text(1:length(b1$n), b1$stats[5,]+1, paste("n=", b1$n), adj=c(NA,-2))
points(means1, col="black", pch=18, cex=2) #add média

dados1

tapply(dados1$Dosagem, dados1$sexo, mean)
tapply(dados1$Dosagem, dados1$sexo, sd)
tapply(dados1$Dosagem, dados1$sexo, var)

var.test(Dosagem~sexo, data=dados1)

t.test(Dosagem~sexo, data=dados1, var.equal=F, alternative="less", conf.level=0.95)
confint(Dosagem~sexo, data=dados1, var.equa)

text(1:length(b1$n), b1$stats[5,]+1, paste("n=", b1$n))
par(mfrow=c(1,2))

########################
###Mann-Whitney U-test##
########################

###### MACHOS ENTRE TEMPORADAS

dadosM<-read.table("Season_male.csv", h=T, sep=";")
head(dadosM)
dadosM$Season[dadosM$Season==1]<- "B"
dadosM$Season[dadosM$Season==0]<- "NB"
dadosM

wilcox.test(Dosagem ~ Season, data=dadosM, a="g") 

tapply(dadosM$Dosagem, dadosM$Season, mean)
tapply(dadosM$Dosagem, dadosM$Season, sd)
tapply(dadosM$Dosagem, dadosM$Season, var)
tapply(dadosM$Dosagem, dadosM$Season, FUN = length) 
  
   ##MACHOS ENTRE TEMPORADAS - SEM OUTLIER

   dadosM1<- subset(dadosM, Dosagem<9)
   head(dadosM1)
   dadosM1$Season[dadosM1$Season==1]<- "B"
   dadosM1$Season[dadosM1$Season==0]<- "NB"
  
    wilcox.test(Dosagem ~ Season, data=dadosM1, a="g") 
  
    tapply(dadosM1$Dosagem, dadosM1$Season, mean)
    tapply(dadosM1$Dosagem, dadosM1$Season, sd)
    tapply(dadosM1$Dosagem, dadosM1$Season, var)
    tapply(dadosM1$Dosagem, dadosM1$Season, FUN = length) 


###### FEMEAS ENTRE TEMPORADAS

dadosF<-read.table("Season_female.csv", h=T, sep=";")
head(dadosF)
dadosF$Season[dadosF$Season==1]<- "B"
dadosF$Season[dadosF$Season==0]<- "NB"
dadosF

wilcox.test(Dosagem ~ Season, data=dadosF, a="g") 

tapply(dadosF$Dosagem, dadosF$Season, mean)
tapply(dadosF$Dosagem, dadosF$Season, sd)
tapply(dadosF$Dosagem, dadosF$Season, var)
tapply(dadosF$Dosagem, dadosF$Season, FUN = length)
  

###### MACHO X FEMEA - PERÍODO REPRODUTIVO

dadosMFBNB<- read.table("sex_season.csv", h=T, sep=";")
dadosMFBNB
dadosMFB<- subset(dadosMFBNB, season=="B")
tail(dadosMFB)
head(dadosMFB)

wilcox.test(Dosagem ~ sexo, data=dadosMFB, a="l")

tapply(dadosMFB$Dosagem, dadosMFB$sexo, mean)
tapply(dadosMFB$Dosagem, dadosMFB$sexo, sd)
tapply(dadosMFB$Dosagem, dadosMFB$sexo, var)

    #### MACHO X FÊMA - PERÍODO REPRODUTIVO SEM OUTLIER
    dadosMFB1<- subset(dadosMFB, Dosagem<9)
    
    wilcox.test(Dosagem ~ sexo, data=dadosMFB1, a="l")
    
    tapply(dadosMFB1$Dosagem, dadosMFB1$sexo, mean)
    tapply(dadosMFB1$Dosagem, dadosMFB1$sexo, sd)
    tapply(dadosMFB1$Dosagem, dadosMFB1$sexo, var)


###### MACHO X FEMEA - ERRADO

dadosMF <- read.table("sex.csv", h=T, sep=";")
head(dadosMF)

wilcox.test(Dosagem ~ sexo, data=dadosMF, a="l")

tapply(dadosMF$Dosagem, dadosMF$sexo, mean)
tapply(dadosMF$Dosagem, dadosMF$sexo, sd)
tapply(dadosMF$Dosagem, dadosMF$sexo, var)

    ##MACHO X FEMEA - SEM OUTLIER
    dadosMF1<- subset(dadosMF, Dosagem<9)
    head(dadosMF1)
    
    wilcox.test(Dosagem ~ sexo, data=dadosMF1, a="l")
    
    tapply(dadosMF1$Dosagem, dadosMF1$sexo, mean)
    tapply(dadosMF1$Dosagem, dadosMF1$sexo, sd)
    tapply(dadosMF1$Dosagem, dadosMF1$sexo, var)

    
    
