rm(list=ls())
require(ordinal)
require(readxl)
require(MASS)
require(vegan)
require(hnp)
ilogit <- function(x){ return( exp(x)/(1+exp(x)) ) }
deltaAIC <- function(x, plot=F, threshold=2, silent=F){
  if(class(x)!='list'){
    stop('First argument must be a list of models from which AIC can be extracted.')
  }else{
    aics  <- sapply(x,AIC)
    daics <- aics - min(aics)
    if(!silent) cat(' Best model: Model', which(daics==0), '\n','Other plausible models: Model(s)', which(daics>0 & daics<=threshold))
    if(plot){
      waics <- exp(-daics/2)/sum(exp(-daics/2))
      x2 <- data.frame(Model=paste('Model',1:length(waics)),WAIC=waics )
      
      x2 <- x2[order(x2$WAIC,decreasing=T),]
      
      par(mar=c(4.5,4.5,1,1))
      plot( x2$WAIC, type='h', xlab='Models', ylab='Akaike weight',xaxt='n')
      axis(1,at=1:length(waics),labels=x2$Model, cex.axis=0.7)
    }
    if(!silent) cat('\n Delta AICs:\n',round(daics,2) )
  }
  return(daics)
}
  rmultinom2 <- function(x){
  ret <- c()
  for(i in 1:nrow(x)){
    ret <- rbind( ret, t(rmultinom(1,1,x[i,])) )
  }
  return(ret)
}

### Data
dados <- read_excel('pasta.xlsx', sheet='DADOS')
str(dados)
dados$PESCADOR <- as.factor(dados$PESCADOR)
dados$LOCAL    <- as.factor(dados$LOCAL)
dados$SOMA.O   <- as.ordered(dados$SOMA)
dados$ITEM1 <- factor(dados$ITEM1, levels=1:5)
dados$ITEM2 <- factor(dados$ITEM2, levels=1:5)
dados$ITEM3 <- factor(dados$ITEM3, levels=1:5)
dados$ITEM4 <- factor(dados$ITEM4, levels=1:5)
dados$ITEM5 <- factor(dados$ITEM5, levels=1:5)
dados$ITEM6 <- factor(dados$ITEM6, levels=1:5)
dados$ITEM7 <- factor(dados$ITEM7, levels=1:5)
dados$ITEM8 <- factor(dados$ITEM8, levels=1:5)
dados$ITEM9 <- factor(dados$ITEM9, levels=1:5)
dados$NCE <- ifelse(dados$SOMA<=2,"incipiente",ifelse( dados$SOMA==3 | dados$SOMA==4, "intermediario", "avancado"))
dados$NCE <- ordered(dados$NCE, levels=c("incipiente","intermediario","avancado"))

### Limpeza
aggregate(EXPERIENCIA~PESCADOR,data=dados, unique)
aggregate(BIODIVERSIDADE~PESCADOR,data=dados, unique)
aggregate(TECNICAS~PESCADOR,data=dados, unique)

dados <- as.data.frame(dados)

# Dados reduzidos (apenas a primeira vez que cada pescador aparece)
dados.red <- c()
for( red.obs in unique(dados$PESCADOR) ){
  dados.red <- rbind(dados.red, dados[ dados$PESCADOR == red.obs, ][1,])
}

dados.red <- as.data.frame( dados.red )
unname(table(dados$PESCADOR)) == dados.red[ order(dados.red$PESCADOR), ]$BIODIVERSIDADE


##### Q1
q1.buna <- subset(dados.red, dados.red$LOCAL==levels(dados.red$LOCAL)[1])
q1.peru <- subset(dados.red, dados.red$LOCAL==levels(dados.red$LOCAL)[2])
q1.prel <- subset(dados.red, dados.red$LOCAL==levels(dados.red$LOCAL)[3])
q1.riov <- subset(dados.red, dados.red$LOCAL==levels(dados.red$LOCAL)[4])

# pdf('itens.pdf', width=9, height=7)
barplot( 
  rbind( 100*table(q1.buna$ITEM1)/sum(table(q1.buna$ITEM1)), 
         100*table(q1.peru$ITEM1)/sum(table(q1.peru$ITEM1)),
         100*table(q1.prel$ITEM1)/sum(table(q1.prel$ITEM1)),
         100*table(q1.riov$ITEM1)/sum(table(q1.riov$ITEM1)),
         100*table(dados.red$ITEM1)/sum(table(dados.red$ITEM1))
  ),
  beside =T, col=c('deeppink3','goldenrod1','darkturquoise','green4', 'black'), 
  ylab='Percentual de respostas', xlab='Nível de concordância',
  main=paste('Item 1 \n')
)
abline( h=100*seq(0,1,0.1), col=grey(0.7,alpha=0.4), lty=2 )
legend("bottomright", legend=c('B. Una', 'Peruíbe', 'Prelado', 'Rio Verde', 'Total'),
       inset=c(0.15,1), xpd=TRUE, horiz=TRUE, bty="n",
       col=c('deeppink3','goldenrod1','darkturquoise','green4', 'black'),
       pch=rep(16,5) 
)


barplot( 
  rbind( 100*table(q1.buna$ITEM2)/sum(table(q1.buna$ITEM2)), 
         100*table(q1.peru$ITEM2)/sum(table(q1.peru$ITEM2)),
         100*table(q1.prel$ITEM2)/sum(table(q1.prel$ITEM2)),
         100*table(q1.riov$ITEM2)/sum(table(q1.riov$ITEM2)),
         100*table(dados.red$ITEM2)/sum(table(dados.red$ITEM2))
  ),
  beside =T, col=c('deeppink3','goldenrod1','darkturquoise','green4', 'black'), 
  ylab='Percentual de respostas', xlab='Nível de concordância',
  main=paste('Item 2 \n')
)
abline( h=100*seq(0,1,0.1), col=grey(0.7,alpha=0.4), lty=2 )
legend("bottomright", legend=c('B. Una', 'Peruíbe', 'Prelado', 'Rio Verde', 'Total'),
       inset=c(0.15,1), xpd=TRUE, horiz=TRUE, bty="n",
       col=c('deeppink3','goldenrod1','darkturquoise','green4', 'black'),
       pch=rep(16,5) 
)

barplot( 
  rbind( 100*table(q1.buna$ITEM3)/sum(table(q1.buna$ITEM3)), 
         100*table(q1.peru$ITEM3)/sum(table(q1.peru$ITEM3)),
         100*table(q1.prel$ITEM3)/sum(table(q1.prel$ITEM3)),
         100*table(q1.riov$ITEM3)/sum(table(q1.riov$ITEM3)),
         100*table(dados.red$ITEM3)/sum(table(dados.red$ITEM3))
  ),
  beside =T, col=c('deeppink3','goldenrod1','darkturquoise','green4', 'black'), 
  ylab='Percentual de respostas', xlab='Nível de concordância',
  main=paste('Item 3 \n')
)
abline( h=100*seq(0,1,0.1), col=grey(0.7,alpha=0.4), lty=2 )
legend("bottomright", legend=c('B. Una', 'Peruíbe', 'Prelado', 'Rio Verde', 'Total'),
       inset=c(0.15,1), xpd=TRUE, horiz=TRUE, bty="n",
       col=c('deeppink3','goldenrod1','darkturquoise','green4', 'black'),
       pch=rep(16,5) 
)


barplot( 
  rbind( 100*table(q1.buna$ITEM4)/sum(table(q1.buna$ITEM4)), 
         100*table(q1.peru$ITEM4)/sum(table(q1.peru$ITEM4)),
         100*table(q1.prel$ITEM4)/sum(table(q1.prel$ITEM4)),
         100*table(q1.riov$ITEM4)/sum(table(q1.riov$ITEM4)),
         100*table(dados.red$ITEM4)/sum(table(dados.red$ITEM4))
  ),
  beside =T, col=c('deeppink3','goldenrod1','darkturquoise','green4', 'black'), 
  ylab='Percentual de respostas', xlab='Nível de concordância',
  main=paste('Item 4 \n')
)
abline( h=100*seq(0,1,0.1), col=grey(0.7,alpha=0.4), lty=2 )
legend("bottomright", legend=c('B. Una', 'Peruíbe', 'Prelado', 'Rio Verde', 'Total'),
       inset=c(0.15,1), xpd=TRUE, horiz=TRUE, bty="n",
       col=c('deeppink3','goldenrod1','darkturquoise','green4', 'black'),
       pch=rep(16,5) 
)



barplot( 
  rbind( 100*table(q1.buna$ITEM5)/sum(table(q1.buna$ITEM5)), 
         100*table(q1.peru$ITEM5)/sum(table(q1.peru$ITEM5)),
         100*table(q1.prel$ITEM5)/sum(table(q1.prel$ITEM5)),
         100*table(q1.riov$ITEM5)/sum(table(q1.riov$ITEM5)),
         100*table(dados.red$ITEM5)/sum(table(dados.red$ITEM5))
  ),
  beside =T, col=c('deeppink3','goldenrod1','darkturquoise','green4', 'black'), 
  ylab='Percentual de respostas', xlab='Nível de concordância',
  main=paste('Item 5 \n')
)
abline( h=100*seq(0,1,0.1), col=grey(0.7,alpha=0.4), lty=2 )
legend("bottomright", legend=c('B. Una', 'Peruíbe', 'Prelado', 'Rio Verde', 'Total'),
       inset=c(0.15,1), xpd=TRUE, horiz=TRUE, bty="n",
       col=c('deeppink3','goldenrod1','darkturquoise','green4', 'black'),
       pch=rep(16,5) 
)


barplot( 
  rbind( 100*table(q1.buna$ITEM6)/sum(table(q1.buna$ITEM6)), 
         100*table(q1.peru$ITEM6)/sum(table(q1.peru$ITEM6)),
         100*table(q1.prel$ITEM6)/sum(table(q1.prel$ITEM6)),
         100*table(q1.riov$ITEM6)/sum(table(q1.riov$ITEM6)),
         100*table(dados.red$ITEM6)/sum(table(dados.red$ITEM6))
  ),
  beside =T, col=c('deeppink3','goldenrod1','darkturquoise','green4', 'black'), 
  ylab='Percentual de respostas', xlab='Nível de concordância',
  main=paste('Item 6 \n')
)
abline( h=100*seq(0,1,0.1), col=grey(0.7,alpha=0.4), lty=2 )
legend("bottomright", legend=c('B. Una', 'Peruíbe', 'Prelado', 'Rio Verde', 'Total'),
       inset=c(0.15,1), xpd=TRUE, horiz=TRUE, bty="n",
       col=c('deeppink3','goldenrod1','darkturquoise','green4', 'black'),
       pch=rep(16,5) 
)

barplot( 
  rbind( 100*table(q1.buna$ITEM7)/sum(table(q1.buna$ITEM7)), 
         100*table(q1.peru$ITEM7)/sum(table(q1.peru$ITEM7)),
         100*table(q1.prel$ITEM7)/sum(table(q1.prel$ITEM7)),
         100*table(q1.riov$ITEM7)/sum(table(q1.riov$ITEM7)),
         100*table(dados.red$ITEM7)/sum(table(dados.red$ITEM7))
  ),
  beside =T, col=c('deeppink3','goldenrod1','darkturquoise','green4', 'black'), 
  ylab='Percentual de respostas', xlab='Nível de concordância',
  main=paste('Item 7 \n')
)
abline( h=100*seq(0,1,0.1), col=grey(0.7,alpha=0.4), lty=2 )
legend("bottomright", legend=c('B. Una', 'Peruíbe', 'Prelado', 'Rio Verde', 'Total'),
       inset=c(0.15,1), xpd=TRUE, horiz=TRUE, bty="n",
       col=c('deeppink3','goldenrod1','darkturquoise','green4', 'black'),
       pch=rep(16,5) 
)


barplot( 
  rbind( 100*table(q1.buna$ITEM8)/sum(table(q1.buna$ITEM8)), 
         100*table(q1.peru$ITEM8)/sum(table(q1.peru$ITEM8)),
         100*table(q1.prel$ITEM8)/sum(table(q1.prel$ITEM8)),
         100*table(q1.riov$ITEM8)/sum(table(q1.riov$ITEM8)),
         100*table(dados.red$ITEM8)/sum(table(dados.red$ITEM8))
  ),
  beside =T, col=c('deeppink3','goldenrod1','darkturquoise','green4', 'black'), 
  ylab='Percentual de respostas', xlab='Nível de concordância',
  main=paste('Item 8 \n')
)
abline( h=100*seq(0,1,0.1), col=grey(0.7,alpha=0.4), lty=2 )
legend("bottomright", legend=c('B. Una', 'Peruíbe', 'Prelado', 'Rio Verde', 'Total'),
       inset=c(0.15,1), xpd=TRUE, horiz=TRUE, bty="n",
       col=c('deeppink3','goldenrod1','darkturquoise','green4', 'black'),
       pch=rep(16,5) 
)


barplot( 
  rbind( 100*table(q1.buna$ITEM9)/sum(table(q1.buna$ITEM9)), 
         100*table(q1.peru$ITEM9)/sum(table(q1.peru$ITEM9)),
         100*table(q1.prel$ITEM9)/sum(table(q1.prel$ITEM9)),
         100*table(q1.riov$ITEM9)/sum(table(q1.riov$ITEM9)),
         100*table(dados.red$ITEM9)/sum(table(dados.red$ITEM9))
  ),
  beside =T, col=c('deeppink3','goldenrod1','darkturquoise','green4', 'black'), 
  ylab='Percentual de respostas', xlab='Nível de concordância',
  main=paste('Item 9 \n')
)
abline( h=100*seq(0,1,0.1), col=grey(0.7,alpha=0.4), lty=2 )
legend("bottomright", legend=c('B. Una', 'Peruíbe', 'Prelado', 'Rio Verde', 'Total'),
       inset=c(0.15,1), xpd=TRUE, horiz=TRUE, bty="n",
       col=c('deeppink3','goldenrod1','darkturquoise','green4', 'black'),
       pch=rep(16,5) 
)
# dev.off()

##### Q3
dados2 <- dados
dados2 <- dados2[order(dados2$PESCADOR),]
dados2.red <- c()

for( red.obs in unique(dados2$PESCADOR) ){
  dados2.red <- rbind(dados2.red, dados2[ dados2$PESCADOR == red.obs, ][1,])
}
dados2.red <- as.data.frame( dados2.red )

d.AA <- c()
for(i in 1:nrow(dados2.red)){
  d.AA <- c(d.AA,vegdist(
    rbind(
      c(dados2.red$COMPRIMENTO_ANTES[i],dados2.red$ALTURA_FUNDO[i],dados2.red$ALTURA_SUPERFICIE[i]),
      c(dados2.red$COMPRIMENTO_ATUAL[i],dados2.red$ALTURA_ATUAL_FUNDO[i], dados2.red$ALTURA_ATUAL_SUPERFICIE[i])
    ),
    method='bray')
  )
}
nec.medio <- aggregate(SOMA~PESCADOR,data=dados2,sum)$SOMA/dados2.red$BIODIVERSIDADE

require(hnp)
hnp(q3.m0<-lm(d.AA~(LOCAL+nec.medio+EXPERIENCIA+TECNICAS)^2-EXPERIENCIA:TECNICAS-TECNICAS:nec.medio-nec.medio:EXPERIENCIA,data=dados2.red), halfnormal = F)
anova(q3.m0)


##### Q4
### Model fitting
# polm.1  <- polr(SOMA.O~1,data=dados)
# polm.2  <- polr(SOMA.O~LOCAL,data=dados)
# polm.3  <- polr(SOMA.O~LOCAL+EXPERIENCIA,data=dados)
# polm.4  <- polr(SOMA.O~LOCAL+EXPERIENCIA+BIODIVERSIDADE,data=dados)
# polm.5  <- polr(SOMA.O~LOCAL+EXPERIENCIA+BIODIVERSIDADE+TECNICAS,data=dados)
# 
# polmm.1 <- clmm(SOMA.O~1+(1|PESCADOR),data=dados)
# polmm.2 <- clmm(SOMA.O~LOCAL+(1|PESCADOR),data=dados)
# polmm.3 <- clmm(SOMA.O~LOCAL+EXPERIENCIA+(1|PESCADOR),data=dados)
# polmm.4 <- clmm(SOMA.O~LOCAL+EXPERIENCIA+BIODIVERSIDADE+(1|PESCADOR),data=dados)
# polmm.5 <- clmm(SOMA.O~LOCAL+EXPERIENCIA+BIODIVERSIDADE+TECNICAS+(1|PESCADOR),data=dados)
##
polm.1  <- polr(NCE~1,data=dados)
polm.2  <- polr(NCE~LOCAL,data=dados)
polm.3  <- polr(NCE~LOCAL+EXPERIENCIA,data=dados)
polm.4  <- polr(NCE~LOCAL+EXPERIENCIA+BIODIVERSIDADE,data=dados)
polm.5  <- polr(NCE~LOCAL+EXPERIENCIA+BIODIVERSIDADE+TECNICAS,data=dados)

polmm.1 <- clmm(NCE~1+(1|PESCADOR),data=dados)
polmm.2 <- clmm(NCE~LOCAL+(1|PESCADOR),data=dados)
polmm.3 <- clmm(NCE~LOCAL+EXPERIENCIA+(1|PESCADOR),data=dados)
polmm.4 <- clmm(NCE~LOCAL+EXPERIENCIA+BIODIVERSIDADE+(1|PESCADOR),data=dados)
polmm.5 <- clmm(NCE~LOCAL+EXPERIENCIA+BIODIVERSIDADE+TECNICAS+(1|PESCADOR),data=dados)

# Extrair a matriz Hessiana diretamente
H <- polmm.4$Hessian

# 1. Verificar autovalores (todos devem ser positivos)
autovalores <- eigen(H)$values
print(autovalores)

# 2. Calcular o número de condição manualmente
cond_H <- max(autovalores) / min(autovalores)
print(cond_H)

# 3. Verificar o gradiente máximo
max_grad <- max(abs(polmm.4$gradient))
print(max_grad)

### Model selection (excluded after fist round of peer review)
# anova(polm.1,polm.2,polm.3,polm.4,polm.5)
# anova(polmm.1,polmm.2,polmm.3,polmm.4,polmm.5)
# 
# ##
# x <- deltaAIC(list(polm.1,polm.2,polm.3,polm.4,polm.5,polmm.1,polmm.2,polmm.3,polmm.4,polmm.5),plot=T)
# 
# ### Valores ajustados / Predicao
# polmm.4$fitted.values[1]
# 
# polmm.4$alpha
# polmm.4$beta
# polmm.4$ranef
# 
# preds.c.ranef.cl  <- c()
# preds.c.ranef     <- c()
# preds.un          <- c()
# obs<-1
# for(obs in 1:nrow(dados)){
#   beta.local <- ifelse(dados$LOCAL[obs]=="PERUIBE",polmm.4$beta[1],0)+
#     ifelse(dados$LOCAL[obs]=="PRELADO",polmm.4$beta[2],0)+
#     ifelse(dados$LOCAL[obs]=="RIO VERDE",polmm.4$beta[3],0)+0
#   beta.covar <- polmm.4$beta[4]*dados$EXPERIENCIA[obs] + polmm.4$beta[5]*dados$BIODIVERSIDADE[obs]
#   b.ranef <- polmm.4$ranef[ which(dados$PESCADOR[obs]==levels(dados$PESCADOR)) ]
#   eta.hat <- beta.local + beta.covar + b.ranef
#   eta.hat.un <- beta.local + beta.covar
#   
#   
#   pred.obs <- switch(as.character(dados$NCE[obs]),
#                      'incipiente'={
#                        unname(ilogit( polmm.4$alpha[1] - eta.hat))
#                      },
#                      'intermediario'={
#                        unname(ilogit( polmm.4$alpha[2] - eta.hat)-ilogit( polmm.4$alpha[1] - eta.hat))
#                      },
#                      'avancado'={
#                        unname(1-ilogit( polmm.4$alpha[2] - eta.hat))
#                      }
#   )
# 
#   preds.c.ranef.cl <- c(preds.c.ranef.cl, pred.obs)
#   preds.c.ranef <- rbind(preds.c.ranef, c(unname(ilogit( polmm.4$alpha[1] - eta.hat)), unname(ilogit( polmm.4$alpha[2] - eta.hat)-ilogit( polmm.4$alpha[1] - eta.hat)), unname(1-ilogit( polmm.4$alpha[2] - eta.hat))) )
#   preds.un      <- c(preds.un,  unname(eta.hat.un))
# }
# 
# ### Simulacao
# sim.a1.e <- c()
# sim.a2.e <- c()
# sim.b1.e <- c()
# sim.b2.e <- c()
# sim.b3.e <- c()
# sim.b4.e <- c()
# sim.b5.e <- c()
# 
# for(B in 1:1000){
#   pred.sim <- preds.un + rep(rnorm(nrow(dados.red), mean=0, sd=as.numeric(polmm.4$ST[[1]])),each=dados.red$BIODIVERSIDADE)
#   pred.sim <- cbind( unname(ilogit(polmm.4$alpha[1] - pred.sim)),
#                      unname(ilogit(polmm.4$alpha[2] - pred.sim)-ilogit( polmm.4$alpha[1] - pred.sim)),
#                      1-unname(ilogit(polmm.4$alpha[2] - pred.sim)))
#   
#   ysim <- apply(rmultinom2(pred.sim),1,FUN=function(x) which(x==1) )
#   ysim <- ifelse(ysim==1,'incipiente',ifelse(ysim==2,'intermediario','avancado'))
#   ysim <- ordered(ysim, levels=c("incipiente","intermediario","avancado"))
#   
#   polmm.4.sim <- clmm(ysim~LOCAL+EXPERIENCIA+BIODIVERSIDADE+(1|PESCADOR),data=dados)
#   
#   sim.a1.e <- c(sim.a1.e,polmm.4.sim$alpha[1])
#   sim.a2.e <- c(sim.a2.e,polmm.4.sim$alpha[2])
#   sim.b1.e <- c(sim.b1.e,polmm.4.sim$beta[1])
#   sim.b2.e <- c(sim.b2.e,polmm.4.sim$beta[2])
#   sim.b3.e <- c(sim.b3.e,polmm.4.sim$beta[3])
#   sim.b4.e <- c(sim.b4.e,polmm.4.sim$beta[4])
#   sim.b5.e <- c(sim.b5.e,polmm.4.sim$beta[5])
# }
# 
# ### Cenarios
# cen.exp <- 10 # cenario: XX anos de experiencia
# cen.bio <- 9  # cenario: XX especies conhecidas
# a1.e <- polmm.4$alpha[1]
# a2.e <- polmm.4$alpha[2]
# b1.e <- polmm.4$beta[1]
# b2.e <- polmm.4$beta[2]
# b3.e <- polmm.4$beta[3]
# b4.e <- polmm.4$beta[4]*cen.exp 
# b5.e <- polmm.4$beta[5]*cen.bio 
# 
# ## Prediction scenarios - Low
# buna.inc     <- ilogit(sim.a1.e-cen.exp*sim.b4.e-cen.bio*sim.b5.e)
# peruibe.inc  <- ilogit(sim.a1.e-cen.exp*sim.b4.e-cen.bio*sim.b5.e-sim.b1.e)
# prelado.inc  <- ilogit(sim.a1.e-cen.exp*sim.b4.e-cen.bio*sim.b5.e-sim.b2.e)
# rioverde.inc <- ilogit(sim.a1.e-cen.exp*sim.b4.e-cen.bio*sim.b5.e-sim.b3.e)
# 
# buna.inc.e     <- ilogit(a1.e-b4.e-b5.e)
# peruibe.inc.e  <- ilogit(a1.e-b4.e-b5.e-b1.e)
# prelado.inc.e  <- ilogit(a1.e-b4.e-b5.e-b2.e)
# rioverde.inc.e <- ilogit(a1.e-b4.e-b5.e-b3.e)
# 
# buna.inc.inf     <- quantile(buna.inc, probs=0.025)
# peruibe.inc.inf  <- quantile(peruibe.inc, probs=0.025)
# prelado.inc.inf  <- quantile(prelado.inc, probs=0.025)
# rioverde.inc.inf <- quantile(rioverde.inc, probs=0.025)
# 
# buna.inc.sup     <- quantile(buna.inc, probs=0.975)
# peruibe.inc.sup  <- quantile(peruibe.inc, probs=0.975)
# prelado.inc.sup  <- quantile(prelado.inc, probs=0.975)
# rioverde.inc.sup <- quantile(rioverde.inc, probs=0.975)
# 
# ## Prediction scenarios - Int
# buna.int     <- ilogit(sim.a2.e-cen.exp*sim.b4.e-cen.bio*sim.b5.e)-ilogit(sim.a1.e-cen.exp*sim.b4.e-cen.bio*sim.b5.e)
# peruibe.int  <- ilogit(sim.a2.e-cen.exp*sim.b4.e-cen.bio*sim.b5.e-sim.b1.e)-ilogit(sim.a1.e-cen.exp*sim.b4.e-cen.bio*sim.b5.e-sim.b1.e)
# prelado.int  <- ilogit(sim.a2.e-cen.exp*sim.b4.e-cen.bio*sim.b5.e-sim.b2.e)-ilogit(sim.a1.e-cen.exp*sim.b4.e-cen.bio*sim.b5.e-sim.b2.e)
# rioverde.int <- ilogit(sim.a2.e-cen.exp*sim.b4.e-cen.bio*sim.b5.e-sim.b3.e)-ilogit(sim.a1.e-cen.exp*sim.b4.e-cen.bio*sim.b5.e-sim.b3.e)
# 
# buna.int.e     <- ilogit(a2.e-b4.e-b5.e)-ilogit(a1.e-b4.e-b5.e)
# peruibe.int.e  <- ilogit(a2.e-b4.e-b5.e-b1.e)-ilogit(a1.e-b4.e-b5.e-b1.e)
# prelado.int.e  <- ilogit(a2.e-b4.e-b5.e-b2.e)-ilogit(a1.e-b4.e-b5.e-b2.e)
# rioverde.int.e <- ilogit(a2.e-b4.e-b5.e-b3.e)-ilogit(a1.e-b4.e-b5.e-b3.e)
# 
# buna.int.inf     <- quantile(buna.int, probs=0.025)
# peruibe.int.inf  <- quantile(peruibe.int, probs=0.025)
# prelado.int.inf  <- quantile(prelado.int, probs=0.025)
# rioverde.int.inf <- quantile(rioverde.int, probs=0.025)
# 
# buna.int.sup     <- quantile(buna.int, probs=0.975)
# peruibe.int.sup  <- quantile(peruibe.int, probs=0.975)
# prelado.int.sup  <- quantile(prelado.int, probs=0.975)
# rioverde.int.sup <- quantile(rioverde.int, probs=0.975)
# 
# ## Prediction scenarios - ADV
# buna.ava     <- 1-ilogit(sim.a2.e-cen.exp*sim.b4.e-cen.bio*sim.b5.e)
# peruibe.ava  <- 1-ilogit(sim.a2.e-cen.exp*sim.b4.e-cen.bio*sim.b5.e-sim.b1.e)
# prelado.ava  <- 1-ilogit(sim.a2.e-cen.exp*sim.b4.e-cen.bio*sim.b5.e-sim.b2.e)
# rioverde.ava <- 1-ilogit(sim.a2.e-cen.exp*sim.b4.e-cen.bio*sim.b5.e-sim.b3.e)
# 
# buna.ava.e     <- 1-ilogit(a2.e-b4.e-b5.e)
# peruibe.ava.e  <- 1-ilogit(a2.e-b4.e-b5.e-b1.e)
# prelado.ava.e  <- 1-ilogit(a2.e-b4.e-b5.e-b2.e)
# rioverde.ava.e <- 1-ilogit(a2.e-b4.e-b5.e-b3.e)
# 
# buna.ava.inf     <- quantile(buna.ava, probs=0.025)
# peruibe.ava.inf  <- quantile(peruibe.ava, probs=0.025)
# prelado.ava.inf  <- quantile(prelado.ava, probs=0.025)
# rioverde.ava.inf <- quantile(rioverde.ava, probs=0.025)
# 
# buna.ava.sup     <- quantile(buna.ava, probs=0.975)
# peruibe.ava.sup  <- quantile(peruibe.ava, probs=0.975)
# prelado.ava.sup  <- quantile(prelado.ava, probs=0.975)
# rioverde.ava.sup <- quantile(rioverde.ava, probs=0.975)
# 
# # Para plotar:
# inc.e <- c(buna.inc.e, peruibe.inc.e, prelado.inc.e, rioverde.inc.e)
# inc.i <- c(buna.inc.inf, peruibe.inc.inf, prelado.inc.inf, rioverde.inc.inf)
# inc.s <- c(buna.inc.sup, peruibe.inc.sup, prelado.inc.sup, rioverde.inc.sup)
# 
# int.e <- c(buna.int.e, peruibe.int.e, prelado.int.e, rioverde.int.e)
# int.i <- c(buna.int.inf, peruibe.int.inf, prelado.int.inf, rioverde.int.inf)
# int.s <- c(buna.int.sup, peruibe.int.sup, prelado.int.sup, rioverde.int.sup)
# 
# ava.e <- c(buna.ava.e, peruibe.ava.e, prelado.ava.e, rioverde.ava.e)
# ava.i <- c(buna.ava.inf, peruibe.ava.inf, prelado.ava.inf, rioverde.ava.inf)
# ava.s <- c(buna.ava.sup, peruibe.ava.sup, prelado.ava.sup, rioverde.ava.sup)
# 
# par(mar=c(4.5,4.5,1,1))
# plot(rep(c(-0.15,-0.05,0.05,0.15),3)+rep(0:2,each=4),c(inc.e, int.e, ava.e),
#      pch=rep( c(15,17,19), each=4), col=rep(c('deeppink3','goldenrod1','darkturquoise','green4'),3),
#      cex=1.4, xaxt='n',xlim=c(-0.45,2.45), ylab='Probabilidade', xlab='NEC')
# abline( h=seq(0,1,0.05), col=grey(0.7,alpha=0.4), lty=2 )
# legend( x=-0.5, y=1, pch=c(rep(16,4),NA), lty=c(rep(0,4),1), box.col = NA, legend=c('B. Una', 'Peruíbe', 'Prelado', 'Rio Verde', '95%CI'),
#         col=c('deeppink3','goldenrod1','darkturquoise','green4', 'black'), cex=0.7, bg="transparent" )
# axis(1,at=c(0,1,2),labels=c('Incipiente','Intermediário','Avançado'))
# segments(x0=rep(c(-0.15,-0.05,0.05,0.15),3)+rep(0:2,each=4),
#          y0=c(inc.e, int.e, ava.e),
#          y1=c(inc.i, int.i, ava.i),
#          col=rep(c('deeppink3','goldenrod1','darkturquoise','green4'),3)
# )
# segments(x0=rep(c(-0.15,-0.05,0.05,0.15),3)+rep(0:2,each=4),
#          y0=c(inc.e, int.e, ava.e),
#          y1=c(inc.s, int.s, ava.s),
#          col=rep(c('deeppink3','goldenrod1','darkturquoise','green4'),3)
# )
# 
# ## Multiple comparisons
# library(emmeans)
# emm <- emmeans::emmeans(polmm.4, ~ LOCAL)
# pairs(emm)
# cld(emm)
require(brms)

ncores <- (parallel::detectCores()-2)
iter   <- 200000
burnin <- 20000
thin   <- 3
chains <- 4
modelo_penalizado <- brm(
  NCE ~ LOCAL+EXPERIENCIA+BIODIVERSIDADE+TECNICAS+(1|PESCADOR),
  data = dados,
  family = cumulative("logit"),
  prior = prior(normal(0, 2.5), class = "b"),
  backend = "cmdstanr",
  iter=iter, warmup=burnin, thin=thin,
  chains = chains, cores = min(chains, ncores)
)


## Formal diagnostics
posteriors <- as.data.frame(as_draws_df(modelo_penalizado))
chains_list <- list()
for(ic in 1:chains){
  chains_list[[ic]] <- as.mcmc(posteriors[posteriors$.chain %in% ic, 1:9])
}
gelman.diag(as.mcmc.list(chains_list))
geweke.diag(posteriors[,1:9])
raftery.diag(posteriors[,1:9])
heidel.diag(posteriors[,1:9])
##
summary(modelo_penalizado)
HPDinterval(as.mcmc(posteriors[,1:9]))

HPDinterval(as.mcmc(posteriors[,3] - as.mcmc(posteriors[,4]) ))
HPDinterval(as.mcmc(posteriors[,3] - as.mcmc(posteriors[,5]) ))
HPDinterval(as.mcmc(posteriors[,4] - as.mcmc(posteriors[,5]) ))









