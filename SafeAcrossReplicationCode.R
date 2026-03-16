#Replication data for Safe Across the Borders
#12/30/2011
library(Zelig)
library(arm)
library(boot)
library(apsrtable)
library(car)

load("Replication/SafeAcrossReplicationData")


#Weak Link
model1z<-zelig(terms(cwmid ~lowdem + lowgdp +  landcontig*nlparity-nlparity + beckpeace*landcontig-beckpeace + landcontig*cvwonset-cvwonset + landcontig*dyaddur-dyaddur + landcontig*samecolony-samecolony + landcontig*ethborder-ethborder + landcontig*terrsim-terrsim + landcontig, keep.order=TRUE), data=data1.subset, model="logit")

model2z<-zelig(cwmid ~lowdem + lowgdp + landcontig + nlparity + beckpeace + cvwonset + dyaddur + samecolony + ethborder + terrsim + landcontig*nlparity + landcontig*beckpeace + landcontig*cvwonset + landcontig*dyaddur + landcontig*samecolony + landcontig*ethborder + landcontig*terrsim + .spline1 + .spline2 +.spline3, data=data1.subset, model="logit")

linear.hypothesis(model2z,c("nlparity=0","cvwonset=0", "dyaddur=0","samecolony=0","ethborder=0","terrsim=0", "beckpeace=0" ))

model3z<-zelig(cwmid ~lowdem + lowgdp + landcontig+ nlparity + beckpeace+ .spline1 + .spline2 + .spline3 + cvwonset + dyaddur + samecolony + ethborder + terrsim + landcontig*nlparity + landcontig*beckpeace + landcontig*.spline1 + landcontig*.spline2 + landcontig*.spline3 + landcontig*cvwonset + landcontig*dyaddur + landcontig*samecolony + landcontig*ethborder + landcontig*terrsim, data=data1.subset, model="logit")

linear.hypothesis(model3z,c("landcontig:.spline1=0","landcontig:.spline2=0","landcontig:.spline3"))

model4z<-zelig(cwmid ~lowdem + lowgdp + landcontig +nlparity + beckpeace+ .spline1 + .spline2 + .spline3 + cvwonset + dyaddur + samecolony + ethborder + terrsim + landcontig*nlparity + landcontig*beckpeace + landcontig*.spline1 + landcontig*.spline2 + landcontig*.spline3 + landcontig*cvwonset + landcontig*dyaddur + landcontig*samecolony + landcontig*ethborder + landcontig*terrsim + prev.mid.count + PostColdWar + majdyad, data=data1.subset, model="logit")

#Compare Fits
aic.models<-c(AIC(model1z), AIC(model2z), AIC(model3z), AIC(model4z))
bic.models<-c(AIC(model1z, k=log(length(model1z$fitted.values))), AIC(model2z,k=log(length(model2z$fitted.values)) ), AIC(model3z, k=log(length(model3z$fitted.values))), AIC(model4z, k=log(length(model4z$fitted.values))))


model1z.alt<-glm(terms(cwmid ~lowdem + lowgdp + beckpeace + .spline1 + .spline2 + .spline3+  landcontig*nlparity-nlparity + beckpeace*landcontig + landcontig*cvwonset-cvwonset + landcontig*dyaddur-dyaddur + landcontig*samecolony-samecolony + landcontig*ethborder-ethborder + landcontig*terrsim-terrsim + landcontig, keep.order=TRUE), data=data1.subset, family=binomial)
sink("TableLowDemRepModelAlternative.out")
apsrtable(model1z.alt,align="l", digits=3, stars=1, order="longest", lev=.05, coef.rows=1, coef.names=c("Intercept","Lowest Dem", "Lowest GDP","Peace Yr.(Linear)","Peace Yr.(Spline 1)", "Peace Yr.(Spline 2)", "Peace Yr. (Spline 3)", "Contiguous","ln(parity)$\\times$Contig","Peace Yr.(L)$\\times$Contig","Civil War$\\times$Contig.","Dyad Age$\\times$Contig.","Col. Hist.$\\times$Contig.","Eth. Border$\\times$Contig.","Terr. Sim.$\\times$Contig."), caption="Logistic regression results predicting militarized interstate dispute onset. This model is identical to model 1 in the paper, but adds non-linear peace year splines.")
sink()


sink("TableLowDem.out")
apsrtable(model1z,model2z,model3z,model4z,align="l", digits=3, stars=1, order="longest", lev=.05, coef.rows=1, coef.names=c("Intercept","Lowest Dem", "Lowest GDP","Contiguous", "Parity","Peace Yr.(Linear)","Peace Yr.(Spline 1)", "Peace Yr.(Spline 2)", "Peace Yr. (Spline 3)", "Civil War", "Dyad Age","Colonial History","Ethnic Border", "Terr. Similarity","Previous Disputes", "Post Cold War", "Major Powers", "ln(parity)$\\times$Contig","Peace Yr.(L)$\\times$Contig","Spline 1$\\times$Contig","Spline 2$\\times$Contig","Spline 3$\\times$Contig","Civil War$\\times$Contig.","Dyad Age$\\times$Contig.","Col. Hist.$\\times$Contig.","Eth. Border$\\times$Contig.","Terr. Sim.$\\times$Contig."), caption="Logistic regression results predicting militarized interstate dispute onset. Model 1 replicates the specification descibed in Gibler(2007). Model 2 adds the omitted main effects as well as non-linear spline terms for peace years. Model 3 adds the full interactions between contiguity and both the linear and nonlinear terms for peace years, while model 4 includes additional control variables.")
sink()

#add territory for final model.
model4zT<-zelig(cwmid ~lowdem + lowgdp + nlparity + beckpeace + .spline1 + .spline2 + .spline3 + cvwonset + dyaddur + samecolony + ethborder + terrsim + landcontig*nlparity + landcontig*beckpeace+ landcontig*.spline1 + landcontig*.spline2 + landcontig*.spline3 + landcontig*cvwonset + landcontig*dyaddur + landcontig + landcontig*samecolony + landcontig*ethborder + landcontig*terrsim + prev.mid.count + PostColdWar + majdyad+terrdyad, data=data1.subset, model="logit")


#more models, not for table, but for graph (7 of these)
#5 take model 4z, but use alternative ethborder var ethborder2
model5.robust<-zelig(cwmid ~lowdem + lowgdp + landcontig +nlparity + beckpeace+ .spline1 + .spline2 + .spline3 + cvwonset + dyaddur + samecolony + ethborder2 + terrsim + landcontig*nlparity + landcontig*beckpeace + landcontig*.spline1 + landcontig*.spline2 + landcontig*.spline3 + landcontig*cvwonset + landcontig*dyaddur + landcontig*samecolony + landcontig*ethborder2 + landcontig*terrsim + prev.mid.count + PostColdWar + majdyad, data=data1.subset, model="logit")

#6 take model 4z, but use untransformed (not logged) terrsim.
data1.subset$terrsim.untrans<-ifelse(data1.subset$mount1==0 & data1.subset$mount2==0 & is.na(data1.subset$mount1)==FALSE & is.na(data1.subset$mount2)==FALSE,0, ifelse(data1.subset$mount1<=data1.subset$mount2,data1.subset$mount1/data1.subset$mount2,data1.subset$mount2/data1.subset$mount1 ))
model6.robust<-zelig(cwmid ~lowdem + lowgdp + landcontig +nlparity + beckpeace+ .spline1 + .spline2 + .spline3 + cvwonset + dyaddur + samecolony + ethborder + terrsim.untrans + landcontig*nlparity + landcontig*beckpeace + landcontig*.spline1 + landcontig*.spline2 + landcontig*.spline3 + landcontig*cvwonset + landcontig*dyaddur + landcontig*samecolony + landcontig*ethborder + landcontig*terrsim.untrans + prev.mid.count + PostColdWar + majdyad, data=data1.subset, model="logit")

#7take model 4z, but use untransfored (not logged) parity
model7.robust<-zelig(cwmid ~lowdem + lowgdp + landcontig +parity + beckpeace+ .spline1 + .spline2 + .spline3 + cvwonset + dyaddur + samecolony + ethborder + terrsim + landcontig*parity + landcontig*beckpeace + landcontig*.spline1 + landcontig*.spline2 + landcontig*.spline3 + landcontig*cvwonset + landcontig*dyaddur + landcontig*samecolony + landcontig*ethborder + landcontig*terrsim + prev.mid.count + PostColdWar + majdyad, data=data1.subset, model="logit")

#8 take model 4z, use new ethborder2 and terrsim.untrans
model8.robust<-zelig(cwmid ~lowdem + lowgdp + landcontig +nlparity + beckpeace+ .spline1 + .spline2 + .spline3 + cvwonset + dyaddur + samecolony + ethborder2 + terrsim.untrans + landcontig*nlparity + landcontig*beckpeace + landcontig*.spline1 + landcontig*.spline2 + landcontig*.spline3 + landcontig*cvwonset + landcontig*dyaddur + landcontig*samecolony + landcontig*ethborder2 + landcontig*terrsim.untrans + prev.mid.count + PostColdWar + majdyad, data=data1.subset, model="logit")

#9 take model 4z, then use new ethborder and parity (un-logged)
model9.robust<-zelig(cwmid ~lowdem + lowgdp + landcontig +parity + beckpeace+ .spline1 + .spline2 + .spline3 + cvwonset + dyaddur + samecolony + ethborder2 + terrsim + landcontig*parity + landcontig*beckpeace + landcontig*.spline1 + landcontig*.spline2 + landcontig*.spline3 + landcontig*cvwonset + landcontig*dyaddur + landcontig*samecolony + landcontig*ethborder2 + landcontig*terrsim + prev.mid.count + PostColdWar + majdyad, data=data1.subset, model="logit")

#10 take model4z, then use terrsim.untrans and parity (un-logged)
model10.robust<-zelig(cwmid ~lowdem + lowgdp + landcontig +parity + beckpeace+ .spline1 + .spline2 + .spline3 + cvwonset + dyaddur + samecolony + ethborder + terrsim.untrans + landcontig*parity + landcontig*beckpeace + landcontig*.spline1 + landcontig*.spline2 + landcontig*.spline3 + landcontig*cvwonset + landcontig*dyaddur + landcontig*samecolony + landcontig*ethborder + landcontig*terrsim.untrans + prev.mid.count + PostColdWar + majdyad, data=data1.subset, model="logit")

#11 take model4z, and use new ethborder2, terrsim.untrans and parity (un-loged)
model11.robust<-zelig(cwmid ~lowdem + lowgdp + landcontig +parity + beckpeace+ .spline1 + .spline2 + .spline3 + cvwonset + dyaddur + samecolony + ethborder2 + terrsim.untrans + landcontig*parity + landcontig*beckpeace + landcontig*.spline1 + landcontig*.spline2 + landcontig*.spline3 + landcontig*cvwonset + landcontig*dyaddur + landcontig*samecolony + landcontig*ethborder2 + landcontig*terrsim.untrans + prev.mid.count + PostColdWar + majdyad, data=data1.subset, model="logit")


coefs<-c(.004, model1z$coef[2], model2z$coef[2], model3z$coef[2], model4z$coef[2],model5.robust$coef[2],model6.robust$coef[2],model7.robust$coef[2],model8.robust$coef[2],model9.robust$coef[2],model10.robust$coef[2],model11.robust$coef[2])
sds <- c(.003, sqrt(vcov(model1z)[2,2]), sqrt(vcov(model2z)[2,2]), sqrt(vcov(model3z)[2,2]), sqrt(vcov(model4z)[2,2]),sqrt(vcov(model5.robust)[2,2]),sqrt(vcov(model6.robust)[2,2]),sqrt(vcov(model7.robust)[2,2]),sqrt(vcov(model8.robust)[2,2]),sqrt(vcov(model9.robust)[2,2]),sqrt(vcov(model10.robust)[2,2]),sqrt(vcov(model11.robust)[2,2]))

#rm(model1z, model2z, model3z,model4z)

safe.trait.mat<-matrix(c(0,0,0,0,0,0  ,0,0,0,0,0,0  ,1,0,0,0,0,0   ,1,1,0,0,0,0   ,1,1,1,0,0,0   ,c(rep(1,3),1,0,0) , c(rep(1,3),0,1,0)  ,c(rep(1,3),0,0,1) , c(rep(1,3),1,1,0) , c(rep(1,3),1,0,1) , c(rep(1,3),0,1,1) , c(rep(1,3),1,1,1) )   ,nrow=12,ncol=6,byrow=TRUE)
#pdf("NewDotPlotLowDem_v2.pdf", height=7, width=8)
test.square.legend(coefs=coefs,sesWide=sds,modelnum=12,traitlabels=c("Low. Order Terms","PY Splines","Add. Controls","Alt. Eth. Link","Alt. Terrain","Alt. Parity"),traitnum=6,modellabels=c("Gibler \n (2007)","Model 1","Model 2","Model 3","Model 4","Model 5","Model 6", "Model 7", "Model 8", "Model 9", "Model 10", "Model 11"), traitmat=safe.trait.mat)
#dev.off()


#bothdem
model1zb<-zelig(cwmid~ bothdem + lowgdp + landnlparity + landbeckpeace + landcvwonset + landdyaddur + landcontig + landcolony + landeth + landterrsim, data=data1.subset, model="logit")

model2zb<-zelig(cwmid ~bothdem + lowgdp + nlparity + beckpeace + cvwonset + dyaddur + samecolony + ethborder + terrsim + landcontig*nlparity + landcontig*beckpeace + landcontig*cvwonset + landcontig*dyaddur + landcontig + landcontig*samecolony + landcontig*ethborder + landcontig*terrsim + .spline1 +.spline2 +.spline3, data=data1.subset, model="logit")

model3zb<-zelig(cwmid ~bothdem + lowgdp + nlparity + beckpeace + .spline1 + .spline2 + .spline3 + cvwonset + dyaddur + samecolony + ethborder + terrsim + landcontig*nlparity + landcontig*beckpeace+ landcontig*.spline1 + landcontig*.spline2 + landcontig*.spline3 + landcontig*cvwonset + landcontig*dyaddur + landcontig + landcontig*samecolony + landcontig*ethborder + landcontig*terrsim, data=data1.subset, model="logit")

model4zb<-zelig(cwmid ~bothdem + lowgdp + nlparity + beckpeace + .spline1 + .spline2 + .spline3 + cvwonset + dyaddur + samecolony + ethborder + terrsim + landcontig*nlparity + landcontig*beckpeace+ landcontig*.spline1 + landcontig*.spline2 + landcontig*.spline3 + landcontig*cvwonset + landcontig*dyaddur + landcontig + landcontig*samecolony + landcontig*ethborder + landcontig*terrsim + prev.mid.count + PostColdWar + majdyad, data=data1.subset, model="logit")

save(list=c("model1zb","model2zb","model3zb","model4zb"),file="BothDemOnly.RData")


#more models, not for table, but for graph (7 of these) BOTHDEM
#5 take model 4zb, but use alternative ethborder var ethborder2 BOTHDEM
model5b.robust<-zelig(cwmid ~bothdem + lowgdp + landcontig +nlparity + beckpeace+ .spline1 + .spline2 + .spline3 + cvwonset + dyaddur + samecolony + ethborder2 + terrsim + landcontig*nlparity + landcontig*beckpeace + landcontig*.spline1 + landcontig*.spline2 + landcontig*.spline3 + landcontig*cvwonset + landcontig*dyaddur + landcontig*samecolony + landcontig*ethborder2 + landcontig*terrsim + prev.mid.count + PostColdWar + majdyad, data=data1.subset, model="logit")

#6 take model 4zb, but use untransformed (not logged) terrsim.
model6b.robust<-zelig(cwmid ~bothdem + lowgdp + landcontig +nlparity + beckpeace+ .spline1 + .spline2 + .spline3 + cvwonset + dyaddur + samecolony + ethborder + terrsim.untrans + landcontig*nlparity + landcontig*beckpeace + landcontig*.spline1 + landcontig*.spline2 + landcontig*.spline3 + landcontig*cvwonset + landcontig*dyaddur + landcontig*samecolony + landcontig*ethborder + landcontig*terrsim.untrans + prev.mid.count + PostColdWar + majdyad, data=data1.subset, model="logit")

#7take model 4zb, but use untransfored (not logged) parity
model7b.robust<-zelig(cwmid ~bothdem + lowgdp + landcontig +parity + beckpeace+ .spline1 + .spline2 + .spline3 + cvwonset + dyaddur + samecolony + ethborder + terrsim + landcontig*parity + landcontig*beckpeace + landcontig*.spline1 + landcontig*.spline2 + landcontig*.spline3 + landcontig*cvwonset + landcontig*dyaddur + landcontig*samecolony + landcontig*ethborder + landcontig*terrsim + prev.mid.count + PostColdWar + majdyad, data=data1.subset, model="logit")

#8 take model 4zb, use new ethborder2 and terrsim.untrans
model8b.robust<-zelig(cwmid ~bothdem + lowgdp + landcontig +nlparity + beckpeace+ .spline1 + .spline2 + .spline3 + cvwonset + dyaddur + samecolony + ethborder2 + terrsim.untrans + landcontig*nlparity + landcontig*beckpeace + landcontig*.spline1 + landcontig*.spline2 + landcontig*.spline3 + landcontig*cvwonset + landcontig*dyaddur + landcontig*samecolony + landcontig*ethborder2 + landcontig*terrsim.untrans + prev.mid.count + PostColdWar + majdyad, data=data1.subset, model="logit")

#9 take model 4zb, then use new ethborder and parity (un-logged)
model9b.robust<-zelig(cwmid ~bothdem + lowgdp + landcontig +parity + beckpeace+ .spline1 + .spline2 + .spline3 + cvwonset + dyaddur + samecolony + ethborder2 + terrsim + landcontig*parity + landcontig*beckpeace + landcontig*.spline1 + landcontig*.spline2 + landcontig*.spline3 + landcontig*cvwonset + landcontig*dyaddur + landcontig*samecolony + landcontig*ethborder2 + landcontig*terrsim + prev.mid.count + PostColdWar + majdyad, data=data1.subset, model="logit")

#10 take model4zb, then use terrsim.untrans and parity (un-logged)
model10b.robust<-zelig(cwmid ~bothdem + lowgdp + landcontig +parity + beckpeace+ .spline1 + .spline2 + .spline3 + cvwonset + dyaddur + samecolony + ethborder + terrsim.untrans + landcontig*parity + landcontig*beckpeace + landcontig*.spline1 + landcontig*.spline2 + landcontig*.spline3 + landcontig*cvwonset + landcontig*dyaddur + landcontig*samecolony + landcontig*ethborder + landcontig*terrsim.untrans + prev.mid.count + PostColdWar + majdyad, data=data1.subset, model="logit")

#11 take model4zb, and use new ethborder2, terrsim.untrans and parity (un-loged)
model11b.robust<-zelig(cwmid ~bothdem + lowgdp + landcontig +parity + beckpeace+ .spline1 + .spline2 + .spline3 + cvwonset + dyaddur + samecolony + ethborder2 + terrsim.untrans + landcontig*parity + landcontig*beckpeace + landcontig*.spline1 + landcontig*.spline2 + landcontig*.spline3 + landcontig*cvwonset + landcontig*dyaddur + landcontig*samecolony + landcontig*ethborder2 + landcontig*terrsim.untrans + prev.mid.count + PostColdWar + majdyad, data=data1.subset, model="logit")


#Compare Fits
aic.modelsb<-c(AIC(model1zb), AIC(model2zb), AIC(model3zb), AIC(model4zb))
bic.modelsb<-c(AIC(model1zb, k=log(length(model1zb$fitted.values))), AIC(model2zb,k=log(length(model2zb$fitted.values)) ), AIC(model3zb, k=log(length(model3zb$fitted.values))), AIC(model4zb, k=log(length(model4zb$fitted.values))))




coefsb<-c(model1zb$coef[2], model2zb$coef[2], model3zb$coef[2], model4zb$coef[2],model5b.robust$coef[2],model6b.robust$coef[2],model7b.robust$coef[2],model8b.robust$coef[2],model9b.robust$coef[2],model10b.robust$coef[2],model11b.robust$coef[2])
sdsb <- c(sqrt(vcov(model1zb)[2,2]), sqrt(vcov(model2zb)[2,2]), sqrt(vcov(model3zb)[2,2]), sqrt(vcov(model4zb)[2,2]),sqrt(vcov(model5b.robust)[2,2]),sqrt(vcov(model6b.robust)[2,2]),sqrt(vcov(model7b.robust)[2,2]),sqrt(vcov(model8b.robust)[2,2]),sqrt(vcov(model9b.robust)[2,2]),sqrt(vcov(model10b.robust)[2,2]),sqrt(vcov(model11b.robust)[2,2]))
safe.trait.matb<-matrix(c(0,0,0,0,0,0  ,1,0,0,0,0,0   ,1,1,0,0,0,0   ,1,1,1,0,0,0   ,c(rep(1,3),1,0,0) , c(rep(1,3),0,1,0)  ,c(rep(1,3),0,0,1) , c(rep(1,3),1,1,0) , c(rep(1,3),1,0,1) , c(rep(1,3),0,1,1) , c(rep(1,3),1,1,1) )   ,nrow=11,ncol=6,byrow=TRUE)
#pdf(file="NewBothDemDotPlotv2.pdf",height=7, width=8)
test.square.legend(coefs=coefsb,sesWide=sdsb,modelnum=11,traitlabels=c("Low. Order Terms","PY Splines","Add. Controls","Alt. Eth. Link","Alt. Terrain","Alt. Parity"),traitnum=6,modellabels=c("Model 1","Model 2","Model 3","Model 4","Model 5","Model 6", "Model 7", "Model 8", "Model 9", "Model 10", "Model 11"), traitmat=safe.trait.matb)
#dev.off()

save(list=c("model5b.robust","model6b.robust","model7b.robust","model8b.robust","model9b.robust","model10b.robust","model11b.robust"), file="BothDemRobustOnly.RData")
rm(list=c("model5b.robust","model6b.robust","model7b.robust","model8b.robust","model9b.robust","model10b.robust","model11b.robust"))


detach(package:arm)
#Probability of MID for different democracy levels across 
#Now Graph Predicted Probabilities with their CIs for stable border variables
#USE last model
#Effect of Democracy
model4.z.test<-zelig(cwmid ~lowdem + lowgdp + nlparity + beckpeace+ .spline1 + .spline2 + .spline3 + cvwonset + dyaddur + samecolony + ethborder + terrsim + landcontig*nlparity +landcontig*beckpeace+ landcontig*.spline1 + landcontig*.spline2 + landcontig*.spline3 + landcontig*cvwonset + landcontig*dyaddur + landcontig + landcontig*samecolony + landcontig*ethborder + landcontig*terrsim + prev.mid.count + PostColdWar + majdyad, data=data1.subset, model="logit")



###LOW DEM

#set up range
dem.range<-min(data1.subset$lowdem, na.rm=TRUE):max(data1.subset$lowdem, na.rm=TRUE)
#set x
x.dem.m1<-setx(model1z, landcontig=0, landbeckpeace=0, landcvwonset=0, lowdem=dem.range)
x.dem.m2<-setx(model2z, beckpeace=0,,.spline1=0, .spline2=0, .spline3=0, samecolony=0, ethborder=0, landcontig=0, cvwonset=0, lowdem=dem.range)
x.dem.m3<-setx(model3z, beckpeace=0, .spline1=0, .spline2=0, .spline3=0, prev.mid.count=0, samecolony=0, ethborder=0, landcontig=0, cvwonset=0, lowdem=dem.range)
x.dem.m4<-setx(model4z, beckpeace=0, .spline1=0, .spline2=0, .spline3=0, prev.mid.count=0, samecolony=0, ethborder=0, landcontig=0, cvwonset=0, majdyad=0, PostColdWar=0, lowdem=dem.range)


#sim
sims.out.m1<- sim(model1z, x=x.dem.m1)
sims.out.m2<- sim(model2z, x=x.dem.m2)
sims.out.m3<- sim(model3z, x=x.dem.m3)
sims.out.m4<- sim(model4z, x=x.dem.m4)

#CIs
bounds.m1 <- t(apply(sims.out.m1$qi$ev, 2, quantile, probs=c(.025,.975)))
bounds.m2 <- t(apply(sims.out.m2$qi$ev, 2, quantile, probs=c(.025,.975)))
bounds.m3 <- t(apply(sims.out.m3$qi$ev, 2, quantile, probs=c(.025,.975)))
bounds.m4 <- t(apply(sims.out.m4$qi$ev, 2, quantile, probs=c(.025,.975)))

pdf("LowDemEffect2.pdf", height=5, width=8, family="Times",pointsize=10)
par(mfrow=c(1,2))
par(mar=c(4,5,2,1))
#x-axis
plot(NA, ylim=c(0,.02), xlim=c(-10,10), xlab="Lowest Democracy Score", ylab=expression(paste(p,"(",y==1,"|",x[i],")")), main="Predicted Probabilities")
#bars
arrows(dem.range,bounds.m1[,1],dem.range,bounds.m1[,2],code=3, length=.1, angle=90, col="grey", lwd=1, lty=2)
arrows(dem.range,bounds.m2[,1],dem.range,bounds.m2[,2], code=3, length=.1, angle=90, col="black", lwd=1, lty=2)
arrows(dem.range,bounds.m3[,1],dem.range,bounds.m3[,2], code=3, length=.1, angle=90, col="grey", lwd=1, lty=1)
arrows(dem.range,bounds.m4[,1],dem.range,bounds.m4[,2], code=3, length=.1, angle=90, col="black", lwd=1, lty=1)
#lines(dem.range, apply(sims.out.m1$qi$ev, 2, mean),col="cyan", lwd=1)
#lines(dem.range, apply(sims.out.m2$qi$ev, 2, mean),col="blue", lwd=1)
#lines(dem.range, apply(sims.out.m3$qi$ev, 2, mean),col="red", lwd=1)
#lines(dem.range, apply(sims.out.m4$qi$ev, 2, mean),col="green", lwd=1)
legend(-3.9,.02,c("Model 1 (Replication)","Model 2 (w/Lower Order Effects)","Model 3 (w/Low. Order and Full Splines)","Model 4 (w/ Add. Controls)"), col=c("grey","black","grey","black"), lwd=c(1,1,1,1), lty=c(2,2,1,1), cex=.6)

#barplot of relative risks
dem.sdplusminus<-c(mean(data1.subset$lowdem, na.rm=TRUE)-sd(data1.subset$lowdem, na.rm=TRUE), mean(data1.subset$lowdem, na.rm=TRUE)+sd(data1.subset$lowdem, na.rm=TRUE))
#This is -10 to 1
rr.m1<-sims.out.m1$qi$ev[,1]/sims.out.m1$qi$ev[,12]
rr.m2<-sims.out.m2$qi$ev[,1]/sims.out.m2$qi$ev[,12]
rr.m3<-sims.out.m3$qi$ev[,1]/sims.out.m3$qi$ev[,12]
rr.m4<-sims.out.m4$qi$ev[,1]/sims.out.m4$qi$ev[,12]

dem.mean.rr<-c(mean(rr.m1), mean(rr.m2), mean(rr.m3), mean(rr.m4))
dem.bound<-matrix(c(quantile(rr.m1, probs=c(.025, .975)),quantile(rr.m2, probs=c(.025,.975)),quantile(rr.m3, probs=c(.025,.975)),quantile(rr.m4, probs=c(.025,.975))),byrow=TRUE, nrow=4, ncol=2)
mp.foo<-barplot(dem.mean.rr,names.arg=c("Model 1 \n Replication", "Model 2 \n Low. Order", "Model 3 \n Low Order and \n PY Splines", "Model 4 \n Add. Controls"), main="Rel. Risk (mean+sd to mean-sd)",ylab=expression(RR==frac(paste(p,"(",y==1,"|",x[1],")"),paste(p,"(",y==1,"|",x[0],")"))), ylim=c(0,2.5), cex.names=.5, cex.lab=.8)
arrows(mp.foo,dem.bound[,1],mp.foo, dem.bound[,2], angle=90, ylim=c(0,6), code=3 ,col=c("grey50","black","grey50","black"), lwd=c(1,1,1,1), lty=c(2,2,1,1))
abline(h=1)
abline(h=0)
box()
dev.off()


##Same for both dem now
##BOTH DEM

x.bdem0.m1<-setx(model1zb, landcontig=0, landbeckpeace=0, landcvwonset=0, bothdem=0)
x.bdem1.m1<-setx(model1zb, landcontig=0, landbeckpeace=0, landcvwonset=0, bothdem=1)

x.bdem0.m2<-setx(model2zb, beckpeace=0, samecolony=0, ethborder=0, landcontig=0, cvwonset=0, bothdem=0)
x.bdem1.m2<-setx(model2zb, beckpeace=0, samecolony=0, ethborder=0, landcontig=0, cvwonset=0, bothdem=1)

x.bdem0.m3<-setx(model3zb, .spline1=0, .spline2=0, .spline3=0, prev.mid.count=0, samecolony=0, ethborder=0, landcontig=0, cvwonset=0, bothdem=0)
x.bdem1.m3<-setx(model3zb, .spline1=0, .spline2=0, .spline3=0, prev.mid.count=0, samecolony=0, ethborder=0, landcontig=0, cvwonset=0, bothdem=1)

x.bdem0.m4<-setx(model4zb, .spline1=0, .spline2=0, .spline3=0, prev.mid.count=0, samecolony=0, ethborder=0, landcontig=0, cvwonset=0, majdyad=0, PostColdWar=0, bothdem=0)
x.bdem1.m4<-setx(model4zb, .spline1=0, .spline2=0, .spline3=0, prev.mid.count=0, samecolony=0, ethborder=0, landcontig=0, cvwonset=0, majdyad=0, PostColdWar=0, bothdem=1)


#sim
sims.outb.m1<- sim(model1zb, x=x.bdem1.m1,  x1=x.bdem0.m1)
sims.outb.m2<- sim(model2zb, x=x.bdem1.m2,  x1=x.bdem0.m2)
sims.outb.m3<- sim(model3zb, x=x.bdem1.m3,  x1=x.bdem0.m3)
sims.outb.m4<- sim(model4zb, x=x.bdem1.m4,  x1=x.bdem0.m4)

#CIs
#boundsb.m1 <- t(apply(sims.outb.m1$qi$rr, 2, quantile, probs=c(.025,.975)))
#boundsb.m2 <- t(apply(sims.outb.m2$qi$rr, 2, quantile, probs=c(.025,.975)))
#boundsb.m3 <- t(apply(sims.outb.m3$qi$rr, 2, quantile, probs=c(.025,.975)))
#boundsb.m4 <- t(apply(sims.outb.m4$qi$rr, 2, quantile, probs=c(.025,.975)))

bdem.mean.rr<-c(mean(sims.outb.m1$qi$rr), mean(sims.outb.m2$qi$rr), mean(sims.outb.m3$qi$rr), mean(sims.outb.m4$qi$rr))
bdem.bound<-matrix(c(quantile(sims.outb.m1$qi$rr, probs=c(.025, .975)),quantile(sims.outb.m2$qi$rr, probs=c(.025,.975)),quantile(sims.outb.m3$qi$rr, probs=c(.025,.975)),quantile(sims.outb.m4$qi$rr, probs=c(.025,.975))),byrow=TRUE, nrow=4, ncol=2)
mp.foob<-barplot(bdem.mean.rr,names.arg=c("Model 1", "Model 2", "Model 3", "Model 4"), main="Both Democracy (1 to 0)",ylab=expression(paste(p,"(",y==1,"|",x[1],")","/",p,"(",y==1,"|",x[0],")"  )), ylim=c(0,5))
arrows(mp.foob,bdem.bound[,1],mp.foob, bdem.bound[,2], angle=90, ylim=c(0,6), code=3 ,col=c("cyan","blue","red","green"))
abline(h=1)
abline(h=0)
box()

#par(mfrow=c(2,2))
#plot.ci(sims.out.m1, xlab="Lowest Dem.", ylab="p(MID)", main="Model 1 (Replication)", ylim=c(0,.01))
#plot.ci(sims.out.m2, xlab="Lowest Dem.", ylab="p(MID)", main="Model 2 (w/Lower Order Effects)", ylim=c(0,.01))
#plot.ci(sims.out.m3, xlab="Lowest Dem.", ylab="p(MID)", main="Model 3 (w/Low. Order and Splines)", ylim=c(0,.01))
#plot.ci(sims.out.m4, xlab="Lowest Dem.", ylab="p(MID)", main="Model 3 (w/Add. Controls)", ylim=c(0,.005))



#MODEL WITHOUT DEMOCRACY--- CLAIMS OF Colinearity in Gibler.
model4z.NODEM<-zelig(cwmid ~lowgdp + nlparity + beckpeace + .spline1 + .spline2 + .spline3 + cvwonset + dyaddur + samecolony + ethborder + terrsim + landcontig*nlparity + landcontig*beckpeace + landcontig*.spline1 + landcontig*.spline2 + landcontig*.spline3 + landcontig*cvwonset + landcontig*dyaddur + landcontig + landcontig*samecolony + landcontig*ethborder + landcontig*terrsim + prev.mid.count + PostColdWar + majdyad, data=data1.subset, model="logit")
r.vcv<-vcovHC(model4z.NODEM)
linear.hypothesis(model4z.NODEM,c("nlparity:landcontig=0","cvwonset:landcontig=0", "dyaddur:landcontig=0","samecolony:landcontig=0","ethborder:landcontig=0","terrsim:landcontig=0" ))   

sink("TableNoDem.out")
apsrtable(model4z.NODEM,align="l", digits=3, stars=1, order="longest", lev=.05, coef.rows=1, coef.names=c("Intercept", "Lowest GDP", "Parity","Peace Yr.(Linear)","Peace Yr.(Spline 1)", "Peace Yr.(Spline 2)", "Peace Yr. (Spline 3)", "Civil War", "Dyad Age","Colonial History","Ethnic Border", "Terr. Similarity", "Contiguous","Previous Disputes", "Post Cold War", "Major Powers", "ln(parity)$\\times$Contig","Peace Yr.(L)$\\times$Contig","Spline 1$\\times$Contig","Spline 2$\\times$Contig","Spline 3$\\times$Contig","Civil War$\\times$Contig.","Dyad Age$\\times$Contig.","Col. Hist.$\\times$Contig.","Eth. Border$\\times$Contig.","Terr. Sim.$\\times$Contig."))
sink()



nlparity.range<- seq(min(data1.subset$nlparity, na.rm=TRUE), max(data1.subset$nlparity,na.rm=TRUE), by=.05)
cvwonset.range<-c(0,1)
samecolony.range<-c(0,1)
ethborder.range<-c(0,1)
dyaddur.range<-seq(min(data1.subset$dyaddur, na.rm=TRUE),max(data1.subset$dyaddur, na.rm=TRUE), by=5)
terrsim.range<-seq(min(data1.subset$terrsim, na.rm=TRUE), max(data1.subset$terrsim, na.rm=TRUE), by=.25)
#spline1.range<-as.numeric(row.names((table(data1.subset$.spline1)))[81:55])
#spline2.range<-as.numeric(row.names((table(data1.subset$.spline2)))[81:55])
#spline3.range<-as.numeric(row.names((table(data1.subset$.spline3)))[81:55])

py.spline.vals<-as.data.frame(unique(data1.subset[,c("beckpeace",".spline1",".spline2",".spline3")]))
py.spline.vals2<-py.spline.vals[order(py.spline.vals[,"beckpeace"]),]
spline1.range<-py.spline.vals2[,".spline1"]
spline2.range<-py.spline.vals2[,".spline2"]
spline3.range<-py.spline.vals2[,".spline3"]

plot.interaction.minmax<- function(model,var,var.range,label,range.max) {
	x.test0min<-setx(model,	fn = list(numeric = mean, ordered = median, others = mode),lowdem=3, lowgdp=.1, PostColdWar=1, majdyad=0, prev.mid.count=1, cvwonset=0, samecolony=0 , beckpeace=0, .spline1=0, .spline2=0, .spline3=0, landcontig=0)
	x.test0min[,var]<-var.range[1]
	x.test0max<-setx(model,	fn = list(numeric = mean, ordered = median, others = mode),lowdem=3, lowgdp=.1, PostColdWar=1, majdyad=0, prev.mid.count=1, cvwonset=0, samecolony=0 , beckpeace=0,  .spline1=0, .spline2=0, .spline3=0, landcontig=0)
    x.test0max[,var]<-var.range[2]
 	x.test1min<-setx(model,	fn = list(numeric = mean, ordered = median, others = mode),lowdem=3, lowgdp=.1, PostColdWar=1, majdyad=0, prev.mid.count=1, cvwonset=0, samecolony=0 , beckpeace=0, .spline1=0, .spline2=0, .spline3=0, landcontig=1)
	x.test1min[,var]<-var.range[1]
	x.test1min[,paste(var,":","landcontig",sep="")]<-var.range[1]
	x.test1max<-setx(model,	fn = list(numeric = mean, ordered = median, others = mode),lowdem=3, lowgdp=.1, PostColdWar=1, majdyad=0, prev.mid.count=1, cvwonset=0, samecolony=0 , beckpeace=0, .spline1=0, .spline2=0, .spline3=0, landcontig=1)
	x.test1max[,var]<-var.range[2]
	x.test1max[,paste(var,":","landcontig",sep="")]<-var.range[2]
#return(rbind(x.test0min,x.test0max,x.test1min,x.test1max))
        sims.all<-sim(model,x=x.test0min, num=5000)
		sim0min<-sims.all$qi$ev
		sim0max<-sim(model,x=x.test0max, prev=sims.all$par)$qi$ev
		sim1min<-sim(model,x=x.test1min, prev=sims.all$par)$qi$ev
		sim1max<-sim(model,x=x.test1max, prev=sims.all$par)$qi$ev
			test.bound0<-quantile(sim0max/sim0min,probs=c(.025,.975))
			test.mean0<-mean(sim0max/sim0min)
			test.bound1<-quantile(sim1max/sim1min,probs=c(.025,.975))	
			test.mean1<-mean(sim1max/sim1min)
			test.bound.diff<-quantile((sim1max/sim1min)/(sim0max/sim0min),probs=c(.025,.975))
			test.mean.diff<-mean((sim1max/sim1min)/(sim0max/sim0min))
				mp<-barplot(c(test.mean1,test.mean0, test.mean.diff),names.arg=c("Contig.", "Non-contig.", "Ratio"), main=paste(label), ylab=expression(RR==frac(paste(p,"(",y==1,"|",x[1],")"),paste(p,"(",y==1,"|",x[0],")")  )), ylim=c(0,range.max),cex.lab=.8, mgp=c(2,1,0))
				arrows(mp,c(test.bound1[1],test.bound0[1],test.bound.diff[1]),mp, c(test.bound1[2],test.bound0[2],test.bound.diff[2]), angle=90, ylim=c(0,range.max), code=3 ,lty=c(1,1,2),col=c("black","grey50","black"))
				abline(h=1)
				abline(h=0)
				abline(v=(mp[2]+mp[3])/2)
				axis(side=4, at=0:range.max,tick=TRUE)
				mtext(bquote(frac(RR[Contig],RR[Non])),side=4, line=3, cex=.45)
				box()
}
#To save uncomment.
#pdf(file="StableBorderEffects.pdf",height=9, width=7)
par(mfcol=c(3,2))
par(mar=c(5.5,5,5,5.5))
par(oma=c(1,1,1,1))


#Civil War(0 to 1)
plot.interaction.minmax(model4z,"cvwonset", c(min(cvwonset.range),max(cvwonset.range)),"Civil War (0 to 1)",range.max=5)

#same colonial history
plot.interaction.minmax(model4z, "samecolony", c(0,1), "Same Col. History (0 to 1)", range.max=5)

#ethnic border
plot.interaction.minmax(model4z, "ethborder", c(0,1),"Divided Ethnic Group  (0 to 1)", range.max=7)

#nlparity
plot.interaction.minmax(model4z, "nlparity", c(mean(data1.subset$nlparity, na.rm=TRUE)-sd(data1.subset$nlparity, na.rm=TRUE), mean(data1.subset$nlparity, na.rm=TRUE)+sd(data1.subset$nlparity, na.rm=TRUE)), "Parity (mean-sd to mean+sd)", range.max=5 )

#terrsim
plot.interaction.minmax(model4z, "terrsim", c(mean(data1.subset$terrsim, na.rm=TRUE)-sd(data1.subset$terrsim, na.rm=TRUE), mean(data1.subset$terrsim, na.rm=TRUE)+sd(data1.subset$terrsim, na.rm=TRUE)), "Terr. Similarity (mean-sd to mean+sd)", range.max=5 )

#Dyad Duration
plot.interaction.minmax(model4z, "dyaddur", c(mean(data1.subset$dyaddur, na.rm=TRUE)-sd(data1.subset$dyaddur, na.rm=TRUE), mean(data1.subset$dyaddur, na.rm=TRUE)+sd(data1.subset$dyaddur, na.rm=TRUE)), "Dyad Duration (mean-sd to mean+sd)", range.max=5 )

#dev.off()

#testing splines
spline.hypothesis.mat<-matrix(rep(0,27*4),ncol=4)
spline.hypothesis.mat[19,1]<-1
spline.hypothesis.mat[20,2]<-1
spline.hypothesis.mat[21,3]<-1
spline.hypothesis.mat[22,4]<-1
linear.hypothesis(model3z,t(spline.hypothesis.mat),rep(0,4))
#is significant, need to look at direction
#risk ratio vs. MID that just happened. (code for this is below)

#Add plot comparing pr(MID) for stable border dyads versus unstable borders (using 7 concepts/9 variables) and a simple territorial dispute measure
#data1.subset$mindyad<-ifelse(data1.subset$majpow1==0 & data1.subset$majpow2==0,1,0)
model5.plus<-zelig(cwmid ~lowdem + lowgdp + nlparity + beckpeace+ .spline1 + .spline2 + .spline3 + cvwonset + dyaddur + samecolony + ethborder + terrsim + landcontig*nlparity + landcontig*beckpeace + landcontig*.spline1 + landcontig*.spline2 + landcontig*.spline3 + landcontig*cvwonset + landcontig*dyaddur + landcontig + landcontig*samecolony + landcontig*ethborder + landcontig*terrsim + prev.mid.count + PostColdWar + majdyad + mindyad + logdist, data=data1.subset, model="logit")
summary(mode15.plus)
model5plus.withTerDispute<-zelig(cwmid ~lowdem + lowgdp + nlparity + beckpeace+ .spline1 + .spline2 + .spline3 + cvwonset + dyaddur + samecolony + ethborder + terrsim + landcontig*nlparity + landcontig*beckpeace + landcontig*.spline1 + landcontig*.spline2 + landcontig*.spline3 + landcontig*cvwonset + landcontig*dyaddur + landcontig + landcontig*samecolony + landcontig*ethborder + landcontig*terrsim + prev.mid.count + PostColdWar + majdyad  + logdist + terrdyad + landcontig*terrdyad, data=data1.subset, model="logit")
summary(model5plus.withTerDispute)




#set up plot
#pdf(file="plotEVTest.pdf")
par(mfrow=c(4,2))
#First For Democracy (weak link), for all 4 models
dem.range<-min(data1.subset$lowdem, na.rm=TRUE):max(data1.subset$lowdem, na.rm=TRUE)
x.dem0<-setx(model4.z.test, .spline1=0, .spline2=0, .spline3=0, prev.mid.count=1, samecolony=0, ethborder=0, landcontig=0, cvwonset=0, lowdem=dem.range)
x.dem1<-setx(model4.z.test, .spline1=0, .spline2=0, .spline3=0, prev.mid.count=1, samecolony=0, ethborder=0, landcontig=1, cvwonset=0, lowdem=dem.range)
sims.out<- sim(model4.z.test, x=x.dem0, x1=x.dem1)

#plot.ci(sims.out, xlab="Lowest Democracy", ylab="p(MID)")

#Then both dem, for all 4 models
#Show change in predicted probability



#Now for Interactions
#Parity
#Expected Values
x.parity0<-setx(model4.z.test, .spline1=0, .spline2=0, .spline3=0, prev.mid.count=1, samecolony=0, ethborder=0, landcontig=0, cvwonset=0, nlparity=nlparity.range)
x.parity1<-setx(model4.z.test, .spline1=0, .spline2=0, .spline3=0, prev.mid.count=1, samecolony=0, ethborder=0, landcontig=1, cvwonset=0, nlparity=nlparity.range)
sims.out<- sim(model4.z.test, x=x.parity0,x1=x.parity1)
plot.ci(sims.out, xlab="Parity", ylab="p(MID)")
#Interaction




#Civial war
x.cvw0<-setx(model4.z.test, .spline1=0, .spline2=0, .spline3=0, prev.mid.count=1, samecolony=0, ethborder=0, landcontig=0, cvwonset=cvwonset.range)
x.cvw1<-setx(model4.z.test, .spline1=0, .spline2=0, .spline3=0, prev.mid.count=1, samecolony=0, ethborder=0, landcontig=1, cvwonset=cvwonset.range)
sims.out<- sim(model4.z.test, x=x.cvw0,x1=x.cvw1)
#plot.ci(sims.out, xlab="Civil War", ylab="p(MID)", ylim=c(0,1))
#FIX THIS


#dyaddur
x.dyaddur0<-setx(model4.z.test, .spline1=0, .spline2=0, .spline3=0, prev.mid.count=1, samecolony=0, ethborder=0, landcontig=0, cvwonset=0, dyaddur=dyaddur.range)
x.dyaddur1<-setx(model4.z.test, .spline1=0, .spline2=0, .spline3=0, prev.mid.count=1, samecolony=0, ethborder=0, landcontig=1, cvwonset=0, dyaddur=dyaddur.range)
sims.out<- sim(model4.z.test, x=x.dyaddur0,x1=x.dyaddur1)
plot.ci(sims.out, xlab="Dyad Duration", ylab="p(MID)")
plot.ci(sims.out, qi="fd", xlab="Dyad Duration", ylab="p(MID|Contig)- p(MID|Noncontig)", col="black", main="Difference")
abline(h=0)


#terrsim
x.terrsim0<-setx(model4.z.test, .spline1=0, .spline2=0, .spline3=0, prev.mid.count=1, samecolony=0, ethborder=0, landcontig=0, cvwonset=0, terrsim=terrsim.range)
x.terrsim1<-setx(model4.z.test, .spline1=0, .spline2=0, .spline3=0, prev.mid.count=1, samecolony=0, ethborder=0, landcontig=1, cvwonset=0, terrsim=terrsim.range)
sims.out<- sim(model4.z.test, x=x.terrsim0,x1=x.terrsim1)

plot.ci(sims.out, xlab="Terr. Similarity", ylab="p(MID)", main="Predicted Probabilities")
plot.ci(sims.out, qi="fd", xlab="Terr. Similarity", ylab="p(MID|Contig)- p(MID|Noncontig)", col="black", main="Difference")
abline(h=0)
#Splines

spline.range.linear<-(1:length(spline1.range)-1)
#dyad dur can be set to mean or to 0:(length(spline1.range)-1)
x.spline0<-setx(model4z, beckpeace=spline.range.linear, .spline1=spline1.range, .spline2=spline2.range, .spline3=spline3.range, prev.mid.count=1, samecolony=0, ethborder=0, landcontig=0, cvwonset=0, terrsim=-1.6, dyaddur=(1:length(spline1.range)-1), prev.mid.count=0, PostColdWar=1, majdyad=0,nlparity=.2)
x.spline1<-setx(model4z, beckpeace=spline.range.linear, .spline1=spline1.range, .spline2=spline2.range, .spline3=spline3.range, prev.mid.count=1, samecolony=0, ethborder=0, landcontig=1, cvwonset=0, terrsim=-1.6, dyaddur=(1:length(spline1.range)-1), prev.mid.count=0, PostColdWar=1, majdyad=0, nlparity=.2)
sims.out<- sim(model4z, x=x.spline0,x1=x.spline1)
correct.ev0<-cbind(spline.range.linear,t(sims.out$qi$ev))
correct.ev1<-cbind(spline.range.linear,t(sims.out$qi$fd+sims.out$qi$ev))
rr.base0<-matrix(NA,ncol=1000,nrow=length(spline.range.linear))
rr.base1<-matrix(NA,ncol=1000,nrow=length(spline.range.linear))
ratio.of.rr.splines<-matrix(NA,ncol=1000,nrow=length(spline.range.linear))
for (i in 1:length(spline1.range)) {
rr.base0[i,]<-correct.ev0[i,-1]/correct.ev0[1,-1]
rr.base1[i,]<-correct.ev1[i,-1]/correct.ev1[1,-1]
ratio.of.rr.splines[i,]<-rr.base1[i,]/rr.base0[i,]
}

bounds0 <- t(apply(rr.base0[,1:1000], 1, quantile, probs=c(.025,.975)))
bounds1 <- t(apply(rr.base1[,1:1000], 1, quantile, probs=c(.025,.975)))
bounds.ratio <- t(apply(ratio.of.rr.splines[,1:1000], 1, quantile, probs=c(.025,.975)))
#x-axis
pdf(file="SplineEffect.pdf", height=8, width=5)
par(mfrow=c(2,1))
par(mar=c(5,6,4,2))
plot(NA, ylim=c(0,.50), xlim=c(1,length(spline1.range)), ylab=expression(RR==frac(paste(p,"(",y==1,"|",x[i],")"),paste(p,"(",y==1,"|",x[0],")"))), main="Risk Ratio for Peace Years (baseline=0)",xlab="Peace Years", cex.lab=.8 )
arrows(1:length(spline1.range),bounds0[,1],1:length(spline1.range),bounds0[,2], length=0,lwd=3,lty=1)
arrows(1:length(spline1.range),bounds1[,1],1:length(spline1.range),bounds1[,2], length=0,lwd=1, lty=1)
abline(h=1)
#
legend(25,.4,c("Contiguous", "Not Contiguous"),lwd=c(1,3), lty=c(1,1))

plot(NA, ylim=c(0,3), xlim=c(1,length(spline1.range)), ylab=expression(frac(RR[Contig],RR[Non])), main="Risk Ratio for Peace Years (baseline=0)",xlab="Peace Years" , cex.lab=.8)
arrows(1:length(spline1.range),bounds.ratio[,1],1:length(spline1.range),bounds.ratio[,2], length=0,col="black")
abline(h=1)
dev.off()
#INSIGNIFICANT DIFFERENCE FROM NEARLY THE WHOLE SPACE--not significant difference
#legend(10,1,c("Contiguous", "Not Contiguous"),col=c("blue","red"),lwd=c(1,1))


#raw p(mid)
bounds0 <- t(apply(correct.ev0[,2:1001], 1, quantile, probs=c(.025,.975)))
bounds1 <- t(apply(correct.ev1[,2:1001], 1, quantile, probs=c(.025,.975)))
#x-axis
plot(NA, ylim=c(0,.2), xlim=c(0,26), ylab=expression(paste(p,"(",y==1,"|",x[i],")")), main="Predicted Probability",xlab="Peace Years" )
arrows(0:26,bounds0[,1],0:26,bounds0[,2], length=0,col="red")
arrows(0:26,bounds1[,1],0:26,bounds1[,2], length=0,col="blue")
#
legend(10,.07,c("Contiguous", "Not Contiguous"),col=c("blue","red"),lwd=c(1,1))


