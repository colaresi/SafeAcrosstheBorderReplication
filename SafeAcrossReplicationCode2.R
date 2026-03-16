#Replication Code for Safe Across the Border
#Analysis of Monadic Democracy 
#findings for Appendix
library(Zelig)
library(arm)
library(boot)
library(apsrtable)
library(car)

load("Replication/SafeAcrossReplicationData2")

modelDem.1<- zelig(dem.dum ~actor.gdp.ln+landnlparity+landterrsim+landbeckpeace+landdyaddur+landeth+landcolony+neighbor.cvwonset+demspline+.spline1+.spline2+.spline3+.prefail, data=Democ.Data1.subset, model="logit")

modelDem.2<- zelig(dem.dum ~actor.gdp.ln+landnlparity+landterrsim+landbeckpeace+landdyaddur+landeth+landcolony+neighbor.cvwonset+demspline+.spline1+.spline2+.spline3+.prefail + year + num.border.ln + actor.age + any.colony , data=Democ.Data1.subset, model="logit")

modelDem.0<-zelig(dem.dum ~actor.gdp.ln+demspline+.spline1+.spline2+.spline3+.prefail+year, data=Democ.Data1.subset, model="logit")

sink("Dem1Results.out")
apsrtable(modelDem.1, modelDem.2, modelDem.0, align="l",digits=3, stars=1, order="longest", lev=.05, coef.rows=1, coef.names=c("Intercept","GDP","Neighbor Parity", "Neighbor Terr. Sim.", "Neighbor Peace Yrs.", "Miniumum Border Age", "Divided Ethnic Group", "Neighbor with Same Col. History", "Civil War in Neighbor" , " Years Democratic","Dem. Spline 1", "Dem. Spline 2", "Dem. Spline 3", "Previous Experience with Dem.","year","ln(Number of Neighbors)" ,"Age of State", "Prev. Colony"), caption="Logistic Regression results predicting whether a state is a democracy. The analysis is conducted at the monadic level only for states that have at least one neighbor.", label="tab:Dem1Results")
sink()

linear.hypothesis(modelDem.2,c("landnlparity=0","landterrsim=0","landdyaddur=0","landeth=0","landcolony=0","neighbor.cvwonset=0"))



modelDem.3<- zelig(dem.dum ~actor.gdp.ln+landnlparity+landterrsim+landbeckpeace+landdyaddur+landeth+landcolony+neighbor.cvwonset+demspline+.spline1+.spline2+.spline3+.prefail + year + num.border.ln + actor.age + any.colony + monadic.peaceyrs, data=Democ.Data1.subset, model="logit")


