library(ggplot2)

# Input indices and variables ----
X0<-read.csv("data/MSASprawl_all_fnc_Dec24.csv")
X0$N76<-round(X0$Pop76/1000)
X0$N92<-round(X0$Pop92/1000)
X0$N16<-round(X0$Pop16/1000)
X0$MSAkm2<-X0$area_ha/100


# Urban and Residential area totals----
##  Effect of removing roads ----
plot(y=density(log10(X0$AU16))$y*nrow(X0),
     x=density(log10(X0$AU16))$x,
     type = "l",
     ylab = "frequency",
     xlab = "log10 (sq.m surface)")
lines(y=density(log10(X0$AU16X))$y*nrow(X0),
      x=density(log10(X0$AU16X))$x,
      lty=3)
lines(y=density(log10(X0$AR16))$y*nrow(X0),
      x=density(log10(X0$AR16))$x,
      col="blue")
lines(y=density(log10(X0$AR16X))$y*nrow(X0),
      x=density(log10(X0$AR16X))$x,
      lty=3 , col="blue")
legend(9.5,250,legend=c("Urban 2016", "Urban-Xroads 2016", "Residential 2016", "Residential-Xroads 2016"),
       col=c("black", "black","blue","blue"), lty=c(1,1,3,3), cex=0.5,
       box.lty=0)

plot(y=density(log10(X0$AU92))$y*nrow(X0),
     x=density(log10(X0$AU92))$x,
     type = "l",
     ylab = "frequency",
     xlab = "log10 (sq.m surface)")
lines(y=density(log10(X0$AU92X))$y*nrow(X0),
      x=density(log10(X0$AU92X))$x,
      lty=3)
lines(y=density(log10(X0$AR92))$y*nrow(X0),
      x=density(log10(X0$AR92))$x,
      col="blue")
lines(y=density(log10(X0$AR92X))$y*nrow(X0),
      x=density(log10(X0$AR92X))$x,
      lty=3 , col="blue")
legend(9.5,250,legend=c("Urban 1992", "Urban-Xroads 1992", "Residential 1992", "Residential-Xroads 1992"),
       col=c("black", "black","blue","blue"), lty=c(1,1,3,3), cex=0.5,
       box.lty=0)

plot(y=density(log10(X0$AU76))$y*nrow(X0),
     x=density(log10(X0$AU76))$x,
     type = "l",
     ylab = "frequency",
     xlab = "log10 (sq.m surface)")
lines(y=density(log10(X0$AU76X))$y*nrow(X0),
      x=density(log10(X0$AU76X))$x,
      lty=3)
lines(y=density(log10(X0$AR76))$y*nrow(X0),
      x=density(log10(X0$AR76))$x,
      col="blue")
lines(y=density(log10(X0$AR76X))$y*nrow(X0),
      x=density(log10(X0$AR76X))$x,
      lty=3 , col="blue")
legend(9.5,250,legend=c("Urban 1976", "Urban-Xroads 1976", "Residential 1976", "Residential-Xroads 1976"),
       col=c("black", "black","blue","blue"), lty=c(1,1,3,3), cex=0.5,
       box.lty=0)

hist((X0[,"AU16"]-X0[,"AU16X"])/X0[,"AU16"])
hist((X0[,"AR16"]-X0[,"AR16X"])/X0[,"AR16"])
hist((X0[,"AU76"]-X0[,"AU76X"])/X0[,"AU76"])
hist((X0[,"AR16"]-X0[,"AR16X"])/X0[,"AR16"])

## Table of surfaces *10^-6(i.e. in sq km)
Surf16<-colSums(X0[,c("AU16","AR16","AU16X","AR16X")])*10^-6
Surf92<-colSums(X0[,c("AU92","AR92","AU92X","AR92X")])*10^-6
Surf76<-colSums(X0[,c("AU76","AR76","AU76X","AR76X")])*10^-6
Surfs<-as.data.frame(rbind(Surf76,Surf92,Surf16))
names(Surfs)<-c("U","R","U-Xroads","R-Xroads")
Surfs

Surfs2<-Surfs
Surfs2[,"UDiff"]<-Surfs2$U-Surfs2$'U-Xroads'
Surfs2[,"RDiff"]<-Surfs2$R-Surfs2$'R-Xroads'
Surfs2[,"UDiff_pc"]<-Surfs2[,"UDiff"]/Surfs2$U
Surfs2[,"RDiff_pc"]<-Surfs2[,"RDiff"]/Surfs2$R
Surfs2$SurfMSA<-sum(X0$MSAkm2)


## Levels of filling up, i.e. tightness of, the MSA total surface
X0$tightness16<-(X0$AU16/1000000)/X0$MSAkm2
X0$tightness92<-(X0$AU92/1000000)/X0$MSAkm2
X0$tightness76<-(X0$AU76/1000000)/X0$MSAkm2
summary(X0$tightness16)
summary(X0$tightness92)
summary(X0$tightness76)
X0[order(X0$tightness16,decreasing = TRUE),c("maincity","N16","tightness16","tightness76")]
#Below I have attempted to use tightness as a control for the regression
# of surfaces on population (scaling, or density elasticity).

# Pop totals (in thousands) ----
Pop76<-sum(X0[,"N76"])
Pop92<-sum(X0[,"N92"])
Pop16<-sum(X0[,"N16"])
ratio_92_76=round(Pop92/Pop76,digits=2)
ratio_16_76=round(Pop16/Pop76,digits=2)
PopTot<-data.frame(Year1976=Pop76,
             Year1992=Pop92,
             ratio1992to1976=ratio_92_76,
             Year2016=Pop16,
             ratio2016to1976=ratio_16_76)
row.names(PopTot)<-"Population N (x1000 inh.)"
PopTot

# Table 1 ----
SurfTot<-data.frame(round(t(Surfs),digits=0))
# add ratio to 1976 for surfaces 92 and 16 as in total pop table
SurfTot$ratio1992to1976<-round(SurfTot[,"Surf92"]/SurfTot[,"Surf76"],digits=2)
SurfTot$ratio2016to1976<-round(SurfTot[,"Surf16"]/SurfTot[,"Surf76"],digits=2)
SurfTot<-SurfTot[,c(1,2,4,3,5)]
names(SurfTot)<-names(PopTot)
rownames(SurfTot)<-c("Urban U (sq.km)","Residential R (sq.km)","U-Xroads (sq.km)","R-Xroads (sq.km)")

Totals<-rbind(PopTot,SurfTot)
Totals

TotTex<-stargazer::stargazer(Totals,summary = FALSE)
cat(TotTex,sep = "\n")

# Table Appendix B----
# Descriptive stats for surfaces and population

XNSurf<-X0[,c("AU76","AU92","AU16",
          "AR76","AR92","AR16",
          "AU76X","AU92X","AU16X",
          "AR76X","AR92X","AR16X")]*10^-6
XNsurftex<-stargazer::stargazer(XNSurf,
                        summary.stat = c("mean", "sd","min","p25","median", "p75", "max"),
                        digits=0)
cat(XNsurftex,sep = "\n")

XNtex<-stargazer::stargazer(X0[,c("N76","N92","N16")],
                     summary.stat = c("mean", "sd","min","p25","median", "p75", "max"),
                     digits=0)
cat(XNtex,sep = "\n")

# Table 2 ----
## Keeps only indices or Table 2 ----
X<-X0[,c("maincity","D16","D92","D76","P16","P92","P76","S16","S92","S76")]
X$B76<-X0[,"sprawl_1976"]
X$B92<-X0[,"sprawl_1992"]

# summary stats of indices to latex
# Pop density and PA without digits
A<-stargazer::stargazer(X[,2:7],
                        summary.stat = c("mean", "sd","min","p25","median", "p75", "max"),
                        digits=0)
# sprawl indices 2 digits
B<-stargazer::stargazer(X[8:12],
                        summary.stat = c("mean", "sd","min", "p25","median", "p75", "max"),
                        digits=2)
#recombine A and B
AB<-c(A[1:17],B[12:16],A[18:20])
cat(AB,sep = "\n")


# Correlations----
corDP16<-round(cor(X0$D16,X0$P16),2) #correlation
gA<-ggplot(data=X0)+
  geom_point(aes(x=D16,y=P16), size=0.5, col='darkred')+
  geom_hline(yintercept=mean(X0$P16),col='darkred', linetype="dashed", alpha=0.5)+
  geom_vline(xintercept=mean(X0$D16),col='darkred', linetype="dashed", alpha=0.5)+
  geom_smooth(aes(x=D16,y=P16), method = "lm", se = FALSE, col='grey', linewidth=0.5)+
  annotate("text", label = paste0("pearson cor.=",corDP16), size = 4,x=Inf, y = Inf,vjust=1, hjust=1)+
  theme_bw()+labs(x="D16",y="P16")
corDS16<-round(cor(X0$D16,X0$S16),2) #correlation
gB<-ggplot(data=X0)+
  geom_point(aes(x=D16,y=S16), size=0.5, col='darkred')+
  geom_hline(yintercept=mean(X0$S16),col='darkred', linetype="dashed", alpha=0.5)+
  geom_vline(xintercept=mean(X0$D16),col='darkred', linetype="dashed", alpha=0.5)+
  geom_smooth(aes(x=D16,y=S16), method = "lm", se = FALSE, col='grey', linewidth=0.5)+
  annotate("text", label = paste0("pearson cor.=",corDS16), size = 4,x=Inf, y = Inf,vjust=1, hjust=1)+
  theme_bw()+labs(x="D16",y="S16")
corPS16<-round(cor(X0$P16,X0$S16),2) #correlation
gC<-ggplot(data=X0)+
  geom_point(aes(x=P16,y=S16), size=0.5, col='darkred')+
  geom_hline(yintercept=mean(X0$S16),col='darkred', linetype="dashed", alpha=0.5)+
  geom_vline(xintercept=mean(X0$P16),col='darkred', linetype="dashed", alpha=0.5)+
  geom_smooth(aes(x=P16,y=S16), method = "lm", se = FALSE, col='grey', linewidth=0.5)+
  annotate("text", label = paste0("pearson cor.=",corPS16), size = 4,x=Inf, y = Inf,vjust=1, hjust=1)+
  theme_bw()+labs(x="P16",y="S16")
gABC<-gridExtra::grid.arrange(gA, gB, gC, nrow = 1)

gABC

# 3D interactive plot of 3 indices:----
library(plotly)
with(X0, plot_ly(x=P16, y=S16, z=D16, type="scatter3d", mode="markers", color=log10(N16*1000)))


# Ten most ten least sprawl >1 milion----
Xmio<-X[X0$N16>1000,]
Xmio$D16<-round(Xmio$D16)
Xmio$S16<-round(Xmio$S16,digits=2)
Xmio$P16<-round(Xmio$P16,digits=0)
Xmio$D76<-round(Xmio$D76)
Xmio$S76<-round(Xmio$S76,digits=2)
Xmio$P76<-round(Xmio$P76,digits=0)

## Sorted according to openness index---- 
#Most sprawled
MostS<-Xmio[order(Xmio$S16,decreasing = TRUE)[1:10],c("maincity","S16","S76","P16","P76","D16","D76")]
#Least sprawled
LeastS<-Xmio[rev(order(Xmio$S16,decreasing = FALSE)[1:10]),c("maincity","S16","S76","P16","P76","D16","D76")]

Mosttex<-stargazer::stargazer(MostS,summary = FALSE,rownames=FALSE,digits=2)
cat(Mosttex,sep = "\n")
Leasttex<-stargazer::stargazer(LeastS,summary = FALSE,rownames=FALSE,digits=2)
cat(Leasttex,sep = "\n")

## Indices compared---- 
MostS<-Xmio[order(Xmio$S16,decreasing = TRUE)[1:10],c("maincity","S16")]
MostP<-Xmio[order(Xmio$P16,decreasing = TRUE)[1:10],c("maincity","P16")]
LeastD<-Xmio[order(Xmio$D16,decreasing = FALSE)[1:10],c("maincity","D16")]
a<-cbind(MostS,MostP,LeastD)

LeastS<-Xmio[rev(order(Xmio$S16,decreasing = FALSE)[1:10]),c("maincity","S16")]
LeastP<-Xmio[rev(order(Xmio$P16,decreasing = FALSE)[1:10]),c("maincity","P16")]
MostD<-Xmio[rev(order(Xmio$D16,decreasing = TRUE)[1:10]),c("maincity","D16")]
b<-cbind(LeastS,LeastP,MostD)
ab<-rbind(a,names(b),b)

mostleast_compt_ex<-stargazer::stargazer(ab,summary = FALSE,rownames=FALSE,digits=2)
cat(mostleast_compt_ex,sep = "\n")

# Area change according to pop change ----
## Residential area change----
ggplot(data=X0)+
  geom_point(aes(x=N16/N76,y=AR16X/AR76X), size=0.5, col='darkblue')+
  geom_vline(aes(xintercept=mean(N16/N76)), lty=5, linewidth=0.5,col='darkblue')+
  geom_hline(aes(yintercept=mean(AR16X/AR76X)), lty=5, linewidth=0.5,col='darkblue')+
  geom_abline(slope=1,col="lightgreen")+#1 to 1 slope, i.e. below means surface growth lower than pop growth
  theme_bw()+labs()
 #rather random but area change ratio always bigger
 # than population change ratio indicating dedensification,
# urban residential development is not as dense as earelier (76) development
 # as it happens in the periphery (still the differences are huge:
 # on average a 5.7-fold residential area increase for a 1.6-fold average increase in population over 40 years)
mean(X0$N16/X0$N76)
mean(X0$AR16X/X0$AR76X)
mean(X0$N92/X0$N76)
mean(X0$AR92X/X0$AR76X)
mean(X0$N16/X0$N92)
mean(X0$AR16X/X0$AR92X)

## Urban area change----
ggplot(data=X0)+
  geom_point(aes(x=N16/N76,y=AU16X/AU76X), size=0.5, col='darkblue')+
  geom_vline(aes(xintercept=mean(N16/N76)), lty=5, linewidth=0.5,col='darkblue')+
  geom_hline(aes(yintercept=mean(AU16X/AU76X)), lty=5, linewidth=0.5,col='darkblue')+
  geom_abline(slope=1,col="lightgreen")+#1 to 1 slope, i.e. below means surface growth lower than pop growth
  theme_bw()+labs()

mean(X0$N16/X0$N76)
mean(X0$AU16X/X0$AU76X)
mean(X0$N92/X0$N76)
mean(X0$AU92X/X0$AU76X)
mean(X0$N16/X0$N92)
mean(X0$AU16X/X0$AU92X)

#Same therefore for overall urban change but the proportions are smaller
#and in fact similar to population change in the period 76-92:
# 1.35 against 1.31 for population

# Area use as a f(population) (elasticity)----

mod76X<-lm(log10(X0$AR76X)~log10(X0$N76))
mod92X<-lm(log10(X0$AR92X)~log10(X0$N92))
mod16X<-lm(log10(X0$AR16X)~log10(X0$N16))
#Including tightness as a control takes care of the reduction of availbale
# area as cities grow given a fixed definition of MSA,
# Some bigger MSA could be more tight and some of the residential are do not appear here
# reduces slightly coefficients
mod76X_tight<-lm(log10(X0$AR76X)~log10(X0$N76)+X0$tightness76)
mod92X_tight<-lm(log10(X0$AR92X)~log10(X0$N92)+X0$tightness92)
mod16X_tight<-lm(log10(X0$AR16X)~log10(X0$N16)+X0$tightness16)

#Compare with MSA based surface (for 92 because it is the corresponding definition)
mod92MAS<-lm(log10(X0$MSAkm2)~log10(X0$N92))
#giving the 0.5 coef similar in Ahlfeldt and Pietronero
mod92MAS

#Robustness to using urban or residential and removing roads
mod92X<-lm(log10(X0$AR92X)~log10(X0$N92))
mod92R<-lm(log10(X0$AR92)~log10(X0$N92))
mod92UX<-lm(log10(X0$AU92X)~log10(X0$N92))
mod92U<-lm(log10(X0$AU92)~log10(X0$N92))
cbind(coef(mod92X)[2],coef(mod92R)[2],coef(mod92UX)[2],coef(mod92U)[2])
mod76X<-lm(log10(X0$AR76X)~log10(X0$N76))
mod76R<-lm(log10(X0$AR76)~log10(X0$N76))
mod76UX<-lm(log10(X0$AU76X)~log10(X0$N76))
mod76U<-lm(log10(X0$AU76)~log10(X0$N76))
cbind(coef(mod76X)[2],coef(mod76R)[2],coef(mod76UX)[2],coef(mod76U)[2])
mod16X<-lm(log10(X0$AR16X)~log10(X0$N16))
mod16R<-lm(log10(X0$AR16)~log10(X0$N16))
mod16UX<-lm(log10(X0$AU16X)~log10(X0$N16))
mod16U<-lm(log10(X0$AU16)~log10(X0$N16))
cbind(coef(mod16X)[2],coef(mod16R)[2],coef(mod16UX)[2],coef(mod16U)[2])

#Coef are similar whether we use urban or residential
# and systematically smaller (strongly for 16) if roads would not
# be excluded

RNplot<-ggplot(data=X0)+
  geom_segment(aes(x=log10(N76),xend=log10(N92),y=log10(AR76X),yend=log10(AR92X)), size=0.1,col='grey')+
  geom_segment(aes(x=log10(N92),xend=log10(N16),y=log10(AR92X),yend=log10(AR16X)), size=0.1,col='grey')+
  geom_point(aes(x=log10(N76),y=log10(AR76X)), size=0.5, col="darkgoldenrod1")+
  #geom_point(aes(x=log10(N92),y=log10(AR92X)), size=0.5, col='coral1')+
  geom_point(aes(x=log10(N16),y=log10(AR16X)), size=0.5, col='darkred')+
  geom_smooth(aes(x=log10(N76),y=log10(AR76X)),method = "lm", se = FALSE, col="darkgoldenrod1", linewidth=0.5)+
  #geom_smooth(aes(x=log10(N92),y=log10(AR92X)),method = "lm", se = FALSE, col="coral1", linewidth=0.5)+
  geom_smooth(aes(x=log10(N16),y=log10(AR16X)),method = "lm", se = FALSE, col='darkred', linewidth=0.5)+
  theme_bw()+labs(x="log (Population)",
                  y="log (Residential area (no roads))")
RNplot2<-RNplot+
  annotate("text", hjust = 1,x = 4.5, y = 7.55,
           label = paste("2016:\n log (R-Xroads16) = ",round(coef(mod16X),3)[1]," + ",round(coef(mod16X),3)[2]," log (N16)"), size=4, col="darkred") +
  #annotate("text", hjust = 0,x = 4.5, y = 7.2,
  #         label = paste("1992: log (R area) = ",round(coef(mod92X),3)[1]," + ",round(coef(mod92X),3)[2]," log (Population)"), size=3, col="coral1") +
  annotate("text", hjust = 1,x = 4.5, y = 7.2,
           label = paste("1976:\n log (R-Xroads76) = ",round(coef(mod76X),3)[1]," + ",round(coef(mod76X),3)[2]," log (N76)"), size=4, col="darkgoldenrod1") 
RNplot2
png("output/RNplot7616.png",
    height = 800,width =500, res=120)
RNplot2
dev.off()

#Compare B and S
plot(x=X$B92, y=X0$S92)

# Density and population change----
ggplot(data=X0)+
  geom_segment(aes(x=log10(N76),xend=log10(N92),y=log10(D76),yend=log10(D92)), size=0.1,col='grey')+
  geom_segment(aes(x=log10(N92),xend=log10(N16),y=log10(D92),yend=log10(D16)), size=0.1,col='grey')+
  geom_point(aes(x=log10(N76),y=log10(D76)), size=0.5, col="darkgoldenrod1")+
 # geom_point(aes(x=log10(N92),y=log10(D92)), size=0.5, col='coral1')+
  geom_point(aes(x=log10(N16),y=log10(D16)), size=0.5, col='darkred')+
  geom_smooth(aes(x=log10(N76),y=log10(D76)), method = "lm", se = FALSE, col="darkgoldenrod1", linewidth=0.5)+
 # geom_smooth(aes(x=log10(N92),y=log10(D92)), method = "lm", se = FALSE, col="coral1", linewidth=0.5)+
  geom_smooth(aes(x=log10(N16),y=log10(D16)), method = "lm", se = FALSE, col='darkred', linewidth=0.5)+
  theme_bw()+labs(x="log (Population)",
                  y="log (Density)")
 # annotate("text", hjust = ,x = 3, y = 7.4,
  #         label = paste("2016: log (R area) = ",round(coef(mod16X),3)[1]," + ",round(coef(mod16X),3)[2]," log (Population)"), size=3, col="darkred") +
  #annotate("text", hjust = 0,x = 3, y = 7.2,
   #        label = paste("1992: log (R area) = ",round(coef(mod92X),3)[1]," + ",round(coef(mod92X),3)[2]," log (Population)"), size=3, col="coral1") +
  #annotate("text", hjust = 0,x = 3, y = 7,
   #        label = paste("1976: log (R area) = ",round(coef(mod76X),3)[1]," + ",round(coef(mod76X),3)[2]," log (Population)"), size=3, col="darkgoldenrod1") 
   #        


# PA and population change----
PNplot<-ggplot(data=X0)+
  geom_segment(aes(x=log10(N76),xend=log10(N92),y=log10(P76),yend=log10(P92)), size=0.1,col='grey')+
  geom_segment(aes(x=log10(N92),xend=log10(N16),y=log10(P92),yend=log10(P16)), size=0.1,col='grey')+
  geom_point(aes(x=log10(N76),y=log10(P76)), size=0.5, col="darkgoldenrod1")+
  #geom_point(aes(x=log10(N92),y=log10(P92)), size=0.5, col='coral1')+
  geom_point(aes(x=log10(N16),y=log10(P16)), size=0.5, col='darkred')+
  geom_smooth(aes(x=log10(N76),y=log10(P76)), method = "lm", se = FALSE, col="darkgoldenrod1", linewidth=0.5)+
  #geom_smooth(aes(x=log10(N92),y=log10(P92)), method = "lm", se = FALSE, col="coral1", linewidth=0.5)+
  geom_smooth(aes(x=log10(N16),y=log10(P16)), method = "lm", se = FALSE, col='darkred', linewidth=0.5)+
  theme_bw()+labs(x="log (Population)",
                  y="log (PA ratio)")
PNplot

#Add models:
mod16PN <- lm(log10(P16)~log10(N16), data=X0)
mod76PN <- lm(log10(P76)~log10(N76), data=X0)

PNplot2<-PNplot +
  annotate("text", hjust = 1,x = 4.5, y = 2.1,
         label = paste("2016:\n log (P16) = ",round(coef(mod16PN),3)[1]," + ",round(coef(mod16PN),3)[2]," log (N16)"), size=4, col="darkred")+
  annotate("text", hjust = 1,x = 4.5, y = 1.9,
           label = paste("1976:\n log (P76) = ",round(coef(mod76PN),3)[1]," + ",round(coef(mod76PN),3)[2]," log (N76)"), size=4, col="darkgoldenrod1") 
PNplot2

png("output/PNplot7616.png",
    height = 800,width =500, res=120)
PNplot2
dev.off()

# Openness and population change----
SNplot<- ggplot(data=X0)+
  geom_segment(aes(x=log10(N76),xend=log10(N92),y=log10(S76),yend=log10(S92)), size=0.1,col='grey')+
  geom_segment(aes(x=log10(N92),xend=log10(N16),y=log10(S92),yend=log10(S16)), size=0.1,col='grey')+
  geom_point(aes(x=log10(N76),y=log10(S76)), size=0.5, col="darkgoldenrod1")+
 # geom_point(aes(x=log10(N92),y=log10(S92)), size=0.5, col='coral1')+
  geom_point(aes(x=log10(N16),y=log10(S16)), size=0.5, col='darkred')+
  geom_smooth(aes(x=log10(N76),y=log10(S76)), method = "lm", se = FALSE, col="darkgoldenrod1", linewidth=0.5)+
 # geom_smooth(aes(x=log10(N92),y=log10(S92)), method = "lm", se = FALSE, col="coral1", linewidth=0.5)+
  geom_smooth(aes(x=log10(N16),y=log10(S16)), method = "lm", se = FALSE, col='darkred', linewidth=0.5)+
  theme_bw()+labs(x="log (Population)",
                  y="log (S openness)")

#Add models:
mod16SN <- lm(log10(S16)~log10(N16), data=X0)
mod76SN <- lm(log10(S76)~log10(N76), data=X0)


SNplot2<-SNplot+
  annotate("text", hjust = 1,x = 4.5, y = 1.25,
           label = paste("2016:\n log (S16) = ",round(coef(mod16SN),3)[1]," + ",round(coef(mod16SN),3)[2]," log (N16)"), size=4, col="darkred")+
  annotate("text", hjust = 1,x = 4.5, y = 1.15,
           label = paste("1976:\n log (S76) = ",round(coef(mod76SN),3)[1]," + ",round(coef(mod76SN),3)[2]," log (N76)"), size=4, col="darkgoldenrod1") 
SNplot2

png("output/SNplot7616.png",
    height = 800,width =500, res=120)
SNplot2
dev.off()
# 
# # EXPLORE PLOTLY####
# my<-ggplot(data=X0)+
#   geom_point(aes(x=D76,y=D16,text=maincity,col=longitude.x), size=0.5)+
#   scale_color_viridis_c(option = 'turbo')+
#   geom_smooth(aes(x=D76,y=D16), method = "lm", se = FALSE, col='grey', linewidth=0.5)+
#   geom_hline(yintercept=mean(X0$D16),col='darkred', linetype="dashed", alpha=0.5)+
#   geom_vline(xintercept=mean(X0$D76),col='darkred', linetype="dashed", alpha=0.5)
# ggplotly(my, tooltip="text")

# Full report of regression models ####
summary(mod76X) #Residential area to population 1976
summary(mod16X) #Residential area to population 2016
summary(mod76SN) #Openness index to population 1976
summary(mod16SN) #Openness index to population 2016
summary(mod76PN) #PA ratio to population 1976
summary(mod16PN) #PA ratio to population 2016

library(modelsummary)
library(openxslx)
library(lmtest)
library(sandwich)


models <- list(
  mod76X  = mod76X,  mod16X  = mod16X,
  mod76SN = mod76SN, mod16SN = mod16SN,
  mod76PN = mod76PN, mod16PN = mod16PN
)

bp_stats <- sapply(models, function(m) bptest(m)$p.value)
bp_stats
#Shows 2 models <0.05 need heterosk robust st errors
# (doesnt bias the coefficients)

models_renamed <- lapply(models, function(m) {
  names(m$coefficients)[2] <- "N"
  m
})

tab <- modelsummary(
  models_renamed,
  vcov = "HC3",
  shape = model ~ term,
  statistic = "conf.int",
  coef_rename = c("(Intercept)" = "Intercept", "N" = "N76/N16"),
  gof_map = c("r.squared"),
  output = "data.frame"
)

tab <- tab[, !names(tab) %in% "part"]

modelsummary::datasummary_df(
  tab,
  notes = "Standard errors underlying the 95% CIs are HC3 heteroscedasticity-robust; N = 275 for all models.",
  output = "regression_table.xlsx"
)
