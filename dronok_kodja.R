setwd("C:/Bibor/EGYETEM/DRONOK_SZAKDOLGOZAT")

### szukseges csomagok betoltese
library(dplyr)
library(lubridate)
library(readr)
library(tidyr)
library(ggplot2)
library(aTSA)
library(vars)
library(pals)
library(aod)
library(remotes)
library(lmtest)
library(patchwork)
library(ConnectednessApproach)
library(qgraph)

#ukran adatok betoltese
ukran <- read_csv("ukran_losses.csv")
ukran$dron_veszteseg<- ukran$uav_losses+ukran$ucav_losses
ukran$harci_veszteseg<- ukran$tank_losses+ukran$inf_fight_losses+
  ukran$arm_person_losses+ ukran$arm_fight_losses +
  ukran$self_prop_art_losses + ukran$self_prop_aa_losses


### hianyzo adatok kipotlasa
ukran_2 <- ukran[,c(1,10:11)]
ukran_2[ukran_2 == 0] <- NA
ukran_2$dron_veszteseg <- na.approx(ukran_2$dron_veszteseg)

#orosz adatok betoltese
orosz <- read_csv("orosz_losses.csv")
orosz$dron_veszteseg <- orosz$uav_losses+orosz$ucav_losses
orosz$harci_veszteseg<- orosz$tank_losses+orosz$inf_fight_losses+
  orosz$arm_person_losses+ orosz$arm_fight_losses +
  orosz$self_prop_art_losses + orosz$self_prop_aa_losses

### hianyzo adatok kipotlasa
orosz_2 <- orosz[,c(1,10:11)]
orosz_2[orosz_2 == 0] <- NA
orosz_2$dron_veszteseg <- na.approx(orosz_2$dron_veszteseg)
orosz_2$harci_veszteseg <- na.approx(orosz_2$harci_veszteseg)

# heti bontas felosszegzes: UA
heti_ua <- ukran_2 %>%
  mutate(het_kezdete = floor_date(date, unit = "week", week_start = 1)) %>%
  group_by(het_kezdete) %>%
  summarise(
    drons_ua = mean(dron_veszteseg),
    vehicles_ua = mean(harci_veszteseg),
    .groups = "drop"
  )

# heti bontas felosszegzes: RU
heti_ru <- orosz_2 %>%
  mutate(het_kezdete = floor_date(date, unit = "week", week_start = 1)) %>%
  group_by(het_kezdete) %>%
  summarise(
    drons_ru = mean(dron_veszteseg),
    vehicles_ru = mean(harci_veszteseg),
    .groups = "drop"
  )

# osszevonas egy adattablaba
heti<-full_join(heti_ua, heti_ru, by = "het_kezdete")

# dronok szamanak alakulasa
ggplot(heti, aes(het_kezdete)) + 
  geom_line(aes(y = drons_ua, colour = "Ukran_dronveszteseg"),size =1) + 
  geom_line(aes(y = drons_ru, colour = "Orosz_dronveszteseg"), size=1)+
  labs(x="Hét (2022. július 4-étõl)",
       y="Kummulált heti drónveszteség",
       title="Orosz és ukrán drónveszteségek alakulása")+
  theme(panel.background = element_rect(fill = "azure2", colour = "grey50"),
        plot.title = element_text(color="darkblue",face = "bold",
                                  size=20, hjust = 0.5),
        plot.margin = margin(2, 2, 2, 2, "cm"),
        axis.title.x = element_text(color="blue3",face = "bold",
                                    size=12, hjust = 0.5),
        axis.title.y = element_text(color="blue3",face = "bold",
                                    size=12, hjust = 0.5),
        axis.text.x = element_text(face="bold", color="blue3", size = 12),
        axis.text.y = element_text(face="bold", color="blue3", size = 12),
        legend.title = element_text(face = "bold",size = 12,color="blue3"),
        legend.text = element_text(face = "bold",size = 12,color="blue3"))


# harci jarmuvek szamanak alakulasa
ggplot(heti, aes(het_kezdete)) + 
  geom_line(aes(y = vehicles_ua, colour = "Ukran_jarmuveszteseg"),size =1) + 
  geom_line(aes(y = vehicles_ru, colour = "Orosz_jarmuveszteseg"),size =1)+
  labs(x="Hét (2022. július 4-étõl)",
       y="Kummulált heti páncélos jármûveszteség",
       title="Orosz és ukrán páncélos jármûveszteség alakulása")+
  theme(panel.background = element_rect(fill = "azure2", colour = "grey50"),
        plot.title = element_text(color="darkblue",face = "bold",
                                  size=20, hjust = 0.5),
        plot.margin = margin(2, 2, 2, 2, "cm"),
        axis.title.x = element_text(color="blue3",face = "bold",
                                    size=12, hjust = 0.5),
        axis.title.y = element_text(color="blue3",face = "bold",
                                    size=12, hjust = 0.5),
        axis.text.x = element_text(face="bold", color="blue3", size = 12),
        axis.text.y = element_text(face="bold", color="blue3", size = 12),
        legend.title = element_text(face = "bold",size = 12,color="blue3"),
        legend.text = element_text(face = "bold",size = 12,color="blue3"))

## stacionaritas vizsgalata
adf.test(heti$drons_ua)
adf.test(heti$drons_ru)
adf.test(heti$vehicles_ua)
adf.test(heti$vehicles_ru)

# differencialassal stacionerre alakitani
heti$d_drons_ua <- c(NA, diff(heti$drons_ua))
heti$d_drons_ru <- c(NA, diff(heti$drons_ru))
heti$d_vehicles_ua <- c(NA, diff(heti$vehicles_ua))
heti$d_vehicles_ru <- c(NA, diff(heti$vehicles_ru))

# ellenorzes
adf.test(heti$d_drons_ua)
adf.test(heti$d_drons_ru)
adf.test(heti$d_vehicles_ua)
adf.test(heti$d_vehicles_ru)
# igen, minden stacioner


## differenciazott idosorok abraja
# diff. dronok szamanak alakulasa
ggplot(heti, aes(het_kezdete)) + 
  geom_line(aes(y = d_drons_ua, colour = "d_Ukran_dronveszteseg"),size =1) + 
  geom_line(aes(y = d_drons_ru, colour = "d_Orosz_dronveszteseg"), size=1)+
  labs(x="Hét (2022. július 4-étõl)",
       y="Kummulált heti drónveszteség",
       title="Orosz és ukrán differenciázott drónveszteségek")+
  theme(panel.background = element_rect(fill = "azure2", colour = "grey50"),
        plot.title = element_text(color="darkblue",face = "bold",
                                  size=20, hjust = 0.5),
        plot.margin = margin(2, 2, 2, 2, "cm"),
        axis.title.x = element_text(color="blue3",face = "bold",
                                    size=12, hjust = 0.5),
        axis.title.y = element_text(color="blue3",face = "bold",
                                    size=12, hjust = 0.5),
        axis.text.x = element_text(face="bold", color="blue3", size = 12),
        axis.text.y = element_text(face="bold", color="blue3", size = 12),
        legend.title = element_text(face = "bold",size = 12,color="blue3"),
        legend.text = element_text(face = "bold",size = 12,color="blue3"))


# diff. harci jarmuvek szamanak alakulasa
ggplot(heti, aes(het_kezdete)) + 
  geom_line(aes(y = d_vehicles_ua, colour = "d_Ukran_jarmuveszteseg"),size =1) + 
  geom_line(aes(y = d_vehicles_ru, colour = "d_Orosz_jarmuveszteseg"),size =1)+
  labs(x="Hét (2022. július 4-étõl)",
       y="Kummulált heti páncélos jármûveszteség",
       title="Orosz és ukrán differenciázott páncélos jármûveszteség")+
  theme(panel.background = element_rect(fill = "azure2", colour = "grey50"),
        plot.title = element_text(color="darkblue",face = "bold",
                                  size=20, hjust = 0.5),
        plot.margin = margin(2, 2, 2, 2, "cm"),
        axis.title.x = element_text(color="blue3",face = "bold",
                                    size=12, hjust = 0.5),
        axis.title.y = element_text(color="blue3",face = "bold",
                                    size=12, hjust = 0.5),
        axis.text.x = element_text(face="bold", color="blue3", size = 12),
        axis.text.y = element_text(face="bold", color="blue3", size = 12),
        legend.title = element_text(face = "bold",size = 12,color="blue3"),
        legend.text = element_text(face = "bold",size = 12,color="blue3"))



##### alap VAR modell ####

# lagok szamanak megallapitasa
VARselect(heti[2:nrow(heti), c("d_drons_ua", "d_drons_ru",
                               "d_vehicles_ua", "d_vehicles_ru")], lag.max = 30)

# alap VAR modell elkeszitese
var_modell <- vars::VAR(heti[2:nrow(heti),
                             c("d_drons_ru", "d_drons_ua",
                               "d_vehicles_ru", "d_vehicles_ua")],
                  p = 2,
                  type = "const")

summary(var_modell)

# feherzaj tesztelese
# egyuttesen: Portmanteau-proba
serial.test(var_modell)

# kulon-kulon
var_hibatagok <- as.data.frame(resid(var_modell))
str(var_hibatagok)
lapply(var_hibatagok, function(i) bgtest(i ~ 1, order = 10))

# egyseggyok vizsgalat:
roots(var_modell) 


# Granger-oksag
wald.test(b=coef(var_modell$varresult$d_vehicles_ua),
          Sigma=vcov(var_modell$varresult$d_vehicles_ua), Terms=c(3,7))

# egyideju korrel matrix
cor(heti[2:nrow(heti), c("d_drons_ru", "d_drons_ua", "d_vehicles_ru","d_vehicles_ua")])

set.seed(10)
######### IRF - valaszfuggvenyek, amik erdekesek
plot(irf(var_modell, impulse = "d_drons_ua", response = "d_vehicles_ua", n.ahead = 15, ortho = TRUE))
plot(irf(var_modell, impulse = "d_vehicles_ru", response = "d_vehicles_ua", n.ahead = 15, ortho = TRUE))

######### IRF - valaszfuggvenyek, amik erdekesek
plot(irf(var_modell, impulse = "d_drons_ua", response = "d_vehicles_ua", n.ahead = 15, ortho = FALSE))
plot(irf(var_modell, impulse = "d_vehicles_ru", response = "d_vehicles_ua", n.ahead = 15, ortho = FALSE))

######### TVP- VAR ##########
# install_github("GabauerDavid/ConnectednessApproach",force = TRUE)

# zoo adatbazis kialakitasa, package miatt
heti_stacioner <- heti[-1,c(1,6:9)]
heti_zoo <- read.zoo(heti_stacioner, index = "het_kezdete")

# hipermarameterekkel teszteles
ertekek_tci<-as.data.frame(heti[-1,1])
nevek <- "het_kezdete"
for (i in seq(0.96, 0.99, by = 0.01)) {
  for (j in seq(0.96, 0.99, by = 0.01)) {
    dca = ConnectednessApproach(heti_zoo, 
                                nlag=2, 
                                nfore=8,
                                model="TVP-VAR",
                                connectedness="Time",
                                VAR_config=list(TVPVAR=list(kappa1=i, kappa2=j, 
                                                            prior="BayesPrior")))
    ertekek_tci<-cbind(ertekek_tci,as.data.frame(dca$TCI))
    nevek <- cbind(nevek, paste("TCI",i,j,sep = "_"))
  }
}

colnames(ertekek_tci)<-nevek[1,] # megfelelo nevkonvencio

# atlagos TCI ertekek
ertekek_tci$atlag_TCI <- rowMeans(ertekek_tci[, 2:17])

# long tipusuva konvertalas
tci_long <- ertekek_tci %>%
  pivot_longer(
    cols = -het_kezdete,            
    names_to = "Kappa_Par",   
    values_to = "TCI_ertek"   
  )

# szinkevero
sajat_szinek <- as.vector(polychrome(17))

# abrazolas TCI ertekparok mellett
ggplot(tci_long, aes(x = het_kezdete, y = TCI_ertek, color = Kappa_Par)) +
  geom_line(linewidth = 1.2) + 
  scale_color_manual(values = sajat_szinek)+
  labs(
    title = "Total Connectedness Index (TCI)",
    x = "D?tum",
    y = "TCI ?rt?kek",
    color = "Kappa p?rok"
  ) +
  
  theme_minimal() +
  theme(
    legend.position = "bottom",         
    legend.direction = "horizontal",
    legend.title = element_text(face = "bold"),
    plot.title = element_text(size = 14, face = "bold", hjust = 0)
  ) 

# atlagos elteres - RSS
atlagos_elteresek <- vector("list", 16)
for (k in 1:16) {
  atlagos_elteresek[[k]]<-sum((ertekek_tci[,k+1] - ertekek_tci[,18])^2)
}
atlagos_elteresek <- as.data.frame(as.matrix(as.numeric(atlagos_elteresek)))
rownames(atlagos_elteresek) <- t(nevek[,-1])

# legkisebb elteresu kivalasztasa
min_oszlop_index <- as.numeric(which(grepl(min(atlagos_elteresek$V1), atlagos_elteresek$V1)))
legjobban_illeszkedo<-rownames(atlagos_elteresek)[min_oszlop_index]
legjobban_illeszkedo

# legjobb TCI abrazolasa az atlag mellett
ggplot(ertekek_tci, aes(x = het_kezdete))+
  geom_line(aes(y = TCI_0.99_0.97, color = "TCI_0.99_0.97"), size = 1.2)+
  geom_line(aes(y = atlag_TCI, color = "atlag_TCI"), size =1.2)+
  labs(
    title = "?tlagos ?s az ?tlagra legjobban illeszked? TCI id?sor",
    x = "D?tum",
    y = "TCI ?rt?kek"
  )


# optimalis kappakkal TVP-VAR modell
dronok_TVP = ConnectednessApproach(heti_zoo, 
                            nlag=2, 
                            nfore=8,
                            model="TVP-VAR",
                            connectedness="Time",
                            VAR_config=list(TVPVAR=list(kappa1=0.99, kappa2=0.97,
                                                        prior="BayesPrior")))

#### BIC
heti_adat <- heti_stacioner[,-1]
fit_tvpvar <- TVPVAR(heti_zoo, configuration = list(nlag=2,
                                                    prior=BayesPrior(heti_zoo, nlag = 2),
                                                    l=c(0.99,0.97)))
akt_lag <- 2
elore_df <- as.data.frame(heti_adat)[FALSE,]

for (t_index in (akt_lag+1):nrow(heti_adat)) {
  
  # lag_matrix (z_t-1) epitese
  for (j in (t_index-1):(t_index-akt_lag)) {
    
    if (j==(t_index-1)) {
      lag_matrix <- as.data.frame(t(as.matrix(heti_adat[j,])))
    } else {
      akt_lag_matrix <- as.data.frame(t(as.matrix(heti_adat[j,])))
      colnames(akt_lag_matrix) <- colnames(lag_matrix)
      lag_matrix <- rbind(lag_matrix,akt_lag_matrix)
    }
  }
  
  elore_t <- as.data.frame(t(fit_tvpvar$B_t[,,t_index] %*% as.matrix(lag_matrix)))
  colnames(elore_t) <- colnames(heti_adat)
  elore_df <- rbind(elore_df, elore_t)
}

sse <- sum((heti_adat[(akt_lag+1):nrow(heti_adat),] - elore_df)^2)
n <- nrow(elore_df)
p <- sum(fit_tvpvar$B_t[,,(akt_lag+1)]!=0) # becsült paraméterek száma
tvBIC <- n*log(sse/n) + p*log(n)

### osszehasonlitas TVPVAR es VAR modell
BIC(var_modell) 
tvBIC


#################### teljes kapcsolodas #################### 
ggplot(ertekek_tci, aes(x = het_kezdete, y = TCI_0.99_0.97))+
  geom_area(aes(y = pmax(TCI_0.99_0.97, 0)), fill = "steelblue", alpha = 0.6)+
  ylim(0,30)+
  labs(
    title = "Teljes kapcsolódási mutató alakulása",
    x = "Dátum",
    y = "TCI értékek"
  )

# net ertekek --> variancia kibocsatok es elnyelok
valtozo_varmodell_net<-as.data.frame(cbind(heti[-1,1],as.data.frame(dronok_TVP$NET)))

p1<-ggplot(valtozo_varmodell_net, aes(x = het_kezdete, y = d_drons_ua)) +
  geom_area(aes(y = pmax(d_drons_ua, 0)), fill = "steelblue", alpha = 0.6) +
  geom_area(aes(y = pmin(d_drons_ua, 0)), fill = "indianred", alpha = 0.6) +
  ylim(-22,22)+
  geom_line(color = "black", size = 0.5)+
  labs(
    title = "Ukrán drónveszteségek",
    x = "",
    y = ""
  )

p2<-ggplot(valtozo_varmodell_net, aes(x = het_kezdete, y = d_drons_ru)) +
  geom_area(aes(y = pmax(d_drons_ru, 0)), fill = "steelblue", alpha = 0.6) +
  geom_area(aes(y = pmin(d_drons_ru, 0)), fill = "indianred", alpha = 0.6) +
  ylim(-22,22)+
  geom_line(color = "black", size = 0.5)+
  labs(
    title = "Orosz drónveszteségek",
    x = "Dátum",
    y = ""
  )

p3<-ggplot(valtozo_varmodell_net, aes(x = het_kezdete, y = d_vehicles_ua)) +
  geom_area(aes(y = pmax(d_vehicles_ua, 0)), fill = "steelblue", alpha = 0.6) +
  geom_area(aes(y = pmin(d_vehicles_ua, 0)), fill = "indianred", alpha = 0.6) +
  ylim(-22,22)+
  geom_line(color = "black", size = 0.5)+
  labs(
    title = "Ukrán páncélos harci jármûveszteségek",
    x = "",
    y = ""
  )

p4<-ggplot(valtozo_varmodell_net, aes(x = het_kezdete, y = d_vehicles_ru)) +
  geom_area(aes(y = pmax(d_vehicles_ru, 0)), fill = "steelblue", alpha = 0.6) +
  geom_area(aes(y = pmin(d_vehicles_ru, 0)), fill = "indianred", alpha = 0.6) +
  ylim(-22,22)+
  geom_line(color = "black", size = 0.5)+
  labs(
    title = "Orosz páncélos harci jármûveszteségek",
    x = "Dátum",
    y = ""
  )

# osszehasonlitva
(p1 + p3)/(p2 + p4)

########## HALOZATOK ###########

# szakaszok kialakitasa
valtozo_varmodell_net$szakasz <- "1. szakasz" 
valtozo_varmodell_net$szakasz[valtozo_varmodell_net$het_kezdete > "2024-01-21" &
                                valtozo_varmodell_net$het_kezdete < "2025-03-03"] <- "2. szakasz"  
valtozo_varmodell_net$szakasz[valtozo_varmodell_net$het_kezdete >= "2025-03-03"] <- "3. szakasz"
valtozo_varmodell_net$szakasz <- as.factor(valtozo_varmodell_net$szakasz)

eredmeny <- valtozo_varmodell_net %>%
  group_by(szakasz) %>%
  summarise(
    min_ertek = min(d_drons_ua, na.rm = TRUE),
    min_datum = het_kezdete[which.min(d_drons_ua)],
    max_ertek = max(d_drons_ua, na.rm = TRUE),
    max_datum = het_kezdete[which.max(d_drons_ua)]
  )

elso_szakasz <- eredmeny[eredmeny$szakasz =='1. szakasz', "min_datum"][[1]]
masodik_szakasz <- eredmeny[eredmeny$szakasz =='2. szakasz', "max_datum"][[1]]
harmadik_szakasz <- eredmeny[eredmeny$szakasz =='3. szakasz', "min_datum"][[1]]

sorszam <- as.numeric(which(valtozo_varmodell_net$het_kezdete == elso_szakasz))

# halozati kapcsolat grafok - PCI
halozati <- as.matrix(as.data.frame(dronok_TVP$PCI[,,sorszam]))
colnames(halozati) <- c("ukrán drón","orosz\ndrón","ukrán jármû","orosz\njármû")
diag(halozati) <- 0
qgraph(halozati,
       layout = "circle",
       edge.color = "darkblue", 
       color = "lightblue",    
       shape = "circle",       
       vsize = 2,
       labels = colnames(halozati), 
       label.color = "red",     
       label.cex = 1.2,         
       label.scale = FALSE,
       node.label.position = c(3,4,1,2),
       vTrans = 200,            
       edge.labels = TRUE,
       edge.label.position =0.6,
       edge.label.margin = 0.01,
       edge.label.cex =1.4,
       weighted = TRUE,        
       arrows = TRUE,          
       fade = FALSE)


# halozati kapcsolat grafok - NPDC
halozati_npdc <- t(as.matrix(as.data.frame(dronok_TVP$NPDC[,,sorszam])))
colnames(halozati_npdc) <- c("ukrán drón","orosz\ndrón","ukrán jármû","orosz\njármû")
halozati_npdc[halozati_npdc < 0] <- 0
qgraph(halozati_npdc,
       layout = "circle", 
       edge.color = "darkblue", 
       color = "lightblue",    
       shape = "circle",       
       vsize = 2,
       labels = colnames(halozati_npdc), 
       label.color = "red",     
       label.cex = 1.2,         
       label.scale = FALSE,   
       node.label.position = c(3,4,1,2),
       vsize = 2,               
       vTrans = 200,       
       edge.label.cex =1.4,
       edge.labels = TRUE,
       edge.label.position =0.7,
       edge.label.margin = 0.01,
       weighted = TRUE,        
       arrows = TRUE,          
       fade = FALSE)

PlotNPDC(dronok_TVP)
