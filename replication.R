#############################
#### Coups and Democracy ####
#############################
#### Version 08/25/2021 #####
#############################
#Author: Kevin Koehler 
#k.koehler@fsw.leidenuniv.nl
#############################

library(foreign)
library(tidyverse)
library(lubridate)

### Load CAM data from militarycoups.org
### Also see the codebook at https://militarycoups.org/Codebook-v3.0.html
cam <- read.dta("https://militarycoups.org/ISQ_rep.dta")

### Convert date variables to R date format
cam <- cam %>%
  mutate(date1=as.Date(date1, origin="1960-01-01")) %>%
  mutate(date2=as.Date(date2, origin="1960-01-01")) %>%
  mutate(date3=as.Date(date3, origin="1960-01-01")) %>%
  mutate(date4=as.Date(date4, origin="1960-01-01")) 


### Figure 1: Coups by Region ###
figure1.data <- cam[!is.na(cam$region),] %>%
  group_by(region) %>%
  mutate(combatcoups=sum(combat1,combat2,combat3,combat4,na.rm = T)) %>%
  mutate(coups=sum(coup1,coup2,coup3,coup4,na.rm=T)) %>%
  mutate(successes=sum(successful1,successful2,successful3,successful4,na.rm = T))%>%
  select(region, combatcoups, coups,successes) %>%
  filter(!duplicated(region)) %>%
  mutate(region=factor(region, 
                       levels=c(1,2,3,4,5),
                       labels=c("Europe",
                                "MENA",
                                "Sub-Saharan Africa",
                                "Asia",
                                "Americas"))) %>%
  pivot_longer(combatcoups:successes,
               names_to="type",
               values_to="number") 

figure1.data$order <- c(11,10,12,2,1,3,14,13,15,8,7,9,5,4,6)
figure1.data <- figure1.data %>%
  mutate(order=order*-1) %>%
  arrange(order) %>%
  mutate(type=case_when(
    type=="coups"~"Any coup",
    type=="combatcoups"~"Combat officer coups",
    type=="successes"~"Successful coups"
  ))

fig1 <- ggplot(figure1.data, 
               aes(x=reorder(region, order),
                   y=number,
                   fill=reorder(type,order))) +
  geom_text(aes(label=number),
            position=position_dodge(width=1),
            hjust=-0.25,
            size=3,
            family="Times New Roman")+
  geom_bar(stat = "identity", position="dodge") +
  guides(fill = guide_legend(reverse=TRUE))+
  scale_fill_manual(values=c("#666666", "#999999", "#333333")) +
  labs(fill = "") +
  theme_classic() +
  theme(text=element_text(family="Times New Roman", color="black")) +
  theme(legend.position="bottom") +
  theme(axis.text.x= element_text(colour="black", size="10", family="Times New Roman")) +
  theme(axis.text.y= element_text(colour="black", size="10", family="Times New Roman")) +
  xlab("") +
  ylab("") +
  ylim(0,200) +
  coord_flip() 
fig1

## Save eps in 300 dpi for publication
ggsave("Figure1.eps", dpi=300, width = 6, height = 6)

### Figure 2: Success Rates
figure2.data <- cam[!is.na(cam$region),] %>%
  group_by(cowcode, year) %>%
  mutate(coups=sum(coup1,coup2,coup3,coup4,na.rm=T)) %>%
  mutate(successes=sum(successful1,successful2,successful3,successful4, na.rm=T))%>%  
  mutate(combatcoups=sum(combat1,combat2,combat3,combat4,na.rm = T)) %>%
  mutate(elitecoups=coups-combatcoups) %>%
  mutate(combatsuccess1=combat1*successful1) %>%
  mutate(combatsuccess2=combat2*successful2) %>%
  mutate(combatsuccess3=combat3*successful3) %>%
  mutate(combatsuccess4=combat4*successful4) %>%
  mutate(combatsuccesses=sum(combatsuccess1,combatsuccess2,combatsuccess3,combatsuccess4,na.rm = T)) %>%
  mutate(elitesuccesses=successes-combatsuccesses) %>%
  mutate(combatfailures=combatcoups-combatsuccesses) %>%
  mutate(elitefailures=elitecoups-elitesuccesses) %>%
  ungroup %>%
  mutate(fyp=case_when(
    year>=1950 & year<1955~"1950-1954",
    year>=1955 & year<1960~"1955-1959",
    year>=1960 & year<1965~"1960-1964",
    year>=1965 & year<1970~"1965-1969",
    year>=1970 & year<1975~"1970-1974",
    year>=1975 & year<1980~"1975-1979",
    year>=1980 & year<1985~"1980-1984",
    year>=1985 & year<1990~"1985-1989",
    year>=1990 & year<1995~"1990-1994",
    year>=1995 & year<2000~"1995-1999",
    year>=2000 & year<2005~"2000-2004",
    year>=2005 & year<2010~"2005-2009",
    year>=2010 & year<2015~"2010-2014",
    year>=2015 & year<2018~"2014-2017",
  )) %>%
  filter(!is.na(fyp)) %>%
  select(combatsuccesses, combatfailures, elitesuccesses, elitefailures, fyp) %>%
  group_by(fyp)%>%
  mutate(combatsuccesses=sum(combatsuccesses)) %>%
  mutate(combatfailures=sum(combatfailures)) %>%
  mutate(elitesuccesses=sum(elitesuccesses)) %>%
  mutate(elitefailures=sum(elitefailures)) %>%
  filter(!duplicated(fyp)) %>%
  pivot_longer(combatsuccesses:elitefailures,
               names_to="type",
               values_to="number") %>%
  mutate(label=ifelse(number>0,number,NA))

fig2 <- ggplot(figure2.data,
               aes(x=fyp, y=number,fill=type))+
  geom_bar(stat = "identity",
           position="stack",
           color="white") +
  geom_text(aes(label=label),
            position="stack",
            hjust=1.5,
            size=2,
            color="white",
            family="Times New Roman")+
  scale_x_discrete(limits=rev)+
  theme_classic() +
  theme_classic() +
  theme(text=element_text(family="Times New Roman", color="black")) +
  theme(legend.position="bottom") +
  theme(axis.text.x= element_text(colour="black", size="10", family="Times New Roman")) +
  theme(axis.text.y= element_text(colour="black", size="10", family="Times New Roman")) +
  guides(fill = guide_legend(nrow=2,byrow=TRUE))+
  scale_fill_manual(name="", 
                    values=c("elitesuccesses"="#000000",
                             "elitefailures"="#333333",
                             "combatsuccesses"="#666666",
                             "combatfailures"="#999999"),
                    labels=c("Elite success",
                             "Elite failure",
                             "Combat success",
                             "Combat failure")) +
  xlab("") +
  ylab("") +
  coord_flip()
fig2

## Save eps in 300 dpi for publication
ggsave("Figure2.eps", dpi=300, width = 6, height = 6)

### Merge GWF data, transform data for analysis
### GWF data from https://dataverse.harvard.edu/dataset.xhtml?persistentId=doi:10.7910/DVN/3IC00L

leader <- read.dta("leader.dta") %>%
  select(cowcode, year, ldr_duration, ldr_id, jan1leader, caseid)
data <- read.dta("GWFtscs2015.dta") %>%
  left_join(leader, by=c("cowcode","year")) %>%
  full_join(cam, by=c("cowcode","year")) %>%
  mutate(gwf_enddate=as.Date(gwf_enddate, format="%d/%m/%Y")) %>%
  mutate(gwf_startdate=as.Date(gwf_startdate, format="%d/%m/%Y")) %>%
  filter(!is.na(gwf_casename)) %>%
  mutate(combat2=case_when(
    !is.na(combat1) & is.na(combat2)~0
  )) %>%
  mutate(combat3=case_when(
    !is.na(combat2) & is.na(combat3)~0
  )) %>%
  mutate(combat4=case_when(
    !is.na(combat3) & is.na(combat4)~0
  )) %>%
  mutate(anycoup=ifelse(coup1+coup2+coup3+coup4>0,1,0)) %>%
  mutate(combatcoup=ifelse(combat1+combat2+combat3+combat4>0,1,0)) %>%
  mutate(elitecoup=ifelse(combat1+combat2+combat3+combat4==0,1,0)) %>%
  mutate(combatcoup=case_when(
    is.na(combatcoup)& !is.na(anycoup)~0,
    TRUE~combatcoup
  )) %>%
  mutate(elitecoup=case_when(
    is.na(elitecoup) & !is.na(anycoup)~0,
    TRUE~elitecoup
  )) %>%
  mutate(flag1=case_when(
    month(gwf_enddate)<month(date1) & gwf_fail==1~1
  )) %>%
  mutate(flag2=case_when(
    month(gwf_enddate)<month(date2) & gwf_fail~1
  )) %>%
  mutate(flag3=case_when(
    month(gwf_enddate)<month(date3) & gwf_fail~1
  )) %>%
  mutate(flag4=case_when(
    month(gwf_enddate)<month(date4) & gwf_fail~1
  )) %>%
  mutate(flag1=case_when(
    month(gwf_enddate)==month(date1) & 
      day(date1) > day(gwf_enddate)+2 & 
      gwf_fail==1~1,
    TRUE~flag1
  )) %>%
  mutate(flag2=case_when(
    month(gwf_enddate)==month(date2) & 
      day(date2) > day(gwf_enddate)+2 & 
      gwf_fail==1~1,
    TRUE~flag2
  )) %>%
  mutate(flag3=case_when(
    month(gwf_enddate)==month(date3) & 
      day(date3) > day(gwf_enddate)+2 & 
      gwf_fail==1~1,
    TRUE~flag3
  )) %>%
  mutate(flag4=case_when(
    month(gwf_enddate)==month(date4) & 
      day(date4) > day(gwf_enddate)+2 & 
      gwf_fail==1~1,
    TRUE~flag4
  )) %>%
  mutate(coup1=as.double(coup1))%>%
  mutate(coup2=as.double(coup2))%>%
  mutate(coup3=as.double(coup3))%>%
  mutate(coup4=as.double(coup4))%>%
  mutate(coup1=case_when(
    flag1==1~0,
    TRUE~coup1
  )) %>%
  mutate(coup2=case_when(
    flag2==1~0,
    TRUE~coup2
  )) %>%
  mutate(coup3=case_when(
    flag3==1~0,
    TRUE~coup3
  )) %>%
  mutate(coup4=case_when(
    flag4==1~0,
    TRUE~coup4
  )) %>%
  mutate(date1=ifelse(coup1==0,NA,date1)) %>%
  mutate(date2=ifelse(coup2==0,NA,date1)) %>%
  mutate(date3=ifelse(coup3==0,NA,date1)) %>%
  mutate(date4=ifelse(coup4==0,NA,date1)) %>%
  mutate(anycoup=ifelse(coup1+coup2+coup3+coup4>0,1,0)) %>%
  mutate(combatcoup=ifelse(combat1+combat2+combat3+combat4>0,1,0)) %>%
  mutate(elitecoup=ifelse(combat1+combat2+combat3+combat4==0,1,0)) %>%
  mutate(combatcoup=case_when(
    is.na(combatcoup)& !is.na(anycoup)~0,
    TRUE~combatcoup
  )) %>%
  mutate(elitecoup=case_when(
    is.na(elitecoup) & !is.na(anycoup)~0,
    TRUE~elitecoup
  )) %>%
  mutate(anysuccess=case_when(
    successful1==1 | successful2==1 | successful3==1 | successful4==1~1,
    successful1==0~0,
    successful1==0 & successful2==0~0,
    TRUE~NA_real_
  )) %>%
  mutate(elitesuc1=ifelse(combat1==0 & successful1==1,1,0)) %>%
  mutate(elitesuc2=ifelse(combat2==0 & successful2==1,1,0)) %>%
  mutate(elitesuc3=ifelse(combat3==0 & successful3==1,1,0)) %>%
  mutate(elitesuc4=ifelse(combat4==0 & successful4==1,1,0)) %>%
  mutate(elitesuccess=case_when(
    elitesuc1==1 | elitesuc2==1 | elitesuc3==1 | elitesuc4==1~1,
    elitesuc1==0~0,
    elitesuc1==0 & elitesuc2==0~0,
    TRUE~NA_real_
  )) %>%
  mutate(combatsuc1=ifelse(combat1==1 & successful1==1,1,0)) %>%
  mutate(combatsuc2=ifelse(combat2==1 & successful2==1,1,0)) %>%
  mutate(combatsuc3=ifelse(combat3==1 & successful3==1,1,0)) %>%
  mutate(combatsuc4=ifelse(combat4==1 & successful4==1,1,0)) %>%
  mutate(combatsuccess=case_when(
    combatsuc1==1 | combatsuc2==1 | combatsuc3==1 | combatsuc4==1~1,
    combatsuc1==0~0,
    combatsuc1==0 & combatsuc2==0~0,
    TRUE~NA_real_
  )) %>%
  mutate(fail1=ifelse(successful1==0,1,NA))%>% 
  mutate(fail2=ifelse(successful2==0,1,NA))%>% 
  mutate(fail3=ifelse(successful3==0,1,NA))%>% 
  mutate(fail4=ifelse(successful4==0,1,NA))%>% 
  mutate(anyfailure=case_when(
    fail1==1 | fail2==1 | fail3==1 | fail4==1~1,
    fail1==0~0,
    fail1==0 & fail2==0~0,
    TRUE~NA_real_
  )) %>%
  mutate(elitefail1=ifelse(combat1==0 & fail1==1,1,0)) %>%
  mutate(elitefail2=ifelse(combat2==0 & fail2==1,1,0)) %>%
  mutate(elitefail3=ifelse(combat3==0 & fail3==1,1,0)) %>%
  mutate(elitefail4=ifelse(combat4==0 & fail4==1,1,0)) %>%
  mutate(elitefailure=case_when(
    elitefail1==1 | elitefail2==1 | elitefail3==1 | elitefail4==1~1,
    elitefail1==0~0,
    elitefail1==0 & elitefail2==0~0,
    TRUE~NA_real_
  )) %>%
  mutate(combatfail1=ifelse(combat1==1 & fail1==1,1,0)) %>%
  mutate(combatfail2=ifelse(combat2==1 & fail2==1,1,0)) %>%
  mutate(combatfail3=ifelse(combat3==1 & fail3==1,1,0)) %>%
  mutate(combatfail4=ifelse(combat4==1 & fail4==1,1,0)) %>%
  mutate(combatfailure=case_when(
    combatfail1==1 | combatfail2==1 | combatfail3==1 | combatfail4==1~1,
    combatfail1==0~0,
    combatfail1==0 & combatfail2==0~0,
    TRUE~NA_real_
  )) %>%
  select(-flag1, -flag2, -flag3, -flag4, 
         -elitesuc1, -elitesuc2, -elitesuc3, -elitesuc4,
         -combatsuc1, -combatsuc2, -combatsuc3, -combatsuc4,
         -elitefail1, -elitefail2, -elitefail3, -elitefail4,
         -combatfail1, -combatfail2, -combatfail3, -combatfail4,
         -fail1,-fail2,-fail3,-fail4,
         -date1, -date2, -date3, -date4,
         -coup1, -coup2, -coup3, -coup4,
         -successful1, -successful2, -successful3, -successful4,
         -combat1, -combat2, -combat3, -combat4) %>%
  mutate(anysuccess=ifelse(is.na(anysuccess),0,anysuccess)) %>%
  mutate(elitesuccess=ifelse(is.na(elitesuccess),0,elitesuccess)) %>%
  mutate(combatsuccess=ifelse(is.na(combatsuccess),0,combatsuccess)) %>%
  mutate(anyfailure=ifelse(is.na(anyfailure),0,anyfailure)) %>%
  mutate(elitefailure=ifelse(is.na(elitefailure),0,elitefailure)) %>%
  mutate(combatfailure=ifelse(is.na(combatfailure),0,combatfailure))

### 3-year variables
data <- data %>%
  group_by(cowcode) %>%
  arrange(cowcode, year) %>%
  mutate(anycoup=ifelse((anycoup+lag(anycoup,1)+lag(anycoup,2))>0,1,0)) %>%
  mutate(anysuccess=ifelse((anysuccess+lag(anysuccess,1)+lag(anysuccess,2))>0,1,0)) %>%
  mutate(anyfailure=ifelse((anyfailure+lag(anyfailure,1)+lag(anyfailure,2))>0,1,0)) %>%
  mutate(elitecoup=ifelse((elitecoup+lag(elitecoup,1)+lag(elitecoup,2))>0,1,0)) %>%
  mutate(elitesuccess=ifelse((elitesuccess+lag(elitesuccess,1)+lag(elitesuccess,2))>0,1,0)) %>%
  mutate(elitefailure=ifelse((elitefailure+lag(elitefailure,1)+lag(elitefailure,2))>0,1,0)) %>%
  mutate(combatcoup=ifelse((combatcoup+lag(combatcoup,1)+lag(combatcoup,2))>0,1,0)) %>%
  mutate(combatsuccess=ifelse((combatsuccess+lag(combatsuccess,1)+lag(combatsuccess,2))>0,1,0)) %>%
  mutate(combatfailure=ifelse((combatfailure+lag(combatfailure,1)+lag(combatfailure,2))>0,1,0)) %>%
  mutate(anycoup=ifelse(is.na(anycoup),0,anycoup))%>%
  mutate(anysuccess=ifelse(is.na(anysuccess),0,anysuccess))%>%
  mutate(anyfailure=ifelse(is.na(anyfailure),0,anyfailure))%>%
  mutate(elitecoup=ifelse(is.na(elitecoup),0,elitecoup))%>%
  mutate(elitesuccess=ifelse(is.na(elitesuccess),0,elitesuccess))%>%
  mutate(elitefailure=ifelse(is.na(elitefailure),0,elitefailure))%>%
  mutate(combatcoup=ifelse(is.na(combatcoup),0,combatcoup))%>%
  mutate(combatsuccess=ifelse(is.na(combatsuccess),0,combatsuccess))%>%
  mutate(combatfailure=ifelse(is.na(combatfailure),0,combatfailure))

### Thyne & Powell data 
#from https://dataverse.harvard.edu/dataset.xhtml?persistentId=doi:10.7910/DVN/RYPUEF

pt <- read.dta("thyne_powell_FPA2013_repdata.dta") %>%
  rename(cowcode=ccode) %>%
  select(cowcode, year, prev_dem, gdppc, chgdppc)
data <- full_join(data, pt, by=c("cowcode","year"))

### Variable construction
### The corrections are from DFGW (see STATA do file at https://dataverse.harvard.edu/dataset.xhtml?persistentId=doi:10.7910/DVN/3IC00L)
data <- data %>%
  mutate(gdem=case_when(
    gwf_fail_subsregime==1~1,
    gwf_fail_subsregime!=1~0,
    is.na(gwf_fail_subsregime)~NA_real_)) %>%
  mutate(gdem=case_when(
    cowcode==365 & year==1991~1,
    cowcode==265 & year==1990~1,
    TRUE~gdem
  )) %>%
  mutate(gdict=case_when(
    gwf_fail_subsregime==2~1,
    gwf_fail_subsregime!=2~0,
    is.na(gwf_fail_subsregime)~NA_real_)) %>%
  mutate(gdict=case_when(
    cowcode==365 & year==1991~0,
    cowcode==265 & year==1990~0,
    TRUE~gdict
  )) %>%
  mutate(gtime=as.double(gwf_duration)) %>%
  mutate(gtime=case_when(
    cowcode==530 & gtime>90~gtime-63,
    cowcode==550 & gtime>30~gtime-38,
    cowcode==698 & gtime>200~gtime-177,
    cowcode==790 & gtime>99~gtime-100, ##cowcode was 530 by mistake, Nepal is 790
    TRUE~gtime
  )) %>%
  mutate(gtime2=gtime^2) %>%
  mutate(gtime3=gtime^3) %>%
  mutate(ld=log(ldr_duration)) %>%
  mutate(coldwar=ifelse(year<1990,1,0))

### Models
library(sandwich)
library(lmtest)
library(stargazer)

logit1 <- glm(gdem~
                anycoup+
                gwf_military+
                gwf_personal+
                gwf_party+
                ld+
                prev_dem+
                pdem+
                gdppc+
                chgdppc +  
                coldwar+
                gtime+
                gtime2+
                gtime3,
              family="binomial",
              data=data)
nobs(logit1)
lrtest(logit1)

##Clustered SEs
vcm1 <- vcovCL(logit1, cluster=data$caseid)
m1 <- coeftest(logit1, vcov=vcm1)

logit2 <- glm(gdem~
                combatcoup+
                elitecoup+
                gwf_military+
                gwf_personal+
                gwf_party+
                ld+
                prev_dem+
                pdem+
                gdppc+
                chgdppc +  
                coldwar+
                gtime+
                gtime2+
                gtime3,
              family = "binomial",
              data=data)
nobs(logit2)
lrtest(logit2)
##Clustered SEs
vcm2 <- vcovCL(logit2, cluster=data$caseid)
m2 <- coeftest(logit2, vcov=vcm2)

logit3 <- glm(gdict~
                anycoup+
                gwf_military+
                gwf_personal+
                gwf_party+
                ld+
                prev_dem+
                pdem+
                gdppc+
                chgdppc +  
                coldwar+
                gtime+
                gtime2+
                gtime3,
              family="binomial",
              data=data)
nobs(logit3)
lrtest(logit3)
##Clustered SEs
vcm3 <- vcovCL(logit3, cluster=data$caseid)
m3 <- coeftest(logit3, vcov=vcm3)                    

logit4 <- glm(gdict~
                combatcoup+
                elitecoup+
                gwf_military+
                gwf_personal+
                gwf_party+
                ld+
                prev_dem+
                pdem+
                gdppc+
                chgdppc +  
                coldwar+
                gtime+
                gtime2+
                gtime3,
              family = "binomial",
              data=data)
nobs(logit4)
lrtest(logit4)
##Clustered SEs
vcm4 <- vcovCL(logit4, cluster=data$caseid)
m4 <- coeftest(logit4, vcov=vcm4)
table2 <- stargazer(m1, m2, m3, m4, 
                    type = "html",
                    covariate.labels = c(
                      "Any coup",
                      "Combat officer coup",
                      "Elite officer coup",
                      "Military regime",
                      "Personalist regime",
                      "Party regime",
                      "Leader duration (log)",
                      "Prior democracy",
                      "Proportion of democracies",
                      "GDP/capita (log)",
                      "Change GDP/capita",
                      "Cold War",
                      "Time",
                      "Time2",
                      "Time3",
                      "Constant"
                    ),
                    no.space = T,
                    star.cutoffs = c(0.05,0.01,0.001),
                    out = "table2.doc")

newdata0 <- newdata1 <- data
newdata0[,"combatcoup"] <- 0
newdata1[,"combatcoup"] <- 1
## combat coups increase predicted probability by 105% (Model 2)
((mean(predict(logit2, type="response", newdata = newdata1),na.rm = T) -
    mean(predict(logit2, type="response", newdata = newdata0),na.rm = T))/
    mean(predict(logit2, type="response", newdata = newdata0),na.rm = T))*100

#### Appendix
##Table A3
logit5 <- glm(gdem~
                anysuccess+
                gwf_military+
                gwf_personal+
                gwf_party+
                ld+
                prev_dem+
                pdem+
                gdppc+
                chgdppc +  
                coldwar+
                gtime+
                gtime2+
                gtime3,
              family="binomial",
              data=data)
nobs(logit5)
lrtest(logit5)
##Clustered SEs
vcm5 <- vcovCL(logit5, cluster=data$caseid)
m5 <- coeftest(logit5, vcov=vcm5)

logit6 <- glm(gdem~
                combatsuccess+
                elitesuccess+
                gwf_military+
                gwf_personal+
                gwf_party+
                ld+
                prev_dem+
                pdem+
                gdppc+
                chgdppc +  
                coldwar+
                gtime+
                gtime2+
                gtime3,
              family = "binomial",
              data=data)
nobs(logit6)
lrtest(logit6)
##Clustered SEs
vcm6 <- vcovCL(logit6, cluster=data$caseid)
m6 <- coeftest(logit6, vcov=vcm6)

logit7 <- glm(gdict~
                anysuccess+
                gwf_military+
                gwf_personal+
                gwf_party+
                ld+
                prev_dem+
                pdem+
                gdppc+
                chgdppc +  
                coldwar+
                gtime+
                gtime2+
                gtime3,
              family="binomial",
              data=data)
nobs(logit7)
lrtest(logit7)
##Clustered SEs
vcm7 <- vcovCL(logit7, cluster=data$caseid)
m7 <- coeftest(logit7, vcov=vcm7)                    

logit8 <- glm(gdict~
                combatsuccess+
                elitesuccess+
                gwf_military+
                gwf_personal+
                gwf_party+
                ld+
                prev_dem+
                pdem+
                gdppc+
                chgdppc +  
                coldwar+
                gtime+
                gtime2+
                gtime3,
              family = "binomial",
              data=data)
nobs(logit8)
lrtest(logit8)
##Clustered SEs
vcm8 <- vcovCL(logit8, cluster=data$caseid)
m8 <- coeftest(logit8, vcov=vcm8)
tableA3 <- stargazer(m5, m6, m7, m8, 
                     type = "html",
                     covariate.labels = c(
                       "Any coup",
                       "Combat officer coup",
                       "Elite officer coup",
                       "Military regime",
                       "Personalist regime",
                       "Party regime",
                       "Leader duration (log)",
                       "Prior democracy",
                       "Proportion of democracies",
                       "GDP/capita (log)",
                       "Change GDP/capita",
                       "Cold War",
                       "Time",
                       "Time2",
                       "Time3",
                       "Constant"
                     ),
                     no.space = T,
                     star.cutoffs = c(0.05,0.01,0.001),
                     out = "tableA3.doc")

#Table A1
## note that the table in the appendix has been completed manually, this code 
## only produces the basic version

library(xlsx)

cam <- read.csv("https://militarycoups.org/cam_wide_3.0.csv")
cam <- cam %>%
  mutate(date1=as.Date(date1)) %>%
  mutate(date2=as.Date(date2)) %>%
  mutate(date3=as.Date(date3)) %>%
  mutate(date4=as.Date(date4)) %>%
  mutate(coup1=ifelse(is.na(coup1),0,coup1)) %>%
  mutate(coup2=ifelse(is.na(coup2),0,coup2)) %>%
  mutate(coup3=ifelse(is.na(coup3),0,coup3)) %>%
  mutate(coup4=ifelse(is.na(coup4),0,coup4)) %>%
  setNames(paste0("cam_",names(.))) %>%
  rename(cowcode=cam_cowcode) %>%
  rename(year=cam_year)

pt <- read_delim("http://www.uky.edu/~clthyn2/coup_data/powell_thyne_ccode_year.txt", delim = "\t", col_names = TRUE)
### Parsing failures, check if corrections still necessary (and if so, where):
pt$date4[1877] <- "03aug1981"
pt$date4[5988] <- "15dec1991"
pt$date1 <- dmy(pt$date1)
pt$date2 <- dmy(pt$date2)
pt$date3 <- dmy(pt$date3)
pt$date4 <- dmy(pt$date4)
pt <- pt %>%
  rename(cowcode=ccode)

cam  <- inner_join(cam,pt,by=c("cowcode","year"))

camvspt <- matrix(ncol=6, nrow=100)
m=0
for(n in 1:length(cam$cam_country)) {
  if(cam$coup1[n]==0 & cam$cam_coup1[n]==1) {
    m = m + 1
    camvspt[m,1] <- cam$cam_country[n]
    camvspt[m,2] <- "NA"
    camvspt[m,3] <- "NA"
    camvspt[m,4] <- format(cam$cam_date1[n], "%d-%b-%Y")
    if(cam$cam_combat1[n]==1 & cam$cam_successful1[n]==1) {
      camvspt[m,5] <- "combat (s)"
    }
    if(cam$cam_combat1[n]==0 & cam$cam_successful1[n]==1) {
      camvspt[m,5] <- "elite (s)"
    }
    if(cam$cam_combat1[n]==0 & cam$cam_successful1[n]==0) {
      camvspt[m,5] <- "elite (f)"
    }
    if(cam$cam_combat1[n]==1 & cam$cam_successful1[n]==0) {
      camvspt[m,5] <- "combat (f)"
    }
    camvspt[m,6] <- "Not in PT"
  }
}
for(n in 1:length(cam$cam_country)) {
  if(cam$coup1[n]>=1 & cam$cam_coup1[n]==0) {
    m = m + 1
    camvspt[m,1] <- cam$cam_country[n]
    camvspt[m,2] <- format(cam$date1[n], "%d-%b-%Y")
    if(cam$coup1[n]==2) {
      camvspt[m,3] <- "success"
    } 
    if(cam$coup1[n]==1) {
      camvspt[m,3] <- "failure"
    }
    camvspt[m,4] <- "NA"
    camvspt[m,5] <- "NA"
    camvspt[m,6] <- "Fill in reason!"
  }
}
for(n in 1:length(cam$cam_country)) {
  if(cam$coup2[n]==0 & cam$cam_coup2[n]==1) {
    m = m + 1
    camvspt[m,1] <- cam$cam_country[n]
    camvspt[m,2] <- "NA"
    camvspt[m,3] <- "NA"
    camvspt[m,4] <- format(cam$cam_date2[n], "%d-%b-%Y")
    if(cam$cam_combat2[n]==1 & cam$cam_successful2[n]==1) {
      camvspt[m,5] <- "combat (s)"
    }
    if(cam$cam_combat2[n]==0 & cam$cam_successful2[n]==1) {
      camvspt[m,5] <- "elite (s)"
    }
    if(cam$cam_combat2[n]==0 & cam$cam_successful2[n]==0) {
      camvspt[m,5] <- "elite (f)"
    }
    if(cam$cam_combat2[n]==1 & cam$cam_successful2[n]==0) {
      camvspt[m,5] <- "combat (f)"
    }
    camvspt[m,6] <- "Not in PT"
  }
}
for(n in 1:length(cam$cam_country)) {
  if(cam$coup2[n]>=1 & cam$cam_coup2[n]==0) {
    m = m + 1
    camvspt[m,1] <- cam$cam_country[n]
    camvspt[m,2] <- format(cam$date2[n], "%d-%b-%Y")
    if(cam$coup2[n]==2) {
      camvspt[m,3] <- "success"
    } 
    if(cam$coup2[n]==1) {
      camvspt[m,3] <- "failure"
    }
    camvspt[m,4] <- "NA"
    camvspt[m,5] <- "NA"
    camvspt[m,6] <- "Fill in reason!"
  }
}
for(n in 1:length(cam$cam_country)) {
  if(cam$coup3[n]==0 & cam$cam_coup3[n]==1) {
    m = m + 1
    camvspt[m,1] <- cam$cam_country[n]
    camvspt[m,2] <- "NA"
    camvspt[m,3] <- "NA"
    camvspt[m,4] <- format(cam$cam_date3[n], "%d-%b-%Y")
    if(cam$cam_combat3[n]==1 & cam$cam_successful3[n]==1) {
      camvspt[m,5] <- "combat (s)"
    }
    if(cam$cam_combat3[n]==0 & cam$cam_successful3[n]==1) {
      camvspt[m,5] <- "elite (s)"
    }
    if(cam$cam_combat3[n]==0 & cam$cam_successful3[n]==0) {
      camvspt[m,5] <- "elite (f)"
    }
    if(cam$cam_combat3[n]==1 & cam$cam_successful3[n]==0) {
      camvspt[m,5] <- "combat (f)"
    }
    camvspt[m,6] <- "Not in PT"
  }
}
for(n in 1:length(cam$cam_country)) {
  if(cam$coup3[n]>=1 & cam$cam_coup3[n]==0) {
    m = m + 1
    camvspt[m,1] <- cam$cam_country[n]
    camvspt[m,2] <- format(cam$date3[n], "%d-%b-%Y")
    if(cam$coup3[n]==2) {
      camvspt[m,3] <- "success"
    } 
    if(cam$coup3[n]==1) {
      camvspt[m,3] <- "failure"
    }
    camvspt[m,4] <- "NA"
    camvspt[m,5] <- "NA"
    camvspt[m,6] <- "Fill in reason!"
  }
}
for(n in 1:length(cam$cam_country)) {
  if(cam$coup4[n]==0 & cam$cam_coup4[n]==1) {
    m = m + 1
    camvspt[m,1] <- cam$cam_country[n]
    camvspt[m,2] <- "NA"
    camvspt[m,3] <- "NA"
    camvspt[m,4] <- format(cam$cam_date4[n], "%d-%b-%Y")
    if(cam$cam_combat4[n]==1 & cam$cam_successful4[n]==1) {
      camvspt[m,5] <- "combat (s)"
    }
    if(cam$cam_combat4[n]==0 & cam$cam_successful4[n]==1) {
      camvspt[m,5] <- "elite (s)"
    }
    if(cam$cam_combat4[n]==0 & cam$cam_successful4[n]==0) {
      camvspt[m,5] <- "elite (f)"
    }
    if(cam$cam_combat4[n]==1 & cam$cam_successful4[n]==0) {
      camvspt[m,5] <- "combat (f)"
    }
    camvspt[m,6] <- "Not in PT"
  }
}
for(n in 1:length(cam$cam_country)) {
  if(cam$coup4[n]>=1 & cam$cam_coup4[n]==0) {
    m = m + 1
    camvspt[m,1] <- cam$cam_country[n]
    camvspt[m,2] <- format(cam$date4[n], "%d-%b-%Y")
    if(cam$coup4[n]==2) {
      camvspt[m,3] <- "success"
    } 
    if(cam$coup4[n]==1) {
      camvspt[m,3] <- "failure"
    }
    camvspt[m,4] <- "NA"
    camvspt[m,5] <- "NA"
    camvspt[m,6] <- "Fill in reason!"
  }
}

camvspt <- as.data.frame(camvspt)
camvspt <- camvspt[!is.na(camvspt$V1),]
write.xlsx(camvspt, "CAMvsPT.xlsx")

## Table A2
cam <- read.csv("https://militarycoups.org/cam_wide_3.0.csv")
cam <- cam %>%
  mutate(date1=as.Date(date1)) %>%
  mutate(date2=as.Date(date2)) %>%
  mutate(date3=as.Date(date3)) %>%
  mutate(date4=as.Date(date4)) %>%
  mutate(coup1=ifelse(is.na(coup1),0,coup1)) %>%
  mutate(coup2=ifelse(is.na(coup2),0,coup2)) %>%
  mutate(coup3=ifelse(is.na(coup3),0,coup3)) %>%
  mutate(coup4=ifelse(is.na(coup4),0,coup4)) %>%
  setNames(paste0("cam_",names(.))) %>%
  rename(cowcode=cam_cowcode) %>%
  rename(year=cam_year)

## De Bruin 
# from https://www.prio.org/utility/DownloadFile.ashx?id=117&type=replicationfile
library(readstata13)
db <- read.dta13("debruin_wtbb_final.dta")
db <- db %>%
  mutate(year=year+1) %>%
  select(ccode,
         year,
         mth,
         day,
         success,
         leader,
         branch,
         general,
         colonelmajor,
         below,
         nonmilitary,
         rank)
db <- db %>% 
  mutate(date=paste(as.character(db$day), 
                    as.character(db$mth), 
                    as.character(db$year), sep="-"))%>%
  filter(!is.na(day)) %>%
  mutate(db_date=dmy(date)) %>%
  select(-date, - mth, -day) %>%
  mutate(leader=ifelse(leader=='',"missing",leader)) %>%
  mutate(branch=ifelse(branch=='',"missing",branch)) %>%
  rename(cowcode=ccode)

cam <- full_join(cam,db,by=c("cowcode", "year")) 

### De Bruin has the 1966 coup in Sudan on 18 Dec--it actually happened on 28 Dec
cam$db_date[cam$state_name=="Sudan" & cam$year==1966] <- date("1966-12-28")

sum(!is.na(cam$general))
### De Bruin has rank information for 394 coups 
sum(cam$general, na.rm=T)
### 154 generals
sum(cam$colonelmajor, na.rm=T)
### 119 colonels/majors
sum(cam$below, na.rm=T)
### 70 below

cam$nonmilitary[cam$rank=="nonmilitary"] <- 1
cam$nonmilitary[cam$general==1] <- 0
cam$nonmilitary[cam$colonelmajor==1] <- 0
cam$nonmilitary[cam$below==1] <- 0
cam$nonmilitary[is.na(cam$nonmilitary) & cam$general==0] <- 1

### Philippines 1986 (July 6) should be coded zero on rank variables
cam$general[cam$country=="Philippines" & cam$mth==7 & cam$day==6 & cam$year==1986] <-0
cam$colonelmajor[cam$country=="Philippines" & cam$mth==7 & cam$day==6 & cam$year==1986] <-0
cam$below[cam$country=="Philippines" & cam$mth==7 & cam$day==6 & cam$year==1986] <-0

cam$cWgen <- case_when(
  cam$cam_combat1==1 & cam$general==1 & 
    abs(cam$cam_date1-cam$db_date)<=3~1,
  cam$cam_combat2==1 & cam$general==1 & 
    abs(cam$cam_date2-cam$db_date)<=3~1,
  cam$cam_combat3==1 & cam$general==1 & 
    abs(cam$cam_date3-cam$db_date)<=3~1,
  cam$cam_combat4==1 & cam$general==1 & 
    abs(cam$cam_date4-cam$db_date)<=3~1,
  TRUE~0
)
table(cam$cWgen)
cam$cWgen_flag <- case_when(
  cam$cam_combat1==1 & cam$general==1 & 
    abs(cam$cam_date1-cam$db_date)<=3~1,
  cam$cam_combat2==1 & cam$general==1 & 
    abs(cam$cam_date2-cam$db_date)<=3~2,
  cam$cam_combat3==1 & cam$general==1 & 
    abs(cam$cam_date3-cam$db_date)<=3~3,
  cam$cam_combat4==1 & cam$general==1 & 
    abs(cam$cam_date4-cam$db_date)<=3~4,
  TRUE~0
)
table(cam$cWgen_flag)
## 50 combat officer coups w/ general
cam$eWOgen <- case_when(
  cam$cam_combat1==0 & cam$general==0 & 
    abs(cam$cam_date1-cam$db_date)<=3~1,
  cam$cam_combat2==0 & cam$general==0 & 
    abs(cam$cam_date2-cam$db_date)<=3~1,
  cam$cam_combat3==0 & cam$general==0 & 
    abs(cam$cam_date3-cam$db_date)<=3~1,
  cam$cam_combat4==0 & cam$general==0 & 
    abs(cam$cam_date4-cam$db_date)<=3~1,
  TRUE~0
)
table(cam$eWOgen)
cam$eWOgen_flag <- case_when(
  cam$cam_combat1==0 & cam$general==0 & 
    abs(cam$cam_date1-cam$db_date)<=3~1,
  cam$cam_combat2==0 & cam$general==0 & 
    abs(cam$cam_date2-cam$db_date)<=3~2,
  cam$cam_combat3==0 & cam$general==0 & 
    abs(cam$cam_date3-cam$db_date)<=3~3,
  cam$cam_combat4==0 & cam$general==0 & 
    abs(cam$cam_date4-cam$db_date)<=3~4,
  TRUE~0
)
table(cam$eWOgen_flag)

camvdb <- cam[cam$rank!="nonmilitary" & (cam$cWgen==1 | cam$eWOgen==1),] %>%
  mutate(cam_date=case_when(
    cWgen==1 & cWgen_flag==1~cam_date1,
    cWgen==1 & cWgen_flag==2~cam_date2,
    eWOgen==1 & eWOgen_flag==1~cam_date1,
    eWOgen==1 & eWOgen_flag==2~cam_date2
  )) %>%
  mutate(cam_type=case_when(
    cWgen==1~"combat",
    eWOgen==1~"elite"
  )) %>%
  mutate(comparison=case_when(
    cWgen==1~"CAM combat w/ General",
    eWOgen==1~"CAM elite w/o General",
  )) %>%
  select(cam_country, cam_date, cam_type, rank, comparison) 
write.xlsx(camvdb, "CAM vs DB.xlsx")

