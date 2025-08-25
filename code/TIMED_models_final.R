#Models for When Drought Happens Matters: Responses of Grassland Productivity and Composition to Dry Periods Depend on Timing and Duration

#Upload necessary libraries and data-----------------------
packages <- c("tidyverse", "here", "lme4", "LMERConvenienceFunctions","lsmeans", "car","lmerTest", "emmeans", "multcomp", "openxlsx", "MuMIn", "vegan")
lapply(packages, library, character.only = T)

#function to calculate percent difference
percent_difference <- function(control, treatment) {
  (abs((control - treatment))) / ((control+treatment)/2) * 100
}

# Soil Moisture -----------------------------------------------------------

##Daily continuous - 15 cm---------
#Upload Data

#format data frame
mean_daily_sm<-read.csv(here("DataFiles", "daily_mean_soilMoisture.csv"))%>%
  mutate(Block.f = as.factor(Block.f),
         Plot.f = as.factor(Plot.f),
         year.f = as.factor(year.f))

sm.daily.mixed <- lmer(mean.log~Treatment*year.f+ (1|Block.f)
                       , data=mean_daily_sm, na.action = na.exclude)
anova(sm.daily.mixed)
# mcp.fnc(sm.daily.mixed)

emm.year <- emmeans(sm.daily.mixed,~Treatment*year.f, pbkrtest.limit = 10202, by = "year.f") %>%
  cld(Letters = letters) %>%
  as_tibble()

sm.daily.anova <- anova(sm.daily.mixed) %>% 
  rownames_to_column(var = "Fixed Effect(s)") %>% 
  mutate(`Fixed Effect(s)` = str_replace(`Fixed Effect(s)`, "year.f", "Year"))

# <- <- loadWorkbook( here("results", "model_results.xlsx"))
# writeData(wb_results, sm.daily.anova, sheet= "SM_anova")
# writeData(wb_results, emm.year, sheet= "SM_daily_emmeans_ByYear")
# saveWorkbook(wb_results, here("results", "model_results.xlsx"), overwrite = T )

## SM_PR2 ------------------------------------------------------------------

SM_PR2_mean <- read.csv(here("DataFiles","SM_PR2.csv"), header=T) %>% 
  mutate(dates = as.POSIXct(strptime(as.character(Date), "%m/%d/%y") ),
    Year = as.factor(year(dates)),
    Block.f = as.factor(Block),
    Plot.f = as.factor(Plot),
    Depth.f = as.factor(Depth..mm.)) %>% 
  group_by(Date, Block, Plot, Treatment, Depth..mm., Block.f,Plot.f, Depth.f, Year) %>% 
  summarise(mean = mean(Soil.Moisture, na.rm=T),
            log.mean = log(mean),
            sqrt.mean= sqrt(mean))

sm.pr2.mean.mixed <- lmer(sqrt.mean~Treatment*Depth.f*Year+ 
                            (1|Block.f)
                          , data=SM_PR2_mean)


sm.pr2.anova <- anova(sm.pr2.mean.mixed) %>% 
  rownames_to_column(var = "Fixed Effect(s)") %>% 
  mutate(`Fixed Effect(s)` = str_replace(`Fixed Effect(s)`, "year.f", "Year"))


#look into how to present this information better, maybe subset by year or something.
emm.year.depth <- emmeans(sm.pr2.mean.mixed,~Treatment*Depth.f*Year, by = c("Year","Depth.f")) %>% 
  cld(Letters = letters) %>% 
  as_tibble()
print(emm.year.depth, n = 25)



# wb_results <- loadWorkbook( here("results", "model_results.xlsx"))
# # addWorksheet(wb_results, sheet = "SM_PR2_anova")
# # addWorksheet(wb_results, sheet = "SM_PR2_emmeans")
# # addWorksheet(wb_results, sheet = "SM_PR2_emmeans_byYearDepth")
# writeData(wb_results, sm.pr2.anova, sheet= "SM_PR2_anova")
# writeData(wb_results, emm.year.depth, sheet= "SM_PR2_emmeans_byYearDepth")
# saveWorkbook(wb_results, here("results", "model_results.xlsx"), overwrite = T )



# ANPP --------------------------------------------------------------------

#upload max harvest data
BH.ANPP <- read_csv(here("DataFiles", "BH_ANPP_max.csv")) %>% 
  mutate(Block.F = as.factor(Block.F),
         E = as.factor(E),
         Mid = as.factor(Mid),
         L = as.factor(L),
         year.f = as.factor(year.f))

## Treatment Model---------------------------------------------------------------
BH.lmer.treat<-lmer(log.Total~Treatment*year.f + (1|Block.F),data=BH.ANPP)
anova(BH.lmer.treat)

BH.lmer.treat.anova <- anova(BH.lmer.treat) %>% 
  rownames_to_column(var = "Fixed Effect(s)") %>% 
  as_tibble() %>% 
  mutate(`Fixed Effect(s)` = str_replace(`Fixed Effect(s)`, "year.f", "Year"))


emm.BH.treat <- emmeans(BH.lmer.treat,~Treatment) %>% 
  cld(Letters = letters) %>% 
  as_tibble()


emm.BH.year <- emmeans(BH.lmer.treat,~year.f) %>% 
  cld(Letters = letters) %>% 
  as_tibble()

# wb_results <- loadWorkbook( here("results", "model_results.xlsx"))
# # addWorksheet(wb_results, sheet = "ANPP_treatment_anova")
# # addWorksheet(wb_results, sheet = "ANPP_treatment_treat_emmeans")
# # addWorksheet(wb_results, sheet = "ANPP_treatment_year_emmeans")
# writeData(wb_results, BH.lmer.treat.anova, sheet= "ANPP_treatment_anova")
# writeData(wb_results, emm.BH.treat, sheet= "ANPP_treatment_treat_emmeans")
# writeData(wb_results, emm.BH.year, sheet= "ANPP_treatment_year_emmeans")
# saveWorkbook(wb_results, here("results", "model_results.xlsx"), overwrite = T )

ANPP_difference_EM_EL <- BH.ANPP %>% 
  filter(Treatment%in% c("EM", "EML", "EL", "L")) %>% 
  mutate(EML_EM = ifelse(Treatment %in% c("EM","EML"), 1, 0)) %>% 
  group_by(EML_EM) %>% 
  summarise(mean = mean(Total.g.m..2.))


ANPP_difference_EM_EL



percent_difference(1609, 890)

ANPP_difference_year <- BH.ANPP %>% 
  group_by(year.f) %>% 
  summarise(mean = mean(Total.g.m..2.))


ANPP_difference_year

percent_difference(1367,1087)


## Timing Model ------------------------------------------------------------

BH_lmer.bme<-lmer(log.Total~E*Mid*L*year.f + (1|Block.F),data=BH.ANPP)
anova(BH_lmer.bme)
# mcp.fnc(BH_lmer.bme)

BH_lmer.bme.anova <- anova(BH_lmer.bme) %>% 
  rownames_to_column(var = "Fixed Effect(s)") %>% 
  as_tibble() %>% 
  mutate(`Fixed Effect(s)` = str_replace(`Fixed Effect(s)`, "year.f", "Year"))

emm.bh.em <- emmeans(BH_lmer.bme,~E*Mid) %>% 
  cld(Letters = letters) %>% 
  as_tibble()%>% 
  mutate(EM = paste(E, Mid, sep = "-"))

emm.bh.l <- emmeans(BH_lmer.bme,~L) %>% 
  cld(Letters = letters) %>% 
  as_tibble()

emm.bh.m <- emmeans(BH_lmer.bme,~Mid) %>% 
  cld(Letters = letters) %>% 
  as_tibble()

ANPP_timing_EM <- BH.ANPP %>% 
  mutate(EML_EM = ifelse(Treatment %in% c("EM","EML"), 1, 0)) %>% 
  group_by(EML_EM) %>% 
  summarise(mean = mean(Total.g.m..2.))


ANPP_timing_EM

percent_difference(1339,890)

names(BH.ANPP)

ANPP_timing_L <- BH.ANPP %>% 
  group_by(L) %>% 
  summarize(mean = mean(Total.g.m..2.))

ANPP_timing_L

percent_difference(1116,1338 )
# wb_results <- loadWorkbook( here("results", "model_results.xlsx"))
# # addWorksheet(wb_results, sheet = "ANPP_bme_anova")
# # addWorksheet(wb_results, sheet = "ANPP_bme_em_emmeans")
# # addWorksheet(wb_results, sheet = "ANPP_bme_l_emmeans")
# # addWorksheet(wb_results, sheet = "ANPP_bme_m_emmeans")
# 
# writeData(wb_results, BH_lmer.bme.anova, sheet= "ANPP_bme_anova")
# writeData(wb_results, emm.bh.em, sheet= "ANPP_bme_em_emmeans")
# writeData(wb_results, emm.bh.l, sheet= "ANPP_bme_l_emmeans")
# writeData(wb_results, emm.bh.m, sheet= "ANPP_bme_m_emmeans")
# 
# saveWorkbook(wb_results, here("results", "model_results.xlsx"), overwrite = T )


## Length Model ------------------------------------------------------------
BH_length.poly<-lmer(log.Total~poly(Length,2)*year.f + (1|Block.F), data=BH.ANPP)
anova(BH_length.poly)
summary(BH_length.poly,  test="F" )
r.squaredGLMM(BH_length.poly)

BH_lmer.length.anova <- anova(BH_length.poly) %>% 
  rownames_to_column(var = "Fixed Effect(s)") %>% 
  as_tibble() %>% 
  mutate(`Fixed Effect(s)` = str_replace(`Fixed Effect(s)`, "year.f", "Year"))

ANPP_timing_length <- BH.ANPP %>% 
  group_by(Length) %>% 
  summarize(mean = mean(Total.g.m..2.))

ANPP_timing_length

# 
# wb_results <- loadWorkbook( here("results", "model_results.xlsx"))
# # addWorksheet(wb_results, sheet = "ANPP_length_anova")
# writeData(wb_results, BH_lmer.length.anova, sheet= "ANPP_length_anova")
# saveWorkbook(wb_results, here("results", "model_results.xlsx"), overwrite = T )



# Community analysis ------------------------------------------------------
PC_diversity <- read_csv(here("DataFiles", "PC_diversity.csv")) %>% 
  mutate_at(c("Block.f", "Plot.f", "year.f", "month.f", "E", "Mid", "L"), factor)


## Diversity Models --------------------------------------------------------
###Treatment ---------------------------------------------------------------

PC.lmer.treat<-lmer(simp~Treatment*year.f + (1|Block.f),data=PC_diversity)
anova(PC.lmer.treat)
mcp.fnc(PC.lmer.treat)

PC.lmer.treat.anova <- anova(PC.lmer.treat) %>% 
  rownames_to_column(var = "Fixed Effect(s)") %>% 
  as_tibble() %>% 
  mutate(`Fixed Effect(s)` = str_replace(`Fixed Effect(s)`, "year.f", "Year"))

emm.PC.treat <- emmeans(PC.lmer.treat,~Treatment*year.f, by = c("year.f")) %>% 
  cld(Letters = letters) %>% 
  as_tibble()

PC_treat_EME <- PC_diversity %>% 
  filter(year.f == "2016" & Treatment%in%c("EM", "E")) %>% 
  group_by(Treatment) %>% 
  summarize(mean = mean(simp))

PC_treat_EME

percent_difference(.73,.61 )

PC_treat_AEL <- PC_diversity %>% 
  filter(year.f == "2017" & Treatment%in%c("A", "EL")) %>% 
  group_by(Treatment) %>% 
  summarize(mean = mean(simp))

PC_treat_AEL

percent_difference(.75,.62 )

# wb_results <- loadWorkbook( here("results", "model_results.xlsx"))
# # addWorksheet(wb_results, sheet = "Simpson_Treatment_anova")
# writeData(wb_results, PC.lmer.treat.anova, sheet= "Simpson_Treatment_anova")
# # addWorksheet(wb_results, sheet = "Simpson_Treatment_emmeans")
# writeData(wb_results, emm.PC.treat, sheet= "Simpson_Treatment_emmeans")
# saveWorkbook(wb_results, here("results", "model_results.xlsx"), overwrite = T )

###Timing ----------------------------------------------------------------

PC.lmer.eml<-lmer(simp~E*Mid*L*year.f + (1|Block.f),data=PC_diversity)
anova(PC.lmer.eml)
mcp.fnc(PC.lmer.eml)

PC.lmer.eml.anova <- anova(PC.lmer.eml) %>% 
  rownames_to_column(var = "Fixed Effect(s)") %>% 
  as_tibble() %>% 
  mutate(`Fixed Effect(s)` = str_replace(`Fixed Effect(s)`, "year.f", "Year"))

PC.lmer.eml.anova <- anova(PC.lmer.eml) %>% 
  rownames_to_column(var = "Fixed Effect(s)") %>% 
  as_tibble() %>% 
  mutate(`Fixed Effect(s)` = str_replace(`Fixed Effect(s)`, "year.f", "Year"))

emm.PC.eml <- emmeans(PC.lmer.eml,~Mid*L*year.f, by = c("year.f")) %>% 
  cld(Letters = letters) %>% 
  as_tibble() %>% 
  mutate(ML = paste(Mid, L, sep = "-"))


PC_eml_ml <- PC_diversity %>%
  filter(year.f=="2016") %>% 
  mutate(ML = paste(Mid, L, sep = "-")) %>% 
  group_by(ML) %>% 
  summarize(mean = mean(simp))

PC_eml_ml
percent_difference(0.617,0.716 )

PC_eml_m_l <- PC_diversity %>%
  filter(year.f=="2017") %>% 
  mutate(ML = paste(Mid, L, sep = "-")) %>% 
  mutate(M_L = ifelse(ML%in% c("0-1","1-1"), 1, 0)) %>% 
  filter(ML!="1-0") %>% 
  group_by(M_L) %>% 
  summarize(mean = mean(simp))

PC_eml_m_l
percent_difference(0.639,0.723 )
# wb_results <- loadWorkbook( here("results", "model_results.xlsx"))
# # addWorksheet(wb_results, sheet = "Simpson_eml_anova")
# writeData(wb_results, PC.lmer.eml.anova, sheet= "Simpson_eml_anova")
# # addWorksheet(wb_results, sheet = "Simpson_eml_emmeans")
# writeData(wb_results, emm.PC.eml, sheet= "Simpson_eml_emmeans")
# saveWorkbook(wb_results, here("results", "model_results.xlsx"), overwrite = T )


###Length ----------------------------------------------------------------
PC.lmer.length<-lmer(simp~poly(Length,2)*year.f + (1|Block.f), data=PC_diversity)
anova(PC.lmer.length)
# poly(Length, 2) 0.9675 0.48375     2    61  4.5219 0.01475 *
summary(PC.lmer.length,  test="F" )
require(MuMIn)
rsq <- r.squaredGLMM(PC.lmer.length) %>% 
  as_tibble()
PC.lmer.length.anova <- anova(PC.lmer.length) %>% 
  rownames_to_column(var = "Fixed Effect(s)") %>% 
  as_tibble() %>% 
  mutate(`Fixed Effect(s)` = str_replace(`Fixed Effect(s)`, "year.f", "Year"))


format(round(rsq$R2c,digits=2),nsmall=2)

# wb_results <- loadWorkbook( here("results", "model_results.xlsx"))
# # addWorksheet(wb_results, sheet = "Simpson_length_anova")
# writeData(wb_results, PC.lmer.length.anova, sheet= "Simpson_length_anova")
# saveWorkbook(wb_results, here("results", "model_results.xlsx"), overwrite = T )

names(PC_diversity)

## Richness ----------------------------------------------------------------

###Treatment ---------------------------------------------------------------
S.lmer.treat<-glmer(S~Treatment*year.f + (1|Block.f),data=PC_diversity, family = poisson)
anova(S.lmer.treat)

S.lmer.treat.anova <- anova(S.lmer.treat) %>% 
  rownames_to_column(var = "Fixed Effect(s)") %>% 
  as_tibble() %>% 
  mutate(`Fixed Effect(s)` = str_replace(`Fixed Effect(s)`, "year.f", "Year"))

###Timing -----------------------------------------------------------------
S.lmer.eml<-glmer(S~E*Mid*L*year.f + (1|Block.f),data=PC_diversity, family = poisson)
anova(S.lmer.eml)

S.lmer.eml.anova <- anova(S.lmer.eml) %>% 
  rownames_to_column(var = "Fixed Effect(s)") %>% 
  as_tibble() %>% 
  mutate(`Fixed Effect(s)` = str_replace(`Fixed Effect(s)`, "year.f", "Year"))

emm.S.eml <- emmeans(S.lmer.eml,~Mid) %>% 
  cld(Letters = letters) %>% 
  as_tibble() 

S_eml_m <- PC_diversity %>%
  group_by(Mid) %>% 
  summarize(mean = mean(S))

S_eml_m
percent_difference(5.88,5.16 )

###Length ----------------------------------------------------------------
S.lmer.length<-glmer(S~poly(Length,2)*year.f + (1|Block.f), data=PC_diversity, family = poisson)
anova(S.lmer.length)
mcp.fnc(S.lmer.length)

S.lmer.length.anova <- anova(S.lmer.length) %>% 
  rownames_to_column(var = "Fixed Effect(s)") %>% 
  as_tibble() %>% 
  mutate(`Fixed Effect(s)` = str_replace(`Fixed Effect(s)`, "year.f", "Year"))


format(round(rsq$R2c,digits=2),nsmall=2)

# wb_results <- loadWorkbook( here("results", "model_results.xlsx"))
# # addWorksheet(wb_results, sheet = "Richness_treatment_anova")
# # addWorksheet(wb_results, sheet = "Richness_timing_anova")
# # addWorksheet(wb_results, sheet = "Richness_length_anova")
# # addWorksheet(wb_results, sheet = "Richness_timing_emmeans")
# writeData(wb_results, S.lmer.length.anova, sheet= "Richness_length_anova")
# writeData(wb_results, S.lmer.treat.anova, sheet= "Richness_treatment_anova")
# writeData(wb_results, S.lmer.eml.anova, sheet= "Richness_timing_anova")
# writeData(wb_results, emm.S.eml, sheet= "Richness_timing_emmeans")
# saveWorkbook(wb_results, here("results", "model_results.xlsx"), overwrite = T )

##Evenness ----------------------------------------------------------------

###Treatment ---------------------------------------------------------------
evenness.lmer.treat<-lmer(SimpsonEvenness~Treatment*year.f + (1|Block.f:year.f),data=PC_diversity)
anova(evenness.lmer.treat)
mcp.fnc(PC.lmer.treat)

evenness.lmer.treat.anova <- anova(evenness.lmer.treat) %>% 
  rownames_to_column(var = "Fixed Effect(s)") %>% 
  as_tibble() %>% 
  mutate(`Fixed Effect(s)` = str_replace(`Fixed Effect(s)`, "year.f", "Year"))

###Timing -----------------------------------------------------------------
evenness.lmer.eml<-lmer(SimpsonEvenness~E*Mid*L*year.f + (1|Block.f:year.f),data=PC_diversity)
anova(evenness.lmer.eml)
mcp.fnc(PC.lmer.eml)

evenness.lmer.eml.anova <- anova(evenness.lmer.eml) %>% 
  rownames_to_column(var = "Fixed Effect(s)") %>% 
  as_tibble() %>% 
  mutate(`Fixed Effect(s)` = str_replace(`Fixed Effect(s)`, "year.f", "Year"))





###Length ----------------------------------------------------------------
evenness.lmer.length<-lmer(SimpsonEvenness~poly(Length,2)*year.f + (1|Block.f:year.f), data=PC_diversity)
anova(evenness.lmer.length)

evenness.lmer.length.anova <- anova(evenness.lmer.length) %>% 
  rownames_to_column(var = "Fixed Effect(s)") %>% 
  as_tibble() %>% 
  mutate(`Fixed Effect(s)` = str_replace(`Fixed Effect(s)`, "year.f", "Year"))


format(round(rsq$R2c,digits=2),nsmall=2)

# wb_results <- loadWorkbook( here("results", "model_results.xlsx"))
# addWorksheet(wb_results, sheet = "Evenness_treatment_anova")
# addWorksheet(wb_results, sheet = "Evenness_timing_anova")
# addWorksheet(wb_results, sheet = "Evenness_length_anova")
# writeData(wb_results, evenness.lmer.length.anova, sheet= "Evenness_length_anova")
# writeData(wb_results, evenness.lmer.treat.anova, sheet= "Evenness_treatment_anova")
# writeData(wb_results, evenness.lmer.eml.anova, sheet= "Evenness_timing_anova")
# saveWorkbook(wb_results, here("results", "model_results.xlsx"), overwrite = T )

# PFT ---------------------------------------------------------------------
PC_PFT <- read_csv(here("DataFiles", "PC_PFT.csv")) %>% 
  mutate_at(c("Block.f", "Plot.f", "year.f", "month.f", "E", "Mid", "L"), factor)

lifeform_lmer.treat<-lmer((proportion_lifeform)~Treatment*Lifeform*year.f + (1|Block),data=PC_PFT)
anova(lifeform_lmer.treat)
mcp.fnc(lifeform_lmer.treat)

lifeform_lmer.treat.anova <- anova(lifeform_lmer.treat) %>% 
  rownames_to_column(var = "Fixed Effect(s)") %>% 
  as_tibble() %>% 
  mutate(`Fixed Effect(s)` = str_replace(`Fixed Effect(s)`, "year.f", "Year"))

emm.PFT.treat <- emmeans(lifeform_lmer.treat,~Treatment*Lifeform, alpha=.05) %>% 
  cld(Letters = letters) %>% 
  as_tibble()

# wb_results <- loadWorkbook( here("results", "model_results.xlsx"))
# addWorksheet(wb_results, sheet = "PFT_treat_anova")
# addWorksheet(wb_results, sheet = "PFT_treat_emmeans")
# writeData(wb_results, lifeform_lmer.treat.anova, sheet= "PFT_treat_anova")
# writeData(wb_results, emm.PFT.treat, sheet= "PFT_treat_emmeans")
# saveWorkbook(wb_results, here("results", "model_results.xlsx"), overwrite = T )

## Grasses -----------------------------------------------------------------
Grass_lmer.treat<-lmer((proportion_lifeform)~Treatment*year.f + (1|Block),data=subset(PC_PFT,Lifeform=="Grass"))
anova(Grass_lmer.treat)
mcp.fnc(Grass_lmer.treat)

grass_lmer.eml<-lmer((proportion_lifeform)~E*Mid*L*year.f + (1|Block),data=subset(PC_PFT,Lifeform=="Grass"))
anova(grass_lmer.eml)
mcp.fnc(grass_lmer.eml)

emm.grass.el <- emmeans(grass_lmer.eml,~E*L) %>% 
  cld(Letters = letters) %>% 
  as_tibble() %>% 
  mutate(EL = paste(E, L, sep = "-"),
         PFT = "Grass")

grass_lmer.length<-lmer((proportion_lifeform)~poly(Length,2)*year.f + (1|Block),data=subset(PC_PFT,Lifeform=="Grass"))
anova(grass_lmer.length)
mcp.fnc(grass_lmer.length)

grass <- subset(PC_PFT,Lifeform=="Grass")
forb <- subset(PC_PFT,Lifeform=="Forb")

grass_lmer.eml.anova <- anova(grass_lmer.eml) %>% 
  rownames_to_column(var = "Fixed Effect(s)") %>% 
  as_tibble() %>% 
  mutate(`Fixed Effect(s)` = str_replace(`Fixed Effect(s)`, "year.f", "Year"))

grass_lmer.length.anova <- anova(grass_lmer.length) %>% 
  rownames_to_column(var = "Fixed Effect(s)") %>% 
  as_tibble() %>% 
  mutate(`Fixed Effect(s)` = str_replace(`Fixed Effect(s)`, "year.f", "Year"))


wb_results <- loadWorkbook( here("results", "model_results.xlsx"))
# addWorksheet(wb_results, sheet = "Grass_eml_anova")
# addWorksheet(wb_results, sheet = "Grass_eml_emmeans")
# addWorksheet(wb_results, sheet = "Grass_length_anova")
# writeData(wb_results, grass_lmer.eml.anova, sheet= "Grass_eml_anova")
# writeData(wb_results, emm.grass.el, sheet= "Grass_eml_emmeans")
# writeData(wb_results, grass_lmer.length.anova, sheet= "Grass_length_anova")
# saveWorkbook(wb_results, here("results", "model_results.xlsx"), overwrite = T )


## Forbs -----------------------------------------------------------------
Forb_lmer.treat<-lmer((proportion_lifeform)~Treatment*year.f + (1|Block),data=subset(PC_PFT,Lifeform=="Forb"))
anova(Forb_lmer.treat)
mcp.fnc(Forb_lmer.treat)


emm.Forb.treat <- emmeans(Forb_lmer.treat,~Treatment) %>% 
  cld(Letters = letters) %>% 
  as_tibble()

Forb_lmer.eml<-lmer((proportion_lifeform)~E*Mid*L*year.f + (1|Block),data=subset(PC_PFT,Lifeform=="Forb"))
anova(Forb_lmer.eml)
mcp.fnc(Forb_lmer.eml)
shapiro.test(resid(Forb_lmer.eml))

emm.Forb.el <- emmeans(Forb_lmer.eml,~E*L) %>% 
  cld(Letters = letters) %>% 
  as_tibble()%>% 
  mutate(EL = paste(E, L, sep = "-"),
         PFT="Forb")

Forb_lmer.length<-lmer((proportion_lifeform)~poly(Length,2)*year.f + (1|Block),data=forb)
anova(Forb_lmer.length)
mcp.fnc(Forb_lmer.length)

Forb_lmer.eml.anova <- anova(Forb_lmer.eml) %>% 
  rownames_to_column(var = "Fixed Effect(s)") %>% 
  as_tibble() %>% 
  mutate(`Fixed Effect(s)` = str_replace(`Fixed Effect(s)`, "year.f", "Year"))

Forb_lmer.length.anova <- anova(Forb_lmer.length) %>% 
  rownames_to_column(var = "Fixed Effect(s)") %>% 
  as_tibble() %>% 
  mutate(`Fixed Effect(s)` = str_replace(`Fixed Effect(s)`, "year.f", "Year"))


# wb_results <- loadWorkbook( here("results", "model_results.xlsx"))
# addWorksheet(wb_results, sheet = "Forb_eml_anova")
# addWorksheet(wb_results, sheet = "Forb_eml_emmeans")
# addWorksheet(wb_results, sheet = "Forb_length_anova")
# writeData(wb_results, Forb_lmer.eml.anova, sheet= "Forb_eml_anova")
# writeData(wb_results, emm.Forb.el, sheet= "Forb_eml_emmeans")
# writeData(wb_results, Forb_lmer.length.anova, sheet= "Forb_length_anova")
# saveWorkbook(wb_results, here("results", "model_results.xlsx"), overwrite = T )

