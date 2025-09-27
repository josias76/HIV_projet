#########################################################
# Script d'analyse VIH - RDC DHS
#########################################################

library(haven)
library(dplyr)
library(ggplot2)

# Import IR file (femmes)
ir <- read_dta("data/CDIR61FL.DTA",
               col_select = c("caseid","v001","v002","v003","v012","v013","v024","v025",
                              "v106","v190","v130","v131",
                              "v751","v754c","v756","v774b","v774c","v779","v780","v825",
                              "v781","v783","v826","v827"))

# Import AR file (HIV tests)
ar <- read_dta("data/CDAR61FL.DTA",
               col_select = c("hivclust","hivnumb","hivline","hiv03","hiv05"))

# Fusion
dhs <- ir %>% 
  left_join(ar, by = c("v001"="hivclust","v002"="hivnumb","v003"="hivline"))

# Poids
dhs <- dhs %>% mutate(hiv_wt = hiv05/1000000)

# Aperçu
print(head(dhs))

# Histogramme âge
ggplot(dhs, aes(x=v012)) +
  geom_histogram(binwidth=5, fill="steelblue", color="white")

# Prévalence par province
dhs %>% group_by(v024) %>%
  summarise(prev = weighted.mean(hiv03==1, hiv_wt, na.rm=TRUE)*100) %>%
  ggplot(aes(x=reorder(v024, -prev), y=prev)) +
  geom_col(fill="darkgreen") +
  labs(title="Prévalence VIH par province", x="Province", y="% VIH+")
