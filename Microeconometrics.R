# 1. Packages
library(did)
library(dplyr)
library(zoo)
library(ggplot2)

# 2. Data
df <- read.csv("/Users/shiver/Downloads/stadium_data.csv")

# 3. Interpolation of placeholder zeros
df_clean <- df %>%
  mutate(house_price = ifelse(house_price == 0, NA, house_price)) %>%
  arrange(zip, month_id) %>%
  group_by(zip) %>%
  mutate(house_price = na.locf(house_price, na.rm = FALSE)) %>%
  mutate(house_price = na.locf(house_price, fromLast = TRUE, na.rm = FALSE)) %>%
  ungroup()

# 4. Staggered DiD Model using the Linear Method
# This stops fastglm from breaking over the single-stadium cohorts!
set.seed(42)

atts <- att_gt(
  yname = "house_price",         
  tname = "month_id",            
  idname = "zip",                
  gname = "stadium_month",       
  xformla = ~Population_Density, 
  data = df_clean,
  clustervars = "zip",           
  control_group = "notyettreated",
  est_method = "lin",             # Crucial choice
  faster_mode = FALSE             # Forces stable matrix calculation
)

# 5. Aggregate into the dynamic event study
es <- aggte(atts, type = "dynamic", min_e = -24, max_e = 24)

# 6. View your results matrix
summary(es)

# 7. Generate the final presentation plot
ggdid(es) + 
  ggtitle("Event Study: Causal Impact of Stadium Openings on Local Housing Prices") +
  xlab("Months Before / After Stadium Opening (Event Time)") +
  ylab("Effect on House Price Index ($)") +
  theme_minimal()