library(readxl)
library(car)
library(MuMIn)
library(vegan)
library(lme4)
library(dplyr)

### Data preprocessing — Timber plantation plots
Timber_plot<- read_excel("Plot_level_dataset.xlsx",'data')
vars <- c(
  "Slope", "Plot_size", "Plot_walking_time_to_road",
  "Plot_initial_plantation_type", "Plot_forestry_years",
  "Abandonment_state", "Proportion_of_off_farm_income",
  "Household_annual_total_income", "Household_labor",
  "Total_plot_area", "Driving_time_to_urban_center", "County_ID"
  )
Timber_plot <- Timber_plot %>% dplyr::select(all_of(vars))

# Retain timber plantation plots only
Timber_plot <- subset(Timber_plot, Plot_initial_plantation_type=='Timber')

# Remove immature plantation plots (stand age ≤ 19 years) and outliers in total plot area, plot size, and household income
Timber_plot <- subset(Timber_plot, Plot_forestry_years > 19 &
                         Total_plot_area < 100 &
                         Plot_size < 50 &
                         Household_annual_total_income < 150000)

# Reverse-code accessibility variables so that a higher value indicates better accessibility
Timber_plot$Plot_accessibility <- max(Timber_plot$Plot_walking_time_to_road, na.rm = TRUE) - 
                                      Timber_plot$Plot_walking_time_to_road
Timber_plot$Urban_center_accessibility <- max(Timber_plot$Driving_time_to_urban_center, na.rm = TRUE) - 
                                      Timber_plot$Driving_time_to_urban_center

# Standardize continuous variables; exclude identifiers, categorical variables, and the outcome
Timber_plot_scale <- Timber_plot[,!(names(Timber_plot) %in% c("County_ID","Abandonment_state","Plot_initial_plantation_type"))]
Timber_plot_scale <- as.data.frame(scale(Timber_plot_scale))
Timber_plot_scale$Y <- Timber_plot$Abandonment_state
Timber_plot_scale$County <- as.factor(Timber_plot$County_ID)
Timber_plot_scale <- na.omit(Timber_plot_scale)


### Model selection and averaging — Timber plantation plots
glmAbandonedPlantation_plot_timber = glm(Y~Slope+Plot_accessibility+Plot_size+Household_labor+
                                            Household_labor*Plot_accessibility+Household_labor*Urban_center_accessibility+
                                           Household_annual_total_income+Proportion_of_off_farm_income+
                                           Total_plot_area+Urban_center_accessibility+County-1, 
                                            data = Timber_plot_scale,family=binomial) 
options(na.action = "na.fail")
dd_plot_scale_timber <- dredge(glmAbandonedPlantation_plot_timber,evaluate=T,rank = AIC)
options(na.action = "na.omit") 

# Get the most complete set of predictor variables from within the top model sets (ΔAIC≤2) for inference
summary(model.avg(dd_plot_scale_timber,subset=delta<2))

# Variable importance: sum of Akaike weights across models containing each term
sw(model.avg(dd_plot_scale_timber))

### Model inference and diagnostics
fullmodel_timber= glm(Y~Slope+Plot_accessibility+Plot_size+Household_labor+
                        Household_labor*Plot_accessibility+Household_labor*Urban_center_accessibility+
                        Household_annual_total_income+Proportion_of_off_farm_income+
                        Total_plot_area+Urban_center_accessibility+County-1, data = Timber_plot_scale,family=binomial) 
summary(fullmodel_timber)
vif_values <- vif(fullmodel_timber)
vif_values 

### Data preprocessing — Bamboo plantation plots
Bamboo_plot <- read_excel("Plot_level_dataset.xlsx",'data')
Bamboo_plot <- Bamboo_plot %>% dplyr::select(all_of(vars))

# Retain bamboo plantation plots only
Bamboo_plot <- subset(Bamboo_plot, Plot_initial_plantation_type=='Bamboo')

# Remove outliers in total plot area, plot size, and household income
Bamboo_plot <- subset(Bamboo_plot, Total_plot_area < 100 &
                        Plot_size < 10 &
                        Household_annual_total_income < 500000)###去除outlier

# Reverse-code accessibility variables so that a higher value indicates better accessibility
Bamboo_plot$Plot_accessibility <- max(Bamboo_plot$Plot_walking_time_to_road, na.rm = TRUE) - 
                                      Bamboo_plot$Plot_walking_time_to_road
Bamboo_plot$Urban_center_accessibility <- max(Bamboo_plot$Driving_time_to_urban_center, na.rm = TRUE) - 
                                      Bamboo_plot$Driving_time_to_urban_center

# Standardize continuous variables; exclude identifiers, categorical variables, and the outcome
Bamboo_plot_scale <- Bamboo_plot[,!(names(Bamboo_plot) %in% c("County_ID","Abandonment_state","Plot_initial_plantation_type"))]
Bamboo_plot_scale <- as.data.frame(scale(Bamboo_plot_scale))
Bamboo_plot_scale$Y <- Bamboo_plot$Abandonment_state
Bamboo_plot_scale$County <- as.factor(Bamboo_plot$County_ID)
Bamboo_plot_scale <- na.omit(Bamboo_plot_scale)

### Model selection and averaging — Bamboo plantation plots
glmAbandonedPlantation_plot_bamboo = glm(Y~Slope+Plot_accessibility+Plot_size+Household_labor+
                                           Household_labor*Plot_accessibility+Household_labor*Urban_center_accessibility+
                                           Household_annual_total_income+Proportion_of_off_farm_income+
                                           Total_plot_area+Urban_center_accessibility+County-1, data = Bamboo_plot_scale,family=binomial) 
options(na.action = "na.fail")
dd_plot_scale_bamboo <- dredge(glmAbandonedPlantation_plot_bamboo,evaluate=T,rank = AIC)
options(na.action = "na.omit") 

# Get the most complete set of predictor variables from within the top model sets (ΔAIC≤2) for inference
summary(model.avg(dd_plot_scale_bamboo,subset=delta<2))

# Variable importance: sum of Akaike weights across models containing each term
sw(model.avg(dd_plot_scale_bamboo))

### Model inference and diagnostics
fullmodel_bamboo= glm(Y~Slope+Plot_accessibility+Plot_size+Household_labor+
                        Household_labor*Plot_accessibility+Household_labor*Urban_center_accessibility+
                        Household_annual_total_income+Proportion_of_off_farm_income+
                        Total_plot_area+Urban_center_accessibility, data = Bamboo_plot_scale,family=binomial) 
summary(fullmodel_bamboo)
vif_values <- vif(fullmodel_bamboo)
vif_values