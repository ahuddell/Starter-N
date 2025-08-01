library(tidyverse)
library(lme4)
library(lmerTest)
library(emmeans)
library(ggtext)
library(here)
library(multcompView)
library(patchwork)
library(broom.mixed) 
library(viridis)  



# Read in  data ----
df <- read_csv(here("corn_rye_data_clean.csv")) 
df<-  filter(df,Rye_kg_ha>0) #remove non-cover crop treatment from this analysis
#df<-  filter(df,CornYield_bu_acre>40) #remove corn yields below 40 bu/acre treatment from this analysis
hist(df$CornYield_bu_acre)

# Ensure categorical variables are factors
# This is important for consistent plotting and prediction behavior.
df$Total_N_kg_ha <- as.factor(df$Total_N_kg_ha)
df$Starter_N_kg_ha <- as.factor(df$Starter_N_kg_ha)

# correlation plots -------------------------------------------------------
vif_test = lm(CornYield_kg_ha ~ Rye_kg_ha +Total_N_kg_ha + Starter_N_kg_ha +
                +CGDD + CPRCP_mm, 
              data = df)

car::vif(vif_test) #all covariates below 4


summary(vif_test)


#fitting effects as interactions
global_model <- lmer(CornYield_kg_ha ~ Rye_kg_ha * Total_N_kg_ha *
                       Starter_N_kg_ha + CGDD + CPRCP_mm +
                       (1 | site) + (1 | site:year) + (1 | site:year:Rep),
                     data = df, REML = T)


summary(global_model)

# Table of fixed effects
library(sjPlot)
tab_model(global_model,
          p.style = "numeric", # Or "numeric" for more typical P-values
          digits = 2,
          show.ci = FALSE,        # Show confidence intervals
          show.se = TRUE,        # Show standard errors
          show.stat = TRUE,
          show.r2 = TRUE,        # Show R-squared values
        #  show.aic = TRUE,       # Show AIC
         # show.icc = TRUE,       # Show Intraclass Correlation Coefficient
          dv.labels = "Corn Yield (kg/ha)", # Label for dependent variable
          string.est = "Estimate",
          string.se = "SE",
        string.stat = "t-value ",
        #  string.ci = "95% CI",
          string.p = " p-value",
          CSS = list(css.tdata = "font-size: 10pt;"), # Smaller font size for table body
          title = "Fixed Effects from Mixed-Effects Model",
        file = "global_model_summary.html"
)

# Get levels for the categorical variables
total_n_levels <- levels(df$Total_N_kg_ha)
starter_n_levels <- levels(df$Starter_N_kg_ha)

# Get range for Rye_kg_ha for prediction
rye_range <- range(df$Rye_kg_ha, na.rm = TRUE)

# Calculate means for continuous covariates to hold them constant in predictions
mean_cgdd <- mean(df$CGDD, na.rm = TRUE)
mean_cprcp_mm <- mean(df$CPRCP_mm, na.rm = TRUE)

# Create a new data frame for prediction
predict_df_base <- expand.grid( # Temporary base for prediction
  Rye_kg_ha = seq(rye_range[1], rye_range[2], length.out = 100),
  Total_N_kg_ha = total_n_levels,
  Starter_N_kg_ha = starter_n_levels,
  CGDD = mean_cgdd,
  CPRCP_mm = mean_cprcp_mm
)

# Predict CornYield_kg_ha using the global_model on the new data
# re.form = NA tells predict() to ignore random effects, giving population-level trends.
pred_output <- predict(global_model, newdata = predict_df_base, re.form = NA, se.fit = TRUE)

# Combine predictions, standard errors, and the original predict_df_base
predict_df <- predict_df_base %>%
  mutate(
    predicted_yield = as.numeric(pred_output$fit), # Convert list to numeric
    se = as.numeric(pred_output$se.fit),
    # Calculate 95% Confidence Interval (approx. +/- 1.96 * SE)
    lower_ci = predicted_yield - (1.96 * se),
    upper_ci = predicted_yield + (1.96 * se)
  )
# Define the combinations to exclude
# Ensure these match the exact factor levels in your data
excluded_total_n <- "0"
excluded_starter_n_values <- c("28.02", "56.04", "84.06")

# Filter the original data (df)
df_filtered <- df %>%
  filter(!(Total_N_kg_ha == excluded_total_n & Starter_N_kg_ha %in% excluded_starter_n_values)) %>%
  # Drop unused factor levels after filtering to prevent empty facets
  droplevels()

# Filter the prediction data (predict_df)
predict_df_filtered <- predict_df %>%
  filter(!(Total_N_kg_ha == excluded_total_n & Starter_N_kg_ha %in% excluded_starter_n_values)) %>%
  # Drop unused factor levels after filtering
  droplevels()

# --- 4. Create the ggplot visualization using the filtered data ---
library(RColorBrewer)
num_starter_n_levels <- length(levels(df_filtered$Starter_N_kg_ha))

green_palette <- brewer.pal(n = 6, name = "Greens")[3:6]


# Labeller for Total_N_kg_ha (re-using the structure from pretty_units_lab)
total_n_facet_labeller <- function(x) {
  # x will be a character vector of the factor levels
  # Example: "Total N: 100 kg ha^-1"
  formatted_labels <- glue::glue("Total N {round(as.numeric(as.character(x)),0)} (kg/ha)")
  return(formatted_labels)
}

# Labeller for Starter_N_kg_ha (the new request)
starter_n_facet_labeller <- function(x) {
  # x will be a character vector of the factor levels
  # Example: "Starter N 0 (kg/ha)"
  formatted_labels <- glue::glue("Starter N {round(as.numeric(as.character(x)),0)} (kg/ha)")
  return(formatted_labels)
}


obj2_p<-ggplot(df_filtered, aes(x = Rye_kg_ha, y = CornYield_kg_ha)) +
  geom_ribbon(data = predict_df_filtered,
              aes(y = predicted_yield, ymin = lower_ci, ymax = upper_ci), 
              alpha = 0.1) + # Make ribbons semi-transparent
  geom_point(aes(color = Total_N_kg_ha), alpha = 0.6) +
  geom_line(data = predict_df_filtered, # Use the filtered prediction data
            aes(x = Rye_kg_ha, y = predicted_yield, color = Total_N_kg_ha),
            size = 1.2) +
  facet_grid(Total_N_kg_ha ~ Starter_N_kg_ha,
             labeller = labeller(
               Total_N_kg_ha = total_n_facet_labeller,     # Apply custom labeller for rows
               Starter_N_kg_ha = starter_n_facet_labeller  # Apply custom labeller for columns
             )) +
  scale_color_manual(
    values = green_palette[2:5], # Use the specified part of your palette
    labels = function(x) {
      # x will be a character vector of the factor levels (e.g., "100", "150")
      # Convert to numeric, round, and convert back to character
      round(as.numeric(as.character(x)))
    }) +  
  labs(
    x= expression(paste('cereal rye biomass (kg',~ha^-1,')')),
      y=expression(paste('corn yield (kg',~ha^-1,')')),
    color = "Total N rate (kg/ha)")+
  theme_bw(base_size = 14) + # Increased base font size
  theme(
    strip.text = element_text(face = "bold"),
    legend.position = "bottom"
  )
  

obj2_p

ggsave(here('figs',"fig2.png"), plot = obj2_p, 
   width = 10, height = 6, dpi = 300)


#####table
  
yield_tab<-df_filtered %>%
  group_by(site, Total_N_kg_ha,Starter_N_kg_ha)%>%
  summarise(mean(CornYield_bu_acre),
            median(CornYield_bu_acre),
            min(CornYield_bu_acre),
            max(CornYield_bu_acre))
flextable(yield_tab)
  