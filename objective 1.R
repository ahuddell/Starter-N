library(tidyverse)
library(patchwork)
library(here)
library(lme4)
library(lmerTest)
library(emmeans)
library(multcompView)
library(multcomp)
library(sjPlot)


# Read in  data ----
df <- read_csv(here("corn_rye_data_clean.csv")) 


# model 1 What the the relationship between corn yield and cover crop biomass? First for No N added--------

#quintiles of cereal rye biomass
quantile(df$Rye_kg_ha, probs = seq(0, 1, by = 0.20), na.rm = TRUE)


#levels of total N
unique(as_factor(df$Total_N_kg_ha))

#filter data by quintiles and total N=0
CC_bins_no_N<- df %>%
  drop_na(Rye_kg_ha)%>%
  filter(as_factor(Total_N_kg_ha)==0) %>%
  mutate(cover_crop_bin = case_when(
    Rye_kg_ha == 0 ~ "no cover crop",
    Rye_kg_ha > 0 & Rye_kg_ha < 328 ~ "1-360",
    Rye_kg_ha >360 & Rye_kg_ha < 993 ~ "361-993",
    Rye_kg_ha >993 & Rye_kg_ha < 2420 ~ "994-2,420",
    Rye_kg_ha >2420 & Rye_kg_ha < 3449 ~ "2,421-3,449",
    Rye_kg_ha >3449 & Rye_kg_ha < 10612 ~ "3,450-10,162"),
    cover_crop_bin = factor(cover_crop_bin, levels = c("no cover crop", "1-360",
                                                       "361-993","994-2,420",
                                                       "2,421-3,449","3,450-10,162")))



 ################################
#plot with all CC bins

# 1. Perform ANOVA
CC_bin_mod_no_N <- lmer(CornYield_kg_ha ~ cover_crop_bin+ 
                    (1|site) + (1|site:year) + (1|site:year:Rep), data = CC_bins_no_N)
summary(CC_bin_mod_no_N)

# 2. Perform Tukey's HSD test and get compact letter display using emmeans
# Get estimated marginal means (EMMs)
emmeans_output <- emmeans(CC_bin_mod_no_N, ~ cover_crop_bin)
emmeans_output

## pairwise comparisons
contrast(emmeans_output, "pairwise")    # or pairs(EMM)

# Generate compact letter display
cld_emmeans <- cld(emmeans_output,
                   alpha = 0.05,       # Significance level
                   Letters = letters,  # Use lowercase letters for display (or LETTERS for uppercase)
                   adjust = "sidak",
                   sort = TRUE,
                   decreasing= TRUE)     
cld_emmeans

# Convert the CLD output to a data frame for plotting
# Rename the '.group' column to 'label' for clarity in ggplot
signif_labels <- as.data.frame(cld_emmeans) %>%
  rename(label = .group)

# 3. Prepare data for plotting letters
# You need to determine the y-position for your labels.
# A common strategy is to place them slightly above the max observed value for each group,
# or slightly above the third quartile (Q3) of the boxplot.

# Let's calculate the max yield per group to place the labels
max_yield_per_group <- CC_bins_no_N %>%
  group_by(cover_crop_bin) %>%
  summarise(
    max_y = max(CornYield_kg_ha, na.rm = TRUE) # Get maximum y-value for each group
  )

# Join the significance labels with the max y-values
signif_labels <- left_join(signif_labels, max_yield_per_group, by = "cover_crop_bin")

# Adjust the y-position slightly upwards for better visual separation from the boxplot
signif_labels$y_pos <- signif_labels$max_y * 1.001 # Adjust this multiplier as needed

# Print the table with significance letters
print("Summary table with significance letters:")
print(signif_labels)


# 4. Create the plot with significance letters
CC_bin_fig1<-CC_bins_no_N %>%
  drop_na(cover_crop_bin)%>%
  ggplot(aes(x = cover_crop_bin, y = CornYield_kg_ha)) +
  geom_jitter(width = 0.15, shape = 21, color = "black", size = 1.5, alpha = 0.7) +
  # scale_fill_brewer(palette = "Dark2") + # Only use this if you have a 'fill' aesthetic in geom_boxplot
  xlab(expression(paste('cereal rye biomass (kg',~ha^-1,')')))+
  ylab(expression(paste('corn yield (kg',~ha^-1,')')))+
  #ylim(20000)+
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1) # Rotate x-axis labels if they overlap
  )+
  ggtitle("No N treatment") +
  theme(plot.title = element_text(hjust = 0.5)) # Center the title
CC_bin_fig1


library(flextable)
emmeans_output_df<-as_data_frame(emmeans_output)
emmt <- flextable(emmeans_output_df) %>%
  set_caption("Estimates Marginal Means Summary Corn Yield by Cover Crop Bin (No N)") %>%
  autofit() %>%
  colformat_double(digits = 1)#%>% # Format columns #,j = c("cover crop bin","estimated marginal means", "SE", "df"
  bold(i = ~ df > 100000)
emmt
save_as_html(emmt, path = "emm summary no N.html") # Save to HTML


# --- Add geom_pointrange using the converted data frame ---
levels(emmeans_output_df$cover_crop_bin)
emmeans_output_df$emmean

CC_bin_fig1<-CC_bin_fig1 +
  geom_pointrange(data = emmeans_output_df, # Use the converted data frame
                  aes(x = cover_crop_bin,
                      y = emmean,
                      ymin = emmean - SE, # Access SE directly from emmeans_output_df
                      ymax = emmean + SE), # Access SE directly from emmeans_output_df
                  color = "red", # Make the pointrange stand out
                  size = 1.5,      # Adjust size of line
                  fatten = 2)   + # Adjust size of point +
  geom_text(data = signif_labels,
          aes(x = cover_crop_bin, y = 18000, label = label),
          inherit.aes = FALSE, # Set to FALSE because x and y are defined within geom_text data
         # vjust = -0.5, # Adjust vertical justification if needed
          size = 5,
          fontface = "bold")  # Make letters bold for visibility
CC_bin_fig1
# ggsave(here('figs',"fig_1.png"), plot = CC_bin_fig,
#       width = 6, height = 4, dpi=300)



# --- 1. Generate Pairwise Comparisons with Sidak Adjustment ---
# This will give you the adjusted p-values for all pairwise comparisons
# that directly inform the compact letter display.
pairwise_comparisons_sidak <- contrast(emmeans_output, "pairwise", adjust = "sidak")

# Print to console to inspect
print(pairwise_comparisons_sidak)

# --- 2. Convert to a Data Frame for Table Presentation ---
pairwise_df <- as.data.frame(pairwise_comparisons_sidak)

# --- 3. Display as a Formatted Table ---
# If you want to save this as a separate HTML file:
# You can capture the kable output or use a more robust package like flextable or gt.
# Example with flextable (more advanced formatting, good for Word/HTML/PDF reports):
library(flextable) # install.packages("flextable")

ft <- flextable(pairwise_df) %>%
  set_caption("Pairwise Comparisons of Corn Yield by Cover Crop Bin (Sidak Adjustment) No N") %>%
  autofit() %>%
  colformat_double(digits = 2, j = c("estimate", "SE", "df", "t.ratio", "p.value"))%>% # Format columns
  bold(i = ~ p.value < 0.05)
ft
save_as_html(ft, path = "pairwise_sidak_comparisons No N.html") # Save to HTML

tab_model(CC_bin_mod_no_N,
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
          title = "Fixed Effects from Mixed-Effects Model No N",
          file = "CC_bin_summary_No_N.html"
)

# analysis for high N treatment -------------------------------------------


#filter data by quintiles and total N=0
CC_bins_high_N<- df %>%
  drop_na(Rye_kg_ha)%>%
  filter(Total_N_kg_ha=="235.38") %>%
  mutate(cover_crop_bin = case_when(
    Rye_kg_ha == 0 ~ "no cover crop",
    Rye_kg_ha > 0 & Rye_kg_ha < 328 ~ "1-360",
    Rye_kg_ha >360 & Rye_kg_ha < 993 ~ "361-993",
    Rye_kg_ha >993 & Rye_kg_ha < 2420 ~ "994-2,420",
    Rye_kg_ha >2420 & Rye_kg_ha < 3449 ~ "2,421-3,449",
    Rye_kg_ha >3449 & Rye_kg_ha < 10612 ~ "3,450-10,162"),
    cover_crop_bin = factor(cover_crop_bin, levels = c("no cover crop", "1-360",
                                                       "361-993","994-2,420",
                                                       "2,421-3,449","3,450-10,162")))

################################
#plot with all CC bins

# 1. Perform ANOVA
CC_bin_mod_high_N <- lmer(CornYield_kg_ha ~ cover_crop_bin+ 
                     (1|site) + (1|site:year) + (1|site:year:Rep), data = CC_bins_high_N)
summary(CC_bin_mod_high_N)

# 2. Perform Tukey's HSD test and get compact letter display using emmeans
# Get estimated marginal means (EMMs)
emmeans_output2 <- emmeans(CC_bin_mod_high_N, ~ cover_crop_bin)
emmeans_output2

## pairwise comparisons
contrast(emmeans_output2, "pairwise")    # or pairs(EMM)

# Generate compact letter display
cld_emmeans2 <- cld(emmeans_output2,
                   alpha = 0.05,       # Significance level
                   Letters = letters,  # Use lowercase letters for display (or LETTERS for uppercase)
                   adjust = "sidak",
                   sort = TRUE,
                   decreasing= TRUE)     

# Convert the CLD output to a data frame for plotting
# Rename the '.group' column to 'label' for clarity in ggplot
signif_labels2 <- as.data.frame(cld_emmeans2) %>%
  rename(label = .group)

# 3. Prepare data for plotting letters
# You need to determine the y-position for your labels.
# A common strategy is to place them slightly above the max observed value for each group,
# or slightly above the third quartile (Q3) of the boxplot.

# Let's calculate the max yield per group to place the labels
max_yield_per_group2 <- CC_bins_high_N %>%
  group_by(cover_crop_bin) %>%
  summarise(
    max_y = max(CornYield_kg_ha, na.rm = TRUE) # Get maximum y-value for each group
  )

# Join the significance labels with the max y-values
signif_labels2 <- left_join(signif_labels2, max_yield_per_group2, by = "cover_crop_bin")

# Adjust the y-position slightly upwards for better visual separation from the boxplot
signif_labels2$y_pos <- signif_labels2$max_y * 1.001 # Adjust this multiplier as needed

# Print the table with significance letters
print("Summary table with significance letters:")
print(signif_labels2)


# 4. Create the plot with significance letters
CC_bin_fig2<-CC_bins_high_N %>%
  drop_na(cover_crop_bin)%>%
  ggplot(aes(x = cover_crop_bin, y = CornYield_kg_ha)) +
  geom_jitter(width = 0.15, shape = 21, color = "black", size = 1.5, alpha = 0.7) +
  xlab(expression(paste('cereal rye biomass (kg',~ha^-1,')')))+
  ylab(expression(paste('corn yield (kg',~ha^-1,')')))+
  
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1) # Rotate x-axis labels if they overlap
  )+
  ggtitle("High N treatment") +
  theme(plot.title = element_text(hjust = 0.5)) # Center the title

emmeans_output_df2<-as_data_frame(emmeans_output2)


emmt2 <- flextable(emmeans_output_df2) %>%
  set_caption("Estimates Marginal Means Summary Corn Yield by Cover Crop Bin (High N)") %>%
  autofit() %>%
  colformat_double(digits = 1)%>% # Format columns #,j = c("cover crop bin","estimated marginal means", "SE", "df"
  bold(i = ~ df > 100000)
emmt2
save_as_html(emmt2, path = "emm summary high N.html") # Save to HTML


# --- Add geom_pointrange using the converted data frame ---
levels(emmeans_output_df2$cover_crop_bin)
emmeans_output_df2$emmean

CC_bin_fig2<-CC_bin_fig2 +
  geom_pointrange(data = emmeans_output_df2, # Use the converted data frame
                  aes(x = cover_crop_bin,
                      y = emmean,
                      ymin = emmean - SE, # Access SE directly from emmeans_output_df
                      ymax = emmean + SE), # Access SE directly from emmeans_output_df
                  color = "red", # Make the pointrange stand out
                  size = 1.5,      # Adjust size of line
                  fatten = 2)   + # Adjust size of point +
  geom_text(data = signif_labels2,
            aes(x = cover_crop_bin, y = 18000, label = label),
            inherit.aes = FALSE, # Set to FALSE because x and y are defined within geom_text data
            #vjust = -0.8, # Adjust vertical justification if needed
            size = 5,
            fontface = "bold")  # Make letters bold for visibility

#################################
################################
CC_bin_fig2
plot<-CC_bin_fig1 + CC_bin_fig2 +
  plot_annotation(tag_levels = "a") 
  
plot

ggsave(here('figs',"fig_1.png"), plot = plot, 
       width = 8, height = 5, dpi=300)

# --- 1. Generate Pairwise Comparisons with Sidak Adjustment ---
# This will give you the adjusted p-values for all pairwise comparisons
# that directly inform the compact letter display.
pairwise_comparisons_sidak2 <- contrast(emmeans_output2, "pairwise", adjust = "sidak")

# Print to console to inspect
print(pairwise_comparisons_sidak2)

# --- 2. Convert to a Data Frame for Table Presentation ---
pairwise_df2 <- as.data.frame(pairwise_comparisons_sidak2)

# --- 3. Display as a Formatted Table ---

# Example with flextable (more advanced formatting, good for Word/HTML/PDF reports):
library(flextable) # install.packages("flextable")

ft2 <- flextable(pairwise_df2 ) %>%
  set_caption("Pairwise Comparisons of Corn Yield by Cover Crop Bin (Sidak Adjustment) High N Treatment") %>%
  autofit() %>%
  colformat_double(digits = 2, j = c("estimate", "SE", "df", "t.ratio", "p.value"))%>% # Format columns
bold(i = ~ p.value < 0.05)

ft2
save_as_html(ft2, path = "pairwise_sidak_comparisons High N.html") # Save to HTML

# #write out table of model summary
# #library(sjPlot)
tab_model(CC_bin_mod_high_N,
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
          title = "Fixed Effects from Mixed-Effects Model High N",
          file = "CC_bin_summary_High_N.html"
)



# supplemental figure breaking high N treatment by site -------------------

site_plot_biomass_yield<-CC_bins_high_N %>%
  drop_na(cover_crop_bin)%>%
  ggplot(aes(x = cover_crop_bin, y = CornYield_kg_ha)) +
  geom_jitter(width = 0.15, shape = 21, color = "black", size = 1.5, alpha = 0.7) +
  xlab(expression(paste('cereal rye biomass (kg',~ha^-1,')')))+
  ylab(expression(paste('corn yield (kg',~ha^-1,')')))+
  
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1) # Rotate x-axis labels if they overlap
  )+
  ggtitle("High N treatment") +
  theme(plot.title = element_text(hjust = 0.5))+ # Center the title
  facet_grid(~site)

ggsave(here('figs',"figS3.png"), plot = site_plot_biomass_yield, 
       width = 8, height = 4, dpi=300)
