    # Ecological Impact Assessment

library(tidyverse) 
library(ggplot2)

    # The following set of code will NOT work 
          
#####################################
## The Bog - Aquatic Invertebrates ##
#####################################

# Import "

ggplot(data = Bog_Aquatic_Invertebrates, aes(x = speciesName, y = individualCount)) +
  geom_col(fill = "skyblue2") +
  scale_y_continuous(
    limits = c(0, 10),
    breaks = seq(0, 10, by = 2)
  ) +
  labs(
    title = "Aquatic Invertebrates (South Slope Bog)",
    x = "Species Name",
    y = "Individual Count"
  ) +
  theme_classic() +
  theme(
    panel.grid.major.y = element_line(color = "grey85", linewidth = 0.5), 
    axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
    plot.title = element_text(hjust = 0.5),
    text = element_text(size = 10)
  ) 

# All code was created using "R All-In_One for Dummies", The R Graph Gallery, Resources from The University of Edinburgh and Google AI. 
