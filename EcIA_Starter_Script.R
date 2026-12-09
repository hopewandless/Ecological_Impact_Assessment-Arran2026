    # Ecological Impact Assessment R Code for Graphs

library(tidyverse) 
library(ggplot2)
ibrary(dplyr)
library(patchwork)

    # The following set of code will NOT work if these 4 libraries are not active

# Import Aquatic Invertebrates Pond Netting CSV File
# Import Birds North Slope Point and Count CSV File
# Import Birds South Slope Point and Count CSV File
# Import Invertebrates North Slope Moth Trap CSV File
# Import Invertebrates South Slope Moth Trap CSV File
# Import Invertebrates North Slope Sweep Netting CSV File
# Import Invertebrates South Slope Sweep Netting CSV File


###########################
## Aquatic Invertebrates ##
###########################

# this code is making a custom vertical bar chart
ggplot(data = Aquatic_Invertebrate_Pond_Netting, aes(x = speciesName, y = individualCount)) +
  geom_col(fill = "skyblue2") +                            # making the bars sky blue
  scale_y_continuous(                                      # ensuring the y axis goes up in increments of 2 up to 10
    limits = c(0, 10),
    breaks = seq(0, 10, by = 2)
  ) +
  labs(                                                     # adding title, x axis and y axis labels
    title = "Aquatic Invertebrates (South Slope Bog)",
    x = "Species Name",
    y = "Individual Count"
  ) +
  theme_classic() +
  theme(
    panel.grid.major.y = element_line(color = "grey85", linewidth = 0.5), 
    axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),                 # tilting the x axis labels so they don't overlap
    plot.title = element_text(hjust = 0.5),                                       # keeping the title in the midde of the graph
    text = element_text(size = 10)
  ) 















##########
## Bats ##
##########

        #################
        ## North Slope ##
        #################

# This is creating a dataframe with all the identified bats on the north                
bat_data_north <- data.frame(
  species = c("Common pipistrelle (Pipistrellus pipistrellus)",
              "Natterer's bat (Myotis nattereri)",
              "Common noctule (Nyctalus noctula)",
              "Leisler's bat (Nyctalus leisleri)",
              "Serotine bat (Eptesicus serotinus)",
              "Western barbastelle (Barbastella barbastellus)",
              "Nathusius' pipistrelle (Pipistrellus nathusii)",
              "Whiskered bat (Myotis mystacinus)",
              "Daubenton's bat (Myotis daubentonii)",
              "Brown long-eared bat (Plecotus auritus)",
              "Grey long-eared bat (Plecotus austriacus)",
              "Bechstein's bat (Myotis bechsteinii)",
              "Soprano pipistrelle (Pipistrellus pygmaeus)",
              "Alcathoe bat (Myotis alcathoe)",
              "Brandt's bat  (Myotis brandtii)"
),
  detections = c(11,7,7,7,5,1,4,5,3,6,7,2,8,4,1) # and adding the number of audiomoth detections to each one
)

# arranging the colours in smooth spectral order
ombre_anchors <- c("palegreen", "mediumaquamarine","lightseagreen", "skyblue", "mediumpurple1", "violet", "plum1")

# generating a smooth gradient matching the exact number of species in the data
num_species <- length(unique(bat_data_north$species))
ombre_palette <- colorRampPalette(ombre_anchors)(num_species)

# plotting with the ombré fill
ggplot(bat_data_north, aes(x = 1, y = detections, fill = reorder(species, -detections))) +
  geom_bar(stat = "identity", width = 1, color = "white") +
  coord_polar("y", start = 0) +
  geom_text(
    aes(x = 1.6, label = detections),
    position = position_stack(vjust = 0.5),
    color = "black",
    size = 4
  ) +
  scale_fill_manual(values = ombre_palette) +
  xlim(0.5, 1.8) +
  theme_void() +
  theme(plot.title = element_text(hjust = 0.5)) +
  labs(
    title = "Bat Species' AudioMoth Detections (North Slope)",
    fill = "Species"
  )

        #################
        ## South Slope ##
        #################

# This is creating a dataframe with all the identified bats on the south
bat_data_south <- data.frame(
  species = c(
    "Serotine bat (Eptesicus serotinus)",
    "Brown long-eared bat (Plecotus auritus)",
    "Natterer's bat (Myotis nattereri)",
    "Nathusius' pipistrelle (Pipistrellus nathusii)",
    "Common pipistrelle (Pipistrellus pipistrellus)",
    "Soprano pipistrelle (Pipistrellus pygmaeus)",
    "Grey long-eared bat (Plecotus austriacus)",
    "Leisler's bat (Nyctalus leisleri)"
  ),
  detections = c(5, 2, 4, 4, 6, 5, 2, 6) # and adding the number of audiomoth detections to each one
)

# arranging the colours in smooth spectral order
ombre_anchors_south <- c("palegreen", "mediumaquamarine", "skyblue", "mediumpurple1", "violet", "plum1")

# this is counting how many unique bat species are in the dataset and generating a custom color gradient with that exact number of shades for plotting.
num_species_south <- length(unique(bat_data_south$species))
ombre_palette_south <- colorRampPalette(ombre_anchors_south)(num_species_south)

# plotting with the ombré fill
ggplot(bat_data_south, aes(x = 1, y = detections, fill = reorder(species, -detections))) +
  geom_bar(stat = "identity", width = 1, color = "white") +
  coord_polar("y", start = 0) +
  geom_text(
    aes(x = 1.6, label = detections),
    position = position_stack(vjust = 0.5),
    color = "black",
    size = 4
  ) +
  scale_fill_manual(values = ombre_palette_south) +
  xlim(0.5, 1.8) +
  theme_void() +
  theme(plot.title = element_text(hjust = 0.5)) +
  labs(
    title = "Bat Species' AudioMoth Detections (South Slope)",
    fill = "Species"
  )













############################
## Birds - Audiomoth Data ##
############################

        #################
        ## North Slope ##
        #################

# This is creating a dataframe with all the identified birds on the north slope on day one of sampling   
bird_north_day1 <- data.frame(
  species = c("Eurasian collared dove (Streptopelia decaocto)",
              "Eurasian blue tit (Cyanistes caeruleus)",
              "European robin (Erithacus rubecula)",
              "Eurasian chaffinch (Fringilla coelebs)",
              "Great tit (Parus major)",
              "Coal tit (Periparus ater)",
              "Common chiffchaff (Phylloscopus collybita)",
              "Dunnock (Prunella modularis)",
              "Eurasian siskin (Spinus spinus)",
              "Eurasian wren (Troglodytes troglodytes)",
              "Redwing (Turdus illiacus)",
              "Song thrush (Turdus philomelos)",
              "Long-tailed tit (Aegithalos caudatus)",
              "Common kingfisher (Alcedo atthis)",
              "European goldfinch (Carduelis carduelis)",
              "Western jackdaw (Corvus monedula)",
              "Yellow-browed warbler (Phylloscopus inornatus)",
              "Red-billed chough (Pyrrhocorax pyrrhocorax)",
              "European Stonechat (Saxicola rubicola)"
),
detections = c(1,1,3,2,2,2,2,4,1,2,1,1,1,1,1,2,1,1,1)  # and adding the number of audiomoth detections to each one
)

# This is creating a dataframe with all the identified birds on the north slope on day two of sampling   
bird_north_day2 <- data.frame(
  species = c(
    "Eurasian collared dove (Streptopelia decaocto)",
    "Eurasian blue tit (Cyanistes caeruleus)",
    "European robin (Erithacus rubecula)",
    "Eurasian chaffinch (Fringilla coelebs)",
    "Great tit (Parus major)",
    "Coal tit (Periparus ater)",
    "Dunnock (Prunella modularis)",
    "Eurasian siskin (Spinus spinus)",
    "Eurasian wren (Troglodytes troglodytes)",
    "Redwing (Turdus illiacus)",
    "Song thrush (Turdus philomelos)",
    "Long-tailed tit (Aegithalos caudatus)",
    "Common kingfisher (Alcedo atthis)",
    "European goldfinch (Carduelis carduelis)",
    "Western jackdaw (Corvus monedula)",
    "Eurasian treecreeper (Certhia familiaris)",
    "White wagtail (Motacilla alba)",
    "Grey wagtail (Motacilla cinerea)",
    "Common blackbird (Turdus merula)",
    "Goldcrest (Regulus regulus)", 
    "Carrion crow (Corvus corone)"
),
  detections = c(1,2,5,1,1,1,4,2,5,1,2,2,1,1,2,1,1,1,1,2,1) # and adding the number of audiomoth detections to each one
)

# This is creating a dataframe with all the identified birds on the north slope on day three of sampling   
bird_north_day3 <- data.frame(
  species = c("Eurasian blue tit (Cyanistes caeruleus)",
              "European robin (Erithacus rubecula)",
              "Eurasian chaffinch (Fringilla coelebs)",
              "Coal tit (Periparus ater)",
              "Dunnock (Prunella modularis)",
              "Eurasian siskin (Spinus spinus)",
              "Eurasian wren (Troglodytes troglodytes)",
              "Song thrush (Turdus philomelos)",
              "Long-tailed tit (Aegithalos caudatus)",
              "Western jackdaw (Corvus monedula)",
              "European Stonechat (Saxicola rubicola)",
              "Eurasian treecreeper (Certhia familiaris)",
              "Grey wagtail (Motacilla cinerea)",
              "Common blackbird (Turdus merula)",
              "Goldcrest (Regulus regulus)",
              "Carrion crow (Corvus corone)",
              "Hooded crow (Corvus cornix)",
              "Rook (Corvus frugilegus)",
              "Eurasian blackcap (Sylvia atricapilla)"
),
  detections = c(1,2,2,1,2,2,2,1,1,2,1,1,2,1,2,2,1,1,1) # and adding the number of audiomoth detections to each one
)


            ######################################
            ## Vertical Histogram - North Slope ##
            ######################################

# this is combing the 3 previous datasets to create 1, whilst remembering the order
all_days <- bind_rows(
  bird_north_day1 %>% mutate(day = "Day 1 (14th)"),
  bird_north_day2 %>% mutate(day = "Day 2 (15th)"),
  bird_north_day3 %>% mutate(day = "Day 3 (16th)")
)

# put them in chronological order
all_days$day <- factor(
  all_days$day,
  levels = c("Day 1 (14th)", "Day 2 (15th)", "Day 3 (16th)")
)

# Made The Order Alphabetical
all_days$species <- factor(
  as.character(all_days$species),
  levels = rev(sort(unique(as.character(all_days$species))))
)

# Final Plot
ggplot(all_days, aes(x = detections, y = species, fill = day)) +
  geom_col(show.legend = FALSE) +
  geom_text(
    aes(label = detections),
    hjust = -0.3,
    size = 3
  ) +
  scale_fill_manual(values = c(       # manually adding in the colours for each day
    "Day 1 (14th)" = "lightgreen",
    "Day 2 (15th)" = "skyblue",
    "Day 3 (16th)" = "mediumpurple1"
  )) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15)), breaks = 0:6) +
  facet_wrap(~day) +
  labs(
    x = "No. of Audiomoth Detections",
    y = "Bird Species"
  ) +
  theme_minimal() +
  theme(
    panel.grid.major.y = element_blank(),
    strip.text = element_text(face = "bold", size = 11)
  )


        #################
        ## South Slope ##
        #################
# This is creating a dataframe with all the identified birds on the south slope on day one of sampling   
bird_south_day1 <- data.frame(
  species = c(
    "Eurasian collared dove (Streptopelia decaocto)",
              "Carrion crow (Corvus corone)",
              "Rook (Corvus frugilegus)",
              "Eurasian blue tit (Cyanistes caeruleus)",
              "European robin (Erithacus rubecula)",
              "Eurasian chaffinch (Fringilla coelebs)",
              "Barn swallow (Hirundo rustica)",
              "Great tit (Parus major)",
              "Dunnock (Prunella modularis)",
              "European Stonechat (Saxicola rubicola)",
              "Eurasian siskin (Spinus spinus)",
              "Eurasian wren (Troglodytes troglodytes)",
              "Western jackdaw (Corvus monedula)",
              "Coal tit (Periparus ater)",
              "Common chiffchaff (Phylloscopus collybita)",
              "Redwing (Turdus illiacus)",
              "Song thrush (Turdus philomelos)",
              "Eurasian treecreeper (Certhia familiaris)",
              "Goldcrest (Regulus regulus)",
              "Long-tailed tit (Aegithalos caudatus)",
              "Meadow pipit (Anthus pratensis)",
              "European goldfinch (Carduelis carduelis)",
              "Common reed bunting (Emberiza schoeniclus)",
              "Common kingfisher (Alcedo atthis)",
              "Yellow-browed warbler (Phylloscopus inornatus)",
              "Red-billed chough (Pyrrhocorax pyrrhocorax)",
              "European greenfinch (Chloris chloris)"
),
  detections = c(1,1,1,3,6,4,1,4,6,2,2,7,3,2,4,2,1,1,2,3,1,2,1,1,1,1,1) # and adding the number of audiomoth detections to each one
)

# This is creating a dataframe with all the identified birds on the south slope on day two of sampling   
bird_south_day2 <- data.frame(
  species = c("Carrion crow (Corvus corone)",
              "Eurasian blue tit (Cyanistes caeruleus)",
              "European robin (Erithacus rubecula)",
              "Eurasian chaffinch (Fringilla coelebs)",
              "Great tit (Parus major)",
              "Dunnock (Prunella modularis)",
              "Eurasian siskin (Spinus spinus)",
              "Eurasian wren (Troglodytes troglodytes)",
              "Eurasian treecreeper (Certhia familiaris)",
              "Goldcrest (Regulus regulus)",
              "Long-tailed tit (Aegithalos caudatus)",
              "Meadow pipit (Anthus pratensis)",
              "Yellow-browed warbler (Phylloscopus inornatus)",
              "Common raven (Corvus corax)",
              "Common linnet (Linaria cannabina)"
),
detections = c(1,1,2,2,1,2,2,2,1,2,2,2,2,1,1) # and adding the number of audiomoth detections to each one
)


# This is creating a dataframe with all the identified birds on the south slope on day three of sampling   
bird_south_day3 <- data.frame(
  species = c("Carrion crow (Corvus corone)",
              "Eurasian blue tit (Cyanistes caeruleus)",
              "European robin (Erithacus rubecula)",
              "Eurasian wren (Troglodytes troglodytes)",
              "Long-tailed tit (Aegithalos caudatus)",
              "Grey wagtail (Motacilla cinerea)"
),
detections = c(1,1,1,1,1,1) # and adding the number of audiomoth detections to each one
)

            ######################################
            ## Vertical Histogram - South SLope ##
            ######################################

# this is combing the 3 previous datasets to create 1, whilst remembering the order
all_days <- bind_rows(
  bird_south_day1 %>% mutate(day = "Day 1 (14th)"),
  bird_south_day2 %>% mutate(day = "Day 2 (15th)"),
  bird_south_day3 %>% mutate(day = "Day 3 (16th)")
)

# putting them in chronological order
all_days$day <- factor(
  all_days$day,
  levels = c("Day 1 (14th)", "Day 2 (15th)", "Day 3 (16th)")
)

# making The order alphabetical
all_days$species <- factor(
  as.character(all_days$species),
  levels = rev(sort(unique(as.character(all_days$species))))
)

# Final Plot
ggplot(all_days, aes(x = detections, y = species, fill = day)) +
  geom_col(show.legend = FALSE) +
  geom_text(
    aes(label = detections),
    hjust = -0.3,
    size = 3
  ) +
  scale_fill_manual(values = c(
    "Day 1 (14th)" = "lightgreen",                        # manually adding in the colours for each day
    "Day 2 (15th)" = "skyblue",
    "Day 3 (16th)" = "mediumpurple1"
  )) +
  scale_x_continuous(
    expand = expansion(mult = c(0, 0.15)), 
    breaks = seq(0, max(all_days$detections), by = 1)
  ) +
  facet_wrap(~day) +
  labs(
    x = "No. of Audiomoth Detections",
    y = "Bird Species"
  ) +
  theme_minimal() +
  theme(
    panel.grid.major.y = element_blank(),
    strip.text = element_text(face = "bold", size = 11)
  )
















##################################
## Birds - Point and Count Data ##
##################################

        #################
        ## North Slope ##
        #################

# making a bar chart for the north slope
ggplot(Birds_North_Slope_Point_and_Count, aes(x = scientificName, y = individualCount, fill = as.numeric(factor(scientificName)))) +
  geom_col() +
  scale_fill_gradientn(
    colours = c("palegreen", "skyblue", "mediumpurple1"),
    guide = "none"
  ) +
  scale_y_continuous(
    limits = c(0, 55),
    breaks = seq(0, 50, by = 10)
  ) +
  labs(
    title = "Point and Count Bird Survey (North Slope)",
    x = "Species",
    y = "No. of Individuals Recorded"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank()
  )

        #################
        ## South Slope ##
        #################

# making a bar chart for the south slope 
ggplot(Birds_South_Slope_Point_and_Count, aes(x = scientificName, y = individualCount, fill = as.numeric(factor(scientificName)))) +
  geom_col() +
  scale_fill_gradientn(
    colours = c("palegreen", "skyblue", "mediumpurple1"),
    guide = "none"
  ) +
  scale_y_continuous(
    limits = c(0, 10),
    breaks = seq(0, 10, by = 2)
  ) +
  labs(
    title = "Point and Count Bird Survey (South Slope)",
    x = "Species",
    y = "No. of Individuals Recorded"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank()
  )


















###################################
## Invertebrates - Moth Trapping ##
###################################

        #################
        ## North Slope ##
        #################

# making a pie chart for audiomoth detections of bats on north slope
northplot<-ggplot(Invertebrates_North_Slope_Moth_Trap, aes(x = speciesName, y = organismQuantity)) +
  geom_col(fill = "lightseagreen") +
  scale_y_continuous(limits = c(0, 14), breaks = seq(0, 14, by = 2)) +
  labs(
    title = "Moth Species (North Slope)",
    x = "Species",
    y = "Frequency"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1),
    plot.title = element_text(hjust = 0.5)
  )

        #################
        ## South Slope ##
        #################

# making a pie chart for audiomoth detections of bats on south slope
southplot<-ggplot(Invertebrates_South_Slope_Moth_Trap, aes(x = speciesName, y = organismQuantity)) +
  geom_col(fill = "lightseagreen") +
  scale_y_continuous(limits = c(0, 14), breaks = seq(0, 14, by = 2)) +
  labs(
    title = "Moth Species (South Slope)",
    x = "Species",
    y = "Frequency"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1),
    plot.title = element_text(hjust = 0.5)
  )


wrap_plots(northplot, southplot, nrow = 1) # puts the two graphs on the same page next to each other


















###################################
## Invertebrates - Sweep Netting ##
###################################

            #################
            ## North slope ##
            #################
            

# Summarises counts so each species/habitat combination has only 1 number
summary_invert_north <- Invertebrates_North_Slope_Sweep_Netting %>%
  group_by(scientificName, habitatType) %>%
  summarise(total_count = sum(organismQuantity, na.rm = TRUE), .groups = "drop") %>%
  filter(total_count > 0)

# plots horizontal stacked bars with your custom color palette
ggplot(summary_invert_north, aes(x = total_count, y = scientificName, fill = habitatType)) +
  geom_col(position = "stack") +
  geom_text(aes(label = total_count),
            position = position_stack(vjust = 0.5),
            size = 3,
            color = "black",
            fontface = "bold") +
  scale_fill_manual(values = c("plum1", "mediumpurple1", "skyblue", "mediumaquamarine", "palegreen")) +
  scale_x_continuous(limits = c(0, 140), breaks = seq(0, 140, by = 20)) + # Sets axis up to 150 in steps of 20
  labs(title = "Invertebrate Species Abundance by Habitat (North Slope) ",
       x = "Total Frequency",
       y = "Species",
       fill = "Habitat Type") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        axis.text.y = element_text(face = "italic"))


            #################
            ## South slope ##
            #################

# Summarises counts so each species/habitat combination has only 1 number
summary_invert_south <- Invertebrates_South_Slope_Sweep_Netting %>%
  group_by(scientificName, habitatType) %>%
  summarise(total_count = sum(organismQuantity, na.rm = TRUE), .groups = "drop") %>%
  filter(total_count > 0)

# plots horizontal stacked bars with your custom color palette
ggplot(summary_invert_south, aes(x = total_count, y = scientificName, fill = habitatType)) +
  geom_col(position = "stack") +
  geom_text(aes(label = total_count),
            position = position_stack(vjust = 0.5),
            size = 3,
            color = "black",
            fontface = "bold") +
  scale_fill_manual(values = c("plum1", "mediumpurple1", "skyblue", "mediumaquamarine", "palegreen")) +
  scale_x_continuous(limits = c(0, 140), breaks = seq(0, 140, by = 20)) + # Sets axis up to 150 in steps of 20
  labs(title = "Invertebrate Species Abundance by Habitat (South Slope) ",
       x = "Total Frequency",
       y = "Species",
       fill = "Habitat Type") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        axis.text.y = element_text(face = "italic"))


# All code was created using "R All-In_One for Dummies", The R Graph Gallery, Resources from The University of Edinburgh and Google AI. 
