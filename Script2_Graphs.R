#GRAPHS


#This rscript included how the graphs/ figures were coded


#recap of ideas for graphs 

#PHASE1
#1: Habitat class veg group (both hillsides) -> boxplot 
#2: Species per sdampling event -> boxplot 
#3:  Veg: plant species top per sampling event (both hillsides) -> barplot
#4: NOOO NOT WOKRING BC NONE ON NORTH veg -> rhododendron boxplot hillsides NOPE bc no rhodo on north side!

#BES
#4:insect
#5:insect
#6: bird bat Birds and bats -> birds species per event (boxplot) for point counts
#7 Birds audiomoth -> species per recording AUDIOMOTHS
#8 Graph_8 Bats detection of bats, barchart + histogram comparing both hillsides 
#9 mammals  -> bars with specie son x axis, showing hillside

#10 : do we target notes for pphase 1? in what form of graph? 



#before anything:

library(tidyverse)
library(ggplot2)
library(dplyr)
library(tidyr)

#we want some colours for the north and south like QGIS so:
cols <- c(North = "#0072B2", South = "#E69F00")

#Phase 1 --------

#Graph 1 - Habitat classes per hillside -----

#boxlopt of both hillsides showing ht eproporiton of each habitat that was surveyed 
str(R_Veg_South_Occ)
summary(R_Veg_South_Occ)

summary(R_Veg_North_Occ)
#can see which columns we are interested in 

#a -> trying to fix the data mistakes 
#we need: habitat, richness. top species and rhododendron
#the columns of interest: "hillside", "eventID", "Habitat.type", "Phase.1.Habitat.Code..JNCC.", "scientificName"
#easier if i create south and north bc we already have separate files for them but names are long
south <- read.csv("R_Veg_South_Occ.csv")
north <- read.csv("R_Veg_North_Occ.csv")
south$hillside <- "South"
north$hillside <- "North"

#now, lets keep the columns we need only:
keep  <- c("hillside", "eventID", "Habitat.type", "Phase.1.Habitat.Code..JNCC.", "scientificName")
veg   <- rbind(south[, keep], north[, keep])
names(veg) <- c("hillside", "eventID", "habitat", "code", "species")

#we dont want the stray species!
#find a way to remove blank cells!!
#google suggested this command : trimwms
#= Removes leading and/or trailing whitespace from character strings.

veg$species <- trimws(veg$species)  
?trimwms #uhh nothing shows up but i think it worked? 
#and now to remove the Bog type of the type...
#tolower() turns upper case into lower case!!
veg$habitat <- tolower(trimws(veg$habitat)) #bc before it was"Wet Mod Bog" vs "wet mod bog"
veg$class   <- substr(trimws(veg$code), 1, 1)   # first letter = class A-E

# There are some typos too...
sort(unique(veg$species))
veg$species[grepl("rhodod", veg$species, ignore.case = TRUE)] <- "Rhododendron ponticum"



#onto the actual graph: 

locations <- distinct(veg, hillside, eventID, class) #trying to add only one row at each location sampling site!    

#see geom slides!!
#can use same colours as in QGIS for habitats yay!!
ggplot(locations, aes(x = hillside, fill = class)) + #we want the 
  geom_bar(position = "fill", colour = "black") +
  scale_fill_manual(values = c(A = "#009E73", B = "#F0E442", C = "#D55E00", #kept forgetting the right letters(dont use the speicific ones instead?)
                               D = "#CC79A7", E = "#332288")) +
  labs(x = "Hillside", y = "Proportion of each Habitats surveyed by hillside", fill = "Habitat class") +
  theme_bw()

ggsave("fig_habitat.png", width = 12, height = 10, units = "cm")

#it finally works...




#Graph 2: Plant species per recording location -------

#we want: hillside again (south and north); teh event IDs; and then the specific number of species!
#use boxplot to shoiw this? similar to graph 1 
#had to check where to use group_by() + summarise()



plant_species <- veg %>% group_by(hillside, eventID) %>% summarise(species = n_distinct(species)) #remember  %>% 
#"takes the output of the expression on its left and passes it as the first argument to the function on its right."
#try simple first: 
boxplot(species ~ hillside, data = plant_species) #ok works but ugly 
#try with ggplot to make it nice 

ggplot(plant_species, aes(x = hillside, y = species, colour = hillside)) +
  geom_boxplot() +
  geom_jitter(width = 0.3, alpha = 0.3) +
  scale_colour_manual(values = cols) +
  labs(x = "Hillside", y = "Plant species per sampling event") +
  theme_bw() + theme(legend.position = "none") #IT WORKED!!

ggsave("fig_richness.png", width = 12, height = 10, units = "cm")


#Graph 3: which plants are found most - most frequent species  -------

# Most frequent plant species per hillside
#so we want: hillside, species again. (using event_IDs) again
#use like in graph 3 (group_by and summaries)
#use barplot again, reuse code 

#didnt work so had to use -> slice_max (from google) -> ((see notes in one note about it))
?slice_max #it subsets rows using their positions
#basically errors in data -> looked up how to fix it, they needed subsetting (with_ties)
most_species <- veg %>% group_by(hillside, species) %>% summarise(n = n_distinct(eventID)) %>%
  group_by(hillside) %>% slice_max(n, n = 8, with_ties = FALSE)
#never mind deleted it bc didnt work!!


#will do top 6 species instead with same colour coding
#it will be for sampling event locations overall
#use decreasing()


top6 <- names(sort(table(veg$species), decreasing = TRUE))[1:6]
veg_top <- subset(veg, species %in% top6)

# one row per species per location, so each location is counted once
veg_top <- distinct(veg_top, hillside, eventID, species)

ggplot(veg_top, aes(x = hillside, fill = species)) +
  geom_bar(position = "dodge", colour = "black") +
  labs(x = "Hillside", y = "Number of sampling event locations", fill = "Plant species") +
  theme_bw()
#red column is all species with no names normally 
ggsave("fig_top_species.png", width = 14, height = 10, units = "cm")



#Graph 4: rhododendron CANCELLED -------

str()

#abandon -> there is no rhododendron on the North hillside!!!!


#BES ---------

#Graph 4: Invertebrates 1 ----------

#we want to show: num,ber of individuals at each site? and also the species composition!
#can do a boxplot? seperate -> one boxplot then barplot for specific composition
#
summary(R_Insects_2)

#data needs fixing first: 

insect1 <- read.csv("R_Insects_2.csv") #using the associated outcomes

insect1 <- fill(insect1, eventID, .direction = "down")           # filling the blank eventIDs
insect1$hillside <- ifelse(substr(insect1$eventID, 1, 2) == "NS", "North", "South") #ifelse -> modyfiying row -> checking each element
insect1$n <- as.numeric(insect1$organismQuantity) #needs to be considered numerical data 

#there are typos in the names 
sort(unique(insect1$scientificName)) #typos
insect1$tick <- grepl("Ixodes", insect1$scientificName)# Ixodes typos need to be fixed



#graph: 

#pts for points 
pts <- insect1 %>% filter(!tick) %>% group_by(hillside, eventID) %>% summarise(total = sum(n, na.rm = TRUE))


ggplot(pts, aes(x = hillside, y = total, colour = hillside)) +
  geom_boxplot() +
  geom_jitter(width = 0.5, alpha = 0.5) + 
  scale_colour_manual(values = cols) +
  labs(x = "Hillside", y = "Individuals per sampling point (ticks excluded)") +
  theme_bw() + theme(legend.position = "none")

#it looks very strange because of outliers
#SHould either remove them? 
#looking at the dataset:
#or could modify y scale ???
#had to google this: use "outlier, shape =NA

#recreate the full version so it can  be reused 
p_full <- ggplot(pts, aes(x = hillside, y = total, colour = hillside)) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.3, alpha = 0.3) +
  scale_colour_manual(values = cols) +
  labs(x = "Hillside", y = "Individuals per sampling event", title = "A. Graph with all data points") +
  theme_bw() + theme(legend.position = "none")

#use the previous now for the zoomed in one 
upper <- quantile(pts$total, 0.9)          # shows 90% of the points; change 0.9
p_zoom <- p_full +
  coord_cartesian(ylim = c(0, upper)) +
  labs(title = "Zoomed in, missing high data points")

p_full
p_zoom




#Graph 5 Invertebrates 2 -------

#
#now for the barplot mentioned above:
#Will be removing ixodida ? to remove ixodida: filter!tick 

points2 <- insect1 %>% filter(!tick) %>% group_by(hillside, eventID) %>% summarise(total = sum(n, na.rm = TRUE))

ggplot(points2, aes(x = hillside, y = total, colour = hillside)) +
  geom_boxplot() +
  geom_jitter(width = 0.3, alpha = 0.3) +
  scale_colour_manual(values = cols) +
  labs(x = "Hillside", y = "Individuals per sampling event (ticks excluded)") +
  theme_bw() + theme(legend.position = "none")

#version with ticks: 
points3 <- insect1 %>% group_by(hillside, eventID) %>% summarise(total = sum(n, na.rm = TRUE))

ggplot(points3, aes(x = hillside, y = total, colour = hillside)) +
  geom_boxplot() +
  geom_jitter(width = 0.3, alpha = 0.3) +
  scale_colour_manual(values = cols) +
  labs(x = "Hillside", y = "Individuals per sampling event (ticks included)") +
  theme_bw() + theme(legend.position = "none")

#need to do a zoomed version again!: because can't really see anything!

#without ticks
pts_no <- insect1 %>% filter(!tick) %>% group_by(hillside, eventID) %>% summarise(total = sum(n, na.rm = TRUE))

p_no <- ggplot(pts_no, aes(x = hillside, y = total, colour = hillside)) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.3, alpha = 0.3) +
  scale_colour_manual(values = cols) +
  labs(x = "Hillside", y = "Individuals per sampling event (ticks excluded)") +
  theme_bw() + theme(legend.position = "none")

upper_no <- quantile(pts_no$total, 0.9)        # change 0.9, or type a number
p_no_zoom <- p_no + coord_cartesian(ylim = c(0, upper_no))

p_no_zoom 

#with ticks 
pts_all <- insect1 %>% group_by(hillside, eventID) %>% summarise(total = sum(n, na.rm = TRUE))

p_all <- ggplot(pts_all, aes(x = hillside, y = total, colour = hillside)) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.3, alpha = 0.3) +
  scale_colour_manual(values = cols) +
  labs(x = "Hillside", y = "Individuals per sampling event (ticks included)") +
  theme_bw() + theme(legend.position = "none")

upper_all <- quantile(pts_all$total, 0.9)
p_all_zoom <- p_all + coord_cartesian(ylim = c(0, upper_all))

p_all_zoom


#Graph 6: Birds and bats -> birds species per event POINT COUNTS----------


#fixing the data:

bb <- read.csv("R_birds_bats2.csv")
bb$hillside <- ifelse(substr(bb$eventID, 1, 2) == "NS", "North",
                      ifelse(substr(bb$eventID, 1, 2) == "SS", "South", NA))

# point counts have no hillside in the ID!!
unique(bb$eventID[is.na(bb$hillside)])
pc <- data.frame(eventID  = c("BBS-PC-149-1", "BBS-PC-149-2"),    # add all the IDs printed above
                 hillside = c("North", "North"))                   # and their hillside
bb$hillside[is.na(bb$hillside)] <- pc$hillside[match(bb$eventID[is.na(bb$hillside)], pc$eventID)]

bb <- subset(bb, occurrenceStatus == 1 & !is.na(hillside))
bb$scientificName <- trimws(bb$scientificName)

#ACTUAL graph: bird species per sampling event (with a boxplot) for point counts!




bb$method <- ifelse(grepl("-PC-", bb$eventID), "Point count", "AudioMoth")
table(bb$method, bb$hillside)       

pc_birds <- bb %>% filter(class == "Aves", method == "Point count") %>%
  group_by(hillside, eventID) %>% summarise(species = n_distinct(scientificName))

ggplot(pc_birds, aes(x = hillside, y = species, colour = hillside)) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.3, alpha = 0.5) +
  scale_colour_manual(values = cols) +
  labs(x = "Hillside", y = "Bird species per 10-minute point count") +
  theme_bw() + theme(legend.position = "none")

#problem pojknt counts only on the soiuth side? 



#OTHER IDEA
#version with birds per hillside (point counts)
pc <- bb %>% filter(class == "Aves", method == "Point count")
pc$individualCount <- as.numeric(pc$individualCount)
# the 8 species with the most individuals overall
top8 <- names(sort(tapply(pc$individualCount, pc$scientificName, sum), decreasing = TRUE))[1:8]
pc$species_grp <- ifelse(pc$scientificName %in% top8, pc$scientificName, "Other")

ggplot(pc, aes(x = hillside, weight = individualCount, fill = species_grp)) +
  geom_bar(position = "fill", colour = "black") +       # proportions; use "stack" for raw counts
  scale_fill_brewer(palette = "Paired") +
  labs(x = "Hillside", y = "Proportion of individuals", fill = "Species") +
  theme_bw()




#Graph 7 ---- Birds audiomoths --------------

am_birds <- bb %>% filter(class == "Aves", method == "AudioMoth") %>%
  group_by(hillside, eventID) %>% summarise(species = n_distinct(scientificName))

ggplot(am_birds, aes(x = hillside, y = species, colour = hillside)) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.3, alpha = 0.5) +
  scale_colour_manual(values = cols) +
  labs(x = "Hillside", y = "Bird species per AudioMoth recording event") +
  theme_bw() + theme(legend.position = "none")

#OR
am <- bb %>% filter(class == "Aves", method == "AudioMoth") %>%
  distinct(hillside, eventID, scientificName)

top8am <- names(sort(table(am$scientificName), decreasing = TRUE))[1:8]
am$species_grp <- ifelse(am$scientificName %in% top8am, am$scientificName, "Other")

ggplot(am, aes(x = hillside, fill = species_grp)) +
  geom_bar(position = "fill", colour = "black") +
  scale_fill_brewer(palette = "Paired") +
  labs(x = "Hillside", y = "Proportion of birds detections per hillside", fill = "Bird Species") +
  theme_bw()


#Graph_8 Bats -------

#first barchart
bats <- bb %>% filter(class == "Mammalia", method == "AudioMoth")
bats$genus <- sub(" .*", "", bats$scientificName)
bats <- distinct(bats, hillside, eventID, genus)

ggplot(bats, aes(x = genus, fill = hillside)) +
  geom_bar(position = "dodge", colour = "black") +
  scale_fill_manual(values = cols) +
  labs(x = "Genus", y = "Recording events with detection of a bat", fill = "Hillside") +
  theme_bw()

#OTHER 

ggplot(bats, aes(x = hillside, fill = genus)) +
  geom_bar(position = "stack", colour = "black") +
  scale_fill_brewer(palette = "Set2") +
  labs(x = "Hillside", y = "Recording events with detection of a bat", fill = "Genus") +
  theme_bw()


#WAIT above i didnt not account for typos!!!
#here:
bats <- bb %>% filter(class == "Mammalia", method == "AudioMoth")
bats$genus <- sub(" .*", "", bats$scientificName)

sort(unique(bats$genus))                                     

bats$genus[grepl("^pip", bats$genus, ignore.case = TRUE)] <- "Pipistrellus"
bats$genus[grepl("^ple", bats$genus, ignore.case = TRUE)] <- "Plecotus"

sort(unique(bats$genus))                                       

bats <- distinct(bats, hillside, eventID, genus)

ggplot(bats, aes(x = genus, fill = hillside)) +
  geom_bar(position = "dodge", colour = "black") +
  scale_fill_manual(values = cols) +
  labs(x = "Genus", y = "Recording events with a detection", fill = "Hillside") +
  theme_bw()

#ORRRRR
ggplot(bats, aes(x = hillside, fill = genus)) +
  geom_bar(position = "stack", colour = "black") +
  scale_fill_brewer(palette = "Set2") +
  labs(x = "Hillside", y = "Recording events with a detection (presence)", fill = "Genus") +
  theme_bw()


#mmm so so many typos..
#Lets try to fix this: 


bats <- bb %>% filter(class == "Mammalia", method == "AudioMoth")
# Now: split the name into genus and species
bats$genus   <- word(bats$scientificName, 1)
bats$species <- word(bats$scientificName, 2)
# need ot fix genus spellings
bats$genus[grepl("^pip", bats$genus, ignore.case = TRUE)] <- "Pipistrellus"
bats$genus[grepl("^ple", bats$genus, ignore.case = TRUE)] <- "Plecotus"
# look at the species names for each genus, and fix any typos 
bats %>% count(genus, species)

#for typos of species name 
bats$species[grepl("^pyg", bats$species, ignore.case = TRUE)] <- "pygmaeus"
bats$species[grepl("^pipi", bats$species, ignore.case = TRUE)] <- "pipistrellus"

#i want both gernus and species to appear not jsut the genus
#(that is what has caused some problems in the graph too)
#lets try with the command paste (see in onenot the command description)

bats$taxon <- paste(bats$genus, tolower(bats$species))      # for ecxample "Pipistrellus pygmaeus"

bats <- distinct(bats, hillside, eventID, taxon)

ggplot(bats, aes(x = hillside, fill = taxon)) +
  geom_bar(position = "stack", colour = "black") +
  scale_fill_brewer(palette = "Set2") +
  labs(x = "Hillside", y = "Recording events with a detection", fill = "Species") +
  theme_bw() +
  theme(legend.text = element_text(face = "italic"))
#not enoiugh colours 




#OPTION 2 USE THIS ONE!!!!!
ggplot(bats, aes(y = taxon, fill = hillside)) +
  geom_bar(position = "dodge", colour = "black") +
  scale_fill_manual(values = cols) +
  labs(x = "Recording events with a detection", y = "Species", fill = "Hillside") +
  theme_bw() +
  theme(axis.text.y = element_text(face = "italic"))
#there is still osme typos!!!
  


#one last try: 
bats <- bb %>% filter(class == "Mammalia", method == "AudioMoth")

bats$genus   <- word(bats$scientificName, 1)
bats$species <- word(bats$scientificName, 2)

# genus fixes
bats$genus[grepl("^pip", bats$genus, ignore.case = TRUE)] <- "Pipistrellus"
bats$genus[grepl("^ple", bats$genus, ignore.case = TRUE)] <- "Plecotus"

# species fix: natterei -> nattereri
bats$species[grepl("^natter", bats$species, ignore.case = TRUE)] <- "nattereri"

bats$taxon <- paste(bats$genus, tolower(bats$species))
bats <- distinct(bats, hillside, eventID, taxon)

ggplot(bats, aes(y = taxon, fill = hillside)) +
  geom_bar(position = "dodge", colour = "black") +
  scale_fill_manual(values = cols) +
  labs(x = "Recording events with a detection", y = "Species", fill = "Hillside") +
  theme_bw() +
  theme(axis.text.y = element_text(face = "italic"))
ggsave("fig_bats.png", width = 16, height = 12, units = "cm")

#SUCCESSSSS!!!


#Graph 9 - mammals (barplot) -------
summary(R_Mammals_2)
str(R_Mammals_2) #so data is weird 

mam <- read.csv("R_Mammals_2.csv")
mam$hillside <- ifelse(substr(mam$eventID, 1, 2) == "NS", "North", "South")
mam <- distinct(mam, hillside, eventID, ScientificName, OccurenceTimeStamp)   # removes duplicate rows

ggplot(mam, aes(x = ScientificName, fill = hillside)) +
  geom_bar(position = "dodge", colour = "black") +
  scale_fill_manual(values = cols) +
  labs(x = "Species", y = "Detections", fill = "Hillside") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 270, vjust = 0.2, hjust = 0))

#mmm does not make sense displaying it as a boxplot actually

#other idea, table?? bc so littel data 


#what about a plot?

#MEH

#with bars?
ggplot(mam_v, aes(y = ScientificName, fill = hillside)) +
  geom_bar(position = "dodge", colour = "black") +
  scale_fill_manual(values = cols) +
  labs(x = "Detections (presence) of mammal", y = "Species detected (presence)", fill = "Hillside") +
  theme_bw()
#Much better??
#shows well teh detection (little) 
#but it is presence!! not abundance 

# Other graph insect + moths +  ==========

#want to plot which moth and other species appear on which hillside 
#so using only both moth smapling events
#all species excluding spiders (becauseonly order level)

library(stringr)

cols <- c(North = "#0072B2", South = "#E69F00")

ins <- read.csv("R_Insects_2.csv")

# need to turn all the blank cells into NA insted
ins$eventID[ins$eventID == ""] <- NA
ins <- fill(ins, eventID, .direction = "down")

# selceting now the 2 moth trap events only
trap <- subset(ins, grepl("-MT-", eventID))
trap$hillside <- ifelse(substr(trap$eventID, 1, 2) == "NS", "North", "South")
trap$n <- as.numeric(trap$organismQuantity)

# names -> what names to keep
trap$taxon <- word(trimws(trap$scientificName), 1, 2)

# removing all the spiders
trap <- subset(trap, !(taxon %in% c("Arachnida", "Aranae", "Araneae")))

# lets see whats left in the tablke now
table(trap$hillside)
#North South 
#27    11
sort(unique(trap$taxon))

#PLot: 

trap_sum <- trap %>% group_by(hillside, taxon) %>% summarise(count = sum(n, na.rm = TRUE))

ggplot(trap_sum, aes(x = count, y = reorder(taxon, count), fill = hillside)) +
  geom_col(position = position_dodge(preserve = "single"), colour = "black") +
  scale_fill_manual(values = cols) +
  scale_x_continuous(breaks = seq(0, 35, 5)) +
  labs(x = "Number of individuals in the trap", y = "Taxon", fill = "Hillside") +
  theme_bw() +
  theme(axis.text.y = element_text(face = "italic"))
ggsave("fig_moth_trap_insects.png", width = 16, height = 18, units = "cm")






