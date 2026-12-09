#PSEE script for graphs

#First turn all individual spreadsheets (both sampling events then associated occurences)
#into CSV files
#importing excel files: 

#FILES ----------

#BES:

R_birds_bats1 #sampling events
R_birds_bats2 #associated occurrences

R_bog_invertebrates1 #sampling events bog invertebrates
R_bog_invertebrates2 #bog invertebrates 

R_Insects_1 #Sampling events
R_Insects_2 #Associated occurrences

R_Mammals_1 #Sampling events
R_Mammals_2 #Associated occurences

#Phase 1:

R_Bog_Phase1_1 #sampling events
R_Bog_Phase1_2 #Associated occurrences

R_Veg_event #Sampling events
R_Veg_Incidentals #Ross sampling and target notes North hillside West side
R_Veg_North_Occ #North hillside
R_Veg_South_Habitat #South hillside, habitats JNCC
R_Veg_South_Occ #South hillside habitats + species INCLUDES INCIDENTALS (Ross)!!!!!

#15 dataset total

#List of graphs to do -------

#Phase 1: 

#1: Habitat classes per hillside
#2. Plant species per recording location
#3. Most frequent plant species per hillside
#4. Presence of rhododendron
#5. What are the types of target notes? 

#BES: 

#6. Invertebrates per somapling point? -> abundance and effect of ticks?
#7. Invertebrate composition
#8. Bird species per count or recording event
#9. Shared and unique bird species
#10. Bat detection by genus


#these numbers have changed

#New updated list of graphs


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




#Some of the data is not ususable, fix it!!!: -------

library(tidyverse) 
library(ggplot2)
#other libraries??

#See new script 2 for graph code


#gettin the project uploaded to github:
usethis::use_git()
usethis::use_github()



