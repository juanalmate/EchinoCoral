#This code was originally built by Naimi Babak https://www.youtube.com/watch?v=83dMS3bcjJM&t=787s

#It was later modified by Oluoch, Wyclife Agumba to update changes in the packages
#https://github.com/Wycology/sdm_tutorials/blob/main/babak_script.R

#I, Juan Maté, modified it from 
#https://github.com/Wycology/sdm_tutorials/blob/main/babak_script.R

#

# In this demonstration, I am going to demonstrate the sdm (and usdm) package
# to fit species distribution models for "Flemingia strobilifera"
# (F. strobilifera (Fabaceae) is an invasive shrub common in Panama and PNM)
# and predict/project the potential distribution in the current and future scenario
# and measure the changes in the potential distribution (range shift) due to climate change
# to ease downloading speed, model is fit to Panama

#Methodology was modified to fit a modified proof of concept version 
#of Kolanowska (2013) whenever possible
#https://doi.org/10.1080/11263504.2013.824042

#This model demo is limited to climatic variables affecting species distribution.
#F. strobilifera's distribution may be also affected by human disturbance and
#edaphic conditions unaccounted in this model demo.

#install.packages("sdm")
#install.packages("mapview")
#install.packages("mapedit")
#install.packages("geodata")
#install.packages("usdm")
#I installed also rJava to use maxEnt
#install.packages("rJava")

library(sdm)
library(dplyr)
library(tidyr)
library(mapview)
library(mapedit)
library(geodata)
library(usdm)
library(dismo)
library(rJava)
#installAll()


#Number of records from GBIF
sp_occurrence(genus = "Flemingia", 
              species = "strobilifera", download = F)

#Downloading of species ocurrence data
sp <- sp_occurrence("Flemingia", "strobilifera", download = T)

class(sp)
dim(sp)

#Basis of record states what source is GBIF using show occurence data
table(sp$basisOfRecord)


#For this demo I am only using Human observations (ie. Photos from Inaturalist)
#and Preserved specimens (Herbaria)
#As this is just a demo,
#I am not cleaning erroneous locations, nor verifying propers species ID
sp <- sp |> 
  filter(basisOfRecord %in% c("HUMAN_OBSERVATION", 
                              "PRESERVED_SPECIMEN"))

nrow(sp)

#I am extracting coordinates for the species location
#This step also eliminates occurence data without location
spg <- sp |> dplyr::select(lon, lat)
head(spg)
spg$species <- 1
spg <- spg |> drop_na()
nrow(spg)


#I am changing spg from data.frame to vector
#This vectors will aid in fitting world clim data
class(spg)
spg <- vect(spg, geom = c("lon", "lat"), crs = 'epsg:4326')
class(spg)

####################################

# download the bioclim data
#Bioclim contains data since 1970 until 2000
# I am using res = 10 because greater resolution would require more processing time
# Ideally res = 2.5
bio <- worldclim_global(var = 'bio', res = 10, path = tempdir())
bio
names(bio)
#As bio names are long, I am changing them to be shorter
names(bio) <- paste0("bio", 1:19)


plot(bio[[1]])
#Adding locations 
#Points in the "sea" are most likely not errors, F. strobilifera is invasive in many
#islands of the Pacific
points(spg)
plot(spg, add = TRUE)

#This feature allows drawing the map of desired model area
#Use layer function and Esri.World Imagery
#Fit location to Panama

# e <- drawExtent()
#e <- drawFeatures()

spg <- crop(spg, e)

# points(spg, col = "red")
#Only fitted location occurence will turn red
plot(spg, col = "red", add = T)

#Mask function allows for the map to crop out places outside of e in polygons
bioc <- crop(bio, e, mask = TRUE)

plot(bioc[[1]])

#VIF predicts how different bioclimatic variables affect the species
vif(bioc)

#ex <- raster::extract(bioc, spg)
ex <- terra::extract(bioc, spg)

head(ex)

#This step show which bioclim vars. have collinearity issues
v <- vifstep(bioc)
v

#This step excludes the bioclim vars. with collinearity issues
# vifcor()
bioc <- exclude(bioc, v)

#-----------------------

#I am using spg as training data
#bg is ?background, I am using pseudoabsence
#gRandom generates background points to teach the model

d <- sdmData(species ~., spg, 
             predictors = bioc, 
             bg = list(method = "gRandom", n = 1000))
d

getmethodNames()
#sdm nor usdm contain on its own, maxEnt.For that reason I included rJava
#rJava allows using maxEnt
#I will test the distribution with maxEnt as Kolanowska.
#Maxent is widely used in SDMs
# I am also including random forest and glm
#?usdm
#?sdm
#test.p = 15 based on Kolanowska
#To replicate Kolanowska n should be 1000
#As presence data excedes 1000 records, I used parallel settings
m <- sdm(species ~., d, methods = c("maxent", "rf", "glm"),
         replication = c("boot"), test.p = 15, n = 8,
         parallelSetting = list(cores = 10, method = 'parallel' ))


#this would be the code if trying to replicate Kol, but, it is really slow
#km <- sdm(species ~., d, methods = c("maxent"),
#replication = c("boot"), test.p = 15, n = 10000,
#parallelSetting = list(cores = 10, method = 'parallel' ),
#seed = TRUE)


m
# m@models$species$rf$`13`@object

#gui allows for grafical user interface
gui(m)

#This step makes the prediction based on the methods
p1 <- predict(m, bioc)
p1
names(p1)
plot(p1[[c(2, 3, 4, 13)]])


#en1 is environment now
?ensemble
en1 <- ensemble(m, bio, filename = 'en.img', 
                setting = list(method = "weighted",
                              stat = "tss", opt = 2),
                overwrite = TRUE,) # id...

en1 <- ensemble(m, p1, filename = 'en2.img', 
                setting = list(method = "weighted", 
                               stat = "tss", opt = 2),
                overwrite = TRUE,) # id...

plot(en1)
#########################

#biof is the future layer
# For this model I am comparing 2061-2080
#?cmip6_world

#geodata sometimes may be offline
#Trouble shooting may be found in:
#https://www.youtube.com/watch?v=oG9ohmvdkN4&t=5591s
#?cmip6_world
#Geodata has no equivalent models to those of Kolanowska
#Nonetheless I will use CanESM5 which should be the most similar
#ssp is set to the lowest value corresponding to lowest fossil fuel emissions
#this should be somewhat equivalent to B2a
#ideally, res should be 2.5


biof <- geodata::cmip6_world(model = "CanESM5", 
                             ssp = "126", 
                             time = "2061-2080", 
                             var = "bioc", 
                             res = 10,
                             path = tempdir())


biof <- crop(biof, ext(p1))

plot(biof[[1]])

names(bioc)
names(biof)
names(biof) <- names(bio)

# en 2 is environment in the future
en2 <- ensemble(m, biof, filename = 'enf2.img', 
                setting = list(method = "weighted", stat = "tss", opt = 2), 
                overwrite = TRUE) # id...

plot(en2)

cl <-  colorRampPalette(c("#3E49BB", "#3498DB", "yellow", "orange", "red", "darkred"))
plot(en1, col = cl(200))
plot(en2, col = cl(200))
#---------------------------------

#I am adding occurence points to the map
#mapview(stack(en1, en2), col.regions = cl(200)) + spg
mapview(en1, col.regions = cl(200)) + spg

#############################
#ch is the change in time in the species distribution
ch <- crop(en2, e, mask = T) - en1

cl2 <- colorRampPalette(c("red", "orange", "yellow", "gray", "green", "blue"))
plot(ch, col = cl2(200))
#According to model, F. strobilifera population should shift from the Canal Zone
#To the rest of Panama
#-----------------------------

df <- as.data.frame(d)
head(df)
#df <- data.frame(species = df$species, coordinates(d))
df <- data.frame(species = df$species, coords(d))

head(df)
xy <- as.matrix(df[, c("x", "y")])
head(xy)

# p is to be the prediction
p <- terra::extract(en1, xy)
head(p)
nrow(df)
# length(p)
p <- p$ensemble_weighted
length(p)
tail(p)


ev <- evaluates(df$species, p)
#------------------------------
#?evaluates
ev@statistics
th <- ev@threshold_based$threshold[2]

#Here data is binarized to showcase presence and absences
# pa1 <- raster(en1)
pa1 <- en1

pa1[] <- ifelse(en1[] >= th, 1, 0)
#Map should showcase presence of F. strobilifera near the Canal Zone and Guna Yala
plot(pa1)

# pa2 <- raster(en2)
#This step should show a shift in F. strobiliferas presence
pa2 <- en2

pa2[] <- ifelse(en2[] >= th, 1, 0)
#This map shows that F. strobilifera's distribution would expand 
plot(pa2)

biof

chp <- crop(pa2, e, mask = T) - pa1

#Map should shows the changes in presence or absence in F. strobilifera 
plot(chp)
plot(chp, col = c("red", "gray", "blue"))


# New function ------------------------------------------------------------
#Another way of showcasing the previous step could be
simplified <- sdm::pa(x = en1, 
                      y = m, 
                      id = 'ensemble', 
                      opt = 2)
plot(simplified)
plot(pa1)

##################################

#Response curve show if the niche has been completely exhausted based on the
#niche theory
#In responde curves rcurve(m, id = c(x), x should be a bioclimatic variable 
#with low collinearity, check bioc

#the most important bioclimatic variable for F. strobilifera is Isothermality
#Isothermality describes the shift of temperature throughout the year

rcurve(m, id = c(2, 3, 4, 8, 13, 15, 18, 19))


#These steps show the importance of the variable
#This can also be seen interactively with gui(m)

getVarImp(m)

getVarImp(m, id = 3)

plot(getVarImp(m))

plot(getVarImp(m, method = "maxent"))
plot(getVarImp(m, method = 'glm'))
plot(getVarImp(m, method = 'rf'))

en1_c <- crop(en1, e, mask = T)

#Niche showcases the two most important bioc variables
#Niche model should show that Low isotermality and low changes in day temperature
#have higher values for possible presence of F. strobilifera
niche(raster::stack(bioc), raster(en1_c), 
      n = c('bio3', 'bio2'), 
      col = cl(200))

#aoa is the area of aplicability
#It shows the similarity between training data and presence data
#It also shows that Panama is a good place to train data for F. strobilifera
#both in the present and future compared to present populations
#?aoa
aoa_b <- aoa(x = exclude(bio, v), 
             d = d)
aoa_p <- aoa(x = exclude(biof, v), 
             d = d)
aoa_pc <- crop(aoa_p, e)
aoa_bc <- crop(aoa_b, e)

#AOA across the world
plot(aoa_b)
#AOA according to prediction 
plot(aoa_pc)
#AOA according to present
plot(aoa_bc)


