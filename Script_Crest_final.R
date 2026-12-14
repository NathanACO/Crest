#!/usr/bin/R

#Check: combine_pdf

args <- commandArgs(trailingOnly = TRUE)
# Check if the correct number of arguments is provided
if (length(args) != 2 && length(args)!=3) {
  stop("Usage: Rscript script.R variable1 variable2")
}

# Assign command-line arguments to variables
Pollen_database <- args[1]

library(crestr)
library(readxl)
library(conflicted)
library(dplyr)
library(tidyverse)
library(rlist)

### A scripter ###
data <- read_excel(Pollen_database, sheet = "Crest_db_100_CypCheno_Refined") #Dataset refine with 100 pollen count minimum and with the Cyperaceae and Chenopodiaceae taxa removed
Crest_PSE <- read_excel(Pollen_database, sheet = "Crest_PSE")

# Subset the data for the specified area
if (length(args) == 2) {
  Area_name <- args[2]
  Area_data <- subset(data, Area == Area_name)
}

if (length(args) == 3) {
  Area_name <- args[3]
  Area_data <- subset(data, Site_name == Area_name)
}



# Extract the columns from the third to the last one
Area_subset <- Area_data[, 3:ncol(Area_data)]
print(nrow(Area_subset))

#Reconstruction Modern
recon_data <- crest.get_modern_data(
  df = Area_subset, # The fossil data
  pse = Crest_PSE, # The proxy-species equivalency table
  taxaType = 1, # The type of taxa is 0 for the example
  site_name = 'Test', # A specific name for the dataset
  minGridCells = 3,
  climate = c("bio1","bio4","bio5","bio6","bio7","bio8","bio9","bio10","bio11","bio12","bio13","bio14","bio15","bio16","bio17","bio18","bio19"), # The climate variables to reconstruct
  selectedTaxa = NA, # The taxa to use for each variable
  dbname = '/projects/sedimentary_dna/sedimentary_dna/gbifcrest/gbif4crest_02-5min.sqlite3', # The database to extract the data
  year_min=-8000,
  year_max=-2400,
  xmn=-11,
  xmx=5,
  ymn=42,
  ymx=56,
  verbose = FALSE # Print status messages
)     

recon_data_calibrate <- crest.calibrate(
  recon_data, # A crestObj produced at the last stage
  climateSpaceWeighting = TRUE, # Correct the PDFs for the heteregenous
  # distribution of the modern climate space
  bin_width = c(0.5,3,0.5,0.5,0.5,0.5,0.5,0.5,0.5,50,50,50,50,50,50,50,50), # The size of bins used for the correction
  shape = c("normal","normal","normal","normal","normal","normal","normal","normal","normal","lognormal","lognormal","lognormal","lognormal","lognormal","lognormal","lognormal","lognormal"), # The shape of the species PDFs
  verbose = FALSE # Print status messages
)

#pdf_filename <- sprintf("rplots_climate_space_%s.pdf", Area_name)
#pdf(pdf_filename)
plot_climateSpace(recon_data_calibrate)
#dev.off()
#PSE_log(recon_data_calibrate)

# Calculate the occurence
occurrence <- colSums(Area_subset[, 2:ncol(Area_subset)] > 0)

# Filter 20-25 occurences
filtered_taxa <- names(occurrence[occurrence < 20])
#filtered_taxa <- names(occurrence[occurrence < 10])
print(filtered_taxa)

# Filter threshold 1%
data_percent <- Area_subset[, 2:ncol(Area_subset)] %>%
  mutate(Total = rowSums(.[, -1], na.rm = TRUE)) %>%
  rowwise() %>%
  mutate(across(-Total, ~ .x / Total * 100)) %>%
  select(-Total)

taxa_names <- colnames(data_percent)  # Get the names of all taxa
#mean_percent <- colMeans(data_percent, na.rm = TRUE)  # Calculate the mean for each column
mean_percent <- apply(data_percent, 2, function(x) {
  calculated_mean <- mean(x[x != 0], na.rm = TRUE)
  ifelse(is.nan(calculated_mean), 0, calculated_mean)
})# Calculate the mean for each column without taking in account the zero
max_percent <- apply(data_percent, 2, max, na.rm = TRUE)  # Calculate the max for each column

summary_table <- data.frame(
  Taxa = taxa_names,
  Mean_Percent = mean_percent,
  Max_Percent = max_percent
)

taxa_1percent = rownames(summary_table)[summary_table[, 2]< 0.5] ## Quite conservative, 1% threshold
#taxa_1percentmax = rownames(summary_table)[summary_table[, 3]< 1] ## Quite conservative, 1% threshold

merge_filter_taxa <- c(taxa_1percent,filtered_taxa)
#merge_filter_taxa <- c(taxa_1percentmax,filtered_taxa)
filter_taxa_sort <- unique(merge_filter_taxa)

#Temperature list Keep Rhamnaceae, Scrophulariaceae, Urticaceae, Ericaceae, Caryophyllaceae
#taxa_autoecology_remove <- c('Fabaceae','Apiaceae','Alismataceae','Crassulaceae','Urticaceae','Armeria maritima','Plumbaginaceae','Lamiaceae','Pinus','Ericaceae','Polygonaceae','Liliaceae','Caryophyllaceae','Scrophulariaceae','Geraniaceae','Asteraceae','Poaceae','Rosaceae','Rubiaceae','Ranunculaceae','Brassicaceae')

##PWet list: Try without Tilia and Ulmus pour Coastland_South? Tilia can be removed or not ,'Ulmus'
taxa_autoecology_remove <- c('Quercus','Rumex','Crassulaceae','Apiaceae','Plantago','Fabaceae','Artemisia','Betula','Fabaceae','Apiaceae','Crassulaceae','Urticaceae','Armeria maritima','Plumbaginaceae','Lamiaceae','Pinus','Ericaceae','Polygonaceae','Liliaceae','Caryophyllaceae','Scrophulariaceae','Geraniaceae','Asteraceae','Poaceae','Rosaceae','Rubiaceae','Ranunculaceae','Brassicaceae')

#Annual Precipitation 'Ericaceae', 'Quercus',
#taxa_autoecology_remove <- c('Rumex','Crassulaceae','Apiaceae','Plantago','Fabaceae','Artemisia','Fabaceae','Apiaceae','Crassulaceae','Urticaceae','Armeria maritima','Plumbaginaceae','Lamiaceae','Pinus','Polygonaceae','Liliaceae','Caryophyllaceae','Scrophulariaceae','Geraniaceae','Asteraceae','Poaceae','Rosaceae','Rubiaceae','Ranunculaceae','Brassicaceae')


#taxa_autoecology_remove <- c('Ericaceae','Abies','Apiaceae','Asteraceae','Betula','Brassicaceae','Caprifoliaceae','Caryophyllaceae','Gentianaceae','Liliaceae','Pinus','Poaceae','Polygonaceae','Populus','Populus tremula','Quercus','Quercus ilex','Ranunculaceae','Rhamnaceae','Rosaceae','Rubiaceae','Salix','Scrophulariaceae','Tilia','Ulmus')
filter_taxa_sort<- list.append(filter_taxa_sort,taxa_autoecology_remove)

print(filter_taxa_sort)

recon_data_calibrate_occurrence <- excludeTaxa(recon_data_calibrate, taxa = filter_taxa_sort, climate=recon_data_calibrate$parameters$climate)

recon_data_occurrence_reconstruct <- crest.reconstruct(recon_data_calibrate_occurrence,taxWeight = "percentages", # A crestObj produced at the previous stage
                              verbose = FALSE # Print status messages
)

pdf_filename <- sprintf("rplots_Percentages_%s.pdf", Area_name)
pdf(pdf_filename)

# List of climates to plot
climates <- c("bio1","bio4","bio5","bio6","bio7","bio8","bio9","bio10","bio11","bio12","bio13","bio14","bio15","bio16","bio17","bio18","bio19")

# Loop through each climate and plot
for (climate in climates) {
  if (climate == "bio1") {
    # For bio1, no uncertainties and default res
    plot(recon_data_occurrence_reconstruct, climate = climate, res = 1/12)
  } else {
    # For other bioclimates, include uncertainties and set simplify
    plot(recon_data_occurrence_reconstruct, climate = climate, simplify = TRUE, uncertainties = c(0.4, 0.6, 0.8), xmin =-5400)
  }
}
dev.off()
#Add range xmin xmax

export(recon_data_occurrence_reconstruct, loc=getwd(), dataname='crest-test')



#LOO Reconstruction
recon_data_occurrence_reconstruct_loo <- loo(recon_data_occurrence_reconstruct)
pdf_filename_loo <- sprintf("loo_Percentages_%s.pdf", Area_name)
pdf(pdf_filename_loo)


# Loop through each climate and plot
#climates <- c("bio1","bio4","bio5","bio6","bio7","bio8","bio9","bio10","bio11","bio12","bio13","bio14","bio15","bio16","bio17","bio18","bio19")
#for (climate in climates) {
#  plot_loo(recon_data_occurrence_reconstruct_loo, climate = climate, filter=0.25, col_pos = "red", col_neg = "blue", sort='decr')
#}


#plot_loo(recon_data_occurrence_reconstruct_loo, climate = 'bio1', filter=0.25, col_pos = "red", col_neg = "blue", sort='decr')
#plot_loo(recon_data_occurrence_reconstruct_loo, climate = 'bio4', filter=0.25, col_pos = "red", col_neg = "blue", sort='decr')
#plot_loo(recon_data_occurrence_reconstruct_loo, climate = 'bio5', filter=0.25, col_pos = "red", col_neg = "blue", sort='decr')
#plot_loo(recon_data_occurrence_reconstruct_loo, climate = 'bio6', filter=0.25, col_pos = "red", col_neg = "blue", sort='decr')
plot_loo(recon_data_occurrence_reconstruct_loo, climate = 'bio7', col_pos = "red", col_neg = "blue", sort='decr')
#plot_loo(recon_data_occurrence_reconstruct_loo, climate = 'bio8', filter=0.25, col_pos = "red", col_neg = "blue", sort='decr')
plot_loo(recon_data_occurrence_reconstruct_loo, climate = 'bio9', col_pos = "red", col_neg = "blue", sort='decr')
#plot_loo(recon_data_occurrence_reconstruct_loo, climate = 'bio10', filter=0.25, col_pos = "red", col_neg = "blue", sort='decr')
#plot_loo(recon_data_occurrence_reconstruct_loo, climate = 'bio11', filter=0.25, col_pos = "red", col_neg = "blue", sort='decr')
#plot_loo(recon_data_occurrence_reconstruct_loo, climate = 'bio12', filter=0.25, col_pos = "red", col_neg = "blue", sort='decr')
#plot_loo(recon_data_occurrence_reconstruct_loo, climate = 'bio13', filter=0.25, col_pos = "red", col_neg = "blue", sort='decr')
#plot_loo(recon_data_occurrence_reconstruct_loo, climate = 'bio14', filter=0.25, col_pos = "red", col_neg = "blue", sort='decr')
#plot_loo(recon_data_occurrence_reconstruct_loo, climate = 'bio15', filter=0.25, col_pos = "red", col_neg = "blue", sort='decr')
plot_loo(recon_data_occurrence_reconstruct_loo, climate = 'bio16', col_pos = "red", col_neg = "blue", sort='decr')
plot_loo(recon_data_occurrence_reconstruct_loo, climate = 'bio17', col_pos = "red", col_neg = "blue", sort='decr')
#plot_loo(recon_data_occurrence_reconstruct_loo, climate = 'bio18', filter=0.25, col_pos = "red", col_neg = "blue", sort='decr')
#plot_loo(recon_data_occurrence_reconstruct_loo, climate = 'bio19', filter=0.25, col_pos = "red", col_neg = "blue", sort='decr')

dev.off()


#pdf_filename_taxaCharacteristics <- sprintf("taxaCharacteristics _%s.pdf", Area_name)
#pdf(pdf_filename_taxaCharacteristics )

plot_taxaCharacteristics(recon_data_occurrence_reconstruct, climate= c("bio7","bio9","bio12","bio16","bio17"),
  taxanames=c('Quercus','Alnus','Corylus','Tilia','Plantago','Rumex','Pinus','Quercus','Ericaceae','Corylus'), save = TRUE,
  filename = 'Figure Quercus.png',
  as.png=TRUE, png.res=600,
  width=6.9, height= 10.548,
  add_modern=TRUE)

#tax <- sample(recon_data_occurrence_reconstruct$input$taxa.name, 15, replace=FALSE)

tax <- c('Quercus','Alnus','Corylus','Tilia','Plantago','Rumex','Pinus','Quercus','Ericaceae','Ulmus')

###Violin plot
climates <- c("bio7","bio9")
for (climate in climates) {
	filename <- sprintf("Figure violinPDF_%s.png", climate)
	plot_violinPDFs(recon_data_occurrence_reconstruct, climate= climate,
  	taxanames = tax,
  	save = TRUE,
  	filename = filename,
  	as.png=TRUE, png.res=600,
  	width = 6.9, height = 3,
  	ylim=c(-5,35))
}

climates <- c("bio12","bio16","bio17")
for (climate in climates) {
	filename <- sprintf("Figure violinPDF_%s.png", climate)
	plot_violinPDFs(recon_data_occurrence_reconstruct, climate= climate,
  	taxanames = tax,
  	save = TRUE,
  	filename = filename,
  	as.png=TRUE, png.res=600,
  	width = 6.9, height = 3)
}

###Combined pdf plot
#climates <- c("bio7","bio9")
#for (climate in climates) {
#	filename <- sprintf("Figure combinedPDF_%s.png", climate)
#	plot_combinedPDFs(recon_data_occurrence_reconstruct, climate= climate,
#    	ages = c(-8000,-2000), save = TRUE,
#    	filename = filename, only.present = TRUE,
#    	as.png=TRUE, png.res=600,
#    	width=6.9, height=3,
#    	xlim=c(-5,35))
#}
#climates <- c("bio12","bio16","bio17")
#for (climate in climates) {
#	filename <- sprintf("Figure combinedPDF_%s.png", climate)
#	plot_combinedPDFs(recon_data_occurrence_reconstruct, climate= climate,
#    	ages = c(-8000,-2000), save = TRUE,
#    	filename = filename, only.present = TRUE,
#    	as.png=TRUE, png.res=600,
#    	width=6.9, height=3,
#    	xlim=c(50,2000))
#}



#plot_taxaCharacteristics(recon_data_occurrence_reconstruct,climate = recon_data_occurrence_reconstruct$parameters$climate,col.density = viridis::plasma(20)[5:20],col.climate = viridis::viridis(22)[3:20],save = FALSE,filename = "taxaCharacteristics.pdf",as.png = FALSE,png.res = 300,width = 7.48,w0 = 0.2,height = 3 * length(climate),add_modern = FALSE,resol = 0.25)
