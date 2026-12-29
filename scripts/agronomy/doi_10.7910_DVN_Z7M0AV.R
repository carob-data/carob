# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"The present data is from a long-term trial set at Msekera Research Station in Zambia to monitor and evaluate the long-term effects of conservation agriculture practices on soil quality, soil water dynamics, weeds, pests/diseases, and crop yield. This trial was conducted from 2012 to 2020. The ten treatments including control were:

T1: Control plot 1 (CPM1): traditional farmers practice mouldboard plough on the flat, maize as a sole crop, no residue retention, stubble incorporated into the row for the following season.
T2: Control plot 2 (CPM2); ridge and furrow system dug by hand, maize as a sole crop, no residue retention, stubble incorporated into the row for the following season
T3: Basins (BAM), residue retention on the surface, maize as a sole crop
T4: Dibble stick (DISM), residue retention on the surface, maize as a sole crop
T5: Direct seeder (DSM), residue retention on the surface, maize as a sole crop
T6: Direct seeding maize/cowpea intercropping (DS-M/C), 90cm rows, residue retention on the surface
T7: Direct seeding cowpea (Cowpea-maize rotation) (DS-MC), residue retention on the surface
T8:Direct seeding maize (Maize-cowpea rotation) (DS-CM), residue retention on the surface
T9:Direct seeding soya (Soybean-maize rotation) (DS-MS), residue retention on the surface
T10: Direct seeding maize (Maize-soybean rotation) (DS-SM), residue retention on the surface"

issues <- "
	The legume yields of 2013, and four cowpea yields of 2015, differ from those in hdl:11529/10844.
"

notes <- "
	Separated land_prep_method (ploughing, ridge tillage, basins, none) from planting_method (manual, dibbling, direct seeding) and extracted intercrops and crop_rotation from treatment descriptions.
	The variable year is the harvest year, as for the same yields in hdl:11529/10548832 and hdl:11529/10844.
	Irrigation status, yield moisture, and yield_isfresh are not reported in the dataset.
	duplicate_of: 192 records of 2012 to 2016 are also in hdl:11529/10844.
	duplicate_of: the 160 records of maize of 2012 to 2016 are also in hdl:11529/10548832.
"
  
  uri <- "doi:10.7910/DVN/Z7M0AV"
  group <- "agronomy"
  ff <- carobiner::get_data(uri, path, group)
 
  meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
    related_to = "overlaps:hdl_11529_10844;overlaps:hdl_11529_10548832",
    project=NA,
    publication= NA,
    data_organization = "CIMMYT;ZARI",
    data_type="experiment",
    carob_contributor="Fredy Chimire",
    carob_effort = NA,
    carob_date="2024-01-16",
	response_vars = "yield",
	treatment_vars = "land_prep_method;planting_method;intercrops;crop_rotation"
  )
  
  f <- ff[basename(ff) == "AR_ZAM_CIMMYT_Msekera_LT trial_2020.csv"]
  
  # Select sheet with revised data from the excel file 
  r <- read.csv(f)
  
  d <- data.frame(
		country=r$County, 
		planting_date=as.character(r$year - 1), # year is of harvest
		harvest_date=as.character(r$year),
		rep=r$Rep, 
		crop=r$Crop, 
		treatment=r$Treatdesc, 
		adm2=r$District, 
		location=r$Location, 
		dmy_total = r$Biomass, 
		yield = r$Grain
	)


	fert <- strsplit(r$Fertilizerrate, ":")
	fert <- data.frame(do.call(rbind, fert))
	fert <- sapply(fert, as.numeric)
	d$N_fertilizer <- fert[,1] * .10 + fert[,2] * .46 
	d$P_fertilizer <- fert[,1] * .20 / 2.29
	d$K_fertilizer <- fert[,1] * .10 / 1.2051
  
	d$fertilizer_type <- ifelse(fert[, 1] > 0 & fert[, 2] > 0, "D-compound;urea",
		ifelse(fert[, 1] > 0, "D-compound",
		ifelse(fert[, 2] > 0, "urea", "none")))

	d$crop <- tolower(d$crop)
	d$crop <- gsub("soyabeans", "soybean", d$crop)
	d$yield <- as.numeric(gsub(",", "", d$yield))
	d$dmy_total <- as.numeric(gsub(",", "", d$dmy_total))

	d$land_prep_method <- ifelse(d$treatment == "CPM1", "ploughing",
		ifelse(d$treatment == "CPM2", "ridge tillage",
		ifelse(d$treatment == "BAM", "basins", "none")))
	d$planting_method <- ifelse(d$treatment %in% c("CPM1", "CPM2", "BAM"), "manual",
		ifelse(d$treatment == "DISM", "dibbling", "direct seeding"))
	d$intercrops <- ifelse(d$treatment == "DS-M/C",
		ifelse(d$crop == "maize", "cowpea", "maize"), "none")
	d$crop_rotation <- ifelse(d$treatment == "DS-CM", "maize;cowpea",
		ifelse(d$treatment == "DS-SM", "maize;soybean", "none"))

	d$is_survey <- FALSE
	d$on_farm <- FALSE
	d$yield_part <- ifelse(d$crop == "maize", "grain", "seed")

	# https://www.findlatitudeandlongitude.com/l/Msekera+Chipata+Zambia/5548305/
	d$latitude <- -13.64451
	d$longitude <- 32.6447
	d$geo_from_source <- FALSE
	d$trial_id <- d$harvest_date

	# the seasons 2012 to 2016 are also in 10844; found by season, treatment, replicate and yield
	same <- (d$trial_id %in% 2012:2016) & ((d$crop %in% "maize") | ((d$crop %in% "cowpea") & (d$trial_id %in% c(2012, 2015, 2016))) |
		((d$crop %in% "soybean") & (d$trial_id %in% 2015:2016)))
	d$duplicate_of <- ifelse(same, "hdl_11529_10844", NA)
	# the maize is also in 10548832
	d$duplicate_of[same & (d$crop %in% "maize")] <- "hdl_11529_10844;hdl_11529_10548832"

	carobiner::write_files(meta, d, path=path, notes=notes, issues=issues)
}


