# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Replication Data for: Understanding the interactions of genotype with environment and management (G×E×M) to maize productivity in conservation agriculture systems of Malawi
  
The database consists of data collected over seven seasons to evaluate maize productivity among smallholder farmers in Malawi, focusing on the performance of various maize genotypes under distinct management practices.
The key objectives of the study included assessing the interactions between genotype (G), environment (E), and management (M) to optimize maize production amid climatic variability and soil fertility challenges."


issues <- "
	Nkhotakota and Balaka each have three publication sites, so those coordinates were not merged on district.
	Chinguluwe has 180 records harvested in 2017, and 90 in the other years. 90 of these have district Dowa, not Salima, and another variety (SC 627, not SC 719). The yields differ, so they are other plots. It is not clear where these were; they get the coordinates of Dowa.
	All villages have a second set of district and community numbers in 2017, so these do not help to find the location.
	Some treatment and land preparation labels differ from those of the same plots in doi:10.71682/10549314.
"

notes <- "
	High maize stalk dry weights (7 rows with dmy_stems 15,276-23,690 kg/ha alongside 5.3-11.9 t/ha grain yields) are kept as reported.
	One erroneous negative grain yield (-317.2 kg/ha) is set to NA.
	duplicate_of: 5280 of the 7110 records are also in doi:10.71682/10549314, with the same yields.
	duplicate_in: the 1785 records of 2014 and 2015 are also in hdl:11529/10829, with the same yields.
"

	uri <- "hdl:11529/10549178"
	group <- "agronomy"

	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "MMOA;TLC;CIMMYT",
		publication = "doi:10.1371/journal.pone.0298009",
		related_to = "overlaps:doi_10.71682_10549314;overlaps:hdl_11529_10829",
		project = NA,
		data_type = "on-farm experiment",
		treatment_vars = "variety; land_prep_method",
		response_vars = "yield", 
		carob_completion = 80,
		carob_contributor = "Blessing Dzuda",
		carob_effort = NA,
		carob_date = "2025-08-20",
		design = "split plot; RCB"
	)
	
	f <- ff[basename(ff) == "Malawi Maize Performance.xlsx"]
	r <- carobiner::read.excel(f, sheet = "Data")

	d <- data.frame(
		country = r$Country,
		harvest_date = as.character(r$`Harvest Year`),
		planting_date = as.character(r$`Harvest Year`-1),
		adm2 = r$District,
		location= r$Village,
		rep = as.integer(r$Rep),
		treatment = r$Tmnt.,
		variety = r$Variety,
		crop= tolower(r$`Crop grown`),
		plant_density= r$`Plant population`,
		dmy_stems= r$`Stalk yield (kg/ha)`, # dry weight according to pub
		yield= r$`Grain yield (kg/ha)`,
		yield_part= "grain",
		CA_years=r$`Years of CA`
	)
	# one erroneous negative yield (-317.2 kg/ha) in raw data
	d$yield[!is.na(d$yield) & d$yield < 0] <- NA

	d$intercrops <- ifelse(r$`Growth strategy` == "intercropped", "legume", "none")
	d$adm2 <- gsub("Nkotakhota", "Nkhotakota", d$adm2)
	pub_data <- data.frame(
	  adm2 = c("Dowa", "Nkhotakota", "Nkhotakota", "Nkhotakota", "Salima", "Balaka", "Balaka", "Balaka", "Machinga", "Zomba"),
	  latitude = c(-13.76, -12.75, -13.29, -13.23, -13.69, -14.88, -14.80, -14.96, -15.18, -15.34),
	  longitude = c(34.05, 34.20, 34.13, 34.26, 34.24, 35.05, 35.02, 34.99, 35.28, 35.39),
	  elevation = c(1166, 491, 632, 535, 657, 635, 720, 605, 688, 788),
	  temp = c(21.5, 26.9, 26.5, 26.9, 26.6, 23.4, 23.4, 23.4, 23.4, 23.5),
	  soil_texture = tolower(c("sandy loam", "sandy loam", "sandy clay loam","sandy clay loam", "sandy clay loam",
	                   "sandy loam", "sandy loam", "loamy sand","sandy loam", "clay loam")))

	pub_data <- pub_data[!(pub_data$adm2 %in% c("Nkhotakota", "Balaka")), ]
	d <- merge(d, pub_data, by = c("adm2"), all.x = TRUE)
	d$trial_id <- paste(d$location, as.character(d$planting_date), sep = "_")
	d$land_prep_method <- ifelse(d$treatment=="Check", "conventional", "none")
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- FALSE
	d$geo_from_source <- !is.na(d$longitude)

	#according to the publication
	d$P_fertilizer <- 21/2.29
	d$K_fertilizer <- 0
	d$N_fertilizer <- 69
	d$S_fertilizer <- 4
	d$yield_moisture <- 12.5

	# the same plots; found by yield, location and year. 10549314 ends in 2019, and does not have the plots of Chinguluwe
	# at longitude 34.24 that were harvested in 2017
	not_there <- (d$harvest_date > "2019") | ((d$location %in% "Chinguluwe") & (d$harvest_date %in% "2017") & (round(d$longitude, 2) == 34.24))
	d$duplicate_of <- ifelse(!not_there, "doi_10.71682_10549314", NA)
	# the harvests of 2014 and 2015 are also in 10829
	d$duplicate_in <- ifelse(d$harvest_date %in% c("2014", "2015"), "hdl_11529_10829", NA)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
