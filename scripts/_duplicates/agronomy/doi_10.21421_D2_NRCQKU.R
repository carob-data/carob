# R script for "carob"
# license: GPL (>=3)

## DUPLICATE
# All 288 records are also in doi:10.21421/D2/FATVHT, with the same yields.


carob_script <- function(path) {

"Productivity and water use efficiency of Sorghum [Sorghum bi color (L.) Moench] grown under different nitrogen applications in Sudan Savanna Zone, Nigeria. To review the nutrient needs, especially N of some of selected sorghum varieties and their water use efficiency on marginal land."

notes <- "
	Stalk yield is mapped to y_residue because fresh vs dry weight is not stated.
	P and K fertilizers, irrigation, harvest_date, and yield moisture are not reported in the dataset.
	Site coordinates were geocoded (geo_from_source = FALSE).
	duplicate_of: all 288 records are also in doi:10.21421/D2/FATVHT, with the same yields.
"

	uri <- "doi:10.21421/D2/NRCQKU"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "ICRISAT",
		publication = NA,
		related_to = "overlaps:doi_10.21421_D2_FATVHT",
		project = NA,
		data_type = "experiment",
		treatment_vars = "N_fertilizer;variety",
		response_vars = "yield;y_residue", 
		carob_contributor = "Mitchelle Njukuya",
		carob_effort = NA,
		carob_date = "2024-08-06"
	)
	

	f <- ff[basename(ff) == "Data file of Sorghum grown under different nitrogen application in sudan savanna zone.xlsx"]
	r <- carobiner::read.excel(f)

	d <- data.frame(
		country = "Nigeria",
		location = r$Location,
		crop= "sorghum",
		yield_part = "grain",
		variety = r$Sorghum,
		planting_date = as.character(r$Year),
		rep = as.integer(r$`Replication number`),
		N_fertilizer = r$Nitrogen,
		LAI = r$LAI_9WAP,
		plant_height = r$PH_M_cm,
		flowering_days = r$Flo_c_day,
		maturity_days = r$Mat_c_day,
		yield = r$GStdYld_c_Kgha,
		y_residue = r$`Stalk yield`,
		seed_weight = r$GW_1000gmM_g
	)
	
	#co-ordinates obtained through carobiner::geocode function
	d$longitude[d$location=="BUK"] <- 8.427
	d$latitude[d$location=="BUK"] <- 11.9703
	d$longitude[d$location=="Minjibir"] <- 8.6142
	d$latitude[d$location=="Minjibir"] <- 12.1936
	d$geo_from_source <- FALSE
	
	d$location <- gsub("BUK","Bayero University Kano",d$location)
	
	d$trial_id <- paste(r$Location, r$Year, sep = "_")
	
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$yield_isfresh <- NA

	# the same plots; found by yield, variety and replicate
	d$duplicate_of <- "doi_10.21421_D2_FATVHT"

	carobiner::write_files(path, meta, d, notes=notes)
}


