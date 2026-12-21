# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"The dataset is meant for developing fertilizer management decision support tool for an effective crop-nutrient management. The dataset is developed on the basis of landscape targeting on-farm trials on crop-nutrient response and crop yield gap assessment across the Africa Rising target districts and other scaling up locations in the Ethiopian highlands."

issues <- "
	Lemo latitude was 5.44 N and was removed; the file does not give coordinates for Lemo.
"

notes <- "
	2014-2015 Wheat Sinana harvest_date 2016-01-15 (509 days after 2014-08-24 planting) was corrected to 2015-01-15 (144 days).
	2014-2015 stover yields above 100,000 kg/ha were divided by 1000 (entered in g/ha); negative stover yields in 2016 were set to NA.
	Irrigation status is not reported in the dataset.
"

	uri <- "doi:10.7910/DVN/ZXH0R8"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		publication="doi:10.1017/S1742170519000504",
		data_organization = "ICRISAT; ARARI; GIZ; ILRI",
		carob_contributor="Siyabusa Mkuhlani; Eduardo Garcia Bendito",
		carob_effort = NA,
		carob_date="2022-02-16",
		data_type="on-farm experiment",
		project="AfricaRISING",	   
		response_vars = "yield",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer;Zn_fertilizer;S_fertilizer"
 	)

	get_rep <- function(d) {
		drep <- rep(NA, nrow(d))
		drep[1] <- 1
		for (r in 2:nrow(d)) { 
			if (d$Treatment[r] == d$Treatment[r-1]) {
			# If the treatment is the same name, it is a replicate...
				drep[r] <- drep[r-1] + 1 
			} else {
			# a new treatment, therefore assign the 1st replicate...
				drep[r] <- 1 
			}
		}
		as.integer(drep)
	}

	get_df <- function(d, trialname) {
		x <- data.frame(
			country = d$Country,
			adm1= d$Region.state,
			adm3 = d$LGA.District,
			planting_date = as.character(as.Date(d$Planting.date)),
			harvest_date = as.character(as.Date(d$Harvest.date)),
			on_farm = TRUE,
			is_survey = FALSE,
			treatment = d$Treatment,
			crop = tolower(d$Crop),
			variety = d$Variety,
			previous_crop = tolower(d$Crop.system),
			rep = get_rep(d),
			soil_type = d$Soil.type,
			#There were two N_splits: Basal (50%) and top dressing (50%)
			N_splits = 2L,
			# Yield data is reported as dry weight
			yield = d$Yield..kg.ha., 
			 # Residue data is measured as dry weight
			dmy_residue = d$Stover.yield..kg.ha,
			
			fertilizer_type = 
				ifelse(d$Treatment == "0.33NP/farmer practice" | d$Treatment == "NP", "urea;DAP",
				ifelse(d$Treatment == "NPK", "urea;DAP;KNO",
				ifelse(d$Treatment == "NPKS", "urea;DAP;SOP", "urea;DAP;SOP;ZnSO4")))
		)
		# these are not present in all files
		x$N_fertilizer <- d$N.fertilizer.amount..kg.ha.
		x$P_fertilizer <- d$P.fertilizer.amount..kg.ha.
		x$K_fertilizer <- d$K.fertilizer.amount..kg.ha.
		x$Zn_fertilizer <- d$Zn.fertilizer.amount..kg.ha.
		x$S_fertilizer <- d$S.fertilizer.amount..kg.ha.
		x$emergence_days <- d$Days.to.emergency
		x$heading_days <- d$Days.to.heading
		x$flowering_days <- d$Days.to.flowering
		x$maturity_days <- d$Days.to.maturity
		if (is.null(d$village.Kebele)) {
			x$location <- d$village
		} else {
			x$location <- d$village.Kebele
		}
		x$trial_id <- paste0(trialname, x$location)

	# x$biomass <- d$Biomass..kg.ha.  # Biomass is collected as fresh biomass
	###x$observation_date <- d$N.topdressing.date # Date of the application of the 2nd split
		x
	}

	read.file <- function(f) {
		d <- carobiner::read.excel(f)
		# standardize names 
		d <- data.frame(d)
		# order to determine the rep
		d[order(d$Treatment), ]
	}


## process 001_2014-2015_Wheat_ICRISAT-AR_ETH.xlsx
	f <- ff[basename(ff) == "001_2014-2015_Wheat_ICRISAT-AR_ETH.xlsx"] 
	d <- read.file(f)
	d2 <- get_df(d, '2014-2015_Wheat_')

	# different names than in the other files
	d2$N_fertilizer <- d$N.fertilizer.amount...19
	d2$P_fertilizer <- ifelse(is.na(d$P.fertilizer.amount), 0, d$P.fertilizer.amount) 
	d2$K_fertilizer <- ifelse(is.na(d$K.fertilizer.amount..K2O.kg.ha..), 0, d$K.fertilizer.amount..K2O.kg.ha.. / 1.2051)
	d2$Zn_fertilizer <- ifelse(is.na(d$Zn.fertilizer.amount..Zn.kg.ha..), 0, d$Zn.fertilizer.amount..Zn.kg.ha..)
	d2$S_fertilizer <- ifelse(is.na(d$S.fertilizer.amount..S.kg.ha..), 0, d$S.fertilizer.amount..S.kg.ha..)
	# 2016-01-15 is a 1-year typo for 2015-01-15 (144 days after 2014-08-24 planting at Sinana)
	d2$harvest_date[d2$planting_date == "2014-08-24" & d2$harvest_date == "2016-01-15"] <- "2015-01-15"
## process 002_2016_Wheat_ ICRISAT-AR_ETH.xlsx
	f <- ff[basename(ff) == "002_2016_Wheat_ ICRISAT-AR_ETH.xlsx"]
	d <- read.file(f)
	d3 <- get_df(d, "2016_Wheat_")
	
## process 003_2017_Sorghum+Tef_ ICRISAT-AR_ETH.xlsx
	f <- ff[basename(ff) == "003_2017_Sorghum+Tef_ ICRISAT-AR_ETH.xlsx"]
	d <- read.file(f)
	d4 <- get_df(d, "2017_Sorghum-Tef_")
	d4$planting_date[is.na(d4$planting_date)] <- "2017"
	
## process 004_2019_Wheat_ ICRISAT-AR_ETH.xlsx
	f <- ff[basename(ff) == "004_2019_Wheat_ ICRISAT-AR_ETH.xlsx"]
	d <- read.file(f)
	d5 <- get_df(d, "2019_Wheat_")	
	d5$planting_date[is.na(d5$planting_date)] <- "2019"
	
## Append the data.frames
	d <- carobiner::bindr(d2, d3, d4, d5)
	
	
	d$yield_part <- "grain"

	d$crop <- gsub("tef", "teff", d$crop)
	d$previous_crop <- gsub("tef", "teff", d$previous_crop)
	d$previous_crop <- gsub("fieldpea", "pea", d$previous_crop)
	d$previous_crop <- gsub(",", ";", d$previous_crop)
	d$previous_crop <- gsub("fababean", "faba bean", d$previous_crop)
	
	d$P_fertilizer[is.na(d$P_fertilizer)] <- 0
	d$K_fertilizer[is.na(d$K_fertilizer)] <- 0
	d$Zn_fertilizer[is.na(d$Zn_fertilizer)] <- 0
	d$S_fertilizer[is.na(d$S_fertilizer)] <- 0

	d$location[d$location == "Goshebado"] <- "Goshe Bado"
	geo <- data.frame(
		location  = c("Goshe Bado", "Gudo Beret", "Hayk", "Kabe", "Lemo", "Selka", "Sinana", "Sirinka", "Tsibet"), 
		longitude = c(39.446, 39.682, 39.684, 39.46, 37.851, 40.289, 40.215, 39.607, 39.482), 
		latitude  = c(9.74, 9.799, 11.316, 10.826, NA, 6.857, 7.068, 11.748, 12.86),
		geo_from_source = FALSE
	)
	d <- merge(d, geo, by="location", all.x=TRUE)

	# 2014-2015 file has some stover yields entered 1000x too high (g/ha instead of kg/ha)
	i <- !is.na(d$dmy_residue) & d$dmy_residue > 100000
	d$dmy_residue[i] <- d$dmy_residue[i] / 1000
	# 2016 file has negative stover yields where Biomass - Grain < 0
	d$dmy_residue[!is.na(d$dmy_residue) & d$dmy_residue < 0] <- NA

	# yield is reported as dry weight
	d$yield_moisture <- 0

	carobiner::write_files(meta, d, path=path, issues=issues, notes=notes)
}

