# R script for "carob"
# license: GPL (>=3)

## ISSUES
# DryBiomass in the 2020 files has unstated and inconsistent units (6-50 in Kobo 2020 vs 601-2704 in Mieso/Melkassa 2020); omitted.
# Melkassa 2020 reports Yield g/plant without plot area or plant density, so grain yield is NA for that site.
#
## NOT PROCESSED
# DryBiomass (Kobo 2020, Melkassa 2020, Mieso 2020): unstated and inconsistent units.
# Yield g/plant (Melkassa 2020): plant density unknown.
# stand (Bako 2020, Kobo 2020): plot area unknown.


carob_script <- function(path) {

"
Replication Data for: Dual purpose sorghum hybrids evaluation at multiple locations in Ethiopia during 2018-2020

Data on agronomic traits of maturity, plant height, grain yield and plant aspect score collected for dual purpose sorghum hybrids evaluated at multiple locations in Ethiopia during 2018-2020
"

	uri <- "doi:10.7910/DVN/NWROYH"
	group <- "varieties_sorghum"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "PURDUE",
		publication = NA,
		project = NA,
		carob_effort = NA,
		carob_date = "2025-09-01",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;fwy_total;plant_height;flowering_days;maturity_days;seed_weight;weed_density", 
		carob_contributor = "Cedric Ngakou",
		carob_completion = 90,	
		notes = NA
	)
	

	ff <- sort(ff[grepl("xlsx$", basename(ff))])
	
#### processing 
	
	process <- function(f){
	   
	   r <- carobiner::read.excel(f, fix_names = TRUE, na = c("", "NA", "."))
	   names(r) <- gsub("Replicate", "rep", names(r))
	   names(r) <- gsub("^PHT$", "PHTMean", names(r))
	   names(r) <- gsub("^Biomass\\.1\\.5$", "FreshBiomass", names(r))
	   names(r) <- gsub("^StandAtHarvest$", "StandAtHarv", names(r))
	   if ("X100GW" %in% names(r)) r$X1000GW <- as.numeric(r$X100GW) * 10
	   for (col in c("X1000GW", "BirdDamage", "FreshBiomass", "Sown", "Pedigree", "Yield.Kg.Ha",
	                 "InsectScore", "DroughtScore", "RootLodging", "StemLodging", "StandAtHarv", "Heads.Plot")) {
	      if (is.null(r[[col]])) r[[col]] <- NA
	   }
	   tid <- gsub("Dual purpose sorghum hybrids at|\\.xlsx| ", "", basename(f))
	   # Kobo 2018/2019, Mieso 2019, Shiraro 2018/2019 have exact plot_area = 7.5 m2 (Yield/Plot vs Yield Kg/Ha)
	   pa <- if (tid %in% c("Kobo2018", "Kobo2019", "Mieso2019", "Shiraro2018", "Shiraro2019")) 7.5 else NA_real_
	   
	   data.frame(
	      year = as.character(r$Year),
	      location = r$Site,
	      plot_id = as.character(r$Plot),
	      rep = as.integer(r$rep),
	      variety = r$Genotype,
	      treatment = r$Genotype,
	      variety_pedigree = r$Pedigree,
	      flowering_days = r$DTF,
	      maturity_days = r$DTM,
	      plant_height = r$PHTMean,
	      seed_weight = r$X1000GW, 
	      yield = r$Yield.Kg.Ha,
	      planting_date = as.character(r$Sown),
	      fwy_total = r$FreshBiomass,
	      plot_area = pa,
	      plant_density = ifelse(is.na(pa), NA_real_, 10000 * as.numeric(r$StandAtHarv) / pa),
	      head_density = ifelse(is.na(pa), NA_real_, 10000 * as.numeric(r$Heads.Plot) / pa),
	      pest_severity = as.character(r$InsectScore),
	      drought_stress = as.character(r$DroughtScore),
	      root_lodging = as.character(r$RootLodging),
	      stalk_lodging = as.character(r$StemLodging),
	      bird_damage = as.character(r$BirdDamage),
	      striga_trial = tid == "Shiraro2018",
	      striga_infected = ifelse(tid == "Shiraro2018", TRUE, NA),
	      trial_id = tid,
	      crop = "sorghum",
	      country = "Ethiopia",
	      yield_part = "grain",
	      on_farm = NA,
	      is_survey = FALSE,
	      irrigated = NA,
	      yield_moisture = as.numeric(NA),
	      yield_isfresh = NA
	   )
	}

	dd <- lapply(ff, process)
	d <- do.call(rbind, dd)
	
	d$location <- gsub("2020|2018|2019| ", "", d$trial_id)
	i <- grepl("/", d$planting_date)
	d$planting_date[i] <- as.character(as.Date(d$planting_date[i], "%m/%d/%Y"))
	yr <- ifelse(nchar(d$year) == 2, paste0("20", d$year), d$year)
	d$planting_date <- ifelse(is.na(d$planting_date), yr, d$planting_date)
	
	### Adding lon and lat
	geo <- data.frame(
	   location = c("Bako", "Kobo", "Melkassa", "Mieso", "Shiraro"),
	   longitude = c(37.0578, 39.636, 39.326, 40.754, 37.77),
	   latitude = c(9.1255, 12.154, 8.417, 9.233, 14.397),
	   geo_from_source = FALSE
	)
	 
	d <- merge(d, geo, by = "location", all.x = TRUE)
	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- as.numeric(NA)
	d$year <- NULL

	### Striga counts at 70 and 90 DAP from Shiraro 2018 (plot_area = 7.5 m2)
	fs <- ff[grepl("Shiraro 2018", basename(ff))]
	rs <- carobiner::read.excel(fs, na = c("", "NA", "."))
	dlong <- rbind(
	   data.frame(trial_id = "Shiraro2018", plot_id = as.character(rs$Plot), DAP = 70L, weed_species = "Striga hermonthica", weed_density = 10000 * as.numeric(rs$`Striga count at 70 days`) / 7.5),
	   data.frame(trial_id = "Shiraro2018", plot_id = as.character(rs$Plot), DAP = 90L, weed_species = "Striga hermonthica", weed_density = 10000 * as.numeric(rs$`Striga count at 90 days`) / 7.5)
	)
	dlong <- dlong[!is.na(dlong$weed_density), ]
	 
	carobiner::write_files(path, meta, d, long = dlong)

}

