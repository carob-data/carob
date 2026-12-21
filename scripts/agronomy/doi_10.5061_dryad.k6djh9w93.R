# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Role of sustainable agricultural intensification in food and nutrition security of smallholder subsistence farmers: Evidence from cereal legume intercropping in Eastern Ethiopia

This data set is a biological data generated through field experimentation on cereal legume intercropping. In general, the contents of the data set are type of treatment (experimental materials), site of experiment, biomass and grain yields, etc. There is no legal and ethical issues related to this data set and its process of generation. The data can be re-used with proper acknowledgement of the authors. 
"

issues <- "
	Harvested net plot area (16.2 m2) is inferred from the 72 expected maize plants at 75 x 30 cm spacing (300 cm across 4 central rows x 5.4 m row length) because row length is not explicitly stated.
	Three maize records with impossible 6-ear shelling ratios (0.086, 1.001, 1.178) have yield set to NA.
	Nine germination_rate values > 100% (101-111%, derived as counted plants in 4 central rows / 72 * 100 for plots with 73-80 plants) are capped at 100%.
	One record has harvest_date within 45 days of planting_date; another had harvest_date = 1900-05-16 (set to NA).
	Basal NPS (19-38-7) rate for maize and common bean fertilizer rates were not reported.
"

notes <- "
	Coordinates are at ADM3 (district) level for 5 ADM4 kebeles, so duplicate coordinates per location are expected.
	yield, biomass (fwy_total, fwy_residue, dmy_total, fwy_stems), and plant_density are computed from 4-central-row measurements using the implied 16.2 m2 net area.
	Maize yield is computed from de-husked ear weight multiplied by the 6-ear shelling ratio at reported harvest grain moisture; common bean yield uses threshed seed weight (yield_part = \"seed\", 22 rows) or fresh pod weight (yield_part = \"pod\", 30 rows) where reported.
	intercrops standardized to \"common bean\" (on maize rows) and \"maize\" (on common bean rows).
	irrigated, P/K/S_fertilizer, and inoculation are not reported in usable form.
"

	uri <- "doi:10.5061/dryad.k6djh9w93"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)


	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=NA,
		data_organization = "HARAU",
		publication = NA,
		project = "InnoVAfrica",
		design = "RCBD",
		data_type = "on-farm experiment",
		treatment_vars = "variety;intercrops",
		response_vars = "yield;fwy_total;fwy_residue;dmy_total;fwy_stems;germination_rate;plant_density",
		carob_contributor = "Premrose Masunungure",
		carob_date = "2026-09-18",
		carob_completion = 90,	
		carob_effort = 14
	)
	

	f1 <- ff[basename(ff) == "Field_Experiment_data.xlsx"]

	r1a <- carobiner::read.excel(f1, sheet="Maize", na="null")
	r1b <- carobiner::read.excel(f1, sheet="Common bean", na="null")

	germ <- as.numeric(r1a$`Estimated germination (%)`)
	germ[germ > 100] <- 100
	# 72 expected maize plants at 75 x 30 cm spacing => 16.2 m2 net area for the 4 central rows (3.0 m x 5.4 m)
	area <- 16.2
	sh <- as.numeric(r1a$`Grain Weight of  6 sample ears per plot (g)`) /
		as.numeric(r1a$`Field weight of 6 sample ears (g)`)
	sh[sh > 1 | sh < 0.2] <- NA

	d1 <- data.frame(
	  adm3 = r1a$District,
	  adm4 = r1a$`Vilage/Kebele`,
	  hhid = r1a$`Farmer/field`,
	  treatment = r1a$Treatment,
	  variety = r1a$`Variety 1 and 2`,
	  intercrops = ifelse(r1a$`Growing system` == "Sole", "none", "common bean"),
	  row_spacing = as.numeric(r1a$`Row spacing (cm)`),
	  plant_spacing = as.numeric(r1a$`B/n plant spacing (cm)`),
	  land_prep_method = r1a$`Tillage method (no tillage, conventional plough, manual hoe tillage)`,
	  planting_date = as.character(r1a$`Date of sowing`),
	  harvest_date = as.character(r1a$`Date of harvesting`),
	  fertilizer_date = as.character(as.Date(r1a$`Date of basal application (year-month-date)`)),
	  germination_rate = germ,
	  plant_density = round(as.numeric(r1a$`Number of Maize plants (from 4 central rows)`) / area * 10000),
	  yield = round(as.numeric(r1a$`Field weight of ears after de-husking of 4 central rows  (kg)`) * sh / area * 10000),
	  fwy_residue = round(as.numeric(r1a$`Weight of total Maize stalks and leaves without cobs (kg) (from 4 central rows)`) / area * 10000),
	  fwy_total = round(as.numeric(r1a$`Aboveground biomass with cobs from 4 central rows (Kg)`) / area * 10000),
	  yield_moisture = as.numeric(r1a$`Grain moisture content (%)`),
	  crop = "maize",
	  yield_part = "grain"
	)
	
	d1$land_prep_method[d1$land_prep_method == "Manual hoe tillage"] <- "hoeing"
	
	###weeding has two dates so I tried to combine them to standardize to weding_dates
	w1 <- as.character(as.Date(r1a$`Date of first weeding (yr-month-date)`))
	w2 <- as.character(as.Date(r1a$`Date of second weeding`))
	w <- paste0(w1, ";", w2)
	w <- gsub("^NA;|;NA$", "", w)
	d1$weeding_dates <- w
	d1$weeding_dates[d1$weeding_dates == "NA"] <- NA
	
	has_pod <- !is.na(r1b$`Fresh weight of pods (kg) (from four central rows)`)
	d2 <- data.frame(
	  adm3 = r1b$District,
	  adm4 = r1b$Kebele,
	  hhid = r1b$Farmer,
	  treatment = as.character(r1b$Treatment),
	  variety = r1b$`Variety 1 and 2`,
	  planting_date = as.character(as.Date(r1b$`Date of sowing`)),
	  plant_density = ifelse(as.numeric(r1b$`Number of Beans plants (from 4 central rows)`) > 0,
	    round(as.numeric(r1b$`Number of Beans plants (from 4 central rows)`) / area * 10000), NA),
	  yield = ifelse(has_pod,
	    round(as.numeric(r1b$`Fresh weight of pods (kg) (from four central rows)`) / area * 10000),
	    round(as.numeric(r1b$`Seed weight of  4 central rows of bean at harvest (g)`) / 1000 / area * 10000)),
	  dmy_total = round(as.numeric(r1b$`Dry weight of above ground biomass of 4 central rows of bean at harvest (kg)`) / area * 10000),
	  fwy_stems = ifelse(as.numeric(r1b$`Fresh weight of Beans stem (kg) (from four central rows)`) > 0,
	    round(as.numeric(r1b$`Fresh weight of Beans stem (kg) (from four central rows)`) / area * 10000), NA),
	  yield_moisture = as.numeric(r1b$`Moisture of Beans grain (%)`),
	  maturity_date = as.character(as.Date(r1b$`Date 90% maturity`)),
	  harvest_date = as.character(as.Date(r1b$`Date of harvesting`)),
	  intercrops = "maize",
	  crop = "common bean",
	  yield_part = ifelse(has_pod, "pod", "seed")
	)
	d2$harvest_date[d2$harvest_date == "1900-05-16"] <- NA

	d <- carobiner::bindr(d1, d2)

	d$adm3 <- gsub("HU|Hu","Haro Maya",d$adm3)
	location <- data.frame(
	  adm3 = c("Kombolcha", "Meta", "Haro Maya"),
	  latitude = c(9.5059, 9.3549, 9.3425),
	  longitude = c(42.1788, 41.5954, 41.9971),
	  geo_uncertainty = c(18345, 25393, 24619 ),
	  geo_source = c("GADM 4.1, adm3", "GADM 4.1, adm3", "GADM 4.1, adm3")
	)
    
	d <- merge(d, location, by = "adm3", all.x = TRUE)
	d$geo_from_source <- FALSE
	
	d$trial_id <- "1"
	
	d$country <- "Ethiopia"
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	maize <- d$crop == "maize"
	d$N_fertilizer <- ifelse(maize, 46, NA)
	d$fertilizer_type <- ifelse(maize, "NPS;urea", NA)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
