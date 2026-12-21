# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path){
  
"Title: N2Africa demo - Ghana, 2014
 
Description: N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries."
  
issues <- "
	Rows without both treatment and yield (shelled grain or unshelled pod weight) are dropped; verify whether non-yield plots should be retained.
	About 41 non-P-fertilizer treatment rows (e.g. inoculant only, fertisol only, control, farmer practice) record fert_1_kg_plot = 1.48 kg/plot in the raw table, contradicting their treatment name/description (e.g. 'without Fertiliser application'); P_fertilizer is set to 0 on these plots based on the treatment name.
	Verify whether the 2 plots in FB_DEMO_GHA_DORIMON_3 with fert_1_kg_plot = 4.8 kg/plot (92 kg P/ha) are typos for 1.48 kg/plot.
	Verify whether raw coordinates in Yendi (near 0 longitude) should be positive east rather than negated west.
"

notes <- "
	Five farms recorded plot area (100 m2) in width_of_plot with depth_of_plot = NA; these are treated as 100 m2 (0.01 ha), matching all other 10 x 10 m plots.
	P_fertilizer is computed from fert_1_kg_plot (TSP, 19.23% elemental P) on P-fertilizer treatments and fertilized variety-trial plots; N_fertilizer and K_fertilizer are 0.
	inoculated, inoculant, OM_used, OM_type ('compost' for Fertisol), and OM_amount are assigned at the plot level from treatment names rather than farm-wide.
	84 groundnut plots with unshelled pod weight (and NA shelled grain weight) are retained with yield_part = 'pod'.
	row_spacing (50) and plant_spacing (10-20) are in cm despite the '.m' suffix in raw column names.
	Not reported in source: irrigated, yield_moisture.
	Not processed: labour_income_and_assets.csv, land_crops_and_livestock.csv, nutrition.csv (household survey modules), variable_definitions.csv (codebook).
"

	uri <- "doi:10.25502/QMSB-P921"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		project="N2Africa",
		publication=NA,
		data_organization="IITA;ICRAF;WUR",
		carob_contributor="Rachel Mukami",
		carob_effort=NA,
		carob_date="2023-08-15",
		data_type="on-farm experiment",
		treatment_vars="fertilizer_type;inoculated;OM_used",
		response_vars="yield;fwy_residue"
	)

	f <- ff[basename(ff) == "general.csv"]
	f1 <- ff[basename(ff) == "experiment.csv"]
	f2 <- ff[basename(ff) == "production.csv"]

	d <- data.frame(read.csv(f)) # general
	d1 <- data.frame(read.csv(f1)) # experiment
	d2 <- data.frame(read.csv(f2)) # production

	# from general
	d$trial_id <- d$farm_id
	d$country <- "Ghana"
	d$adm2 <- carobiner::fix_name(d$district, "title")
	d$adm2[d$adm2 %in% c("Nadowli- Kaleo", "Nadowli-Kaleo")] <- "Nadowli"
	d$adm2[d$adm2 %in% c("Wa- West", "Wa-West")] <- "Wa West"
	d$adm2[d$adm2 == "Savelugu Per Nanton"] <- "Savelugu Nanton"
	d$adm2 <- gsub(" Municipal", "", d$adm2)
	d$adm3 <- carobiner::fix_name(d$village, "title")

	d$latitude <- d$gps_latitude_field
	d$longitude <- d$gps_longitude_field
	d$elevation <- d$gps_altitude_hh.m

	r <- d[, c("trial_id", "country", "adm2", "adm3", "latitude", "longitude", "elevation")]
	r$geo_from_source <- TRUE

	# EGB: Fix coordinates from those already assumed to be correct in the dataset
	r$longitude[r$adm3 %in% c("Dorimon", "Piisie") & r$latitude < 2] <- 2.7
	r$latitude[r$adm3 %in% c("Dorimon", "Piisie") & r$latitude < 2] <- 10
	r$longitude[r$adm3 == "Kojokpere" & r$latitude < 2] <- 2.2
	r$latitude[r$adm3 == "Kojokpere" & r$latitude < 2] <- 10.2
	r$longitude[r$adm3 == "Nyoli" & r$latitude < 2] <- 2.3
	r$latitude[r$adm3 == "Nyoli" & r$latitude < 2] <- 9.5
	r$longitude[r$adm3 == "Kangba" & r$latitude < 2] <- 2.6
	r$latitude[r$adm3 == "Kangba" & r$latitude < 2] <- 9.9
	r$longitude[r$adm3 == "Tampieni" & r$latitude < 2] <- 2.6
	r$latitude[r$adm3 == "Tampieni" & r$latitude < 2] <- 10
	r$longitude[r$adm3 == "Natinga" & r$latitude < 2] <- 0.5
	r$latitude[r$adm3 == "Natinga" & r$latitude < 2] <- 10.8
	r$longitude[r$adm3 == "Pion"] <- 0
	r$latitude[r$adm3 == "Pion"] <- 9.6
	r$longitude[r$adm3 == "Nafkolga"] <- -0.3
	r$latitude[r$adm3 == "Nafkolga"] <- 10.9
	r$longitude[r$adm3 == "Tansia"] <- -0.3
	r$latitude[r$adm3 == "Tansia"] <- 10.9
	# 3 records are flipped (lat is long; long is lat)
	r$longitude[r$adm2 == "Yendi" & r$adm3 == "Gbung"] <- 0.0
	r$latitude[r$adm2 == "Yendi" & r$adm3 == "Gbung"] <- 9.6
	r$longitude[r$adm2 == "Yendi" & r$adm3 == "Limpua"] <- 0.1
	r$latitude[r$adm2 == "Yendi" & r$adm3 == "Limpua"] <- 9.6
	r$longitude[r$adm2 == "Yendi" & r$adm3 == "Chirifoyili"] <- 0.1
	r$latitude[r$adm2 == "Yendi" & r$adm3 == "Chirifoyili"] <- 9.7
	# some of the longitude values seem to be reversed
	r$longitude[r$longitude > 0 & !is.na(r$longitude)] <- r$longitude[r$longitude > 0 & !is.na(r$longitude)] * -1

	# incorrect location coords (guzongo)
	i <- r$adm3 == "Guzongo" & r$latitude > 11.5 & !is.na(r$latitude)
	r$latitude[i] <- 11.1
	r$geo_from_source[i] <- FALSE

	# missing coords replaced with medians
	miss <- is.na(r$latitude) | is.na(r$longitude)
	for (v in unique(stats::na.omit(r$adm3[miss]))) {
		k <- which(r$adm3 == v & !miss)
		m <- which(r$adm3 == v & miss)
		if (length(k) > 0) {
			r$latitude[m] <- median(r$latitude[k])
			r$longitude[m] <- median(r$longitude[k])
			r$geo_from_source[m] <- FALSE
		}
	}

	# experiment
	d1$trial_id <- d1$farm_id
	d1$inoculant <- carobiner::fix_name(d1$experimental_treatments_inoculant_type, "title")

	d1$crop <- carobiner::fix_name(d1$experimental_treatments_crop_1, "lower")
	d1$crop[d1$crop == "soya bean"] <- "soybean"
	d1$crop[grepl("bean", ignore.case=TRUE, d1$experiment_id)] <- "soybean"
	d1$crop[grepl("cow", ignore.case=TRUE, d1$experiment_id)] <- "cowpea"
	d1$crop[grepl("ground", ignore.case=TRUE, d1$experiment_id)] <- "groundnut"

	d1$variety <- carobiner::fix_name(d1$experimental_treatments_variety_crop_1, "title")
	d1$variety[grepl("song", ignore.case=TRUE, d1$variety)] <- "Songotra"
	d1$variety[grepl("varietal|chinese, samnut", ignore.case=TRUE, d1$variety)] <- NA_character_

	# converting from wide to long based on treatments and their characteristics
	vars <- c("description", "width", "depth", "grain_weight", "pod_weight", "above_ground_biomass", "fert_1_kg_plot", "manure_kg_plot")
	i <- grepl(paste(vars, collapse="|"), names(d1))
	gh <- names(d1)[i] # more information on treatments 1 - 8 properties
	ghh <- gh[c(1:48, 89:length(gh))] # subsetting treatment details for crop1 only

	des <- grepl("description", ghh)
	wdt <- grepl("width", ghh)
	len <- grepl("depth", ghh)
	grn <- grepl("grain_weight", ghh)
	pod <- grepl("pod_weight", ghh)
	mass <- grepl("biomass", ghh)
	fert <- grepl("fert_1_kg_plot", ghh)
	manu <- grepl("manure_kg_plot", ghh)

	treatments <- names(d1)[5:12]

	b3 <- reshape(d1,
		direction="long",
		varying=list(c(treatments),
			ghh[des], ghh[wdt], ghh[len], ghh[grn], ghh[pod], ghh[mass], ghh[fert], ghh[manu]),
		v.names=c("treatment", "treatment_description", "plot_width", "plot_length",
			"grain_weight_shelledcrop1_kg/plot", "pod_weight_unshelledcrop1_kg/plot",
			"above_ground_biomass_husksstover_kg/plot", "fert_amtkg/plot", "manure_amtkg/plot"),
		idvar="trial_id",
		timevar="treatment_number"
	)
	rownames(b3) <- NULL

	b3$treatment <- carobiner::fix_name(b3$treatment, "lower")
	b3$treatment[grepl("song", b3$treatment)] <- "songotra"
	b3$treatment[b3$treatment == "zaayura"] <- "zayura"
	b3$treatment[b3$treatment == "paditura"] <- "padituya"
	b3$treatment[grepl("variety|seed", b3$treatment)] <- "farmer's variety"
	b3$treatment[grepl("practice", b3$treatment)] <- "farmer's practice"
	b3$treatment[b3$treatment %in% c("fertisol + phosphorus only", "fertisol+p fertiliser", "p fertiliser + fertisol")] <- "fertisol + p fertiliser"
	b3$treatment[b3$treatment %in% c("i + p", "inculant + p fertiliser", "inoculant + p fertilizer", "p fertiliser + inoculant", "p+ inoculant")] <- "inoculant + p fertiliser"
	b3$treatment[b3$treatment %in% c("i only", "inocualnt only")] <- "inoculant only"
	b3$treatment[b3$treatment %in% c("fertisol", "fertisol  only")] <- "fertisol only"
	b3$treatment[b3$treatment %in% c("p fertiliser", "p only", "phosphorus only")] <- "p fertiliser only"
	b3$treatment[b3$treatment == "fertisol + inoculant"] <- "inoculant + fertisol"

	# Five farms entered 100 m2 plot area in plot_width with plot_length = NA
	b3$plot_area <- ifelse(!is.na(b3$plot_width) & !is.na(b3$plot_length),
		b3$plot_width * b3$plot_length,
		ifelse(b3$plot_width == 100 & is.na(b3$plot_length), 100, NA_real_))
	plot_size_ha <- b3$plot_area / 10000

	# Variety-trial plots carry variety name in treatment
	var_trts <- c("songotra", "zayura", "padituya", "samnut 22", "samnut 23", "samnut 24", "chinese", "farmer's variety")
	is_var <- b3$treatment %in% var_trts
	b3$variety[is_var] <- carobiner::fix_name(b3$treatment[is_var], "title")

	# Plot-level P fertilizer (TSP = 19.23% P), inoculation, and organic amendment (Fertisol compost)
	has_P <- grepl("p fertiliser", b3$treatment) | (is_var & !is.na(b3$`fert_amtkg/plot`) & b3$`fert_amtkg/plot` > 0)
	b3$N_fertilizer <- 0
	b3$P_fertilizer <- ifelse(has_P, b3$`fert_amtkg/plot` / plot_size_ha * 0.1923, 0)
	b3$K_fertilizer <- 0
	b3$fertilizer_type <- ifelse(has_P, "TSP", "none")

	b3$inoculated <- grepl("inoculant", b3$treatment)
	b3$inoculant[!b3$inoculated] <- NA_character_

	b3$OM_used <- grepl("fertisol", b3$treatment)
	b3$OM_type <- ifelse(b3$OM_used, "compost", "none")
	b3$OM_amount <- ifelse(b3$OM_used, b3$`manure_amtkg/plot` / plot_size_ha, 0)

	# Use shelled grain weight where available; fall back to unshelled pod weight (84 groundnut plots)
	has_grain <- !is.na(b3$`grain_weight_shelledcrop1_kg/plot`)
	b3$yield <- ifelse(has_grain, b3$`grain_weight_shelledcrop1_kg/plot`, b3$`pod_weight_unshelledcrop1_kg/plot`) / plot_size_ha
	b3$yield_part <- ifelse(has_grain, "seed", "pod")
	b3$fwy_residue <- b3$`above_ground_biomass_husksstover_kg/plot` / plot_size_ha

	b3$row_spacing <- b3$experimental_treatments_density_1_row_spacing.m
	b3$plant_spacing <- b3$experimental_treatments_density_1_plant_spacing.m

	r1 <- b3[, c("trial_id", "crop", "variety", "treatment", "plot_area", "inoculated", "inoculant",
		"fertilizer_type", "N_fertilizer", "P_fertilizer", "K_fertilizer",
		"OM_used", "OM_type", "OM_amount", "row_spacing", "plant_spacing",
		"fwy_residue", "yield", "yield_part")]

	# production
	d2$trial_id <- d2$farm_id
	d2$planting_date <- as.character(as.Date(paste(2014, d2$date_of_planting_mm, d2$date_of_planting_dd, sep="-"), "%Y-%B-%d"))
	d2$harvest_date <- as.character(as.Date(paste(2014, d2$date_of_final_harvest_mm, d2$date_of_final_harvest_dd, sep="-"), "%Y-%B-%d"))
	r2 <- d2[, c("trial_id", "planting_date", "harvest_date")]

	rr <- merge(r, r2, by="trial_id", all=TRUE)
	z <- merge(r1, rr, by="trial_id", all.x=TRUE)
	z$is_survey <- FALSE
	z$on_farm <- TRUE

	# dropping plots without treatment or yield information
	i <- complete.cases(z[, c("treatment", "yield")])
	z <- z[i, ]

	carobiner::write_files(meta, z, path=path, issues=issues, notes=notes)
}
