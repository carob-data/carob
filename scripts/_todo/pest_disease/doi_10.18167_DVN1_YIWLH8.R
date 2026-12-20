# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# cropping_system: management system ("agroforestry" or "conventional")
# pair: paired farm/site block ("Bourguignon", "Petite_Barriere", "Canal_Fanny")
# campaign: sampling campaign code in wide table (2Q, 3Q, 4Q)
# fauna_campaign: sampling campaign code in long macrofauna table
# litter_twigs, litter_cover_crop, litter_tree_leaves, litter_banana_leaves: litter mass (g/sample)
# canopy_openness: mean hemispherical canopy openness (%)
# soil_void_ratio: volume of voids / volume of solids (Iv)
# soil_microporosity, soil_macroporosity: soil microporosity and macroporosity (%)
# soil_CN_ratio: soil C:N ratio
# soil_infiltrability: soil infiltrability (mm/h, 0-10 cm)
# trap_method: macrofauna sampling method
# fauna_group: broad taxon group ("Macro-arthropods" or "Earthworms")
# fauna_class, fauna_order, fauna_family, fauna_species: taxonomic identification
# fauna_abundance: individuals per sample
# diversity_used: status in diversity analysis ("yes", "no", "garder larve")

carob_script <- function(path) {

"
Abundance, Biomass, and Functional Traits of Macroinvertebrates and Environmental Parameters in Banana Agroecosystems: A Dataset Comparing Agroforestry and Conventional Systems

This dataset includes values for abundance, biomass, and functional traits of macroinvertebrates (arthropods and earthworms), as well as data on soil physicochemical properties, canopy cover and litter traits. A total of 144 samples were collected from the soil of 6 banana fields (3 conventional and 3 agroforestry) in Martinique. Three sampling campaigns were conducted over three consecutive years (2019, 2020, and 2021). Eight independent sampling points were defined per plot for each of which two distinct methods were used: (i) the litter quadrat followed by Tullgren extraction of macroarthropods and (ii) the soil quadrat followed by manual sorting of soil to collect earthworms until 30 cm depth. The individuals were identified to the most precise taxonomic level possible. Soil physico-chemical properties and vegetation cover were measured only during the last campaign.
"

	issues <- "
	Exact field coordinates absent; Basse-Pointe (N Martinique) used (15 km).
	Author should georeference Bourguignon, Petite Barrière, Canal Fanny pairs.
	Campaigns 2/3/4 mapped to 2019/2020/2021; soil/canopy only in campaign 4Q.
	diversity.csv omits Replicate; fauna record_id = first sample of plot x year.
	soil_infiltrability (mm/h) exceeds soil_Ksat valid_max if converted to cm/h.
	"

	notes <- "
	Missing: yield, yield_moisture, yield_part, planting_date, harvest_date.
	Paired agroforestry vs conventional banana fields in Martinique (2019-2021).
	d = litter (+ canopy); soil layers and macrofauna are in long.
	Group is pest_disease but content is soil/macrofauna ecology (stress = none).
	Not processed: ImageJ particle measurements and codebook spreadsheets (*_labels.xlsx, etc.).
	"

	uri <- "doi:10.18167/DVN1/YIWLH8"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "fauna_abundance;canopy_openness;soil_pH;soil_C_total;soil_bd",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 75,
		carob_effort = 0
	)

	read_fr <- function(fname) {
		f <- ff[basename(ff) == fname]
		r <- read.csv(f, sep=";", dec=",", na.strings=c("NA", ""), check.names=FALSE, fileEncoding="Latin1")
		names(r) <- trimws(names(r))
		for (nm in names(r)) {
			if (is.character(r[[nm]])) r[[nm]] <- trimws(enc2utf8(r[[nm]]))
		}
		r
	}

	norm_sys <- function(x) {
		ifelse(grepl("^agro", tolower(x)), "agroforestry", "conventional")
	}
	camp_year <- function(x) {
		c("2"="2019", "3"="2020", "4"="2021")[substr(trimws(x), 1, 1)]
	}

	## 1. Litter composition (144 samples: 6 plots x 8 reps x 3 campaigns)
	r_lit <- read_fr("composition_litter.csv")
	d <- data.frame(
		record_id = seq_len(nrow(r_lit)),
		sample_id = r_lit$Code,
		campaign = r_lit$Date,
		date = unname(camp_year(r_lit$Date)),
		plot_id = gsub("_", "-", r_lit$Plot),
		pair = r_lit$Pair,
		cropping_system = norm_sys(r_lit$System),
		rep = as.integer(r_lit$Replicate),
		litter_twigs = as.numeric(r_lit$Category_TW),
		litter_cover_crop = as.numeric(r_lit$Category_CC),
		litter_tree_leaves = as.numeric(r_lit$Category_TL),
		litter_banana_leaves = as.numeric(r_lit$Category_BL)
	)
	d$trial_id <- paste(d$plot_id, d$date, sep="_")
	d$treatment <- d$cropping_system

	## 2. Canopy openness (48 samples in 4Q / 2021)
	r_can <- read_fr("canopee_opening.csv")
	open1 <- 100 * as.numeric(r_can$Canopy_Opening_1) / as.numeric(r_can$Total_1)
	open2 <- 100 * as.numeric(r_can$Canopy_Opening_2) / as.numeric(r_can$Total_2)
	open3 <- 100 * as.numeric(r_can$Canopy_Opening_3) / as.numeric(r_can$Total_3)
	d_can <- data.frame(
		sample_id = r_can$Code,
		canopy_openness = rowMeans(cbind(open1, open2, open3), na.rm=TRUE)
	)
	d <- merge(d, d_can, by="sample_id", all.x=TRUE)
	d <- d[order(d$record_id), ]
	rownames(d) <- NULL

	d$country <- "Martinique"
	d$crop <- "banana"
	# Basse-Pointe (northern Martinique banana zone); pair sites need refinement
	d$location <- "Basse-Pointe"
	d$latitude <- 14.868
	d$longitude <- -61.119
	d$geo_uncertainty <- 15000
	d$geo_source <- "GeoNames Basse-Pointe (northern Martinique; pair sites approximate)"
	d$geo_from_source <- FALSE
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$stress <- "none"

	## 3. Soil properties (96 rows: 48 samples x 2 depths) -> long
	r_soil <- read_fr("soil_properties.csv")
	rec_soil <- match(r_soil$Code, d$sample_id)
	long_soil <- data.frame(
		record_id = d$record_id[rec_soil],
		trial_id = d$trial_id[rec_soil],
		soil_sample_date = "2021",
		depth_top = ifelse(r_soil$Depth == "0-10cm", 0, 10),
		depth_bottom = ifelse(r_soil$Depth == "0-10cm", 10, 20),
		soil_bd = as.numeric(r_soil$Dapp),
		soil_GWC = as.numeric(r_soil$Eaufield) / 100,
		soil_FC = as.numeric(r_soil$EauCC),
		soil_void_ratio = as.numeric(r_soil$Iv),
		soil_microporosity = as.numeric(r_soil$Microporosite),
		soil_macroporosity = as.numeric(r_soil$Macroporosite),
		soil_stones = as.numeric(r_soil$Pierrosite),
		soil_pH = as.numeric(r_soil$pH),
		soil_C_total = as.numeric(r_soil$C),
		soil_N_total = as.numeric(r_soil$N) * 10000,
		soil_CN_ratio = as.numeric(r_soil$CN),
		soil_infiltrability = as.numeric(r_soil$Infiltrability)
	)

	## 4. Macroinvertebrate diversity (3,004 rows; no Replicate — link via trial_id)
	r_div <- read_fr("diversity.csv")
	clean <- function(x) {
		x <- trimws(as.character(x))
		x[x == ""] <- NA_character_
		x
	}
	# diversity.csv omits Replicate; attach first record_id per plot x year
	tid_rec <- tapply(d$record_id, d$trial_id, min)
	fauna_tid <- paste(gsub("_", "-", r_div$Plot), unname(camp_year(r_div$Date)), sep="_")
	long_fauna <- data.frame(
		record_id = as.integer(unname(tid_rec[fauna_tid])),
		trial_id = fauna_tid,
		order = as.integer(r_div[[1]]),
		fauna_campaign = clean(r_div$Date),
		trap_method = clean(r_div$trapping_method),
		fauna_group = clean(r_div$taxa),
		fauna_class = clean(r_div$nom_classe),
		fauna_order = clean(r_div$nom_ordre),
		fauna_family = clean(r_div$nom_famille),
		fauna_species = clean(r_div$nom_espece),
		fauna_abundance = as.numeric(r_div$abundance),
		diversity_used = clean(r_div$diversity)
	)

	long <- carobiner::bindr(long_soil, long_fauna)

	carobiner::write_files(path, meta, d, long=long, issues = issues, notes = notes)
}
