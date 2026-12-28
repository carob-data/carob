# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# bed: number of the 8 m2 cropping bed in the plot (1-6); only for carrot and lettuce
# harvest_yield: fresh tomato yield of one of the five weekly harvests (kg/ha); in the long table
# harvest_yield_marketable: as harvest_yield, but only for intact fruits (kg/ha)
# harvest_yield_moisture: moisture content of the fruits of one harvest (%)

## NEW VALUES
# OM_type: digestate (cow dung after anaerobic digestion in a biodigester)
# disease: tomato yellow leaf curl, alternaria disease, bacterial leaf spot, root necrosis
# pest_species: Tuta absoluta, Nesidiocoris tenuis, Pseudococcus viburni, Liriomyza, Cuscuta


carob_script <- function(path) {

"
Replication Data for: A dataset of soil properties and crop observations from a long-term organic fertilization trial in Sub-Sahelian market gardening

Recycling the growing stock of organic waste products (OWP) from cities, factories, and farms is a key challenge for sustainable agriculture. However, it must be done with awareness of potential long-term environmental and health risks. The SOERE PRO observatory was created in this context, including the trial in Sangalkam, Dakar region (Senegal), where these data were collected. Since 2016, four fertiliser types - one mineral (synthetic) and three organic - were applied on three crops a year (tomato, lettuce, carrot). A multi-variable dataset was consistently documented, including soil physico-chemical parameters measured at three depth once a year, OWP characterization, crop parameters, and management activities. All soil, OWP and vegetables samples are stored in a sample bank in Dakar, also described in the dataset, and available for additional analyses. The dataset has been shared in a Dataverse repository for free (re)use in meta-analyses, process modelling and other environmental studies or new projects (the trial is still running), in particular for understanding tropical ecosystem dynamics (nutrients, contaminants, biodiversity), and guiding sustainable land management practices.
"

issues <- "
	Sample moisture of failed carrot plots is low (36 to 70%, C3 to C6), probably because of dehydrated roots.
	It is not clear if the bare soil plots (BS) received the fertilizers in their name; inputs left out.
	Likely data errors, kept as reported: soil_P_total up to 5070 mg/kg, soil N of 40 mg/kg in one sample.
"

notes <- "
	Methods from Vermeire et al. (2026): location, design, spacing, sources of the organic products; no pesticides were used.
	Lettuce and carrot were harvested by bed (8 m2); tomato by plot (6 beds, 48 m2). Yield is the total of all quality classes.
	For carrot C2, lettuce C2 and lettuce C3 the source divided the harvest of the plot equally over the beds.
	Carrot failed on many plots from C3 on (no roots, weight of 0): yield is 0.
	N, P and K of the organic products are from the analysis of each batch; missing for C4, C5, C10 and some other batches.
	Soil was sampled after the carrot crop and is linked to it; the samples of February 2016 are linked to the first crop (lettuce C1).
	Pest and disease incidence is the percentage of the observed plants (3 to 8 per plot) with the pest or disease.
	MISSING
	Irrigation method; the crops got 45 to 55 L per bed per day.
	NOT PROCESSED
	Size of sampled carrots and lettuces, leaves per tomato plant, fruit firmness, and the size classes of the harvest.
	pH, C, Ca, Mg and Na of the organic products.
"

	uri <- "doi:10.18167/DVN1/CHZ81W"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "CIRAD; IRD",
		publication = "doi:10.1016/j.dib.2026.112456",
		project = "SOERE PRO",
		design = "completely randomized, 3 replicates",
		data_type = "experiment",
		treatment_vars = "OM_type;OM_amount;N_fertilizer;P_fertilizer;K_fertilizer",
		response_vars = "yield;yield_marketable;fwy_residue;plant_density",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 85
	)

	f1 <- ff[basename(ff) == "1_DATA_SOIL_SOERE-PRO_SENEGAL.xlsx"]
	f2 <- ff[basename(ff) == "2_DATA_FERTILIZATION_SOERE-PRO_SENEGAL.xlsx"]
	f3 <- ff[basename(ff) == "3_DATA_MANAGEMENT_SOERE-PRO_SENEGAL.xlsx"]
	f4 <- ff[basename(ff) == "4_DATA_CROP_CARROT_SOERE-PRO_SENEGAL.xlsx"]
	f5 <- ff[basename(ff) == "5_DATA_CROP_LETTUCE_SOERE-PRO_SENEGAL.xlsx"]
	f6 <- ff[basename(ff) == "6_DATA_CROP_TOMATO_SOERE-PRO_SENEGAL.xlsx"]

	nas <- c("", "NA", "na", "<QL", "no_thinning")
	r1 <- carobiner::read.excel(f1, sheet="data_SOIL", na=nas)
	# analysis and amounts of the organic and mineral fertilizers
	r2a <- carobiner::read.excel(f2, sheet="data_CHEM_PROPERTIES", na=nas)
	r2b <- carobiner::read.excel(f2, sheet="data_AMOUNT", na=nas)
	r3 <- carobiner::read.excel(f3, sheet="data_MANAGEMENT", na=nas)
	# harvest, moisture, and pests and diseases by crop
	r4a <- carobiner::read.excel(f4, sheet="data_CARROT_harvest", na=nas)
	r4b <- carobiner::read.excel(f4, sheet="data_CARROT_dry_weight", na=nas)
	r4c <- carobiner::read.excel(f4, sheet="data_CARROT_observations", na=nas)
	r5a <- carobiner::read.excel(f5, sheet="data_LETTUCE_harvest ", na=nas)
	r5b <- carobiner::read.excel(f5, sheet="data_LETTUCE_dry_weight", na=nas)
	r5c <- carobiner::read.excel(f5, sheet="data_LETTUCE_observations", na=nas)
	r6a <- carobiner::read.excel(f6, sheet="data_TOMATO_harvest", na=nas)
	r6b <- carobiner::read.excel(f6, sheet="data_TOMATO_dry_weight", na=nas)
	r6c <- carobiner::read.excel(f6, sheet="data_TOMATO_observations", na=nas)

	# composition of the organic products (mean if there was more than one batch for a crop)
	d2a <- data.frame(
		Cycle = r2a$Cycle,
		crop = tolower(r2a$Crop),
		product = tolower(r2a$Fertilizer_type),
		DM = as.numeric(r2a$DM) / 100,
		# g/kg and mg/kg of dry matter to fractions
		N = as.numeric(r2a$N_tot) / 1000,
		P = as.numeric(r2a$P_tot) / 1e6,
		K = as.numeric(r2a$K_tot) / 1e6
	)
	d2a <- aggregate(cbind(DM, N, P, K) ~ Cycle + crop + product, d2a, mean, na.rm=TRUE, na.action=na.pass)
	
	npk <- r2b$Amount_applied_chem_10_10_20
	urea <- r2b$Amount_applied_chem_urea
	sop <- r2b$Amount_applied_chem_K2SO4
	d2b <- data.frame(
		Cycle = r2b$Cycle,
		crop = tolower(r2b$Crop),
		treatment = r2b$Treatment,
		product = tolower(r2b$Fertilizer_type),
		npk = npk,
		topdressing = urea + sop,
		fertilizer_used = (npk + urea + sop) > 0,
		fertilizer_type = paste0(ifelse(npk > 0, "NPK;", ""), ifelse(urea > 0, "urea;", ""), ifelse(sop > 0, "SOP;", "")),
		fertilizer_amount = npk + urea + sop,
		N_fertilizer = npk * 0.10 + urea * 0.46,
		P_fertilizer = npk * 0.10 / 2.29,
		# the potassium sulfate had 51% K2O (Vermeire et al. 2026)
		K_fertilizer = (npk * 0.20 + sop * 0.51) / 1.2051,
		# tonnes of raw matter to kg
		OM_amount = r2b$Amount_applied_OWP * 1000
	)
	d2b$fertilizer_type <- sub(";$", "", d2b$fertilizer_type)
	d2b$fertilizer_type[d2b$fertilizer_type == ""] <- "none"
	d2b$OM_used <- d2b$OM_amount > 0
	d2b$OM_type <- c("sewage sludge (dried, municipal)", "poultry litter", "digestate", "none")[
		match(d2b$product, c("sewage_sludge", "poultry_litter", "digestate", "synthetic_fertilizer"))]
	d2 <- merge(d2b, d2a, by=c("Cycle", "crop", "product"), all.x=TRUE)
	d2$N_organic <- ifelse(d2$OM_used, d2$OM_amount * d2$DM * d2$N, 0)
	d2$P_organic <- ifelse(d2$OM_used, d2$OM_amount * d2$DM * d2$P, 0)
	d2$K_organic <- ifelse(d2$OM_used, d2$OM_amount * d2$DM * d2$K, 0)
	d2$product <- d2$DM <- d2$N <- d2$P <- d2$K <- NULL

	d3 <- data.frame(
		Cycle = r3$Cycle,
		crop = tolower(r3$Crop),
		planting_date = as.character(as.Date(r3$Date_sowing)),
		transplanting_date = as.character(as.Date(r3$Date_transplanting_or_thinning)),
		harvest_date = as.character(as.Date(r3$Harvest_date)),
		land_prep_date = as.character(as.Date(r3$Tillage_start_date)),
		OM_date = as.character(as.Date(r3$OWP_application_date)),
		npk_date = as.character(as.Date(r3$SF_application_date)),
		top_date = as.character(as.Date(r3$Date_chemical_complementation))
	)
	# for carrot this is the date of thinning
	d3$transplanting_date[d3$crop == "carrot"] <- NA

	# kg per bed of 8 m2
	d4 <- data.frame(
		Cycle = r4a$Cycle,
		crop = "carrot",
		treatment = r4a$Treatment,
		plot_id = r4a$Plot,
		bed = as.integer(r4a$Cropping_bed),
		plot_area = 8,
		yield = r4a$Tot_weight_carrots / 8 * 10000,
		yield_marketable = r4a$Weight_diam_sup_2cm / 8 * 10000,
		fwy_residue = r4a$Total_weight_leaves / 8 * 10000,
		plant_density = r4a$Tot_nb_carrots / 8 * 10000
	)
	d4b <- data.frame(
		Cycle = r4b$Cycle,
		plot_id = r4b$Plot,
		yield_moisture = r4b$Perc_hum_carrot_root
	)
	d4 <- merge(d4, d4b, by=c("Cycle", "plot_id"), all.x=TRUE)

	d5 <- data.frame(
		Cycle = r5a$Cycle,
		crop = "lettuce",
		treatment = r5a$Treatment,
		plot_id = r5a$Plot,
		bed = as.integer(r5a$Cropping_bed),
		plot_area = 8,
		yield = r5a$Tot_weight_lettuce / 8 * 10000,
		yield_marketable = r5a$Weight_headed / 8 * 10000,
		plant_density = r5a$Tot_nb_lettuce / 8 * 10000
	)
	d5b <- data.frame(
		Cycle = r5b$Cycle,
		plot_id = r5b$Plot,
		yield_moisture = r5b$Perc_hum_lettuce_leaves
	)
	d5 <- merge(d5, d5b, by=c("Cycle", "plot_id"), all.x=TRUE)

	# tomato: five weekly harvests of the 48 m2 with crops
	d6a <- data.frame(
		Cycle = r6a$Cycle,
		treatment = r6a$Treatment,
		plot_id = r6a$Plot,
		Harvest_nb = r6a$Harvest_nb,
		order = as.integer(sub("H", "", r6a$Harvest_nb)),
		date = as.character(as.Date(r6a$Date_harvest)),
		yield = (r6a$Cat1_tot_weight + r6a$Cat2_weight + r6a$Cat3_weight + r6a$Cat4_weight + r6a$Cat5_weight) / 48 * 10000,
		yield_marketable = r6a$Cat1_tot_weight / 48 * 10000,
		plant_density = r6a$Nb_plants / 48 * 10000
	)
	d6b <- data.frame(
		Cycle = r6b$Cycle,
		plot_id = r6b$Plot,
		Harvest_nb = r6b$Harvest_nb,
		yield_moisture = r6b$Perc_hum_tomato_fruit
	)
	d6 <- aggregate(cbind(yield, yield_marketable) ~ Cycle + treatment + plot_id, d6a, sum)
	d6 <- merge(d6, aggregate(plant_density ~ Cycle + plot_id, d6a, max), by=c("Cycle", "plot_id"), all.x=TRUE)
	d6 <- merge(d6, aggregate(yield_moisture ~ Cycle + plot_id, d6b, mean), by=c("Cycle", "plot_id"), all.x=TRUE)
	d6$crop <- "tomato"
	d6$plot_area <- 48

	d <- carobiner::bindr(d4, d5, d6)
	# digestate was not used in the first cycle; these rows have no data
	d <- d[!(d$Cycle == "C1" & d$treatment %in% c("D100", "D200")), ]
	d <- merge(d, d2, by=c("Cycle", "crop", "treatment"), all.x=TRUE)
	d <- merge(d, d3, by=c("Cycle", "crop"), all.x=TRUE)

	# NPK was given at transplanting or thinning; urea and potassium sulfate halfway through the season
	d$fertilizer_date <- ifelse(d$npk > 0 & d$topdressing > 0, paste(d$npk_date, d$top_date, sep=";"),
		ifelse(d$npk > 0, d$npk_date, ifelse(d$topdressing > 0, d$top_date, NA)))
	d$OM_date[!d$OM_used] <- NA
	d$npk <- d$topdressing <- d$npk_date <- d$top_date <- NULL

	d$variety <- c(tomato="Mongal", lettuce="Eden", carrot="Pamela +")[d$crop]
	d$yield_part <- c(tomato="fruit", lettuce="leaves", carrot="roots")[d$crop]
	d$yield_isfresh <- TRUE
	# Vermeire et al. (2026)
	d$plant_spacing <- c(tomato=50, lettuce=30, carrot=NA)[d$crop]
	d$row_spacing <- c(tomato=NA, lettuce=NA, carrot=25)[d$crop]
	d$land_prep_method <- "tillage"
	d$land_prep_implement <- "manual"
	d$weeding_done <- TRUE
	d$weeding_method <- "manual"
	d$pesticide_used <- FALSE
	d$irrigated <- TRUE

	# soil, sampled after carrot. C0 was sampled just before the first crop (lettuce)
	depth <- do.call(rbind, strsplit(r1$Depth_soil, "_"))
	long1 <- data.frame(
		trial_id = ifelse(r1$Cycle == "C0", "Sangalkam_C1_lettuce", paste0("Sangalkam_", r1$Cycle, "_carrot")),
		plot_id = r1$Plot,
		date = as.character(as.Date(r1$Date_sampling)),
		timing = ifelse(r1$Cycle == "C0", "before the experiment", "end of the rotation cycle"),
		depth_top = as.numeric(depth[,1]),
		depth_bottom = as.numeric(depth[,2]),
		soil_clay = r1$Clay,
		soil_silt_fine = r1$Fine_silt,
		soil_silt_coarse = r1$Coarse_silt,
		soil_silt = r1$Fine_silt + r1$Coarse_silt,
		soil_sand_fine = r1$Fine_sand,
		soil_sand_coarse = r1$Coarse_sand,
		soil_sand = r1$Fine_sand + r1$Coarse_sand,
		soil_pH = r1$pH_H2O,
		soil_pH_KCl = r1$pH_KCl,
		soil_NO3 = r1$N_NO3,
		soil_NH4 = r1$N_NH4,
		# g/kg to mg/kg
		soil_N_total = r1$N_tot * 1000,
		# g/kg to %
		soil_C_total = r1$C_tot / 10,
		soil_SOC = r1$C_org / 10,
		soil_P_total = r1$P_tot,
		soil_P = r1$P_avail,
		soil_Ca_exch = r1$Ca_exch,
		soil_Mg_exch = r1$Mg_exch,
		soil_Na_exch = r1$Na_exch,
		soil_K_exch = r1$K_exch,
		soil_CEC = r1$CEC
	)

	d$trial_id <- paste("Sangalkam", d$Cycle, d$crop, sep="_")
	d$Cycle <- NULL
	d$rep <- as.integer(sub(".*_", "", d$plot_id))

	# plots with bare soil, without crops since 2016, only have soil data
	bare <- unique(long1[grepl("^BS", long1$plot_id), c("trial_id", "plot_id")])
	bare$treatment <- bare$plot_id
	bare$crop <- "none"
	bare$yield_part <- "none"
	d <- carobiner::bindr(d, bare)
	d$record_id <- 1:nrow(d)

	d$crop_rotation <- ifelse(d$crop == "none", NA, "tomato;lettuce;carrot")
	d$country <- "Senegal"
	d$adm1 <- "Dakar"
	d$adm2 <- "Rufisque"
	d$location <- "Sangalkam"
	# 14d47'34" N, 17d13'30" W, 10 m (Vermeire et al. 2026)
	d$longitude <- -17.2250
	d$latitude <- 14.7928
	d$elevation <- 10
	d$geo_from_source <- TRUE
	d$soil_type <- "Arenosol"
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	# the individual tomato harvests
	long2 <- merge(d6a, d6b, by=c("Cycle", "plot_id", "Harvest_nb"), all.x=TRUE)
	long2$trial_id <- paste0("Sangalkam_", long2$Cycle, "_tomato")
	long2$timing <- paste("harvest", long2$order)
	long2 <- long2[, c("trial_id", "plot_id", "date", "timing", "order", "yield", "yield_marketable", "yield_moisture")]
	names(long2)[6:8] <- c("harvest_yield", "harvest_yield_marketable", "harvest_yield_moisture")

	# Percentage of the observed plants with a disease or pest (0 = absent, 1 = present, -1 = dead plant)
	incidence <- function(r, crop, date, v, type, value) {
		x <- as.numeric(r[[v]])
		x[x < 0] <- NA
		a <- aggregate(list(incidence = x * 100), list(trial_id = paste("Sangalkam", r$Cycle, crop, sep="_"), 
			plot_id = gsub("-", "_", r$Plot), date = date), mean, na.rm=TRUE)
		a <- a[!is.na(a$incidence), ]
		if (type == "pest") {
			a$pest_incidence <- as.integer(round(a$incidence))
			a$pest_species <- value
		} else {
			a$disease_incidence <- as.character(round(a$incidence))
			a$disease <- value
		}
		a$incidence <- NULL
		a
	}
	dat4 <- d3$harvest_date[match(paste(r4c$Cycle, "carrot"), paste(d3$Cycle, d3$crop))]
	dat5 <- d3$harvest_date[match(paste(r5c$Cycle, "lettuce"), paste(d3$Cycle, d3$crop))]
	dat6 <- as.character(as.Date(r6c$Observation_date))
	long3 <- carobiner::bindr(
		incidence(r4c, "carrot", dat4, "Powdery_mildew_leaves", "disease", "powdery mildew"),
		incidence(r4c, "carrot", dat4, "Alternaria_disease_leaves", "disease", "alternaria disease"),
		incidence(r4c, "carrot", dat4, "Nematodes_roots", "pest", "nematode"),
		incidence(r4c, "carrot", dat4, "Cuscuta_leaves", "pest", "Cuscuta"),
		incidence(r5c, "lettuce", dat5, "Leaf_miner", "pest", "leafminer"),
		incidence(r5c, "lettuce", dat5, "Brown_spots_leaves", "disease", "leaf spot"),
		incidence(r5c, "lettuce", dat5, "Nematodes_roots", "pest", "nematode"),
		incidence(r5c, "lettuce", dat5, "Root_necrosis", "disease", "root necrosis"),
		incidence(r6c, "tomato", dat6, "TYLCV", "disease", "tomato yellow leaf curl"),
		incidence(r6c, "tomato", dat6, "Bacterial_wilt", "disease", "bacterial wilt"),
		incidence(r6c, "tomato", dat6, "Alternaria_disease", "disease", "alternaria disease"),
		incidence(r6c, "tomato", dat6, "Bacterial_leaf_spot", "disease", "bacterial leaf spot"),
		incidence(r6c, "tomato", dat6, "Helicoverpa_armigera", "pest", "Helicoverpa armigera"),
		incidence(r6c, "tomato", dat6, "Tuta_absoluta", "pest", "Tuta absoluta"),
		incidence(r6c, "tomato", dat6, "Aleyrodoidea", "pest", "whitefly"),
		incidence(r6c, "tomato", dat6, "Mites", "pest", "mites"),
		incidence(r6c, "tomato", dat6, "Mealybug", "pest", "Pseudococcus viburni"),
		incidence(r6c, "tomato", dat6, "Nesidiocoris_tenuis", "pest", "Nesidiocoris tenuis"),
		incidence(r6c, "tomato", dat6, "Liriomyza_sp", "pest", "Liriomyza"),
		incidence(r6c, "tomato", dat6, "Aphids", "pest", "aphid"),
		incidence(r6c, "tomato", dat6, "Grasshopper", "pest", "grasshopper"),
		incidence(r6c, "tomato", dat6, "Thrips_sp", "pest", "thrips"),
		incidence(r6c, "tomato", dat6, "Caterpillars", "pest", "caterpillar"),
		incidence(r6c, "tomato", dat6, "Spodoptera_sp", "pest", "Spodoptera")
	)

	long <- carobiner::bindr(long1, long2, long3)

	soilmeta <- data.frame(variable="soil_P", method="Olsen")

	carobiner::write_files(path, meta, d, long=long, var_meta=soilmeta, issues=issues, notes=notes)
}
