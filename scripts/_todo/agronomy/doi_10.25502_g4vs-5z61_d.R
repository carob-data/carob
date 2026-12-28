# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# weeding_dap: days after planting of the hoe weedings (";"-separated)
# marketable_root_density: number of marketable storage roots at harvest (/ha)
# emerged_density: number of emerged plants (/ha)
# weed_control: effectiveness of the weed control as scored in the field (%)

## NEW VALUES
# weed_species: "all weeds"; and "broadleaf", "grass" and "sedge" (classes of weeds)

carob_script <- function(path) {

"
Evaluation of foramsulfuron-sodium + thiecarbazone-methyl + cyprosulfamide for post-emergence weed control in cassava (Onstation2019_Lagon_All_Locations)

Monsoon Active [foramsulfuron-sodium + thiecarbazone-methyl + cyprosulfamide ] was evaluated for post-emergence weed control cassava and cassava/maize intercrop for three years at six different sites across five States [Benue, Ogun, Osun, Oyo, and the Rivers States] in Nigeria. Monsoon was compared with Paraquat, a toxic herbicide already marked for de-registration in Nigeria. The evaluation included manual hoe weeding treatments. All post-emergence herbicides treatments in the assessment were applied under the canopy with a backpack spray fitted with a sprayhood. In 2020, a treatment where Monsoon was used under cassava canopy without a sprayhood was included in the assessment. All the trials were set up in a randomized complete block design and replicated four times. Cassava was monitored for injury. Treatment efficacy was assessed visually and from weed dry matter. Cassava and maize population at crop harvest and yield were assessed. The result showed that Monsoon was superior to Paraquat and manual hoe weeding in reducing weed pressure at most sites. Monsoon provided excellent control of major cassava weeds at all the sites. Monsoon did not affect crop stand negatively or depress cassava yield in both monocrop and intercropped plots. No crop injury was observed when Monsoon was applied under cassava canopy with or without a sprayhood at 7 to 8 weeks after planting cassava, indicating that Monsoon is suitable for post-emergence weed control in cassava and a potential replacement for Paraquat.
"

issues <- "
	Yields of untreated intercrop plots at IITA are implausible: 22 to 28 t/ha with 0% weed control.
	The week of the post-emergence weed control is missing for 9 of the 23 combinations of trial and treatment that had one.
	The dose of paraquat is not given.
"

notes <- "
	Missing: variety, fertilizer, irrigated and plot size are not reported; no paper about these trials was found.
	The intercrop and the monocrop are separate trials, with different treatments.
	There are two records for each intercrop plot, one for cassava and one for maize.
	The yield of 0 is kept; no plants survived in this plot without weed control.
	The pre-emergence herbicide is assumed to be applied at planting (herbicide_timing is 0).
	herbicide_timing and weeding_dap have the known times only; the week is missing for some trials.
	The long table has weed control, density and dry weight (for the cassava records) and the number of emerged plants.
	DAP is the number of weeks after planting times 7.
	Cyprosulfamide in Monsoon Active is a safener; it is not included in herbicide_product.
	fwy_stems is fresh weight, as in the dictionary of the 2020 trials (doi:10.25502/drav-rw21).
	doi:10.25502/yk2e-ny35/d has the weed density by species for the same plots; merge with plot_id.
"

	uri <- "doi:10.25502/g4vs-5z61/d"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "Evaluate Monsoon Active for post-emergency weed control in cassava in 5 locations in Nigeria",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "herbicide_product;herbicide_product_dose;weeding_times",
		response_vars = "yield;fwy_stems;fwy_cobs;plant_density;stem_density;marketable_root_density;weed_control;dmy_weeds;weed_density",
		related_to = "agronomy:doi_10.25502_yk2e-ny35_d",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "onstation2019_lagon_all_locations_datafile_rft.csv"]
	r1 <- read.csv(f1, na.strings=c("", " ", "NA"))

	# Lagon (1.25 L/ha) is isoxaflutole and aclonifene; Monsoon Active (1.5 or 3 L/ha) is foramsulfuron
	# and thiencarbazone-methyl. The doses are in ml/ha
	trts <- data.frame(
		treatment = c("1HW/MonAct1.5", "1HW/MonAct3.0", "2HW/2HWeed", "3HW/3HWeed", "Lag/1HWeed", "Lag/MonAct1.5", "Lag/Paraqt", "Unt/Untrtd"),
		herbicide_product = c("foramsulfuron;thiencarbazone-methyl", "foramsulfuron;thiencarbazone-methyl", "none", "none",
			"isoxaflutole;aclonifene", "isoxaflutole;aclonifene;foramsulfuron;thiencarbazone-methyl",
			"isoxaflutole;aclonifene;paraquat dichloride", "none"),
		herbicide_product_dose = c("1500;1500", "3000;3000", "0", "0", "1250;1250", "1250;1250;1500;1500", "1250;1250;unknown", "0"),
		herbicide_times = c(1L, 1L, 0L, 0L, 1L, 2L, 2L, 0L),
		weeding_times = c(1L, 1L, 2L, 3L, 1L, 0L, 0L, 0L)
	)

	sites <- data.frame(
		Site = c("Ucha_Makurdi", "FUNAAB", "AgoOwu", "IITA", "Onne"),
		location = c("Makurdi", "Abeokuta", "Ago-Owu", "Ibadan", "Onne"),
		site = c("Ucha", "FUNAAB", "Ago-Owu", "IITA", "Onne")
	)

	d <- data.frame(
		plot_id = r1$UniqueID,
		country = "Nigeria",
		adm1 = r1$Loc,
		Site = r1$Site,
		latitude = r1$Lat,
		longitude = r1$Long,
		geo_from_source = TRUE,
		rep = as.integer(r1$Rep),
		treatment = r1$Treatment,
		# week of the post-emergence weed control
		week = r1$PostApplWAT,
		crop = "cassava",
		intercropped = r1$CropSystem == "Intercrop",
		intercrops = ifelse(r1$CropSystem == "Intercrop", "maize", "none"),
		planting_date = as.character(as.Date(r1$Date_Planted_Cas, "%m/%d/%Y")),
		harvest_date = as.character(as.Date(r1$Date_Harvested_Cas, "%m/%d/%Y")),
		plant_density = r1$Standha_Cas,
		stem_density = r1$Stemha_Cas,
		# from t/ha to kg/ha
		fwy_stems = r1$Wtstemtha * 1000,
		yield = r1$RootYldtha * 1000,
		yield_part = "roots",
		yield_isfresh = TRUE,
		marketable_root_density = r1$NoOkRootsha,
		stress = "weeds",
		on_farm = FALSE,
		is_survey = FALSE
	)

	m <- data.frame(
		d[, c("plot_id", "country", "adm1", "Site", "latitude", "longitude", "geo_from_source", "rep", "treatment", "week",
			"intercropped", "stress", "on_farm", "is_survey")],
		crop = "maize",
		intercrops = "cassava",
		planting_date = as.character(as.Date(r1$Date_Planted_Mz, "%m/%d/%Y")),
		harvest_date = as.character(as.Date(r1$Date_Harvested_Mz, "%m/%d/%Y")),
		plant_density = r1$MzStandCount_ha,
		# from t/ha to kg/ha
		fwy_cobs = r1$FrshCobYld_tha * 1000,
		yield = r1$MzGrainYld_tha * 1000,
		yield_part = "grain",
		yield_moisture = 12
	)
	d <- carobiner::bindr(d, m[m$intercropped, ])

	d <- merge(d, trts, by="treatment")
	d <- merge(d, sites, by="Site")
	d$trial_id <- paste0(d$site, "_2019_", ifelse(d$intercropped, "intercrop", "monocrop"))
	d$record_id <- 1:nrow(d)

	d$herbicide_used <- d$herbicide_product != "none"
	pre <- grepl("^Lag", d$treatment)
	post <- grepl("MonAct|Paraqt", d$treatment)
	d$herbicide_timing <- ifelse(pre, "0", NA)
	i <- post & !is.na(d$week)
	d$herbicide_timing[i] <- ifelse(pre[i], paste0("0;", 7 * d$week[i]), 7 * d$week[i])
	# from the abstract; for the post-emergence herbicides
	d$herbicide_implement <- ifelse(post, "backpack sprayer", NA)

	d$weeding_done <- d$weeding_times > 0
	d$weeding_method <- ifelse(d$weeding_done, "manual", "none")
	d$weeding_implement <- ifelse(d$weeding_done, "hoe", "none")
	d$weeding_dap <- NA
	i <- d$treatment == "Lag/1HWeed"
	d$weeding_dap[i] <- 7 * d$week[i]
	d$weeding_dap[d$treatment %in% c("1HW/MonAct1.5", "1HW/MonAct3.0")] <- "28"
	d$weeding_dap[d$weeding_times == 2] <- "28;56"
	d$weeding_dap[d$weeding_times == 3] <- "28;56;84"

	d$week <- d$Site <- NULL

	n <- nrow(r1)
	control <- density <- biomass <- list()
	# weeks after planting
	for (w in c(4, 6, 8, 10, 12, 15)) {
		wap <- sprintf("%02dWAP", w)
		control[[wap]] <- data.frame(plot_id = rep(r1$UniqueID, 4), DAP = as.integer(7 * w),
			weed_species = rep(c("all weeds", "broadleaf", "grass", "sedge"), each=n),
			weed_control = unlist(r1[paste0(c("TWControl_", "Broadleaf_", "Grass_", "Sedge_"), wap)]))
		# from m-2 to ha-1
		density[[wap]] <- data.frame(plot_id = r1$UniqueID, DAP = as.integer(7 * w), weed_species = "all weeds",
			weed_density = 10000 * r1[[paste0("Wddenm2_", wap)]])
		# from g/m2 to kg/ha
		biomass[[wap]] <- data.frame(plot_id = rep(r1$UniqueID, 3), DAP = as.integer(7 * w),
			weed_species = rep(c("broadleaf", "grass", "sedge"), each=n),
			dmy_weeds = 10 * unlist(r1[paste0(c("Broadleaf_gm2_", "Grass_gm2_", "Sedge_gm2_"), wap)]))
	}

	control <- do.call(rbind, control)
	density <- do.call(rbind, density)
	biomass <- do.call(rbind, biomass)
	dweeds <- merge(control, density, by=c("plot_id", "DAP", "weed_species"), all=TRUE)
	dweeds <- merge(dweeds, biomass, by=c("plot_id", "DAP", "weed_species"), all=TRUE)

	dweeds$crop <- "cassava"

	demerged <- data.frame(
		plot_id = rep(r1$UniqueID, 7),
		crop = rep(c("cassava", "maize"), c(4 * n, 3 * n)),
		DAP = rep(as.integer(7 * c(2, 4, 6, 8, 2, 4, 6)), each=n),
		emerged_density = c(r1$CasSprt_ha_02WAP, r1$CasSprt_ha_04WAP, r1$CasSprt_ha_06WAP, r1$CasSprt_ha_08WAP,
			r1$MzGerm_ha_02WAP, r1$MzGerm_ha_04WAP, r1$MzGerm_ha_06WAP)
	)

	dlong <- carobiner::bindr(dweeds, demerged)
	i <- rowSums(!is.na(dlong[, c("weed_control", "weed_density", "dmy_weeds", "emerged_density")])) > 0
	dlong <- merge(d[, c("plot_id", "crop", "record_id")], dlong[i, ], by=c("plot_id", "crop"))
	dlong$plot_id <- dlong$crop <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
