# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# herbicide_adjuvant (logical): was an adjuvant added to the post-emergence herbicide?
# weeding_dap: days after planting of the hoe weedings (";"-separated)
# marketable_root_density: number of marketable storage roots at harvest (/ha)
# emerged_density: number of emerged plants (/ha)
# weed_control: effectiveness of the weed control as scored in the field (%)

## NEW VALUES
# weed_species: "all weeds"; and "broadleaf", "grass" and "sedge" (classes of weeds)

carob_script <- function(path) {

"
Evaluation of foramsulfuron-sodium + thiecarbazone-methyl + cyprosulfamide for post-emergence weed control in cassava (Onstation2018_Lagon_All_Locations)

Monsoon Active [foramsulfuron-sodium + thiecarbazone-methyl + cyprosulfamide ] was evaluated for post-emergence weed control cassava and cassava/maize intercrop for three years at six different sites across five States [Benue, Ogun, Osun, Oyo, and the Rivers States] in Nigeria. Monsoon was compared with Paraquat, a toxic herbicide already marked for de-registration in Nigeria. The evaluation included manual hoe weeding treatments. All post-emergence herbicides treatments in the assessment were applied under the canopy with a backpack spray fitted with a sprayhood. In 2020, a treatment where Monsoon was used under cassava canopy without a sprayhood was included in the assessment. All the trials were set up in a randomized complete block design and replicated four times. Cassava was monitored for injury. Treatment efficacy was assessed visually and from weed dry matter. Cassava and maize population at crop harvest and yield were assessed. The result showed that Monsoon was superior to Paraquat and manual hoe weeding in reducing weed pressure at most sites. Monsoon provided excellent control of major cassava weeds at all the sites. Monsoon did not affect crop stand negatively or depress cassava yield in both monocrop and intercropped plots. No crop injury was observed when Monsoon was applied under cassava canopy with or without a sprayhood at 7 to 8 weeks after planting cassava, indicating that Monsoon is suitable for post-emergence weed control in cassava and a potential replacement for Paraquat.
"

issues <- "
	The name and dose of the adjuvant that was used with Monsoon are not given.
	The coordinates of the IITA site are 11 km north of the IITA campus, near Ijaye.
"

notes <- "
	Missing: variety, fertilizer, irrigated and plot size are not reported; no paper about these trials was found.
	The planting year at IITA was changed from 2019 to 2018; the trial is from 2018 and was harvested in July 2019.
	Yields of 0 are kept; no plants survived in these plots without weed control.
	The pre-emergence herbicide is assumed to be applied at planting (herbicide_timing is 0).
	The long table has weed control, density and dry weight, and the number of emerged cassava plants.
	DAP is the number of weeks after planting times 7.
	Cyprosulfamide in Monsoon Active is a safener; it is not included in herbicide_product.
	fwy_stems is fresh weight, as in the dictionary of the 2020 trials (doi:10.25502/drav-rw21).
	doi:10.25502/we8c-t953 has the weed density by species for the same plots; merge with plot_id.
"

	uri <- "doi:10.25502/rnbm-3x44/d"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "Evaluate Monsoon Active for post-emergency weed control in cassava in 5 locations in Nigeria",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "herbicide_product;herbicide_product_dose;weeding_times",
		response_vars = "yield;fwy_stems;plant_density;stem_density;marketable_root_density;weed_control;dmy_weeds;weed_density",
		related_to = "agronomy:doi_10.25502_we8c-t953",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "onstation2018_lagon_all_locations_datafile_rft.csv"]
	r1 <- read.csv(f1, na.strings=c("", " ", "NA"))
	# empty rows at the end
	r1 <- r1[!is.na(r1$UniqueID), ]

	# Lagon (1.25 L/ha) is isoxaflutole and aclonifene; Lifeline (1.6 L/ha) is glufosinate-ammonium;
	# Monsoon Active (1.5 L/ha) is foramsulfuron and thiencarbazone-methyl. The doses are in ml/ha
	trts <- data.frame(
		treatment = c("2HW/2HWeed", "3HW/3HWeed", "Lag/1HWeed", "Lag/Liflin", "Lag/Mon+Adj", "Unt/Untrtd"),
		herbicide_product = c("none", "none", "isoxaflutole;aclonifene", "isoxaflutole;aclonifene;glufosinate-ammonium",
			"isoxaflutole;aclonifene;foramsulfuron;thiencarbazone-methyl", "none"),
		herbicide_product_dose = c("0", "0", "1250;1250", "1250;1250;1600", "1250;1250;1500;1500", "0"),
		herbicide_adjuvant = c(FALSE, FALSE, FALSE, FALSE, TRUE, FALSE),
		herbicide_times = c(0L, 0L, 1L, 2L, 2L, 0L),
		weeding_times = c(2L, 3L, 1L, 0L, 0L, 0L)
	)

	sites <- data.frame(
		Site = c("UAM", "FUNAAB", "AgoOwu", "IITAIbadan", "Onne"),
		location = c("Makurdi", "Abeokuta", "Ago-Owu", "Ibadan", "Onne"),
		site = c("UAM", "FUNAAB", "Ago-Owu", "IITA", "Onne")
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
		intercropped = FALSE,
		intercrops = "none",
		planting_date = as.character(as.Date(r1$Date_Planted_Cas, "%d/%m/%Y")),
		harvest_date = as.character(as.Date(r1$Date_Harvested_Cas, "%d/%m/%Y")),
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

	# error in the year
	d$planting_date[d$planting_date == "2019-06-05"] <- "2018-06-05"

	d <- merge(d, trts, by="treatment")
	d <- merge(d, sites, by="Site")
	d$trial_id <- paste0(d$site, "_2018")
	d$record_id <- 1:nrow(d)

	d$herbicide_used <- d$herbicide_product != "none"
	d$herbicide_timing <- c(NA, "0", "0")[d$herbicide_times + 1]
	i <- d$herbicide_times == 2
	d$herbicide_timing[i] <- paste0("0;", 7 * d$week[i])
	# from the abstract; for the post-emergence herbicides
	d$herbicide_implement <- ifelse(i, "backpack sprayer", NA)

	d$weeding_done <- d$weeding_times > 0
	d$weeding_method <- ifelse(d$weeding_done, "manual", "none")
	d$weeding_implement <- ifelse(d$weeding_done, "hoe", "none")
	d$weeding_dap <- NA
	d$weeding_dap[d$weeding_times == 1] <- 7 * d$week[d$weeding_times == 1]
	d$weeding_dap[d$weeding_times == 2] <- "28;56"
	d$weeding_dap[d$weeding_times == 3] <- "28;56;84"

	d$week <- d$Site <- NULL

	n <- nrow(r1)
	control <- density <- biomass <- list()
	# weeks after planting
	for (w in c(4, 6, 8, 10, 12)) {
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
	biomass[["15WAP"]] <- data.frame(plot_id = r1$UniqueID, DAP = 105L, weed_species = "all weeds",
		dmy_weeds = 10 * r1$WeedBMass_gm2_15WAP)

	control <- do.call(rbind, control)
	density <- do.call(rbind, density)
	biomass <- do.call(rbind, biomass)
	dweeds <- merge(control, density, by=c("plot_id", "DAP", "weed_species"), all=TRUE)
	dweeds <- merge(dweeds, biomass, by=c("plot_id", "DAP", "weed_species"), all=TRUE)

	demerged <- data.frame(plot_id = rep(r1$UniqueID, 3), DAP = rep(c(14L, 28L, 42L), each=n),
		emerged_density = c(r1$CasSprt_ha_02WAP, r1$CasSprt_ha_04WAP, r1$CasSprt_ha_06WAP))

	dlong <- carobiner::bindr(dweeds, demerged)
	i <- rowSums(!is.na(dlong[, c("weed_control", "weed_density", "dmy_weeds", "emerged_density")])) > 0
	dlong <- merge(d[, c("plot_id", "record_id")], dlong[i, ], by="plot_id")
	dlong$plot_id <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
