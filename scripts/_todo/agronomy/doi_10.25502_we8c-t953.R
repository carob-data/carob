# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# herbicide_adjuvant (logical): was an adjuvant added to the post-emergence herbicide?
# weeding_dap: days after planting of the hoe weedings (";"-separated)

## NEW VALUES
# weed_species: "unidentified broadleaf" and "unidentified sedge", for weeds that were not identified to species

carob_script <- function(path) {

"
Evaluation of foramsulfuron-sodium + thiecarbazone-methyl + cyprosulfamide for post-emergence weed control in cassava (Onstation2018_Lagon_All_Loc_WeedSpecies)

Monsoon Active [foramsulfuron-sodium + thiecarbazone-methyl + cyprosulfamide ] was evaluated for post-emergence weed control cassava and cassava/maize intercrop for three years at six different sites across five States [Benue, Ogun, Osun, Oyo, and the Rivers States] in Nigeria. Monsoon was compared with Paraquat, a toxic herbicide already marked for de-registration in Nigeria. The evaluation included manual hoe weeding treatments. All post-emergence herbicides treatments in the assessment were applied under the canopy with a backpack spray fitted with a sprayhood. In 2020, a treatment where Monsoon was used under cassava canopy without a sprayhood was included in the assessment. All the trials were set up in a randomized complete block design and replicated four times. Cassava was monitored for injury. Treatment efficacy was assessed visually and from weed dry matter. Cassava and maize population at crop harvest and yield were assessed. The result showed that Monsoon was superior to Paraquat and manual hoe weeding in reducing weed pressure at most sites. Monsoon provided excellent control of major cassava weeds at all the sites. Monsoon did not affect crop stand negatively or depress cassava yield in both monocrop and intercropped plots. No crop injury was observed when Monsoon was applied under cassava canopy with or without a sprayhood at 7 to 8 weeks after planting cassava, indicating that Monsoon is suitable for post-emergence weed control in cassava and a potential replacement for Paraquat.
"

issues <- "
	The name and dose of the adjuvant that was used with Monsoon are not given.
	In 24 of 424 cases the sum over the species differs from the total density in doi:10.25502/rnbm-3x44/d.
"

notes <- "
	Weed density by species for the 120 plots of doi:10.25502/rnbm-3x44/d, which has yield and weed control; merge with plot_id.
	Missing: yield, planting_date, harvest_date (see doi:10.25502/rnbm-3x44/d); variety, fertilizer and irrigated are not reported.
	There is one record per plot; the density of each weed species is in the long table. DAP is weeks after planting times 7.
	Coordinates are from doi:10.25502/rnbm-3x44/d.
	Spelling errors in the names of the weed species were corrected.
	The pre-emergence herbicide is assumed to be applied at planting (herbicide_timing is 0).
	Cyprosulfamide in Monsoon Active is a safener; it is not included in herbicide_product.
	A species that is not listed for a plot was not observed.
"

	uri <- "doi:10.25502/we8c-t953"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "Evaluate Monsoon Active for post-emergency weed control in cassava in 5 locations in Nigeria",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "herbicide_product;herbicide_product_dose;weeding_times",
		response_vars = "weed_density",
		related_to = "agronomy:doi_10.25502_rnbm-3x44_d",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 100
	)

	f1 <- ff[basename(ff) == "onstation2018_lagon_all_loc_weedspecies_datafile_rft.csv"]
	r1 <- read.csv(f1, na.strings=c("", " ", "NA"))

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

	# coordinates from doi:10.25502/rnbm-3x44/d
	sites <- data.frame(
		Site = c("UAM", "FUNAAB", "AgoOwu", "IITAIbadan", "Onne"),
		location = c("Makurdi", "Abeokuta", "Ago-Owu", "Ibadan", "Onne"),
		site = c("UAM", "FUNAAB", "Ago-Owu", "IITA", "Onne"),
		latitude = c(7.87694, 7.23390, 7.26189, 7.59194, 4.72002),
		longitude = c(8.81639, 3.44490, 4.27013, 3.88342, 7.17646)
	)

	d <- data.frame(
		plot_id = r1$UniqueID,
		country = "Nigeria",
		adm1 = r1$Loc,
		Site = r1$Site,
		geo_from_source = FALSE,
		geo_source = "doi:10.25502/rnbm-3x44/d",
		geo_uncertainty = 500,
		rep = as.integer(r1$Rep),
		treatment = r1$Treatment,
		# week of the post-emergence weed control
		week = r1$PostApplWAT,
		crop = "cassava",
		intercropped = FALSE,
		intercrops = "none",
		yield_part = "roots",
		stress = "weeds",
		on_farm = FALSE,
		is_survey = FALSE
	)
	# one record per plot
	d <- unique(d)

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

	species <- trimws(r1$WeedSpecies)
	# correct the spelling; "sp." for genera
	species <- carobiner::replace_values(species, c(
		"Aspilla africana" = "Aspilia africana", "Calapogonium mucunoides" = "Calopogonium mucunoides",
		"Corchorus olitorus" = "Corchorus olitorius", "Acmella branchglossa" = "Acmella brachyglossa",
		"Amarantus spinosus" = "Amaranthus spinosus", "Cochorus spp" = "Corchorus sp.",
		"Euphorpia heterophylla" = "Euphorbia heterophylla", "Euphorpia hyssopifolia" = "Euphorbia hyssopifolia",
		"Heterostis rotundifolia" = "Heterotis rotundifolia", "Ipomea involucrata" = "Ipomoea involucrata",
		"Lufa cylindrical" = "Luffa cylindrica", "Mariscus alternifolia" = "Mariscus alternifolius",
		"Merremia aequptia" = "Merremia aegyptia", "Mitracarpus vilosus" = "Mitracarpus villosus",
		"Mormodica spp" = "Momordica sp.", "Pasplum scrobiculatum" = "Paspalum scrobiculatum",
		"Phyllantus amarus" = "Phyllanthus amarus", "Similax sp" = "Smilax sp.",
		"Pennisetum pedunculatum" = "Pennisetum pedicellatum", "Physalis unguiculata" = "Physalis angulata",
		"Tridax pocumbens" = "Tridax procumbens"
	))
	species <- gsub(" spp?$", " sp.", species)
	species <- carobiner::replace_values(species, c("Sedges" = "unidentified sedge", "Unidentified broadleaf" = "unidentified broadleaf"))

	dlong <- list()
	# weeks after planting
	for (w in c(4, 6, 8, 10, 12)) {
		# from m-2 to ha-1
		dlong[[w]] <- data.frame(plot_id = r1$UniqueID, DAP = as.integer(7 * w), weed_species = species,
			weed_density = 10000 * r1[[sprintf("Wddenm2_%02dWAP", w)]])
	}
	dlong <- do.call(rbind, dlong)
	dlong <- merge(d[, c("plot_id", "record_id")], dlong[!is.na(dlong$weed_density), ], by="plot_id")
	dlong$plot_id <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
