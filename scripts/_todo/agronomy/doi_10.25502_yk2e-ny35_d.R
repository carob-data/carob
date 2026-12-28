# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# weeding_dap: days after planting of the hoe weedings (";"-separated)

## NEW VALUES
# weed_species: "unidentified sedge", for weeds that were not identified to species

carob_script <- function(path) {

"
Evaluation of foramsulfuron-sodium + thiecarbazone-methyl + cyprosulfamide for post-emergence weed control in cassava (Onstation2019_Lagon_All_Locs_WdSpecies)

Monsoon Active [foramsulfuron-sodium + thiecarbazone-methyl + cyprosulfamide ] was evaluated for post-emergence weed control cassava and cassava/maize intercrop for three years at six different sites across five States [Benue, Ogun, Osun, Oyo, and the Rivers States] in Nigeria. Monsoon was compared with Paraquat, a toxic herbicide already marked for de-registration in Nigeria. The evaluation included manual hoe weeding treatments. All post-emergence herbicides treatments in the assessment were applied under the canopy with a backpack spray fitted with a sprayhood. In 2020, a treatment where Monsoon was used under cassava canopy without a sprayhood was included in the assessment. All the trials were set up in a randomized complete block design and replicated four times. Cassava was monitored for injury. Treatment efficacy was assessed visually and from weed dry matter. Cassava and maize population at crop harvest and yield were assessed. The result showed that Monsoon was superior to Paraquat and manual hoe weeding in reducing weed pressure at most sites. Monsoon provided excellent control of major cassava weeds at all the sites. Monsoon did not affect crop stand negatively or depress cassava yield in both monocrop and intercropped plots. No crop injury was observed when Monsoon was applied under cassava canopy with or without a sprayhood at 7 to 8 weeks after planting cassava, indicating that Monsoon is suitable for post-emergence weed control in cassava and a potential replacement for Paraquat.
"

issues <- "
	The dose of paraquat is not given.
	The sum over the species differs from the total in doi:10.25502/g4vs-5z61/d for two plots at Ucha.
"

notes <- "
	Weed density by species for the 184 plots of doi:10.25502/g4vs-5z61/d, which has yield and weed control; merge with plot_id.
	Missing: yield, planting_date, harvest_date (see doi:10.25502/g4vs-5z61/d); variety, fertilizer and irrigated are not reported.
	There is one record per plot; the density of each weed species is in the long table. DAP is weeks after planting times 7.
	The names of four columns are in the wrong order; PlotNo has the pre-emergence treatment, Replicate the post-emergence
	treatment, Pretreat the plot number and Posttreat the replicate. This was checked with doi:10.25502/g4vs-5z61/d.
	Treatment Lag/MonAct is Lag/MonAct1.5 in doi:10.25502/g4vs-5z61/d; the latter name is used.
	herbicide_timing has the pre-emergence application only (0, assumed); some of the post-emergence weeks are in doi:10.25502/g4vs-5z61/d.
	The crop is cassava for all records; the intercrop plots also have maize.
	Coordinates are from doi:10.25502/g4vs-5z61/d.
	Nine rows without UniqueID are from plot 301 of the monocrop trial at Ago-Owu (OsBy19Mn301).
	Spelling errors in the names of the weed species were corrected.
	Cyprosulfamide in Monsoon Active is a safener; it is not included in herbicide_product.
	A species that is not listed for a plot was not observed.
"

	uri <- "doi:10.25502/yk2e-ny35/d"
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
		related_to = "agronomy:doi_10.25502_g4vs-5z61_d",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 100
	)

	f1 <- ff[basename(ff) == "onstation2019_lagon_all_locs_wdspecies_datafile_rft.csv"]
	r1 <- read.csv(f1, na.strings=c("", " ", "NA"))
	# nine rows of plot 301 of the monocrop trial at Ago-Owu do not have an identifier
	r1$UniqueID[is.na(r1$UniqueID)] <- "OsBy19Mn301"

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

	# coordinates from doi:10.25502/g4vs-5z61/d
	sites <- data.frame(
		Site = c("Ucha_Makurdi", "Ucha_Makurdi", "FUNAAB", "FUNAAB", "AgoOwu", "AgoOwu", "IITA", "IITA", "Onne"),
		intercropped = c(TRUE, FALSE, TRUE, FALSE, TRUE, FALSE, TRUE, FALSE, FALSE),
		location = c("Makurdi", "Makurdi", "Abeokuta", "Abeokuta", "Ago-Owu", "Ago-Owu", "Ibadan", "Ibadan", "Onne"),
		site = c("Ucha", "Ucha", "FUNAAB", "FUNAAB", "Ago-Owu", "Ago-Owu", "IITA", "IITA", "Onne"),
		latitude = c(7.7786, 7.7794, 7.2341, 7.2339, 7.2619, 7.2619, 7.4918, 7.4918, 4.72),
		longitude = c(8.6244, 8.6239, 3.445, 3.4453, 4.2701, 4.2701, 3.9087, 3.9087, 7.1765)
	)

	d <- data.frame(
		plot_id = r1$UniqueID,
		country = "Nigeria",
		adm1 = r1$Loc,
		Site = r1$Site,
		geo_from_source = FALSE,
		geo_source = "doi:10.25502/g4vs-5z61/d",
		geo_uncertainty = 500,
		# the column names are shifted
		rep = as.integer(r1$Posttreat),
		treatment = r1$Treatment,
		crop = "cassava",
		intercropped = r1$Cropsystem == "Intercrop",
		intercrops = ifelse(r1$Cropsystem == "Intercrop", "maize", "none"),
		yield_part = "roots",
		stress = "weeds",
		on_farm = FALSE,
		is_survey = FALSE
	)
	# one record per plot
	d <- unique(d)
	d$treatment[d$treatment == "Lag/MonAct"] <- "Lag/MonAct1.5"

	d <- merge(d, trts, by="treatment")
	d <- merge(d, sites, by=c("Site", "intercropped"))
	d$trial_id <- paste0(d$site, "_2019_", ifelse(d$intercropped, "intercrop", "monocrop"))
	d$record_id <- 1:nrow(d)

	d$herbicide_used <- d$herbicide_product != "none"
	d$herbicide_timing <- ifelse(grepl("^Lag", d$treatment), "0", NA)
	# from the abstract; for the post-emergence herbicides
	d$herbicide_implement <- ifelse(grepl("MonAct|Paraqt", d$treatment), "backpack sprayer", NA)

	d$weeding_done <- d$weeding_times > 0
	d$weeding_method <- ifelse(d$weeding_done, "manual", "none")
	d$weeding_implement <- ifelse(d$weeding_done, "hoe", "none")
	d$weeding_dap <- NA
	d$weeding_dap[d$treatment %in% c("1HW/MonAct1.5", "1HW/MonAct3.0")] <- "28"
	d$weeding_dap[d$weeding_times == 2] <- "28;56"
	d$weeding_dap[d$weeding_times == 3] <- "28;56;84"

	d$Site <- NULL

	species <- trimws(r1$WeedSpecies)
	# correct the spelling; "sp." for genera
	species <- carobiner::replace_values(species, c(
		"Aspilla africana" = "Aspilia africana", "Calapogonium mucunoides" = "Calopogonium mucunoides",
		"Corchorus olitorus" = "Corchorus olitorius", "Acmella branchglossa" = "Acmella brachyglossa",
		"Amarantus spinosus" = "Amaranthus spinosus", "Dioda spp" = "Diodia sp.",
		"Euphorpia heterophylla" = "Euphorbia heterophylla", "Gomephrena celosiodes" = "Gomphrena celosioides",
		"Heterostis rotundifolia" = "Heterotis rotundifolia", "Ipomea involucrata" = "Ipomoea involucrata",
		"Linderia sp" = "Lindernia sp.", "Lufa cylindrical" = "Luffa cylindrica",
		"Mariscus alternifolia" = "Mariscus alternifolius", "Mitracarpus vilosus" = "Mitracarpus villosus",
		"Mormodica spp" = "Momordica sp.", "Pasplum scrobiculatum" = "Paspalum scrobiculatum",
		"Phyllantus amarus" = "Phyllanthus amarus", "Tridax pocumbens" = "Tridax procumbens",
		"Veronia spp" = "Vernonia sp.", "Setaria longitudinal" = "Setaria longiseta",
		"Physalis unguiculata" = "Physalis angulata"
	))
	species <- gsub(" spp?$", " sp.", species)
	species <- carobiner::replace_values(species, "Sedges", "unidentified sedge")

	dlong <- list()
	# weeks after planting
	for (w in c(4, 6, 8, 10, 12, 15)) {
		# from m-2 to ha-1
		dlong[[w]] <- data.frame(plot_id = r1$UniqueID, DAP = as.integer(7 * w), weed_species = species,
			weed_density = 10000 * r1[[sprintf("Wddenm2_%02dWAP", w)]])
	}
	dlong <- do.call(rbind, dlong)
	dlong <- merge(d[, c("plot_id", "record_id")], dlong[!is.na(dlong$weed_density), ], by="plot_id")
	dlong$plot_id <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
