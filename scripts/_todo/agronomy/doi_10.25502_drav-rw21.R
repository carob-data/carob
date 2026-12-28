# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# marketable_root_density: number of marketable storage roots at harvest (/ha)
# emerged_density: number of emerged plants (/ha)
# weed_control: effectiveness of the weed control as scored in the field (%)
# weed_code: code of the source for weeds without a name (weed_species is "unknown")


carob_script <- function(path) {

"
Evaluation of foramsulfuron-sodium + thiecarbazone-methyl + cyprosulfamide for post-emergence weed control in cassava (Bayer_trials_on_Monsoon)

Monsoon Active [foramsulfuron-sodium + thiecarbazone-methyl + cyprosulfamide ] was evaluated for post-emergence weed control cassava and cassava/maize intercrop for three years at six different sites across five States [Benue, Ogun, Osun, Oyo, and the Rivers States] in Nigeria. Monsoon was compared with Paraquat, a toxic herbicide already marked for de-registration in Nigeria. The evaluation included manual hoe weeding treatments. All post-emergence herbicides treatments in the assessment were applied under the canopy with a backpack spray fitted with a sprayhood. In 2020, a treatment where Monsoon was used under cassava canopy without a sprayhood was included in the assessment. All the trials were set up in a randomized complete block design and replicated four times. Cassava was monitored for injury. Treatment efficacy was assessed visually and from weed dry matter. Cassava and maize population at crop harvest and yield were assessed. The result showed that Monsoon was superior to Paraquat and manual hoe weeding in reducing weed pressure at most sites. Monsoon provided excellent control of major cassava weeds at all the sites. Monsoon did not affect crop stand negatively or depress cassava yield in both monocrop and intercropped plots. No crop injury was observed when Monsoon was applied under cassava canopy with or without a sprayhood at 7 to 8 weeks after planting cassava, indicating that Monsoon is suitable for post-emergence weed control in cassava and a potential replacement for Paraquat.
"

issues <- "
	The treatments are only given as codes (1 to 8); their meaning (herbicides, hoe weeding) is not reported.
	The cob weights of ten maize plots (101 to 205) are the same at IITA and Ijaye; probably a copy error.
	The planting date is not reported; it was estimated from the observation dates.
	Eight weed species codes could not be linked to a name.
	Two observations at Ago-Owu (2 and 4 weeks after planting) have the same date.
"

notes <- "
	Missing: variety, fertilizer and irrigated are not reported; no paper about these trials was found.
	Missing: cassava yield at Onne, and maize yield at Ago-Owu. There are no maize records for Ago-Owu.
	The observation dates are day/month/year if the day is below 13, and otherwise month/day/year. This was checked
	with the number of weeks after planting. 11/12/2020 (Onne, week 15) is 12 November.
	The date of the weed density in week 12 at Ijaye was changed from 14 to 30 September, as for the weed biomass.
	Planting dates (month) are the observation dates minus the number of weeks after planting.
	DAP is the number of weeks after planting times 7.
	The names of the weed species are from the codes in doi:10.25502/we8c-t953 and doi:10.25502/yk2e-ny35/d.
	Species that were entered twice for a plot and date were added up.
	yield is all storage roots; yield_marketable excludes the damaged roots.
	Maize yield is Gyieldtha, at the moisture content that was measured at harvest (Perc_mc).
	The emerged density of maize is MzCnt; MzCntha is the same but with a maximum of 40000.
	Coordinates are from doi:10.25502/g4vs-5z61/d, except for Ijaye.
	Not processed: cassava-harvest-intercrop.csv, the same records are in cassava-harvest-monocrop.csv;
	counts per row and per quadrat, and maize cob and stover subsamples.
	doi:10.25502/4kkc-7m70/d has the same trials without the cassava harvest, and was rejected.
"

	uri <- "doi:10.25502/drav-rw21"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "Evaluate Monsoon Active for post-emergency weed control in cassava in 5 locations in Nigeria",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "treatment",
		response_vars = "yield;yield_marketable;fwy_stems;dmy_residue;plant_density;stem_density;weed_control;weed_density;dmy_weeds",
		related_to = "agronomy:doi_10.25502_rnbm-3x44_d;agronomy:doi_10.25502_g4vs-5z61_d",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 80
	)

	f1 <- ff[basename(ff) == "cassava-harvest-monocrop.csv"]
	f2 <- ff[basename(ff) == "maizeharvest.csv"]
	f3 <- ff[basename(ff) == "sproutweed-controlefficacy_mono.csv"]
	f4 <- ff[basename(ff) == "sproutweedcontrolefficacyinter.csv"]
	f5 <- ff[basename(ff) == "weedbiomass_mono.csv"]
	f6 <- ff[basename(ff) == "weedbiomass_inter.csv"]
	f7 <- ff[basename(ff) == "weeddensity_mono.csv"]
	f8 <- ff[basename(ff) == "weeddensity_inter.csv"]
	f9 <- ff[basename(ff) == "maizeexterbishment.csv"]

	r1 <- read.csv(f1)
	r2 <- read.csv(f2)
	r3 <- carobiner::bindr(read.csv(f3), read.csv(f4))
	r4 <- carobiner::bindr(read.csv(f5), read.csv(f6))
	r5 <- carobiner::bindr(read.csv(f7)[, 1:14], read.csv(f8)[, 1:14])
	r5 <- r5[!is.na(r5$PlotNo), ]
	r6 <- read.csv(f9)

	d1 <- data.frame(
		Loc = r1$Loc,
		intercropped = r1$CropSystem == "Intercrop",
		plot = r1$PlotNo,
		rep = as.integer(r1$Rep),
		treatment = as.character(r1$TRT),
		harvest_date = as.character(as.Date(r1$HarvestDate, "%m/%d/%Y")),
		plot_area = r1$NetPltm2,
		plant_density = r1$NoPltha,
		stem_density = r1$NoStemha,
		# from t/ha to kg/ha
		fwy_stems = r1$StmWttha * 1000,
		yield = r1$TRtYldtha * 1000,
		yield_marketable = r1$OkRtWttha * 1000,
		yield_isfresh = TRUE,
		marketable_root_density = r1$NoOkRtha,
		storage_density = r1$NoOkRtha + r1$NoBdRtha
	)

	# there are no harvest data for Onne
	i <- r3$Loc == "Onne" & r3$WAP == 4
	d2 <- data.frame(
		Loc = "Onne",
		intercropped = FALSE,
		plot = r3$PlotNo[i],
		rep = as.integer(r3$Rep[i]),
		treatment = as.character(r3$TRT[i])
	)
	dc <- carobiner::bindr(d1, d2)
	dc$crop <- "cassava"
	dc$intercrops <- ifelse(dc$intercropped, "maize", "none")
	dc$yield_part <- "roots"

	dm <- data.frame(
		Loc = r2$Loc,
		intercropped = TRUE,
		plot = r2$PlotNo,
		rep = as.integer(r2$Rep),
		treatment = as.character(r2$TRT),
		crop = "maize",
		intercrops = "cassava",
		harvest_date = as.character(as.Date(r2$HarvestDate, "%d/%m/%Y")),
		# four rows of 4.8 m, 1.125 m apart
		plot_area = 21.6,
		plant_density = r2$Mstandha,
		# from t/ha to kg/ha
		yield = r2$Gyieldtha * 1000,
		yield_moisture = r2$Perc_mc,
		yield_part = "grain",
		dmy_residue = r2$StvYldtha * 1000
	)
	d <- carobiner::bindr(dc, dm)

	# coordinates of Ago-Owu, IITA and Onne are from doi:10.25502/g4vs-5z61/d
	sites <- data.frame(
		site = c("Ago-Owu", "IITA", "Ijaye", "Onne"),
		location = c("Ago-Owu", "Ibadan", "Ijaye", "Onne"),
		adm1 = c("Osun", "Oyo", "Oyo", "Rivers"),
		latitude = c(7.2619, 7.4918, 7.628, 4.72),
		longitude = c(4.2701, 3.9087, 3.829, 7.1765),
		geo_from_source = FALSE,
		geo_source = c("doi:10.25502/g4vs-5z61/d", "doi:10.25502/g4vs-5z61/d", NA, "doi:10.25502/g4vs-5z61/d"),
		geo_uncertainty = c(500, 500, 2000, 500),
		planting_date = c("2020-07", "2020-06", "2020-06", "2020-07")
	)

	d$site <- carobiner::replace_values(d$Loc, c("Ago Owu", "Iita"), c("Ago-Owu", "IITA"))
	d$Loc <- NULL
	d <- merge(d, sites, by="site")
	d$system <- ifelse(d$intercropped, "intercrop", "monocrop")
	d$trial_id <- paste0(d$site, "_2020_", d$system)
	d$plot_id <- paste(d$site, d$system, d$plot, sep="_")
	d$country <- "Nigeria"
	d$stress <- "weeds"
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$record_id <- 1:nrow(d)
	d$plot <- d$system <- NULL

	species <- data.frame(
		code = c(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 18, 19, 20, 21, 22, 23, 24, 25, 27, 31, 32,
			35, 36, 37, 38, 39, 40, 41, 42, 43, 44, 46, 49, 53, 54, 56, 57, 58, 59, 64, 65, 71, 74, 77, 84, 88,
			89, 94, 95, 96, 106, 110, 121, 137, 146, 178, 185, 187, 189, 194, 197, 204, 223),
		weed_species = c("none", "Acalypha ciliata", "Ageratum conyzoides", "Amaranthus spinosus", "Amaranthus viridis",
			"Aspilia africana", "Boerhavia diffusa", "Brachiaria sp.", "Calopogonium mucunoides", "Celosia trigyna",
			"Centrosema pubescens", "Chromolaena odorata", "Cleome viscosa", "Commelina benghalensis", "Cynodon dactylon",
			"Cyperus esculentus", "Desmodium scorpiurus", "Digitaria horizontalis", "Emilia coccinea", "Euphorbia heterophylla",
			"Euphorbia hyssopifolia", "Euphorbia hirta", "Gomphrena celosioides", "Ipomoea involucrata", "Ipomoea mauritiana",
			"Panicum maximum", "Paspalum orbiculare", "Paspalum scrobiculatum", "Passiflora foetida", "Phyllanthus amarus",
			"Portulaca oleracea", "Rottboellia cochinchinensis", "Scoparia dulcis", "unidentified sedge", "Sida acuta",
			"Spigelia anthelmia", "Talinum triangulare", "Tridax procumbens", "Urena lobata", "Commelina diffusa",
			"Croton lobatus", "Setaria barbata", "Acanthospermum hispidum", "Ipomoea triloba", "Boerhavia erecta",
			"Oldenlandia sp.", "Physalis angulata", "Cyperus rotundus", "Heterotis rotundifolia", "Cleome ciliata",
			"Mitracarpus villosus", "Commelina erecta", "Oplismenus erecta", "Acmella brachyglossa", "Brachiaria deflexa",
			"Physalis sp.", "Vernonia sp.", "Tithonia diversifolia", "Physalis micrantha", "Celosia sp.",
			"Cleome sp.", "Momordica sp.", "Luffa cylindrica", "Solanum nigrum", "Laportea aestuans",
			"Peperomia pellucida", "Diodia scandens")
	)

	n <- nrow(r3)
	control <- data.frame(
		r3[, c("Loc", "CropSystem", "PlotNo", "WAP", "HarvestDate")],
		crop = "cassava",
		weed_species = rep(c("all weeds", "broadleaf", "grass", "sedge"), each=n),
		weed_control = c(r3$WCRTotal, r3$WCRBL, r3$WCRGR, r3$WCRSG)
	)

	n <- nrow(r4)
	biomass <- data.frame(
		r4[, c("Loc", "CropSystem", "PlotNo", "WAP", "HarvestDate")],
		crop = "cassava",
		weed_species = rep(c("broadleaf", "grass", "sedge"), each=n),
		# from g/m2 to kg/ha
		dmy_weeds = 10 * c(r4$BLBiogm2, r4$GrBiogm2, r4$SgBiogm2)
	)

	density <- data.frame(
		r5[, c("Loc", "CropSystem", "PlotNo", "WAP", "HarvestDate")],
		crop = "cassava",
		weed_species = species$weed_species[match(r5$SpeciesCode, species$code)],
		weed_code = "",
		# from m-2 to ha-1
		weed_density = 10000 * r5$Denm2
	)
	i <- is.na(density$weed_species)
	# keep the code of the weeds without a name, so that they are not combined
	density$weed_code[i] <- r5$SpeciesCode[i]
	density$weed_species[i] <- "unknown"
	# wrong date
	density$HarvestDate[density$Loc == "Ijaye" & density$WAP == 12] <- "9/30/2020"
	density <- aggregate(weed_density ~ ., data=density, FUN=sum)
	density$weed_code[density$weed_code == ""] <- NA

	emerged <- data.frame(
		r3[, c("Loc", "CropSystem", "PlotNo", "WAP", "HarvestDate")],
		crop = "cassava",
		emerged_density = r3$CaSprtha
	)
	emaize <- data.frame(
		r6[, c("Loc", "CropSystem", "PlotNo", "WAP", "HarvestDate")],
		crop = "maize",
		emerged_density = r6$MzCnt
	)

	dlong <- carobiner::bindr(control, biomass, density, emerged, emaize)
	dlong <- dlong[rowSums(!is.na(dlong[, c("weed_control", "dmy_weeds", "weed_density", "emerged_density")])) > 0, ]
	dlong$DAP <- as.integer(7 * dlong$WAP)

	# day/month/year, but month/day/year if the day is above 12
	date <- as.Date(dlong$HarvestDate, "%d/%m/%Y")
	i <- is.na(date)
	date[i] <- as.Date(dlong$HarvestDate[i], "%m/%d/%Y")
	date[dlong$HarvestDate == "11/12/2020"] <- as.Date("2020-11-12")
	dlong$date <- as.character(date)

	site <- carobiner::replace_values(dlong$Loc, c("Ago Owu", "Ago-owu", "Ago_owu", "Iita"), c("Ago-Owu", "Ago-Owu", "Ago-Owu", "IITA"))
	system <- ifelse(dlong$CropSystem == "Cassava", "monocrop", "intercrop")
	dlong$plot_id <- paste(site, system, dlong$PlotNo, sep="_")
	dlong$Loc <- dlong$CropSystem <- dlong$PlotNo <- dlong$WAP <- dlong$HarvestDate <- NULL

	dlong <- merge(d[, c("plot_id", "crop", "record_id")], dlong, by=c("plot_id", "crop"))
	dlong$plot_id <- dlong$crop <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
