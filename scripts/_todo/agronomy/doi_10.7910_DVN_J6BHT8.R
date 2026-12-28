# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Scaling-Up Sustainable Cropping Practices: 'Zai' and 'Micro-dosing'

This data study explores raising and sustaining productivity in cereal-legume cropping systems in northern Ghana.

In Ghana, Zai has been successfully been introduced on a limited scale to farmers in the East Gonja, East Mamprusi districts in the Northern region and Guru and Builsa district in Upper East region Presbyterian Agricultural Services. However, Zai farming is an innovative technology which involves the burial of manure/organic matter in holes/ pits and planting the crop later on top of the pit. The objectives of this study are to evaluate and disseminate the Zai and fertilizer Micro-dosing techniques on-farm; to undertake cost benefit analysis of the Zai and fertilizer Micro-dosing; to explore the potential increase in grain yield of Zai and fertilizer Micro-dosing over farmers practice in the Africa RISING intervention communities; to undertake comparative analysis of the effect of Zai and fertilizer Micro-dosing on maize,sorghum, and millet.
"

issues <- "
	Grain yield is higher than the cob weight in five maize plots (e.g. farmer practice in Gia).
	Millet in Gia, zai: 1333 kg/ha in Data.csv, but 460 g per plot (613 kg/ha) in Millet-Gia.csv.
	The files by community also differ from Data.csv for sorghum in Samboligo.
	Fertilizer use in farmer practice, and manure use with microdosing, are not described.
"

notes <- "
	One plot per treatment, crop and community. Per hectare values in Data.csv are kg per 7.5 m2 plot times 10000 / 7.5.
	Removed: sorghum in Nyangua (4 records), an exact copy of sorghum in Gia; it has no file of its own.
	Corrected: millet in Gia, farmer practice, 394.67 instead of 3946.67 kg/ha (296 g per plot); biomass and harvest index recomputed.
	Gia and Nyangua are in Kassena Nankana; the sheet has Bongo for sorghum.
	Zai plots have manure in the planting pits; the amount is not given.
	planting_date is the year of the data collection (June to September 2014).
	Coordinates of the communities are approximate.
	MISSING: fertilizer type and amount for microdosing, varieties, planting and harvest dates.
	NOT PROCESSED: days to maturity (48 to 68 days, not possible for maize), plant stand, number of panicles, cob and panicle weight.
"

	uri <- "doi:10.7910/DVN/J6BHT8"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "IITA;CSIR-SARI",
		publication = NA,
		project = "Africa RISING",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "land_prep_method;OM_used;fertilizer_used",
		response_vars = "yield;y_residue;y_total;harvest_index;plant_height;cob_density",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 85
	)

	f <- ff[basename(ff) == "Data.csv"]
	r <- read.csv(f, fileEncoding="UTF-8-BOM")

	# codes are explained in Codebook.csv
	d <- data.frame(
		crop = c("maize", "millet", "sorghum")[r$CRP],
		location = c("Nyangua", "Gia", "Samboligo")[r$CMMTY],
		treatment = c("zai", "zai + microdosing", "microdosing", "farmer practice")[r$TRT],
		land_prep_method = c("basins", "basins", "conventional", "conventional")[r$TRT],
		OM_used = c(TRUE, TRUE, FALSE, NA)[r$TRT],
		OM_type = c("unknown", "unknown", "none", NA)[r$TRT],
		fertilizer_used = c(FALSE, TRUE, TRUE, NA)[r$TRT],
		yield = r$GYD,
		y_residue = r$FODDER,
		y_total = r$TBMSS,
		harvest_index = r$HINDX,
		plant_height = r$PLNTH,
		plant_density = as.numeric(gsub(",", "", r$NPLTHV)),
		cob_density = ifelse(r$CRP == 1, r$NCOB / 7.5 * 10000, NA),   # plots of 7.5 m2
		plot_area = 7.5
	)

	# copy of the sorghum data of Gia
	d <- d[!(d$crop == "sorghum" & d$location == "Nyangua"), ]

	# decimal error; 296 g per plot in Millet-Gia.csv
	i <- which(d$crop == "millet" & d$location == "Gia" & d$treatment == "farmer practice")
	d$yield[i] <- 394.67
	d$y_total[i] <- d$yield[i] + d$y_residue[i]
	d$harvest_index[i] <- 100 * d$yield[i] / d$y_total[i]

	geo <- data.frame(
		location = c("Nyangua", "Gia", "Samboligo"),
		adm2 = c("Kassena Nankana", "Kassena Nankana", "Bongo"),
		latitude = c(10.900, 10.883, 10.950),
		longitude = c(-1.067, -1.117, -0.833)
	)
	d <- merge(d, geo, by="location", all.x=TRUE)

	d$country <- "Ghana"
	d$adm1 <- "Upper East"
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 5000
	d$planting_date <- "2014"
	d$trial_id <- paste(d$crop, d$location, sep="_")
	d$plot_id <- paste(d$trial_id, d$treatment, sep="_")
	d$rep <- 1L
	d$yield_part <- "grain"
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
