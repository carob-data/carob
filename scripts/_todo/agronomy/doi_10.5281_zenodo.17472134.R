# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# irrigation_regime: "full irrigation" (100% of the water requirement) or "deficit irrigation"
# stem_water_potential: water potential of the stem at midday (MPa)
# stomatal_conductance: stomatal conductance of the leaf (mol H2O m-2 s-1)
# transpiration: transpiration of the leaf (mmol H2O m-2 s-1)
# leaf_temperature: temperature of the leaf (C)
# canopy_width: width of the canopy (cm)

## NEW VALUES
# data_organization: "IRTA" (Institute of Agrifood Research and Technology, Catalonia)

carob_script <- function(path) {

"
Field data collection in a vineyard experiment with cover crop and tillage during 2024

This dataset correponds to physiological measurements conducted in a vineyard trial with different treatments including cover crop and tillage, as well as full and deficit irrigation. Measurements include stem water potential, leaf gas exchanges, harvest and also soil water content measured with neutron probe.
"

issues <- "
	The harvest file has other treatments for plots 4 to 12 than the readme, canopy and stem water potential files.
	There: 4-6 cover crop deficit, 7-9 cover crop 100%, 10-12 tillage 100%. The authors have to confirm which one is right.
	Yield is only known per vine (3 vines per plot); vine spacing is needed to compute the yield per ha.
	The date in four porometer files is 1 to 5 days before the date in the file name; the date in the file is used.
"

notes <- "
	Chardonnay vineyard with tillage or a cover crop, and with full or deficit irrigation; Raimat, Spain, 2024.
	Treatments by plot are from the readme files (plots 1 to 12), and agree with the other files, except for the harvest.
	The readings are plot means: stem water potential, leaf gas exchange and light interception (3 vines per plot).
	IPAR is the fraction of light intercepted: 1 - (mean of 5 readings below the canopy / reading above).
	The porometer file of 13 September has no plot numbers; it has 6 readings per plot, in plot order (readme).
	The two porometer readings of 19 August labelled 7.3, but made directly after 6.2, are assigned to plot 6.
	Soil moisture is gravimetric, from a calibrated neutron probe (mean of up to 4 tubes); only in plots 2, 5, 8 and 11.
	MISSING: yield per ha, vine spacing, irrigation amount, fertilizer, cover crop species, year of planting.
	NOT PROCESSED: harvest of 28 August (0.7 to 9.7 kg and 7 to 75 bunches per vine), see issues.
	NOT PROCESSED: porometer file of 16 July (56 readings, without plot numbers); chlorophyll fluorescence (many negative values).
"

	uri <- "doi:10.5281/zenodo.17472134"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=4, minor=NA,
		data_organization = "IRTA",
		publication = NA,
		project = "ET4DROUGHT",
		design = NA,
		data_type = "experiment",
		treatment_vars = "land_prep_method;cover_crop_used;irrigation_regime",
		response_vars = "stem_water_potential;stomatal_conductance;IPAR;LAI;soil_GWC",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 75
	)

	f1 <- ff[basename(ff) == "ET4DROUGHT_IRTA_Dosel vegetativo_2024.xls"]
	f2 <- ff[basename(ff) == "ET4DROUGHT_IRTA_Potencial stem 2024.xlsx"]
	f3 <- ff[basename(ff) == "ET4DROUGHT_IRTA_Intercepcio radiacio_2024.xls"]
	f4 <- ff[basename(ff) == "ET4DROUGHT_IRTA_Sondaneutronesvinya_2024.xls"]
	f5 <- ff[grepl("_porometro.xlsx$", ff) & !grepl("2024_07_16", ff)]

	r1 <- carobiner::read.excel(f1, sheet="2024-05-28", col_names=FALSE, col_types="text")[, c(1, 3, 4, 6, 8)]
	names(r1) <- c("plot", "soil", "water", "top", "width")
	r1 <- r1[which(r1$plot %in% 1:12), ]
	r1$plot <- as.integer(r1$plot)

	d <- data.frame(
		record_id = r1$plot,
		trial_id = "Raimat_2024",
		plot_id = as.character(r1$plot),
		# three adjacent plots for each treatment
		rep = as.integer((r1$plot - 1) %% 3 + 1),
		land_prep_method = ifelse(r1$soil == "LL", "tillage", "none"),
		cover_crop_used = r1$soil == "C",
		irrigated = TRUE,
		irrigation_regime = ifelse(r1$water == "1", "full irrigation", "deficit irrigation"),
		crop = "grape",
		variety = "Chardonnay",
		harvest_date = "2024-08-28",
		yield_part = "fruit",
		country = "Spain",
		adm1 = "Catalonia",
		location = "Raimat",
		# 41 39 50.32 N, 0 29 33.76 E
		latitude = 41.66398,
		longitude = 0.49271,
		geo_from_source = TRUE,
		on_farm = TRUE,
		is_survey = FALSE
	)
	d$treatment <- paste(ifelse(d$cover_crop_used, "cover crop", "tillage"), d$irrigation_regime, sep="; ")

	canopy <- data.frame(
		record_id = r1$plot,
		date = "2024-05-28",
		plant_height = as.numeric(r1$top) * 100,
		canopy_width = as.numeric(r1$width) * 100
	)

	# bar to MPa
	stem <- NULL
	for (day in c("2024-05-28", "2024-06-27", "2024-07-03", "2024-07-18", "2024-07-30", "2024-08-19", "2024-09-13")) {
		r <- carobiner::read.excel(f2, sheet=day, col_names=FALSE, col_types="text")
		r <- r[which(r[[1]] %in% 1:12), ]
		stem <- rbind(stem, data.frame(
			record_id = as.integer(r[[1]]),
			date = day,
			stem_water_potential = -rowMeans(sapply(r[4:6], as.numeric), na.rm=TRUE) / 10
		))
	}

	# Each sheet has two tables next to each other: plots 1 to 6, and plots 10 to 12 and 7 to 9
	light <- NULL
	for (day in c("2024-05-09", "2024-05-28", "2024-06-27", "2024-07-18", "2024-08-19", "2024-09-13")) {
		r <- carobiner::read.excel(f3, sheet=day, col_names=FALSE, col_types="text", na=c("", "#DIV/0!"))
		left <- r[, c(1, 2, 5:9, 10:11)]
		right <- r[, c(13, 14, 16:20, 21:22)]
		names(left) <- names(right) <- c("plot", "vine", paste0("b", 1:5), "label", "value")
		x <- rbind(left, right)
		x <- x[which(x$plot %in% 1:12 & x$vine %in% 1:3), ]
		x$below <- rowMeans(sapply(x[, paste0("b", 1:5)], as.numeric))
		x$value <- as.numeric(x$value)
		below <- aggregate(below ~ plot, data=x, mean)
		above <- x[x$label == "Above", c("plot", "value")]
		lai <- x[x$label == "LAI", c("plot", "value")]
		names(above)[2] <- "above"
		names(lai)[2] <- "LAI"
		x <- merge(merge(below, above, by="plot"), lai, by="plot")
		light <- rbind(light, data.frame(
			record_id = as.integer(x$plot),
			date = day,
			IPAR = 1 - x$below / x$above,
			LAI = x$LAI
		))
	}

	gas <- NULL
	for (f in f5) {
		h <- unlist(carobiner::read.excel(f, skip=1, n_max=1, col_names=FALSE, col_types="text"))
		r <- carobiner::read.excel(f, skip=3, col_names=FALSE, col_types="text")
		# "plot.vine" is in "remark" or in "Planta"
		plot <- r[[which(h == "remark")]]
		if (all(is.na(plot))) plot <- r[[which(h == "Planta")]]
		plot <- as.integer(floor(as.numeric(plot)))
		# not in the file of 13 September: 6 readings per plot, in the order of the plots (see the readme)
		if (all(is.na(plot))) plot <- rep(1:12, each=6)
		# 20 August: two readings of vine 6.3 are labelled 7.3; made directly after 6.2, and 32 minutes before plot 7
		if (grepl("2024_08_20", f)) plot[35:36] <- 6L
		day <- r[[which(h == "Date")]][1]
		if (!grepl("-", day)) day <- as.character(as.Date(as.numeric(day), origin="1899-12-30"))
		x <- data.frame(
			record_id = plot,
			date = day,
			stomatal_conductance = as.numeric(r[[which(h == "gsw")]]),
			transpiration = as.numeric(r[[which(h == "E_apparent")]]),
			leaf_temperature = as.numeric(r[[which(h == "Tleaf")]])
		)
		gas <- rbind(gas, aggregate(. ~ record_id + date, data=x, mean))
	}

	# One table per date; the date is in the first column of the row with the names of the plots
	r <- carobiner::read.excel(f4, sheet="Summary", col_names=FALSE, col_types="text", na=c("", "#DIV/0!", "#VALUE!"))
	start <- which(r[[2]] == "P-2")
	soil <- NULL
	for (i in start) {
		x <- r[(i + 2):(i + 10), 1:17]
		x[] <- lapply(x, as.numeric)
		soil <- rbind(soil, data.frame(
			record_id = rep(c(2L, 5L, 8L, 11L), each=9),
			date = as.character(as.Date(as.numeric(r[[1]][i]), origin="1899-12-30")),
			depth = rep(x[[1]], 4),
			soil_GWC = c(rowMeans(x[2:5], na.rm=TRUE), rowMeans(x[6:9], na.rm=TRUE),
				rowMeans(x[10:13], na.rm=TRUE), rowMeans(x[14:17], na.rm=TRUE)) / 100
		))
	}
	# one value is zero (plot 11, 180 cm, 16 April), that is a missing reading
	soil <- soil[which(soil$soil_GWC > 0), ]

	long <- merge(canopy, stem, by=c("record_id", "date"), all=TRUE)
	long <- merge(long, light, by=c("record_id", "date"), all=TRUE)
	long <- merge(long, gas, by=c("record_id", "date"), all=TRUE)
	long <- carobiner::bindr(long, soil)

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
