# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# shrub_density_level: shrub density treatment ("none", "low", "medium", "high")
# pod_yield: sun-dried cowpea pods with grain, kg/ha
# coppice_number: number of the coppicing event within the year (1, 2 or 3)
# dmy_coppice: aboveground dry matter of the shrubs at a coppicing event, kg/ha

## NEW VALUES
# crop: piliostigma (Piliostigma sp., native evergreen shrub; terminag only has "camel's foot tree" for P. thonningii)


carob_script <- function(path) {

"
Crop-News: Experimenting intercropping Sorghum sp., cowpea and native evergreen woody shrub (Piliostigma sp) at Kamboinse - Burkina Faso - 2018-2022

Intercropping sorghum sp., cowpea and native evergreen woody shrub was tested during this period, using 2 soil tillage methods : Zai vs No-tillage, and 4 shrub densities (0, low, medium and high).
"

issues <- "
	Mineral fertilizer on sorghum is not reported; only that cowpea did not receive any. N, P and K of sorghum are NA.
	The number of shrubs per ha at the low, medium and high density is not reported.
	Cowpea occupied one half of each plot; not clear if the sorghum yield is that of the whole plot.
	Cowpea 2018: pods weigh 1.3 to 3.1 times the grain, against 1.2 to 1.5 in the other years.
	Sorghum 2022, plot 24: grain yield (846 kg/ha) is 2.6 times that of the next best plot.
	Date of the second coppicing in 2018 is 8 August in the biomass file and 3-7 September in the operations file.
	Weather: rain of 299 mm on 2022-08-26 is very high; no temperature and humidity on 284 days.
	The harvest dates of 2022, and of cowpea in 2018, are missing.
"

notes <- "
	The shrubs were coppiced two or three times a year and used as mulch on their own plot.
	OM_amount is the shrub dry matter of that year; sorghum straw mulch is only reported as a mean over plots (1-1.8 t/ha).
	Zai pits are \"basins\". Plot 26 is outside the blocks and has no rep.
	Plots are the same in all years. The dates are the first day of each operation.
	Weeding dates are not reported for 2022.
	In the cowpea file the order of the columns changes in 2020; columns are used by name.
	Sorghum grain yield is after threshing; grain and straw moisture are not reported. Cowpea was sun-dried.
	No straw yield in 2022.

	NOT PROCESSED: Crop-Shrub-Operations: mean amounts of sorghum straw and shrub mulch over all plots.
"

	uri <- "doi:10.18167/DVN1/MB93LU"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=2,
		data_organization = "CIRAD; IRD",
		publication = NA,
		project = "Crop-News",
		design = "randomized complete block; 4 blocks of 6 plots",
		data_type = "experiment",
		treatment_vars = "land_prep_method;shrub_density_level",
		response_vars = "yield;y_residue;pod_yield;dmy_total",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "Crop-Shrub-Operations_2018-2022.xlsx"]
	f2 <- ff[basename(ff) == "Rendement-Sorgho_2018-2022.xlsx"]
	f3 <- ff[basename(ff) == "Rendement-niebe_2018-2022.xlsx"]
	f4 <- ff[basename(ff) == "Shrub-Aboveground-Biomass_2018-2022.xlsx"]
	f5 <- ff[basename(ff) == "Climat_Daily_2018-2022.xlsx"]

	# the first rows are headers; operations have a start and an end date
	r1s <- carobiner::read.excel(f1, sheet="Sorghum", skip=2, na="/", col_types="text",
		col_names=c("year", "prep", "prep_end", "sow", "sow_end", "weed1", "weed1_end", "weed2", "weed2_end", "weed3", "weed3_end", "harvest", "harvest_end", "mulch", "mulch_end"))
	r1c <- carobiner::read.excel(f1, sheet="Cowpea", skip=2, na="/", col_types="text",
		col_names=c("year", "prep", "prep_end", "sow", "sow_end", "weed1", "weed1_end", "weed2", "weed2_end", "weed3", "weed3_end", "harvest", "harvest_end"))
	plot_names <- c("block", "plot", "tillage", "shrub")
	r2 <- carobiner::read.excel(f2, skip=2, col_names=c(plot_names, paste0("grain", 2018:2022), paste0("straw", 2018:2021)))
	r3 <- carobiner::read.excel(f3, col_names=FALSE, col_types="text")
	r4a <- carobiner::read.excel(f4, sheet="Annual_Aboveground_Dry-Biomass", skip=2, col_names=FALSE)[, 1:9]
	r4b <- carobiner::read.excel(f4, sheet="Aboveground_DB_at_Coppicing", col_names=FALSE, col_types="text")
	r5 <- carobiner::read.excel(f5, sheet="donn jour", na=c("na", "NA"))

	## d1: dates of the operations
	r1s$crop <- "sorghum"
	r1c$crop <- "cowpea"
	r1 <- carobiner::bindr(r1s, r1c)
	r1[, -match(c("year", "crop"), names(r1))] <- lapply(r1[, -match(c("year", "crop"), names(r1))], carobiner::parse_dates)
	d1 <- data.frame(
		year = as.integer(r1$year),
		crop = r1$crop,
		planting_date = r1$sow,
		harvest_date = r1$harvest,
		weeding_dates = paste(r1$weed1, r1$weed2, r1$weed3, sep=";")
	)
	d1$weeding_dates[is.na(r1$weed1)] <- NA
	d1$weeding_times <- ifelse(is.na(r1$weed1), NA, 3L)
	d1$weeding_done <- ifelse(is.na(r1$weed1), NA, TRUE)
	d1$weeding_method <- ifelse(is.na(r1$weed1), NA, "manual")

	## d2: sorghum, Mg/ha
	d2 <- reshape(r2, direction="long", idvar="plot", timevar="year", times=2018:2021,
		varying=list(paste0("grain", 2018:2021), paste0("straw", 2018:2021)), v.names=c("yield", "y_residue"), drop="grain2022")
	d2 <- carobiner::bindr(d2, data.frame(r2[, plot_names], year=2022, yield=r2$grain2022))
	d2$yield <- d2$yield * 1000
	d2$y_residue <- d2$y_residue * 1000
	d2$crop <- "sorghum"
	d2$variety <- "Sariasso-18"
	d2$yield_part <- "grain"

	## d3: cowpea; 4 columns per year, the year is only in the first one
	head1 <- unlist(r3[1, ])
	years <- head1[!is.na(head1)][cumsum(!is.na(head1))[-(1:4)]]
	gcol <- which(grepl("^rdt grain", unlist(r3[2, ])))
	pcol <- which(grepl("^rdt gousses", unlist(r3[2, ])))
	r3 <- r3[-(1:2), ]
	d3 <- lapply(1:5, \(i) data.frame(
		block = r3[[1]],
		plot = as.integer(r3[[2]]),
		tillage = r3[[3]],
		shrub = r3[[4]],
		year = as.integer(years[gcol[i] - 4]),
		yield = as.numeric(r3[[gcol[i]]]),
		pod_yield = as.numeric(r3[[pcol[i]]])
	)) |> do.call(rbind, args=_)
	d3$crop <- "cowpea"
	d3$variety <- "Beng Raaga"
	d3$yield_part <- "seed"
	d3$yield_isfresh <- TRUE      # sun-dried
	d3$plot_area <- 141.44        # half of the plot
	d3$fertilizer_used <- FALSE
	d3$fertilizer_type <- "none"
	d3$N_fertilizer <- d3$P_fertilizer <- d3$K_fertilizer <- 0

	## d4: shrubs, sum of the coppicings of each year, Mg/ha
	names(r4a) <- c(plot_names, 2018:2022)
	d4 <- reshape(r4a, direction="long", idvar="plot", timevar="year", times=2018:2022,
		varying=list(as.character(2018:2022)), v.names="dmy_total")
	d4$dmy_total <- d4$dmy_total * 1000
	mulch <- data.frame(plot=d4$plot, year=d4$year, OM_amount=d4$dmy_total)
	d4$crop <- "piliostigma"
	d4$yield_part <- "none"       # not harvested, used as mulch

	d <- carobiner::bindr(d2, d3, d4)
	d <- merge(d, d1, by=c("year", "crop"), all.x=TRUE)
	d <- merge(d, mulch, by=c("plot", "year"), all.x=TRUE)
	d <- d[order(d$year, d$plot, d$crop), ]

	d$record_id <- seq_len(nrow(d))
	d$trial_id <- paste0("Kamboinse_", d$year)
	d$plot_id <- as.character(d$plot)
	d$rep <- as.integer(ifelse(grepl("^[1-4]$", d$block), d$block, NA))
	d$treatment <- paste(d$tillage, d$shrub, sep="-")
	d$land_prep_method <- c(Z="basins", Nt="none")[d$tillage]
	d$shrub_density_level <- c(NS="none", LSD="low", MSD="medium", HSD="high")[d$shrub]

	d$intercropped <- TRUE
	shrub <- ifelse(d$shrub == "NS", "", ";piliostigma")
	d$intercrops <- c(sorghum="cowpea", cowpea="sorghum", piliostigma="sorghum;cowpea")[d$crop]
	d$intercrops <- ifelse(d$crop == "piliostigma", d$intercrops, paste0(d$intercrops, shrub))

	d$OM_used <- TRUE             # all plots kept their sorghum straw
	d$OM_type <- ifelse(d$shrub == "NS", "straw", "straw;foliage")

	d$country <- "Burkina Faso"
	d$adm1 <- "Centre"
	d$adm2 <- "Kadiogo"
	d$location <- "Kamboinse"
	# CREAF/INERA research station
	d$latitude <- 12.4467
	d$longitude <- -1.5625
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"
	d$geo_uncertainty <- 2000
	d$irrigated <- FALSE
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	## long: shrub biomass at each coppicing
	labels <- unlist(r4b[2, ])
	dates <- unlist(r4b[3, ])
	cols <- grep("^rec_", labels)
	r4b <- r4b[-(1:3), ]
	r4b <- r4b[!is.na(r4b[[2]]), ]
	long <- lapply(cols, \(i) data.frame(
		plot_id = r4b[[2]],
		date = carobiner::parse_dates(dates[i]),
		coppice_number = as.integer(substr(labels[i], 5, 5)),
		dmy_coppice = as.numeric(r4b[[i]]) * 1000
	)) |> do.call(rbind, args=_)
	long$trial_id <- paste0("Kamboinse_", substr(long$date, 1, 4))
	long <- merge(d[d$crop == "piliostigma", c("record_id", "trial_id", "plot_id")], long, by=c("trial_id", "plot_id"))

	d[, c("plot", "year", "block", "tillage", "shrub", "id")] <- NULL

	## weather
	wth <- data.frame(
		station_id = "Kamboinse",
		station_name = "Kamboinse",
		country = "Burkina Faso",
		location = "Kamboinse",
		latitude = 12.4467,
		longitude = -1.5625,
		geo_from_source = FALSE,
		date = as.character(as.Date(r5[[1]])),
		tmin = r5$TMin,
		tmax = r5$Tmax,
		rhmn = r5$`Hum Min`,
		rhmx = r5$`Hum max`,
		prec = r5$`pluie (mm)`
	)
	wth <- wth[!is.na(wth$date), ]

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
