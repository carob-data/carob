# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# pre_herbicide: herbicide applied before crop emergence ("none" if not applied)
# post_herbicide: herbicide applied after crop emergence ("none" if not applied)

carob_script <- function(path) {

"
8.3-Zero tillage maize weed management-on-station research trials-SRFSI Project-ACIAR-CIMMYT

The direct seeded maize in no-till/strip till/permanent beds or tilled soil with fresh beds is an alternate option through mechanized precision planting in a single pass. The CA-based crop management techniques will be faced major concern of weed management initially. To address the weed management problems in CA-based maize production under no-till systems, different weed management options trial is designed to convince different stakeholders including farmers, input dealers, extension officers, private sectors, researchers, and policymakers.
"

issues <- "
	The third pre-emergence treatment is called Oxadiazon (Topstar) for replicates 2 and 3 in Rajshahi and Dinajpur,
	and Atrazine in replicate 1, in the protocol, in the pesticide sheet and at the other stations.
	The names in the data are used (oxadiazon for 48 plots), but it may have been atrazine in all replicates.
	The weed biomass in Rajshahi for 2016-17 is a copy of 2015-16. It is only used for 2015-16.
	The weed biomass in Cooch Behar and Bihar for 2016-17 is the same. It is not clear where it was measured; it is not used.
	The stover, plant height, grain weight and cobs in Bihar for 2016-17 are copies from other workbooks; they are not used.
	Some yields are very high, and doubtful: 12.7 to 18.9 t/ha in Dinajpur for 2016-17 (all 54 plots), and up to 17 t/ha in Bihar. The samples in Dinajpur were small
	(0.36 m2 in 2015-16, 4.8 m2 in 2016-17), and the yields in Rangpur were computed from single plants.
"

notes <- "
	The herbicide treatments are taken from the treatment codes (PH1 to PH3 and PO1 to PO6).
	Sunsari 2015-16: the names of the herbicides are the same in all replicates, but the codes were randomised.
	The names are wrong for replicates 2 and 3. The codes explain the weed biomass much better than the names do.
	Sunsari 2016-17: the codes and names differ for some plots. The treatment number (T1 to T18) was used.
	Yield is standardized to 15.5% moisture, except for Cooch Behar 2015-16 (14%) and for Bihar 2016-17 (15%) and
	Sunsari (not adjusted). It was not reported for Rangpur and for Sunsari 2015-16.
	The weed biomass was recomputed with the sampled area because not all of the values that are called g/m2 are in g/m2.
	Fertilizer rates are given for one plot (Sunsari) or for all plots (Bihar, and Rajshahi 2016-17).
	The columns for silking and tasseling were switched in some workbooks; the first date is used for tasseling.
	Glyphosate was also used before planting in Rangpur and Rajshahi in 2016-17, in all plots.
	MISSING: fertilizer for Dinajpur, Rangpur, Rajshahi 2015-16 and Cooch Behar (no amounts), and the coordinates.
	NOT PROCESSED: weed counts at 15, 30 and 60 days, plant counts and heights at 30 and 60 days, cobs, labour and prices,
	herbicide rates and dates (not given for most stations).
"

	uri <- "hdl:11529/10548059"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=3,
		data_organization = "CIMMYT; UBKV; BARI; RDRS; BAUB; NARC",
		publication = NA,
		project = "SRFSI",
		carob_date = "202?-??-??",
		design = "split plot with pre-emergence herbicide as main plot and post-emergence herbicide as subplot",
		data_type = "experiment",
		treatment_vars = "pre_herbicide;post_herbicide",
		response_vars = "yield;dmy_weeds",
		carob_completion = 80,
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6"
	)

	ff <- ff[grepl("^[1-6]-Rabi maize", basename(ff))]

	## stations. weed_factor converts the weed dry matter in the workbook to kg/ha (NA if the data are not used)
	stations <- data.frame(
		pattern = c("2015-16.*Rangpur", "2016-17.*Rangpur", "2015-16.*Rajshahi", "2016-17.*Rajshahi", "2015-16.*Dinajpur", "2016-17.*Dinajpur",
			"2015-16.*Behar", "2016-17.*behar", "2015-16.*Bihar", "2016-17.*Bihar", "2015-16.*Sunsari", "2016-17.*Sunsari"),
		country = rep(c("Bangladesh", "India", "Nepal"), c(6, 4, 2)),
		adm1 = rep(c("Rangpur", "Rajshahi", "Rangpur", "West Bengal", "Bihar", "Koshi"), each=2),
		adm2 = rep(c("Rangpur", "Rajshahi", "Dinajpur", "Cooch Behar", "Bhagalpur", "Sunsari"), each=2),
		location = rep(c("Rangpur", "Rajshahi", "Dinajpur", "Pundibari", "Sabour", "Tarahara"), each=2),
		site = rep(c("OFRD", "RWRC", "WRC", "UBKV", "BAU", "RARS"), each=2),
		latitude = rep(c(25.746, 24.374, 25.741, 26.403, 25.261, 26.701), each=2),
		longitude = rep(c(89.252, 88.604, 88.672, 89.386, 87.045, 87.277), each=2),
		land_prep_method = c(NA, NA, NA, "strip tillage", NA, NA, "none", "none", "conventional", "conventional", "conventional", NA),
		weed_factor = c(10, 10, 10/18, NA, 10/0.3, 10, NA, NA, NA, NA, 10, NA),
		yield_moisture = c(NA, NA, 15.5, 15.5, 15.5, 15.5, 14, 15.5, 15.5, 15, NA, NA)
	)

	pre  <- c("none", "pendimethalin", "atrazine")
	post <- c("none", "atrazine", "tembotrione", "halosulfuron-methyl", "tembotrione;atrazine", "halosulfuron-methyl;atrazine")

	# get the rows with plots of a sheet, with the text of the (one or two) header rows as names
	get_sheet <- function(f, topic) {
		s <- grep(topic, readxl::excel_sheets(f), value=TRUE)
		r <- as.data.frame(carobiner::read.excel(f, sheet=s, col_names=FALSE, col_types="text"))
		plots <- which(rowSums(sapply(r, \(x) x %in% paste0("PO", 1:6))) > 0)
		header <- apply(r[1:(plots[1]-1), ], 2, \(x) paste(x[!is.na(x)], collapse="_"))
		r <- r[plots, ]
		names(r) <- gsub("[[:space:]]+", " ", header)
		r
	}
	# the last column with a matching name (the calculated values are at the end), as numbers
	getcol <- function(r, pattern) {
		i <- grep(pattern, names(r), ignore.case=TRUE)
		if (length(i) == 0) return(rep(NA, nrow(r)))
		as.numeric(r[[i[length(i)]]])
	}
	# Excel dates, or days after sowing, to days after sowing
	das <- function(x, sowing) ifelse(x > 1000, x - sowing, x)
	excel_date <- function(x) as.character(as.Date(x, origin="1899-12-30"))

	read_station <- function(f) {
		station <- stations[sapply(stations$pattern, \(p) grepl(p, basename(f))), ]
		harv <- get_sheet(f, "harvest\\)")
		phen <- get_sheet(f, "Stand counts")
		fert <- get_sheet(f, "Fertilizer am")
		n <- nrow(harv)
		tnr <- as.integer(gsub("T", "", harv[[grep("^Tmnt No", names(harv))]]))
		main <- as.integer(gsub("PH", "", toupper(harv[[grep("^Main plotT", names(harv))]])))
		sub <- as.integer(gsub("PO", "", harv[[grep("^Sub plotT", names(harv))]]))
		if (grepl("Rajshahi", f)) main <- ceiling(tnr / 6)   # not filled for 2015-16
		if (grepl("2016-17.*Sunsari", f)) {
			main <- ceiling(tnr / 6)
			sub <- (tnr - 1) %% 6 + 1
		}
		sowing <- getcol(phen, "^Date of seeding")
		area <- as.numeric(harv[[grep("^Plot size", names(harv))]])
		d <- data.frame(
			station[-1],
			row.names = NULL,
			year = gsub("^.*maize |-herb.*$", "", basename(f)),
			rep = (1:n - 1L) %/% 18L + 1L,   # 18 plots in a replicate (12 for the second replicate in Cooch Behar)
			row = 1:n,
			main = main,
			sub = sub,
			plot_area = area,
			planting_date = excel_date(sowing),
			harvest_date = excel_date(getcol(phen, "^Dat[ew] of harvest")),
			emergence_days = das(getcol(phen, "50% plant emergence"), sowing),
			tassling_days = das(getcol(phen, "tasseling"), sowing),
			silking_days = das(getcol(phen, "silking"), sowing),
			maturity_days = das(getcol(phen, "80% physiological"), sowing),
			variety = if (any(grepl("^Variety", names(phen)))) phen[[grep("^Variety", names(phen))]] else NA,
			row_spacing = as.numeric(gsub(" ?x.*", "", phen[[grep("^Row spacing", names(phen))]])),
			seed_rate = getcol(phen, "^Seedrate"),
			yield = getcol(harv, "^Grain y[ie]+ld \\(t|^GY$") * 1000,
			fwy_residue = getcol(harv, "(stover|straw|yield).*\\(t/ha\\)$") * 1000,
			harvest_index = getcol(harv, "^HI$") * 100,
			seed_weight = getcol(harv, "TGW|^1000-grain weight \\(g\\)|100-grain wt"),
			plant_height = getcol(harv, "Plant height.*\\((m|cm)\\)$"),
			dmy_weeds = getcol(harv, "^Oven dry weed biomass")
		)
		
		## fertilizer: product, % N, P2O5 and K2O, date, g/plot, and price of up to five applications
		# (some of the amounts are missing for Cooch Behar)
		i <- grep("Product used", names(fert))
		if (!all(is.na(fert[1, i+5])) & station$location != "Pundibari") {
			# the rates are the same for all plots, but not always repeated for each plot
			x <- fert[1, ]
			kgha <- as.numeric(unlist(x[i+5])) * 10 / area[1]
			grade <- sapply(1:3, \(k) as.numeric(unlist(x[i+k])))
			grade[is.na(grade)] <- 0
			nutrients <- colSums(kgha * grade / 100)
			product <- tolower(unlist(x[i]))
			type <- ifelse(grepl("urea", product), "urea", ifelse(grepl("dap", product), "DAP", ifelse(grepl("tsp", product), "TSP", "KCl")))
			d$N_fertilizer <- nutrients[1]
			d$P_fertilizer <- nutrients[2] / 2.29
			d$K_fertilizer <- nutrients[3] / 1.2051
			d$fertilizer_type <- paste(unique(type), collapse=";")
			d$N_splits <- sum(type == "urea")
		}
		d
	}

	i <- grepl("Rangpur", ff)
	d1 <- do.call(carobiner::bindr, lapply(ff[!i], read_station))

	## Rangpur has another format
	read_rangpur <- function(f) {
		station <- stations[sapply(stations$pattern, \(p) grepl(p, basename(f))), ]
		r <- as.data.frame(carobiner::read.excel(f, sheet="Stat", .name_repair="minimal"))
		r <- r[!is.na(r$gy), names(r) != ""]
		weeds <- as.data.frame(carobiner::read.excel(f, sheet="Data", col_names=FALSE, col_types="text"))
		j <- which(sapply(weeds, \(x) any(grepl("WeedDW Final", x))))
		weeds <- weeds[grepl("^20", weeds[[1]]), j]
		data.frame(
			station[-1],
			row.names = NULL,
			year = r$Year,
			rep = as.integer(r$rep),
			row = 1:nrow(r),
			main = as.integer(gsub("PH", "", r$mtrt)),
			sub = as.integer(gsub("PO", "", r$strt)),
			plant_height = as.numeric(r$pht),
			seed_weight = as.numeric(r$tgw),
			yield = as.numeric(r$gy) * 1000,
			fwy_residue = as.numeric(r$sy) * 1000,
			harvest_index = as.numeric(r$hi) * 100,
			dmy_weeds = as.numeric(weeds)
		)
	}
	d2 <- do.call(rbind, lapply(ff[i], read_rangpur))
	# from the "General" sheet
	k <- d2$year == "2015-16"
	d2$planting_date <- ifelse(k, "2015-12-22", "2016-12-11")
	d2$emergence_days <- ifelse(k, 11, NA)
	d2$maturity_days <- ifelse(k, 155, 155)
	d2$variety <- ifelse(k, NA, "Miracle")
	d2$row_spacing <- ifelse(k, NA, 60)
	d2$plant_spacing <- ifelse(k, NA, 20)

	d <- carobiner::bindr(d1, d2)

	d$crop <- "maize"
	d$pre_herbicide <- pre[d$main]
	# in the data for replicates 2 and 3 at these stations, see issues
	i <- d$location %in% c("Rajshahi", "Dinajpur") & d$rep > 1 & d$main == 3
	d$pre_herbicide[i] <- "oxadiazon"
	d$post_herbicide <- post[d$sub]
	d$treatment <- paste0("PH", d$main, "-PO", d$sub)
	d$herbicide_used <- d$pre_herbicide != "none" | d$post_herbicide != "none"
	d$herbicide_product <- gsub("^none;|;none$", "", paste(d$pre_herbicide, d$post_herbicide, sep=";"))

	d$dmy_weeds <- d$dmy_weeds * d$weed_factor
	## not adjusted for moisture; the measured moisture is available for 2016-17
	i <- d$location == "Tarahara" & d$year == "2016-17"
	d$yield_moisture[i] <- getcol(get_sheet(ff[grepl("2016-17.*Sunsari", ff)], "harvest\\)"), "MC% of grain sample1")

	## copies of data from other stations or years
	i <- d$location == "Sabour" & d$year == "2016-17"
	d[i, c("fwy_residue", "harvest_index", "seed_weight", "plant_height")] <- NA

	## plant height in m or cm; zero if not measured
	i <- which(d$plant_height < 5)
	d$plant_height[i] <- d$plant_height[i] * 100
	d$plant_height[d$plant_height == 0] <- NA
	## 100 grain weight for Bihar
	i <- which(d$location == "Sabour")
	d$seed_weight[i] <- d$seed_weight[i] * 10

	d$seed_weight[d$seed_weight == 0] <- NA

	d$emergence_days[d$emergence_days < 3 | d$emergence_days > 40] <- NA
	tassel <- pmin(d$tassling_days, d$silking_days)
	d$silking_days <- pmax(d$tassling_days, d$silking_days)
	d$tassling_days <- tassel

	# some of the numbers were increased by dragging the cell in Excel
	d$variety[grepl("^TX", d$variety)] <- "TX 369"
	d$variety[grepl("^DKC", d$variety)] <- "DKC 9081"
	d$variety[d$variety %in% "NK-40"] <- "NK 40"
	d$variety[d$location == "Sabour"] <- "Pioneer 3522"
	# 60 x 20, 61 x 20 etc. in Sunsari
	d$row_spacing[d$location == "Tarahara"] <- 60
	d$plant_spacing[d$location == "Tarahara" & d$year == "2015-16"] <- 20
	d$planting_method <- "line sowing"

	## Bihar: six irrigations of 240 seconds with 20 liter in 6 seconds, on 15 m2 plots
	i <- d$location == "Sabour"
	d$irrigated <- ifelse(i, TRUE, NA)
	d$irrigation_number <- ifelse(i, 6L, NA)
	d$irrigation_amount <- ifelse(i, 6 * 240 * 20 / 6 / 15, NA)

	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE
	d$season <- "rabi"
	d$stress <- "weeds"
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"
	d$geo_uncertainty <- 10000
	d$trial_id <- paste(d$location, d$year, sep="_")
	d$plot_id <- paste(d$trial_id, d$row, sep="_")
	d[c("year", "row", "main", "sub", "weed_factor")] <- NULL

	## daily rainfall (mm); rows are days, columns are months (a name, or the date of a day in that month)
	get_rain <- function(f) {
		r <- as.data.frame(carobiner::read.excel(f, sheet="1- Daily rainfall", col_names=FALSE, col_types="text"))
		h <- unlist(r[which(r[[1]] == "Date"), -1])
		v <- r[r[[1]] %in% 1:31, -1]
		v <- v[, !is.na(h)]
		h <- h[!is.na(h)]
		first <- as.integer(gsub("^.*maize |-.*$", "", substr(basename(f), 3, 30)))
		month <- match(substr(h, 1, 3), month.abb)
		h <- ifelse(grepl("^[0-9]+$", h), substr(excel_date(as.numeric(gsub("[^0-9]", "", h))), 1, 7), paste(first + (month < 10), month, sep="-"))
		data.frame(
			location = ifelse(grepl("Bihar", f), "Sabour", "Tarahara"),
			date = as.Date(paste(rep(h, each=nrow(v)), rep(1:nrow(v), length(h)), sep="-"), "%Y-%m-%d"),
			prec = as.numeric(unlist(v))
		)
	}
	wth <- do.call(rbind, lapply(ff[grepl("Bihar|Sunsari", ff)], get_rain))
	wth <- unique(wth[!is.na(wth$date) & !is.na(wth$prec), ])
	wth$date <- as.character(wth$date)
	wth <- merge(wth, unique(d[c("country", "adm1", "adm2", "location", "latitude", "longitude", "geo_from_source", "geo_uncertainty")]), by="location")

	carobiner::write_files(path, meta, d, wth=wth, issues=issues, notes=notes)
}
