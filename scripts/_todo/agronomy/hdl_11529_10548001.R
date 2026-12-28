# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
5.1-Rabi (winter) crops-all nodes-Inter-cropping trial-Rajshahi-Bangladesh

Farmer participatory on-farm trials with CA technologies comparing with farmers’ practices (CT), were conducted in several fields in each community. Likewise, farmer-participatory intercropping leafy vegetables in maize trials were conducted comparing to existing practices and to find out suitable and more profitable crop production practices, prioritized to increase visibility and to avoid implementation and management problems that emerge when utilizing small plots with significant edge effects. Most trials were replicated in several fields within each community and were farmer-managed with backstopping from project staff and NARES partners. Project partners and staff coordinated monitoring and data acquisition. Where possible, collaborating farmers were selected by the community, and the project worked with existing farmer groups, with groups of both men and women farmers.
"

issues <- "
	The yields of the intercrops and the kernel weights for 2015-16 are the same as for 2014-15.
	The biomass of maize in 2014-15 is that of the wheat trial 2014-15 in Rajshahi (hdl:11529/10548007).
"

notes <- "
	Maize with leafy vegetables or green pea, with three farmers in two seasons (2014-15 and 2015-16).
	The intercrops have a separate record, with the same plot_id as the maize. Their yield is fresh.
	Values for 2015-16 that were copied from 2014-15, and biomass from another trial, were removed.
	N, P and K were computed from the amounts of each product in each plot, with standard nutrient contents.
	K in the workbook is K2O. Gypsum is the amount of product.
	The yield of green pea is taken to be that of the pods.
	There are no coordinates for one farmer; the mean of the other two (in the same village) is used.
	MISSING: moisture of maize, harvest dates of the intercrops.
	NOT PROCESSED: labour, time, plant counts, ponding, weed and disease scores, pesticide rates, straw price.
"

	uri <- "hdl:11529/10548001"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT; BARI; BRRI",
		publication = "doi:10.1016/j.fcr.2019.04.005",
		project = "SRFSI",
		carob_date = "202?-??-??",
		design = "on-farm, farmers as replicates, unbalanced",
		data_type = "on-farm experiment",
		treatment_vars = "intercrops",
		response_vars = "yield",
		carob_completion = 95,
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6"
	)

	# There is one workbook per season and node (or for all nodes together), with one sheet per topic.
	# In all sheets, the header starts with "Year" and the plots are listed in the same order.
	# This function returns the rows with plots, with the text of the (one or two) header rows as names.
	get_sheet <- function(f, topic) {
		s <- grep(topic, readxl::excel_sheets(f), value=TRUE, ignore.case=TRUE)
		if (length(s) == 0) return(NULL)
		r <- as.data.frame(carobiner::read.excel(f, sheet=s[length(s)], col_names=FALSE, col_types="text", na=c("", "NA"), n_max=400))
		r[] <- lapply(r, \(x) gsub("[[:space:]]+", " ", trimws(x)))
		first <- which(r[[1]] %in% c("Year"))[1]
		plots <- grep("^20[0-9][0-9]", r[[1]])
		header <- apply(r[first:(plots[1]-1), ], 2, \(x) paste(x[!is.na(x)], collapse="_"))
		r <- r[plots, ]
		names(r) <- header
		r
	}

	# text to numbers. Some cells have a remark instead of a number
	num <- function(x) {
		x[tolower(x) %in% c("-", "na", "crop failure")] <- NA
		as.numeric(x)
	}
	# most dates are Excel numbers; some are text (day, month, year)
	dates <- function(x) {
		out <- rep(NA, length(x))
		i <- grepl("^[0-9.]+$", x) & x != "0"
		out[i] <- as.character(as.Date(floor(as.numeric(x[i])), origin="1899-12-30"))
		txt <- gsub("/(20|1)([0-9][0-9])$", "/\\2", gsub("[-/]+", "/", x[!i]))
		out[!i] <- as.character(as.Date(txt, format="%d/%m/%y"))
		# some are month, day, year
		out[!i][grepl("^[0-9]*/(1[3-9]|2[0-9]|3[01])/", txt)] <- as.character(as.Date(txt[grepl("^[0-9]*/(1[3-9]|2[0-9]|3[01])/", txt)], format="%m/%d/%y"))
		# 10 January 2016 was read by Excel as 1 October 2016
		out[out %in% "2016-10-01"] <- "2016-01-10"
		# 2105, 2106 and 2107 instead of 2015, 2016 and 2017; other years are not possible
		out <- gsub("^210([567])", "201\\1", out)
		out[!grepl("^201[4-7]", out)] <- NA
		out
	}
	days <- function(x, start) as.numeric(as.Date(dates(x)) - as.Date(dates(start)))
	collapse <- function(x) {
		x <- unique(unlist(strsplit(x[!is.na(x)], ";")))
		if (length(x) == 0) NA else paste(x, collapse=";")
	}
	# set the values to NA where i is not TRUE
	keep <- function(x, i) {
		x[!(i %in% TRUE)] <- NA
		x
	}
	# remove dates that are not between 60 days before planting and the harvest (typing errors)
	in_season <- function(day, d) {
		x <- matrix(as.numeric(as.Date(day)), nrow(d)) - as.numeric(as.Date(d$planting_date))
		keep(day, x > -60 & x <= ifelse(is.na(d$harvest_days), 200, d$harvest_days))
	}
	# a column by its header, because some of the calculated columns are not at the same position in all workbooks
	getcol <- function(r, pattern) {
		i <- grep(pattern, names(r), ignore.case=TRUE)
		if (length(i) == 0) rep(NA, nrow(r)) else num(r[[i[1]]])
	}

	pesticides <- data.frame(matrix(c(
		"karate", "lambda-cyhalothrin", "insecticide"
	), ncol=3, byrow=TRUE, dimnames=list(NULL, c("pattern", "name", "type"))))

	read_season <- function(f) {
		pheno <- get_sheet(f, "Stand counts")
		site  <- get_sheet(f, "Site info")
		tills <- get_sheet(f, "Land Prep")
		manag <- get_sheet(f, "Crop Mgmt")
		ferts <- get_sheet(f, "Fertilizer am")
		irrig <- get_sheet(f, "Irrigation")
		pests <- get_sheet(f, "Pesticide")
		grain <- get_sheet(f, "Grain Harvest")
		price <- get_sheet(f, "farm gate")
		inter <- get_sheet(f, "Intercrop")
		n <- sapply(list(pheno, site, tills, manag, ferts, irrig, pests, grain, price, inter), NROW)
		if (any(!(n %in% c(0, n[1])))) stop(paste("the sheets do not have the same plots:", basename(f)))

		## crop establishment and phenology (the first 34 columns are the same in all workbooks)
		d <- data.frame(
			file = basename(f),
			row = seq_len(nrow(pheno)),
			year = pheno[[1]],
			crop_rotation = pheno[[4]],
			location = pheno[[6]],
			field_id = pheno[[7]],
			treatment = pheno[[9]],
			treatment_no = pheno[[10]],
			plot_area = num(pheno[[11]]),
			crop = tolower(pheno[[12]]),
			variety = pheno[[13]],
			stubble_height = num(pheno[[14]]),
			planting_date = dates(pheno[[15]]),
			harvest_date = dates(pheno[[34]]),
			seeded = pheno[[17]],                       # 1 = in rows, 2 = broadcast
			row_spacing = num(pheno[[18]]),
			seed_rate = num(pheno[[19]]),
			seed_price = num(pheno[[20]]),
			emergence_days = days(pheno[[21]], pheno[[15]]),   # 50%
			anthesis_days = days(pheno[[31]], pheno[[15]]),    # 50%
			flowering_days = days(pheno[[32]], pheno[[15]]),   # 50% first flower
			maturity_days = days(pheno[[33]], pheno[[15]]),    # 80%
			harvest_days = days(pheno[[34]], pheno[[15]])
		)

		## site
		if (!is.null(site)) {
			d$landscape_position <- site[[12]]
			d$soil_texture <- tolower(site[[13]])
			d$soil_constraint <- tolower(site[[14]])
			d$latitude <- num(site[[15]])
			d$longitude <- num(site[[16]])
		}

		## yield and biomass, of sun-dried samples
		d$yield <- getcol(grain, "^(Cal[a-z]*_)?(grain ?(yield|\\()|GY)") * 1000
		d$fwy_total <- getcol(grain, "^(Calculation_)?biomass") * 1000
		d$fwy_residue <- getcol(grain, "straw ?(yield)? ?\\(") * 1000
		d$harvest_index <- getcol(grain, "(^|_)HI$") * 100
		d$seed_weight <- getcol(grain, "TGW")
		d$crop_price <- getcol(price, "(^|_)grain|fiber")

		## the intercrop (the yield is zero for plots without an intercrop)
		d$inter_crop <- tolower(inter[[12]])
		d$inter_variety <- inter[[13]]
		d$inter_planting <- dates(inter[[14]])
		d$inter_harvest <- dates(inter[[32]])
		d$inter_seeded <- inter[[15]]
		d$inter_spacing <- num(inter[[16]])
		d$inter_rate <- num(inter[[17]])
		d$inter_seedprice <- num(inter[[18]])
		d$inter_emergence <- days(inter[[19]], inter[[14]])
		d$inter_yield <- num(inter[[44]]) * 1000
		d$inter_price <- num(price[[14]])

		## land preparation: date, name, implement, labour, time and cost of up to five operations
		if (!is.null(tills)) {
			i <- grep("Name of operation", names(tills))
			operation <- sapply(tills[i], tolower)
			tool <- sapply(tills[i+1], tolower)
			till <- matrix(grepl("till|wheel", operation), nrow(d))
			implement <- matrix(NA, nrow(till), ncol(till))
			implement[till & grepl("rot[ao]v", tool)] <- "rotovator"
			implement[till & grepl("cultiv", tool)] <- "cultivator"
			implement[till & grepl("power", tool)] <- "2 wheel tractor"
			d$land_prep_times <- as.integer(rowSums(till))
			d$land_prep_times[rowSums(!is.na(operation)) == 0] <- NA
			d$land_prep_implement <- apply(implement, 1, collapse)
			sowing <- matrix(NA, nrow(till), ncol(till))
			sowing[grepl("seeding", operation) & grepl("man", tool)] <- "manual"
			sowing[grepl("seeding", operation) & grepl("machine", tool)] <- "seed drill"
			d$planting_implement <- apply(sowing, 1, collapse)
		}

		## weeding
		i <- grep("Name of operation", names(manag))
		operation <- sapply(manag[i], tolower)
		weeding <- matrix(grepl("weeding", operation), nrow(d))
		day <- in_season(keep(sapply(manag[i-1], dates), weeding), d)
		d$weeding_times <- as.integer(rowSums(weeding))
		d$weeding_times[rowSums(!is.na(operation)) == 0] <- NA
		d$weeding_dates <- apply(day, 1, \(x) collapse(sort(x)))

		## fertilizer: product, % N, P2O5 and K2O, date, g/plot, and price per kg of up to seven applications
		i <- grep("Product used", names(ferts))
		product <- sapply(ferts[i], tolower)
		N <- sapply(ferts[i+1], num)
		P <- sapply(ferts[i+2], num)
		K <- sapply(ferts[i+3], num)
		day <- in_season(sapply(ferts[i+4], dates), d)
		kgha <- sapply(ferts[i+5], num) * 10 / d$plot_area
		type <- matrix(NA, nrow(product), ncol(product))
		type[grepl("urea", product)] <- "urea"
		type[grepl("dap", product)] <- "DAP"
		type[grepl("tsp", product)] <- "TSP"
		type[grepl("mop|muriate", product)] <- "KCl"
		type[grepl("^n:p:k", product)] <- "NPK"
		type[grepl("gypsum|gysum", product)] <- "gypsum"
		type[grepl("^zinc|znso", product)] <- "ZnSO4"
		type[grepl("boric acid", product)] <- "H3BO3"
		type[grepl("boron", product)] <- "Solubor"
		type <- keep(type, kgha > 0)
		amount <- function(x, grade) rowSums((type %in% x) * kgha * grade / 100, na.rm=TRUE)
		d$N_fertilizer <- amount("urea", 46) + amount("DAP", 18) + amount("NPK", N)
		d$P_fertilizer <- (amount(c("DAP", "TSP"), 46) + amount("NPK", P)) / 2.29
		d$K_fertilizer <- (amount("KCl", 60) + amount("NPK", K)) / 1.2051
		d$B_fertilizer <- amount("H3BO3", 17.5) + amount("Solubor", 20)
		d$gypsum <- amount("gypsum", 100)
		d$fertilizer_cost <- rowSums((!is.na(type)) * kgha * sapply(ferts[i+6], num), na.rm=TRUE)
		d$fertilizer_type <- apply(type, 1, collapse)
		d$fertilizer_date <- apply(keep(day, !is.na(type)), 1, \(x) collapse(sort(x)))
		d$N_splits <- apply(keep(day, type %in% c("urea", "DAP", "NPK")), 1, \(x) length(unique(x[!is.na(x)])))
		d$N_splits[d$N_splits == 0] <- NA
		d[is.na(d$fertilizer_type), grep("_fertilizer$|^gypsum|fertilizer_cost", names(d))] <- NA

		## irrigation: date, area, start and end time, and pump discharge of up to five events
		i <- grep("Date of irrigation", names(irrig))
		day <- in_season(sapply(irrig[i], dates), d)
		d$irrigation_number <- as.integer(rowSums(!is.na(sapply(irrig[i], dates))))
		d$irrigation_dates <- apply(day, 1, \(x) collapse(sort(x)))
		d$irrigation_amount <- getcol(irrig, "irrigation water") * 10    # cm to mm
		d$irrigation_cost <- getcol(irrig, "irrigation cost ?\\(.*/ha")
		d$irrigation_fuel <- getcol(irrig, "total irri-fuel|irrigation \\(l/ha")
		# amounts of zero are the result of formulas with empty cells
		v <- c("irrigation_amount", "irrigation_cost", "irrigation_fuel")
		d[v][d[v] == 0] <- NA
		d$irrigation_number[d$irrigation_number == 0] <- NA

		## pesticides: date, product, % active ingredient, method, rate, labour, time and price of up to eight applications
		i <- grep("Product", names(pests))
		product <- sapply(pests[i], tolower)
		day <- in_season(sapply(pests[i-1], dates), d)
		name <- kind <- matrix(NA, nrow(product), ncol(product))
		for (j in 1:nrow(pesticides)) {
			k <- grepl(pesticides$pattern[j], product)
			name[k] <- pesticides$name[j]
			kind[k] <- pesticides$type[j]
		}
		d$herbicide_product <- apply(keep(name, kind == "herbicide"), 1, collapse)
		d$herbicide_dates <- apply(keep(day, kind == "herbicide"), 1, \(x) collapse(sort(x)))
		d$insecticide_product <- apply(keep(name, kind == "insecticide"), 1, collapse)
		d$fungicide_product <- apply(keep(name, kind == "fungicide"), 1, collapse)
		d$pesticide_cost <- getcol(pests, "pesticide cost")
		d$pesticide_cost[d$pesticide_cost == 0] <- NA
		d
	}

	ff <- ff[grepl("\\.xlsx$", basename(ff))]
	d <- do.call(carobiner::bindr, lapply(ff, read_season))

	d$crop <- "maize"
	d$variety <- "NK-40"
	d$inter_crop <- gsub("green pea", "pea", d$inter_crop)
	## biomass from another trial, and yields that were copied from the previous season
	d[d$year == "2014-15", c("fwy_total", "fwy_residue", "harvest_index")] <- NA
	d$seed_weight[d$year == "2015-16"] <- NA
	d$inter_yield[d$year == "2015-16"] <- NA

	## one record for each of the two crops of a plot
	e <- d[!is.na(d$inter_crop), ]
	d$intercrops <- d$inter_crop
	e$intercrops <- e$crop
	e$crop <- e$inter_crop
	e$variety <- e$inter_variety
	e$planting_date <- e$inter_planting
	e$harvest_date <- e$inter_harvest
	e$harvest_days <- as.numeric(as.Date(e$harvest_date) - as.Date(e$planting_date))
	e$emergence_days <- e$inter_emergence
	e$row_spacing <- e$inter_spacing
	e$seed_rate <- e$inter_rate
	e$seed_price <- e$inter_seedprice
	e$yield <- e$inter_yield
	e$crop_price <- e$inter_price
	e$seeded <- e$inter_seeded
	e[c("anthesis_days", "flowering_days", "maturity_days", "fwy_total", "fwy_residue", "harvest_index", "seed_weight")] <- NA
	d <- rbind(d, e)
	d[grep("^inter_", names(d))] <- NULL
	d <- d[!is.na(d$yield), ]

	d$land_prep_method <- "conventional"
	# the code for the maize with an intercrop is that of the intercrop
	d$planting_method <- ifelse(d$crop == "maize", "line sowing", c("1"="line sowing", "2"="broadcasting")[d$seeded])
	d$previous_crop <- "rice"
	d$crop_rotation <- "rice;maize"
	i <- !is.na(d$intercrops)
	d$crop_rotation[i] <- paste0("rice;maize_", ifelse(d$crop == "maize", d$intercrops, d$crop)[i])
	## days that are not possible (mostly dates with a wrong year)
	d$emergence_days[d$emergence_days < 3 | d$emergence_days > 40] <- NA
	for (v in c("anthesis_days", "flowering_days", "maturity_days")) {
		d[[v]][d[[v]] < 25 | d[[v]] > d$harvest_days | d[[v]] > 230] <- NA
	}
	d$row_spacing[d$row_spacing == 0] <- NA
	d$seed_weight[d$seed_weight == 0] <- NA
	zero <- c("P_fertilizer", "K_fertilizer", "B_fertilizer", "gypsum", "fertilizer_cost")
	d[zero][d[zero] == 0] <- NA
	## site
	d$landscape_position <- c(HL="high land", MHL="medium high land", MLL="medium low land", LL="low land")[d$landscape_position]
	p <- gsub("loamy", "loam", gsub("silty? loamy?", "silty loam", d$soil_texture))
	d$soil_texture <- ifelse(p %in% c("sandy", "sand"), "coarse", p)
	p <- d$soil_constraint
	d$soil_constraint <- NA
	d$soil_constraint[grepl("acid|low soil ph", p)] <- "acidity"
	d$soil_constraint[p %in% "no"] <- "none"

	d$country <- "Bangladesh"
	d$adm1 <- "Rajshahi"
	d$adm2 <- "Rajshahi"
	## the coordinates are only given for the first plot of a farmer
	d$latitude <- ave(d$latitude, d$field_id, FUN=\(x) mean(x, na.rm=TRUE))
	d$longitude <- ave(d$longitude, d$field_id, FUN=\(x) mean(x, na.rm=TRUE))
	d$geo_from_source <- !is.nan(d$latitude)
	d$geo_source <- ifelse(d$geo_from_source, NA, "mean of the other fields in Premtoli")
	d$geo_uncertainty <- ifelse(d$geo_from_source, 100, 2000)
	d$latitude[!d$geo_from_source] <- 24.4107
	d$longitude[!d$geo_from_source] <- 88.4323
	d$season <- "rabi"

	d$trial_id <- paste(d$location, d$year, sep="_")
	d$plot_id <- paste(d$trial_id, d$field_id, d$row, sep="_")
	d$field_id <- paste(d$location, d$field_id, sep="_")

	## daily rainfall (mm), October to September; only given for 2014-15
	r <- as.data.frame(carobiner::read.excel(ff[grepl("2014-15", basename(ff))], sheet="1- Daily rainfall", col_names=FALSE, col_types="text", n_max=40))
	month <- match(unlist(r[which(r[[1]] == "Date"), 2:13]), month.abb)
	r <- r[r[[1]] %in% 1:31, 2:13]
	wth <- data.frame(
		country = "Bangladesh",
		location = "Premtoli",
		latitude = 24.4107,
		longitude = 88.4323,
		geo_from_source = FALSE,
		date = as.character(as.Date(paste(rep(ifelse(month > 9, 2014, 2015), each=31), rep(month, each=31), 1:31), "%Y %m %d")),
		prec = as.numeric(unlist(r))
	)
	wth <- wth[!is.na(wth$date) & !is.na(wth$prec), ]

	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- ifelse(is.na(d$irrigation_number) & is.na(d$irrigation_amount), NA, TRUE)
	d$herbicide_used <- ifelse(is.na(d$herbicide_product), NA, TRUE)
	d$insecticide_used <- ifelse(is.na(d$insecticide_product), NA, TRUE)
	d$fungicide_used <- ifelse(is.na(d$fungicide_product), NA, TRUE)
	d$yield_part <- c("maize"="grain", "red amaranth"="leaves", "spinach"="leaves", "pea"="pod")[d$crop]
	d$yield_moisture <- as.numeric(NA)
	d$yield_isfresh <- TRUE
	d$currency <- "BDT"
	d$seed_cost <- d$seed_rate * d$seed_price
	d$planting_date[is.na(d$planting_date)] <- substr(d$year[is.na(d$planting_date)], 1, 4)
	d[c("file", "row", "year", "treatment_no", "seeded")] <- NULL
	# remove the (other) variables that were not recorded
	d <- d[colSums(!is.na(d)) > 0 | names(d) %in% c("irrigated", "yield_moisture")]

	carobiner::write_files(path, meta, d, wth=wth, issues=issues, notes=notes)
}
