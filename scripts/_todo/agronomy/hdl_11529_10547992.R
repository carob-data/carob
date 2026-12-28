# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# insecticides: profenofos (Shobicron)
# fungicides: propineb (Antracol)

carob_script <- function(path) {

"
4.1-Rabi (winter) crops-all nodes-Alternative cropping systems trial-Rajshahi-Bangladesh

Farmer participatory on-farm trials with CA technologies comparing with farmers’ practices (CT), were conducted in several fields in each community. Likewise, farmer-participatory  cropping systems trials were conducted comparing to exiting systems and to find out suitable and more profitable cropping systems, prioritized to increase visibility and to avoid implementation and management problems that emerge when utilizing small plots with significant edge effects.  Most trials were replicated in several fields within each community and were farmer-managed with backstopping from project staff and NARES partners.  Project partners and staff coordinated monitoring and data acquisition. Where possible, collaborating farmers were selected by the community, and the project worked with existing farmer groups, with groups of both men and women farmers.
"

issues <- "
	The potato yields of Baduria and of site 4 in Dharampur are nearly the same.
	Irrigation is zero for all plots, also for potato. It was probably not recorded.
	The names of the tillage operations for potato were changed by dragging cells; they are not used.
"

notes <- "
	Farmers' fields with different crops (and tillage) after rainy season rice, in one season (2014-15).
	CT: conventional tillage, ST: strip tillage, BP: bed planter.
	Grain is sun-dried (12% moisture, Islam et al. 2019). Potato is the fresh weight of the tubers.
	Potato has the bed width as row spacing, and the reported 'row spacing' (15 or 20 cm) as plant spacing.
	The biomass of potato is the sum of fresh tubers and dry tops, and was not used.
	N, P and K were computed from the amounts of each product in each plot, with standard nutrient contents.
	K in the workbook is K2O. Gypsum is the amount of product.
	Site numbers are repeated, so farmers were numbered in the order of the workbook.
	MISSING: coordinates (the centroid of the district is used) and moisture of potato.
	NOT PROCESSED: labour, time, plant counts, ponding, weed and disease scores, pesticide rates, straw price.
"

	uri <- "hdl:11529/10547992"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=2,
		data_organization = "CIMMYT; BARI; BWMRI",
		publication = "doi:10.1016/j.fcr.2019.04.005",
		project = "SRFSI",
		carob_date = "202?-??-??",
		design = "on-farm, farmers as replicates, unbalanced",
		data_type = "on-farm experiment",
		treatment_vars = "crop_rotation;land_prep_method",
		response_vars = "yield",
		carob_completion = 90,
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
		"glyph|roundup", "glyphosate", "herbicide",
		"aff?inity|hamar|carfent", "carfentrazone-ethyl", "herbicide",
		"indofil|mancozeb", "mancozeb", "fungicide",
		"acrovet", "dimethomorph;mancozeb", "fungicide",
		"bavistin", "carbendazim;dimethomorph", "fungicide",
		"revus", "mandipropamid", "fungicide",
		"antracol", "propineb", "fungicide",
		"shobicron", "profenofos;cypermethrin", "insecticide",
		"actara", "thiamethoxam", "insecticide"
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
		n <- sapply(list(pheno, site, tills, manag, ferts, irrig, pests, grain, price), NROW)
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
		}

		## yield and biomass, of sun-dried samples
		d$yield <- getcol(grain, "^(Cal[a-z]*_)?(grain ?(yield|\\()|GY)") * 1000
		d$fwy_total <- getcol(grain, "^(Calculation_)?biomass") * 1000
		d$fwy_residue <- getcol(grain, "straw ?(yield)? ?\\(") * 1000
		d$harvest_index <- getcol(grain, "(^|_)HI$") * 100
		d$seed_weight <- getcol(grain, "TGW")
		d$crop_price <- getcol(price, "(^|_)grain|fiber")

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

	d$location <- gsub("Laxipur", "Laxmipur", d$location)
	d$crop <- gsub("chick pea", "chickpea", d$crop)
	d$land_prep_method <- c(CT="conventional", ST="strip tillage", BP="raised beds")[d$treatment_no]
	d$previous_crop <- "rice"
	d$crop_rotation <- c("R-CP"="rice;chickpea", "R-L"="rice;lentil", "R-W"="rice;wheat", "R-Mu"="rice;mustard",
		"R-P-M"="rice;potato;maize", "R-P-J"="rice;potato;jute")[d$crop_rotation]

	## the potato workbooks have other columns for the row spacing and the bed width (centre to centre)
	potato <- d$crop == "potato"
	d$plant_spacing <- as.numeric(ifelse(potato, d$seeded, NA))
	d$planting_method <- ifelse(d$seeded == "Broadcast", "broadcasting", "line sowing")
	d$land_prep_times[potato] <- NA
	d$planting_implement[potato] <- NA
	d$fwy_total[potato] <- NA
	d$harvest_index[potato] <- NA
	## a harvest index above 0.6 is not likely; the biomass must be wrong
	i <- which(d$harvest_index > 60)
	d[i, c("fwy_total", "fwy_residue", "harvest_index")] <- NA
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
	d$latitude <- 24.374
	d$longitude <- 88.604
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 15000
	d$season <- "rabi"

	## the plots of a farmer start with the first treatment in the workbook
	d$field_id <- ave(d$treatment, d$file, FUN=\(x) cumsum(x == x[1]))
	d$trial_id <- paste(d$location, d$year, sep="_")
	d$plot_id <- paste(d$trial_id, d$field_id, d$row, sep="_")
	d$field_id <- paste(d$location, d$field_id, sep="_")
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- ifelse(is.na(d$irrigation_number) & is.na(d$irrigation_amount), NA, TRUE)
	d$herbicide_used <- ifelse(is.na(d$herbicide_product), NA, TRUE)
	d$insecticide_used <- ifelse(is.na(d$insecticide_product), NA, TRUE)
	d$fungicide_used <- ifelse(is.na(d$fungicide_product), NA, TRUE)
	d$yield_part <- ifelse(potato, "tubers", ifelse(d$crop == "wheat", "grain", "seed"))
	d$yield_moisture <- ifelse(potato, NA, 12)
	d$yield_isfresh <- TRUE
	d$currency <- "BDT"
	d$seed_cost <- d$seed_rate * d$seed_price
	d$planting_date[is.na(d$planting_date)] <- substr(d$year[is.na(d$planting_date)], 1, 4)
	d[c("file", "row", "year", "treatment_no", "seeded")] <- NULL
	# remove the (other) variables that were not recorded
	d <- d[colSums(!is.na(d)) > 0 | names(d) %in% c("irrigated", "yield_moisture")]

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
