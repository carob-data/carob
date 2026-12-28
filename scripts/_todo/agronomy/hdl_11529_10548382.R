# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
2.6-Rabi (winter) crops-all nodes-Long term trial (LT)-Sunsari-Nepal

Farmers’ participatory researchers managed long-term trails aimed at improving the productivity, profitability, and sustainability of smallholder agriculture in the EGP by addressing the following objectives: 
1.	Understand farmer circumstances with respect to cropping systems, natural and economic resources base, livelihood strategies, and capacity to bear risk and undertake technological innovation. 
2.	Develop with farmers more productive and sustainable technologies that are resilient to climate risks and profitable for small holders. 
3.	Facilitate widespread adoption of sustainable, resilient, and more profitable farming systems
"

issues <- "
	Many samples are repeated: wheat 2014-15 in Kaptanganj, Bhokraha and Simariya (the same values for the zero tillage
	treatments of a farmer) and kidney bean 2015-16 (20 of 24 plots).
	Maize in Bhokraha in 2014-15 was not adjusted for moisture (26 to 33%, see yield_moisture).
	Saalbani: 8 irrigation records for 2016-17 are the same as for 2015-16.
	There are no coordinates in the workbooks. The centroid of the district is used for all locations.
"

notes <- "
	Long-term trial of the SRFSI project (rice followed by wheat, maize, lentil, kidney bean, mustard, mung bean or jute).
	Treatment codes: establishment of rice, tillage of the rabi crop, and tillage of the third crop.
	CT: conventional tillage, ZT: zero tillage, ST: strip tillage, RL: relay sowing (no tillage).
	Sun-dried grain (12% moisture); maize in Saalbani 2015-16 was standardized to 15%. Not known for other maize.
	Crops that failed ('fail' in all sheets) have a yield of zero: 7 wheat plots in Bhaluwa, and 6 wheat
	and 3 lentil plots in Simariya, all in 2014-15.
	N, P and K were computed from the amounts of each product in each plot, because the totals in the workbook
	do not include all applications. Standard nutrient contents were used because grades were increased by dragging cells.
	Urea and DAP were switched in some cases; the grade and the price were used to correct this.
	Dates that are not possible (for example flowering after harvest) were set to NA.
	Maize that was sown in February or March after kidney bean has season 'spring'.
	Mahendranagar and Saalbani are the same location (same farmers).
	Rainfall is only used for 2015-16 because the sheets for other years are copies.
	NOT PROCESSED: labour, time, plant counts, ponding, weed and disease scores, herbicide rates, straw price, and harrowing.
"

	uri <- "hdl:11529/10548382"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT; NARC",
		publication = "doi:10.1016/j.fcr.2019.04.005",
		project = "SRFSI",
		carob_date = "202?-??-??",
		design = "on-farm, farmers as replicates, unbalanced",
		data_type = "on-farm experiment",
		treatment_vars = "land_prep_method",
		response_vars = "yield;fwy_total",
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
		x[tolower(x) %in% c("fail", "failed", "not done", "crop failure")] <- NA
		as.numeric(x)
	}
	# most dates are Excel numbers; some are text (day, month, year)
	dates <- function(x) {
		x[x %in% "703/2015"] <- "7/03/2015"
		x[x %in% "7/042015"] <- "7/04/2015"
		x[x %in% "17ap2015"] <- "17/04/2015"
		x[x %in% "Dec 16, 2014"] <- "16/12/2014"
		out <- rep(NA, length(x))
		i <- grepl("^[0-9.]+$", x) & x != "0"
		out[i] <- as.character(as.Date(floor(as.numeric(x[i])), origin="1899-12-30"))
		txt <- gsub("/(20|1)([0-9][0-9])$", "/\\2", gsub("[-/]+", "/", x[!i]))
		out[!i] <- as.character(as.Date(txt, format="%d/%m/%y"))
		# 2105 and 2106 instead of 2015 and 2016; other years are not possible 
		out <- gsub("^210([56])", "201\\1", out)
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
		"pendimeth", "pendimethalin", "herbicide",
		"^2[-,]4", "2,4-D", "herbicide",
		"atrazine", "atrazine", "herbicide"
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
			stubble_height = num(gsub(" cm", "", pheno[[14]])),
			planting_date = dates(pheno[[15]]),
			transplanting_date = dates(pheno[[16]]),
			harvest_date = dates(pheno[[34]]),
			seeded = pheno[[17]],                       # 1 = in rows, 2 = broadcast or random
			row_spacing = pheno[[18]],
			seed_rate = num(pheno[[19]]),
			seed_price = num(pheno[[20]]),
			transplanting_days = days(pheno[[16]], pheno[[15]]),
			emergence_days = days(pheno[[21]], pheno[[15]]),   # 50%
			anthesis_days = days(pheno[[31]], pheno[[15]]),    # 50%
			flowering_days = days(pheno[[32]], pheno[[15]]),   # 50% first flower
			maturity_days = days(pheno[[33]], pheno[[15]]),    # 80%
			harvest_days = days(pheno[[34]], pheno[[15]]),
			failed = apply(pheno, 1, \(x) any(tolower(x) %in% c("fail", "failed")))
		)

		## site
		if (!is.null(site)) {
			d$landscape_position <- site[[12]]
			d$soil_texture <- tolower(site[[13]])
			d$soil_constraint <- tolower(site[[14]])
		}

		## yield and biomass, of sun-dried samples
		d$yield <- getcol(grain, "^(Cal[a-z]*_)?(Sun dry )?grain ?(yield|\\()") * 1000
		d$fwy_total <- getcol(grain, "^(Calculation_)?(Total |Dry )?biomass") * 1000
		d$fwy_residue <- getcol(grain, "stra[wy] ?(yield)? ?\\(|steak") * 1000
		d$moisture <- getcol(grain, "moisture")
		d$harvest_index <- getcol(grain, "(^|_)HI$") * 100
		d$seed_weight <- getcol(grain, "TGW")
		d$crop_price <- getcol(price, "(^|_)grain|fiber")

		## land preparation: date, name, implement, labour, time and cost of up to five operations
		if (!is.null(tills)) {
			i <- grep("Name of operation", names(tills))
			operation <- sapply(tills[i], tolower)
			tool <- sapply(tills[i+1], tolower)
			till <- matrix(grepl("till|pud|plough", operation) & !grepl("^un|zero", operation), nrow(d))
			implement <- matrix(NA, nrow(till), ncol(till))
			implement[till & grepl("rot[ao]v", tool)] <- "rotovator"
			implement[till & grepl("cultiv", tool)] <- "cultivator"
			implement[till & grepl("power|2.?wheel", tool)] <- "2 wheel tractor"
			implement[till & grepl("^tractor|4.?wheel", tool)] <- "4 wheel tractor"
			d$land_prep_times <- as.integer(rowSums(till))
			d$land_prep_times[rowSums(!is.na(operation)) == 0] <- NA
			d$land_prep_implement <- apply(implement, 1, collapse)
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
		# the grade and the price show that urea and DAP were swapped in some cases
		type[grepl("urea|dap", product) & N %in% 46] <- "urea"
		type[grepl("urea|dap", product) & N %in% 18] <- "DAP"
		type[grepl("tsp", product)] <- "TSP"
		type[grepl("mop|muriate", product)] <- "KCl"
		type[grepl("npk|0\\.435", product) | N %in% 12 & P %in% 32] <- "NPK"
		type[grepl("gypsum", product)] <- "gypsum"
		type[grepl("^zinc|znso", product)] <- "ZnSO4"
		type[grepl("zn edta|micronutrient", product)] <- "Zinc chelate"
		type[grepl("multiplus|fertimin", product)] <- "unknown"
		type <- keep(type, kgha > 0)
		amount <- function(x, grade) rowSums((type %in% x) * kgha * grade / 100, na.rm=TRUE)
		d$N_fertilizer <- amount("urea", 46) + amount("DAP", 18) + amount("NPK", N)
		d$P_fertilizer <- (amount(c("DAP", "TSP"), 46) + amount("NPK", P)) / 2.29
		d$K_fertilizer <- (amount("KCl", 60) + amount("NPK", K)) / 1.2051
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
		d$irrigation_fuel <- getcol(irrig, "total irri-fuel|total fuel")
		# amounts of zero are the result of formulas with empty cells
		v <- c("irrigation_amount", "irrigation_cost", "irrigation_fuel")
		d[v][d[v] == 0] <- NA
		d$irrigation_number[d$irrigation_number == 0] <- NA

		## pesticides: date, product, % active ingredient, method, rate, labour, time and price of up to seven applications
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

	# remove the empty rows of the template
	d <- d[!(d$location %in% c(NA, "0") | d$field_id %in% c(NA, "0")), ]
	d$location <- carobiner::fix_name(d$location, "title")
	d$location[d$location == "Mahendranagar"] <- "Saalbani"   # the same farmers
	d$treatment <- gsub("ZT-MB", "ZTMB", gsub("ZT M", "ZTM", d$treatment))
	d$treatment <- gsub("(CTW|ZTW)-(CTW|ZTW)$", "\\1", d$treatment)
	d$crop <- gsub("kidneybean", "kidney bean", d$crop)

	## failed crops ("fail" in all sheets) have a yield of zero
	i <- d$failed & is.na(d$yield)
	d[i, c("yield", "fwy_total", "fwy_residue")] <- 0
	d$failed <- NULL
	d <- d[!is.na(d$yield), ]
	## the yield is higher than the total biomass 
	i <- which(d$fwy_residue < 0 | d$harvest_index > 70)
	d[i, c("fwy_total", "fwy_residue", "harvest_index")] <- NA
	d[c("transplanting_date", "transplanting_days")] <- NULL
	## irrigation records for 2016-17 that are the same as in 2015-16 (Saalbani)
	v <- c("irrigation_amount", "irrigation_cost", "irrigation_fuel")
	key <- do.call(paste, d[c("location", "field_id", "treatment_no", v)])
	i <- d$location == "Saalbani" & d$year == "2016-17" & !is.na(d$irrigation_amount) & key %in% key[d$year == "2015-16"]
	d[i, c(v, "irrigation_number", "irrigation_dates")] <- NA

	## the second part of the treatment code is the tillage for this crop; the first part is the establishment of the preceding rice
	tillage <- substr(gsub("^[A-Z]*-", "", d$treatment), 1, 2)
	d$land_prep_method <- c(CT="conventional", ZT="none", RL="none", ST="strip tillage")[tillage]
	d$planting_method <- c("1"="line sowing", "2"="broadcasting")[d$seeded]
	d$previous_crop <- "rice"
	## a harvest index above 0.6 is not likely; the biomass must be wrong
	i <- which(d$harvest_index > 60)
	d[i, c("fwy_total", "fwy_residue", "harvest_index")] <- NA
	## a spacing of zero is used for broadcast rice, "20x15" is the distance between the rows and between the hills
	spacing <- d$row_spacing
	d$plant_spacing <- ifelse(grepl("x", spacing), gsub(".*x", "", spacing), NA) |> as.numeric()
	d$row_spacing <- as.numeric(gsub("x.*", "", spacing))
	d$row_spacing[d$row_spacing == 0] <- NA
	## days that are not possible (mostly dates with a wrong year)
	d$emergence_days[d$emergence_days < 3 | d$emergence_days > 40] <- NA
	for (v in c("anthesis_days", "flowering_days", "maturity_days")) {
		d[[v]][d[[v]] < 25 | d[[v]] > d$harvest_days | d[[v]] > 230] <- NA
	}

	## a zero indicates that the amounts of the main fertilizers were not recorded
	d[d$N_fertilizer %in% 0, c("N_fertilizer", "P_fertilizer", "K_fertilizer", "fertilizer_cost")] <- NA
	d$P_fertilizer[d$P_fertilizer == 0] <- NA
	d$fertilizer_cost[d$fertilizer_cost == 0] <- NA
	## varieties (some numbers were increased by dragging the cell in Excel)
	p <- tolower(d$variety)
	p[grepl("adatiya", p)] <- "Aditya"
	p[grepl("bijay|vijay", p)] <- "Vijay"
	p[grepl("dkc", p)] <- "DKC 9081"
	p[grepl("local", p)] <- "local"
	p[grepl("simal", p)] <- "Simal"
	p[grepl("^tx", p)] <- "TX 369"
	d$variety <- p
	d$crop_rotation <- c("R-W"="rice;wheat", "R-W-MB"="rice;wheat;mung bean", "R-L"="rice;lentil", "R-M"="rice;maize", "R-KB-M"="rice;kidney bean;maize")[d$crop_rotation]
	## site
	d$landscape_position <- c(HL="high land", MHL="medium high land", MLL="medium low land", LL="low land")[d$landscape_position]
	p <- gsub("silti", "silty", d$soil_texture)
	p <- gsub("silt loam", "silty loam", p)
	d$soil_texture <- c(p)
	d$soil_texture[p %in% c("0", "fail")] <- NA
	d$soil_texture[p %in% "sandy"] <- "coarse"
	p <- d$soil_constraint
	d$soil_constraint <- NA
	d$soil_constraint[grepl("acid", p)] <- "acidity"
	d$soil_constraint[grepl("flood|food", p)] <- "flooding"
	d$soil_constraint[grepl("low om", p)] <- "low organic matter"
	d$soil_constraint[p %in% "no"] <- "none"

	d$country <- "Nepal"
	d$adm2 <- "Sunsari"
	d$season <- "rabi"
	# centroid of the district
	d$latitude <- 26.628
	d$longitude <- 87.175
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 15000

	d$trial_id <- paste(d$location, d$year, sep="_")
	d$plot_id <- paste(d$trial_id, d$field_id, d$row, sep="_")
	d$field_id <- paste(d$location, d$field_id, sep="_")
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- ifelse(is.na(d$irrigation_number) & is.na(d$irrigation_amount), NA, TRUE)
	d$herbicide_used <- ifelse(is.na(d$herbicide_product), NA, TRUE)
	d$insecticide_used <- ifelse(is.na(d$insecticide_product), NA, TRUE)
	d$fungicide_used <- ifelse(is.na(d$fungicide_product), NA, TRUE)
	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE
	d$currency <- "NPR"
	d$seed_cost <- d$seed_rate * d$seed_price
	d$planting_date[is.na(d$planting_date)] <- substr(d$year[is.na(d$planting_date)], 1, 4)
	d$season[grepl("-0[2-4]-", d$planting_date)] <- "spring"
	d$yield_part <- ifelse(d$crop %in% c("lentil", "kidney bean"), "seed", "grain")
	## sun-dried grain, or standardized (maize in Saalbani 2015-16). The yield of maize was not standardized in Bhokraha in 2014-15
	d$yield_moisture <- ifelse(d$crop == "maize", NA, 12)
	i <- d$crop == "maize" & grepl("Maize 2014-15-LT-Bhokraha", d$file)
	d$yield_moisture[i] <- d$moisture[i]
	d$yield_moisture[grepl("Maize 2015-16-LT-Saalbani", d$file)] <- 15
	d$yield_moisture[grepl("Maize 2015-16-LT-Bhokraha", d$file)] <- 12
	d$moisture <- NULL
	d[c("file", "row", "year", "treatment_no", "seeded")] <- NULL
	# remove the variables that were not recorded
	d <- d[colSums(!is.na(d)) > 0]

	## daily rainfall (mm) in each node; rows are days, columns are months (October to September)
	get_rain <- function(f) {
		r <- as.data.frame(carobiner::read.excel(f, sheet="1- Daily rainfall", col_names=FALSE, col_types="text", na=c("", "X", "x"), n_max=45))
		h <- which(r[[1]] == "Date")
		v <- r[r[[1]] %in% 1:31, 2:13]
		month <- rep(match(substr(unlist(r[h, 2:13]), 1, 3), month.abb), each=nrow(v))
		data.frame(
			location = gsub(".*201[56]-1[67]-(LT-)?|-Suns.*", "", basename(f)),
			date = as.Date(paste(ifelse(month > 9, 2015, 2016), month, rep(1:nrow(v), 12), sep="-"), "%Y-%m-%d"),
			prec = as.numeric(unlist(v))
		)
	}
	# only the sheets for 2015-16 are used. The sheets for Simariya 2014-15 and Saalbani 2016-17 are copies of these
	wth <- do.call(rbind, lapply(ff[grepl("2015-16", basename(ff))], get_rain))
	wth <- unique(wth[!is.na(wth$date) & !is.na(wth$prec), ])
	# there is a row with the number 5 for all months
	wth <- wth[!(wth$location == "Bhaluwa" & format(wth$date, "%d") == "18" & wth$date < "2016-03-01"), ]
	wth$date <- as.character(wth$date)
	wth$country <- "Nepal"
	wth$adm2 <- "Sunsari"
	wth$latitude <- 26.628
	wth$longitude <- 87.175
	wth$geo_from_source <- FALSE
	wth$geo_uncertainty <- 15000

	carobiner::write_files(path, meta, d, wth=wth, issues=issues, notes=notes)
}
