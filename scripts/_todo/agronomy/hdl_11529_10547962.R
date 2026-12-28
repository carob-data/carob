# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# insecticide_product: cartap

carob_script <- function(path) {

"
1.8-Kharif (summer) rice-all nodes-Long term (LT) trial-Malda-West Bengal

Farmers’ participatory researchers managed long-term trails aimed to improve the productivity, profitability, and sustainability of smallholder agriculture in the EGP by activities carried out to address the objectives: 
1.	Understand farmer circumstances with respect to cropping systems, natural and economic resources base, livelihood strategies, and capacity to bear risk and undertake technological innovation. 
2.	Develop with farmers more productive and sustainable technologies that are resilient to climate risks and profitable for small holders. 
3.	Facilitate widespread adoption of sustainable, resilient, and more profitable farming systems. 
"

issues <- "
	The yield, biomass, dates and farmers for Manikchak 2017 and Urgitola 2017 are the same (40 plots).
	They are included once, as Urgitola, because the treatments are complete and the site numbers are those of 2014 to 2016.
	The land preparation, weeding and pesticide records for Urgitola 2017 are copies of 2016.
	They are not used; the fertilizer, irrigation, herbicides and transplanting dates are from the Manikchak workbook.
	There are no coordinates in the workbooks. The centroid of the district is used for all locations.
"

notes <- "
	Long-term trial of the SRFSI project (rice followed by wheat, maize, lentil, kidney bean, mustard, mung bean or jute).
	Treatment codes: establishment of rice, tillage of the rabi crop, and tillage of the third crop.
	CTTPR: transplanted after puddling; UPTPR: transplanted, not puddled; ZTDSR: direct seeded without tillage.
	Grain and biomass are sun-dried (12% moisture, Islam et al. 2019).
	N, P and K were computed from the amounts of each product in each plot, because the totals in the workbook
	do not include all applications. Standard nutrient contents were used because grades were increased by dragging cells.
	The NPK fertilizer is 10-26-26. Records without NPK are incomplete; N, P and K are set to NA.
	Some 1000 grain weights (more than 40 g) were removed.
	Dates that are not possible (for example flowering after harvest) were set to NA.
	The rainfall for 2017 is a copy of 2016 and is not used.
	MISSING: site characteristics.
	NOT PROCESSED: labour, time, plant counts, ponding, weed and disease scores, herbicide rates, straw price, and harrowing.
"

	uri <- "hdl:11529/10547962"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=2,
		data_organization = "CIMMYT; UBKV",
		publication = "doi:10.1016/j.fcr.2019.04.005",
		project = "SRFSI",
		carob_date = "202?-??-??",
		design = "on-farm, farmers as replicates, unbalanced",
		data_type = "on-farm experiment",
		treatment_vars = "land_prep_method;planting_method",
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
		"pretilach", "pretilachlor", "herbicide",
		"^2[-,]4", "2,4-D", "herbicide",
		"bis-?pyrib|nomni", "bispyribac-sodium", "herbicide",
		"ricestar|fenoxaprop", "fenoxaprop-p-ethyl", "herbicide",
		"sunrice", "ethoxysulfuron", "herbicide",
		"darsban|chlorp|chlorop", "chlorpyrifos", "insecticide",
		"fipronil", "fipronil", "insecticide",
		"chlorantr", "chlorantraniliprole", "insecticide",
		"cartap", "cartap", "insecticide",
		"carbofuran|carbutaf", "carbofuran", "insecticide",
		"nativo|trifloxi", "trifloxystrobin;tebuconazole", "fungicide"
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
			harvest_days = days(pheno[[34]], pheno[[15]])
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
		d$Zn_fertilizer <- amount("Zinc chelate", 12)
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

	ff2 <- ff[grepl("Manikchak", basename(ff))]
	ff <- ff[grepl("LT.*\\.xlsx$", basename(ff))]
	d <- do.call(carobiner::bindr, lapply(ff, read_season))

	d$location <- carobiner::fix_name(d$location, "title")
	d$crop <- "rice"
	## The workbook for Manikchak 2017 has the same farmers, dates, yields and biomass as Urgitola 2017, with other site numbers.
	## These records are not added, but the management is used because, for Urgitola, it is a copy of 2016 
	f <- ff2
	r <- as.data.frame(carobiner::read.excel(f, sheet="Crop Management", col_names=FALSE, col_types="text", na=c("", "NA")))
	r <- r[r[[4]] %in% 41:54, ]
	p <- as.data.frame(carobiner::read.excel(f, sheet="Crop Parameter", col_names=FALSE, col_types="text", na=c("", "NA")))
	p <- p[p[[4]] %in% 41:54, ]
	m <- data.frame(
		planting_date = dates(r[[10]]),
		transplanting_date = dates(r[[11]]),
		plot_area = num(r[[14]]),
		yield = num(p[[36]]) * 100
	)
	m$transplanting_date[grepl("DSR", r[[6]])] <- NA
	m$transplanting_days <- as.numeric(as.Date(m$transplanting_date) - as.Date(m$planting_date))
	## product, date, and g/plot of up to seven fertilizer applications
	i <- c(15, 32, 49, 66, 83, 100, 117)
	product <- sapply(r[i], tolower)
	type <- matrix(NA, nrow(product), ncol(product))
	type[grepl("npk", product)] <- "NPK"   # 10-26-26 
	type[grepl("urea", product)] <- "urea"
	type[grepl("mop", product)] <- "KCl"
	type[grepl("edta", product)] <- "Zinc chelate"
	kgha <- sapply(r[i+11], num) * 10 / m$plot_area
	type <- keep(type, kgha > 0)
	amount <- function(x, grade) rowSums((type %in% x) * kgha * grade / 100, na.rm=TRUE)
	m$N_fertilizer <- amount("urea", 46) + amount("NPK", 10)
	m$P_fertilizer <- amount("NPK", 26) / 2.29
	m$K_fertilizer <- (amount("KCl", 60) + amount("NPK", 26)) / 1.2051
	m$Zn_fertilizer <- amount("Zinc chelate", 12)
	m$fertilizer_cost <- rowSums((!is.na(type)) * kgha * sapply(r[i+12], num), na.rm=TRUE)
	m$fertilizer_type <- apply(type, 1, collapse)
	day <- keep(sapply(r[i+5], dates), !is.na(type))
	m$fertilizer_date <- apply(day, 1, \(x) collapse(sort(x)))
	m$N_splits <- apply(keep(day, type %in% c("NPK", "urea")), 1, \(x) length(unique(x[!is.na(x)])))
	## irrigation
	day <- sapply(r[c(152, 171, 190, 209, 228)], dates)
	m$irrigation_number <- as.integer(rowSums(!is.na(day)))
	m$irrigation_dates <- apply(day, 1, \(x) collapse(sort(x)))
	## herbicides
	i <- c(248, 265, 282, 299)
	product <- sapply(r[i], tolower)
	name <- matrix(NA, nrow(product), ncol(product))
	for (j in 1:nrow(pesticides)) name[grepl(pesticides$pattern[j], product)] <- pesticides$name[j]
	name[grepl("patelachor", product)] <- "pretilachlor"
	name[grepl("pendimithalin", product)] <- "pendimethalin"
	m$herbicide_product <- apply(name, 1, collapse)
	m$herbicide_dates <- apply(keep(sapply(r[i-1], dates), !is.na(name)), 1, \(x) collapse(sort(x)))
	i <- which(d$location == "Urgitola" & d$year == 2017)
	if (any(abs(d$yield[i] - m$yield) > 1)) stop("Manikchak and Urgitola do not have the same plots")
	d[i, c("land_prep_times", "land_prep_implement", "weeding_times", "weeding_dates", "insecticide_product", "fungicide_product",
		"pesticide_cost", "irrigation_amount", "irrigation_cost", "irrigation_fuel")] <- NA
	v <- setdiff(names(m), c("planting_date", "plot_area", "yield"))
	d[i, v] <- m[v]

	# a 1000 grain weight of more than 40 g is not possible for rice
	d$seed_weight[d$seed_weight > 40] <- NA
	d <- d[!is.na(d$yield), ]

	d$treatment <- gsub("^CTPR", "CTTPR", d$treatment)
	d$treatment <- gsub("CTMustard", "CTMu", gsub("ZTMustard", "ZTMu", d$treatment))
	d$treatment <- gsub("CTLentil", "CTL", gsub("ZTLentil", "ZTL", d$treatment))
	## rice was grown after conventional tillage and puddling (CTTPR), after unpuddled tillage (UPTPR), or without tillage (ZTDSR)
	rice <- gsub("-.*", "", d$treatment)
	d$land_prep_method <- c(CTTPR="puddled", UPTPR="not puddled", ZTDSR="none")[rice]
	d$planting_method <- c(CTTPR="transplanting", UPTPR="transplanting", ZTDSR="direct seeding")[rice]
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
	bad <- which(d$transplanting_days < 5 | d$transplanting_days > 70)
	d$transplanting_date[bad] <- NA
	d$transplanting_days[bad] <- NA

	## a zero indicates that the amounts of the main fertilizers were not recorded
	d[d$N_fertilizer %in% 0, c("N_fertilizer", "P_fertilizer", "K_fertilizer", "fertilizer_cost")] <- NA
	d$P_fertilizer[d$P_fertilizer == 0] <- NA
	d$fertilizer_cost[d$fertilizer_cost == 0] <- NA
	## varieties (some numbers were increased by dragging the cell in Excel)
	p <- tolower(d$variety)
	p[grepl("775", p)] <- "775 (Daania) Tata"
	p[grepl("786", p)] <- "786 (Sriram)"
	p[grepl("br-?11", p)] <- "BR 11"
	p[grepl("gourab", p)] <- "Gourab"
	p[grepl("kanak", p)] <- "Kanak NP-423"
	p[grepl("7029", p)] <- "MTU 7029"
	p[grepl("mtu 1[01]", p)] <- "MTU 1075"
	p[grepl("maharaja", p)] <- "Maharaja"
	p[grepl("narendra", p)] <- "Narendra Madhusudan"
	p[grepl("parosh", p)] <- "Parosh Mani"
	p[grepl("pratiksha", p)] <- "Pratiksha"
	p[grepl("s ?s ?1", p)] <- "SS 1"
	p[grepl("shilpi", p)] <- "Shilpi"
	p[grepl("^sourav$", p)] <- "Sourav"
	p[grepl("sourav-np", p)] <- "Sourav NP-950"
	p[grepl("^swarna$", p)] <- "Swarna"
	p[grepl("swarna sub", p)] <- "Swarna Sub-1"
	d$variety <- p
	d$crop_rotation <- c("R-W-MB"="rice;wheat;mung bean", "R-L-MB"="rice;lentil;mung bean", "R-M"="rice;maize", "R-Mu-M"="rice;mustard;maize")[d$crop_rotation]
	d[c("landscape_position", "soil_texture", "soil_constraint")] <- NULL

	d$country <- "India"
	d$adm1 <- "West Bengal"
	d$adm2 <- "Malda"
	d$season <- "kharif"
	# centroid of the district
	d$latitude <- 25.011
	d$longitude <- 88.141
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
	d$yield_moisture <- 12   # sun-dried
	d$currency <- "INR"
	d$seed_cost <- d$seed_rate * d$seed_price
	d$planting_date[is.na(d$planting_date)] <- substr(d$year[is.na(d$planting_date)], 1, 4)
	d[c("file", "row", "year", "treatment_no", "seeded")] <- NULL
	# remove the variables that were not recorded
	d <- d[colSums(!is.na(d)) > 0]

	## daily rainfall (mm) in each node; 2015 has one sheet per node, with days as rows and months (October to September) as columns
	f <- ff[grepl("2015-LT", basename(ff))]
	get_rain <- function(s) {
		r <- as.data.frame(carobiner::read.excel(f, sheet=s, col_names=FALSE, col_types="text", na=c("", "X", "x"), n_max=45))
		h <- which(r[[1]] == "Date")
		v <- r[r[[1]] %in% 1:31, 2:13]
		data.frame(
			location = r[grep("Country", r[[1]]), 10],
			date = as.Date(paste("2015", rep(match(substr(unlist(r[h, 2:13]), 1, 3), month.abb), each=nrow(v)), rep(1:nrow(v), 12), sep="-"), "%Y-%m-%d"),
			prec = as.numeric(unlist(v))
		)
	}
	w1 <- do.call(rbind, lapply(grep("^1.*rainfall", readxl::excel_sheets(f), value=TRUE, ignore.case=TRUE), get_rain))
	# October to December are for the year before
	i <- which(format(w1$date, "%m") > "09")
	w1$date[i] <- as.Date(gsub("^2015", "2014", w1$date[i]))

	# 2016 has one table (that is repeated in the file for 2017)
	r <- as.data.frame(carobiner::read.excel(ff[grepl("2016-LT", basename(ff))], sheet="All Node Rainfall Data", col_names=FALSE, col_types="text", na=c("", "X", "x")))
	node <- unlist(r[grep("^YEAR$", r[[3]]), 6:10])
	r <- r[grepl("^20", r[[3]]), ]
	w2 <- data.frame(
		location = rep(node, each=nrow(r)),
		date = as.Date(paste(r[[3]], match(carobiner::fix_name(substr(r[[4]], 1, 3), "title"), month.abb), r[[5]], sep="-"), "%Y-%m-%d"),
		prec = as.numeric(unlist(r[6:10]))
	)
	wth <- rbind(w1, w2)
	wth <- wth[!is.na(wth$date) & !is.na(wth$prec), ]
	wth$date <- as.character(wth$date)
	wth$location <- gsub("Ugritola", "Urgitola", gsub("Gour", "Gaur", carobiner::fix_name(wth$location, "title")))
	wth$country <- "India"
	wth$adm1 <- "West Bengal"
	wth$adm2 <- "Malda"
	wth$latitude <- 25.011
	wth$longitude <- 88.141
	wth$geo_from_source <- FALSE
	wth$geo_uncertainty <- 15000

	carobiner::write_files(path, meta, d, wth=wth, issues=issues, notes=notes)
}
