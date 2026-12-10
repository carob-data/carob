# R script for "carob"
# license: GPL (>=3)

## NOTES
# On-farm alternative cropping-system trial at Malda, West Bengal. The grain-harvest sheet header says Country: WB (India) and District: Malda.
# Latitude and longitude columns on the site sheet are empty.
# In the 2015-16 fertilizer sheet, N.kg.ha matches urea and DAP nitrogen. P.kg.ha equals DAP times 0.46 and K.kg.ha equals MOP times 0.60, so those two columns are oxides and are converted to elemental P and K.
# Zinc sulphate is recorded, and the zinc column repeats the product rate. The hydrate is not stated, so zinc is not stored.
# 2016-17 grain yield is quintals per hectare.

## ISSUES
# Coordinates are not in the files.
# 2016-17 fertilizer, pesticide, and irrigation blocks are repeated across the sheet and are not read.
# Kharif and pre-kharif yields on the 2016-17 stat sheet are not in the rabi crop rows.
# Biomass is not labeled fresh or dry. One 2016-17 lentil harvest serial is outside 2014-2018 and is not stored.
# One harvest cell is the text 29-02-2017. 2017 is not a leap year, so that date is not stored.
# Plot size in 2016-17 is 666.5 m2.

## NOT PROCESSED
# 2015-16: rainfall, land preparation, crop management operations, irrigation amounts, ponding, pesticides, weeds, biomass, soil analysis, prices.
# 2016-17: Crop Management, Land Preparation, Summary costs, pivot table, and the stat sheet except the node name.
# Zinc sulphate rate.


carob_script <- function(path) {

"
4.6-Rabi (winter) crops-all nodes-Alternative cropping systems trial -Malda-West Bengal

Farmer participatory on-farm trials with CA technologies comparing with farmers’ practices (CT), were conducted in several fields in each community. Likewise, farmer-participatory alternative cropping systems trials were conducted comparing to exiting systems to find out suitable and more profitable cropping systems, prioritized to increase visibility and to avoid implementation and management problems that emerge when utilizing small plots with significant edge effects. Most trials were replicated in several fields within each community and were farmer-managed with backstopping from project staff and NARES partners. Project partners and staff coordinated monitored and acquired data. Where possible, collaborating farmers were selected by the community, and the project worked with already existed farmer groups, with groups of both men and women farmers.
"

	uri <- "hdl:11529/10548383"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIMMYT",
		publication = NA,
		project = "SRFSI",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "crop_rotation",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 65,
		carob_effort = 0
	)

	read_irr <- function(f, site_no, tmnt, seq_id, tmnt_no = NULL) {
		n <- length(site_no)
		empty <- data.frame(irrigated=rep(NA, n), irrigation_number=rep(NA_integer_, n), irrigation_amount=rep(NA_real_, n))
		sh <- readxl::excel_sheets(f)
		ish <- sh[grepl("irrig", sh, ignore.case=TRUE)]
		if (!length(ish)) return(empty)
		ri <- tryCatch(as.data.frame(carobiner::read.excel.hdr(f, sheet=ish[1], skip=4, hdr=2, col_types="text")), error=function(e) NULL)
		if (is.null(ri) || !nrow(ri)) return(empty)
		if (!"Site.No" %in% names(ri) && "Unique.Farmer.s.code" %in% names(ri)) ri$Site.No <- ri$Unique.Farmer.s.code
		if (!"Site.No" %in% names(ri)) return(empty)
		# drop blank rows
		keep <- !is.na(ri$Site.No) & nzchar(trimws(as.character(ri$Site.No)))
		ri <- ri[keep, , drop=FALSE]
		if (!nrow(ri)) return(empty)
		dcols <- grep("Date\\.of\\.irrigation|Irrigation\\.[0-9]+_Date", names(ri), ignore.case=TRUE)
		nirr <- if (length(dcols)) apply(ri[, dcols, drop=FALSE], 1, function(z) sum(!is.na(z) & !(trimws(as.character(z)) %in% c("", "0", "-", "NA", "na")))) else rep(NA_integer_, nrow(ri))
		wcols <- grep("Irrigation\\.water\\.(ha\\.cm|cm\\.ha)", names(ri), ignore.case=TRUE)
		iamt <- rep(NA_real_, nrow(ri))
		if (length(wcols)) {
			wv <- trimws(as.character(ri[[wcols[1]]]))
			wv[wv %in% c("", "-", "NA", "na", "#DIV/0!", "#VALUE!", "#REF!")] <- NA_character_
			# ha-cm to mm (x 10)
			iamt <- as.numeric(wv) * 10
		}
		# match on (Site.No, Tmnt, seq) then fallback to (Site.No, Tmnt.No, seq) or (Site.No, seq)
		idx <- rep(NA_integer_, n)
		if (!is.null(tmnt) && "Tmnt" %in% names(ri)) {
			ri_seq <- ave(seq_len(nrow(ri)), trimws(as.character(ri$Site.No)), trimws(as.character(ri$Tmnt)), FUN=seq_along)
			idx <- match(paste(trimws(as.character(site_no)), trimws(as.character(tmnt)), seq_id), paste(trimws(as.character(ri$Site.No)), trimws(as.character(ri$Tmnt)), ri_seq))
		}
		if (all(is.na(idx)) && !is.null(tmnt_no) && "Tmnt.No" %in% names(ri)) {
			ri_seq <- ave(seq_len(nrow(ri)), trimws(as.character(ri$Site.No)), trimws(as.character(ri$Tmnt.No)), FUN=seq_along)
			idx <- match(paste(trimws(as.character(site_no)), trimws(as.character(tmnt_no)), seq_id), paste(trimws(as.character(ri$Site.No)), trimws(as.character(ri$Tmnt.No)), ri_seq))
		}
		if (all(is.na(idx))) {
			ri_seq <- ave(seq_len(nrow(ri)), trimws(as.character(ri$Site.No)), FUN=seq_along)
			idx <- match(paste(trimws(as.character(site_no)), seq_id), paste(trimws(as.character(ri$Site.No)), ri_seq))
		}
		m_nirr <- as.integer(nirr[idx])
		m_iamt <- iamt[idx]
		m_nirr[!is.na(m_nirr) & m_nirr == 0 & is.na(m_iamt)] <- NA_integer_
		m_irr <- ifelse((!is.na(m_nirr) & m_nirr > 0) | (!is.na(m_iamt) & m_iamt > 0), TRUE, ifelse(!is.na(m_iamt) & m_iamt == 0, FALSE, NA))
		data.frame(irrigated=m_irr, irrigation_number=m_nirr, irrigation_amount=m_iamt)
	}

	as_date <- function(x) {
		if (inherits(x, "POSIXt") || inherits(x, "Date")) {
			y <- as.character(as.Date(x))
		} else if (is.numeric(x)) {
			y <- as.character(as.Date(x, origin="1899-12-30"))
		} else {
			y <- trimws(as.character(x))
			y[y %in% c("", "NA")] <- NA_character_
		}
		yr <- as.integer(substr(y, 1, 4))
		y[!is.na(yr) & (yr < 2014 | yr > 2018)] <- NA_character_
		y
	}

	crop_name <- function(x) {
		x <- tolower(trimws(as.character(x)))
		x[x %in% c("balck cumin", "black cumin")] <- "black cumin"
		x[x == "corriander"] <- "coriander"
		x
	}

	rotation <- function(x) {
		x <- trimws(as.character(x))
		m <- c(
			"R-W-Mun" = "rice;wheat;mung bean",
			"R-L-Mun" = "rice;lentil;mung bean",
			"R-C-Mun" = "rice;coriander;mung bean",
			"R-BC-Mun" = "rice;black cumin;mung bean",
			"R-L-R" = "rice;lentil;rice",
			"BG-W-J" = "black gram;wheat;jute",
			"BG-L-J" = "black gram;lentil;jute",
			"Rice-Wheat" = "rice;wheat",
			"RICE- WHEAT" = "rice;wheat",
			"RICE-LENTIL-MUNGBEAN" = "rice;lentil;mung bean",
			"RICE-LENTIL-MUNG BEAN" = "rice;lentil;mung bean",
			"Rice-Lentil-Mungbean" = "rice;lentil;mung bean",
			"RICE-CORRIANDER" = "rice;coriander;mung bean",
			"Rice-Coriander" = "rice;coriander",
			"RICE-BLACK CUMIN" = "rice;black cumin;mung bean",
			"Rice-Black Cumin" = "rice;black cumin",
			"RICE-MUSTARD-BORO RICE" = "rice;mustard;rice",
			"Rice-Mustard-Boro" = "rice;mustard;rice",
			"BLACK GRAM-WHEAT-JUTE" = "black gram;wheat;jute",
			"BLACK GRAM-LENTIL-JUTE" = "black gram;lentil;jute"
		)
		out <- unname(m[x])
		miss <- is.na(out)
		out[miss] <- x[miss]
		out
	}

	f1 <- ff[basename(ff) == "Rabi crops  2015-16-ACST-All node -Malda.xlsx"]
	r1 <- as.data.frame(carobiner::read.excel.hdr(f1, sheet="4- Stand counts & Phenology", skip=4, hdr=2))
	r2 <- as.data.frame(carobiner::read.excel.hdr(f1, sheet="14 - Grain Harvest ", skip=4, hdr=2))
	r3 <- as.data.frame(carobiner::read.excel.hdr(f1, sheet="6 - Fertilizer amounts ", skip=4, hdr=2))
	r4 <- as.data.frame(carobiner::read.excel.hdr(f1, sheet="7 - Irrigation ", skip=4, hdr=2))
	r1 <- r1[!is.na(r1$Year) & !is.na(r1$Crop), ]
	r2 <- r2[!is.na(r2$Year), ]
	r3 <- r3[!is.na(r3$Year), ]

	key <- function(x) {
		paste(
			trimws(as.character(x$Year)),
			trimws(as.character(x$Node)),
			trimws(as.character(x$Site.No)),
			trimws(toupper(as.character(x$Farmer.s.name))),
			trimws(toupper(as.character(x$Tmnt)))
		)
	}
	ig <- match(key(r1), key(r2))
	ifr <- match(key(r1), key(r3))
	irr <- read_irr(f1, r1$Site.No, r1$Tmnt, ave(seq_len(nrow(r1)), r1$Site.No, r1$Tmnt, FUN=seq_along), if ("Tmnt.No" %in% names(r1)) r1$Tmnt.No else NULL)

	prod <- function(x) {
		x <- trimws(as.character(x))
		x[x %in% c("", "NA")] <- NA_character_
		x[toupper(x) == "MURIATE"] <- "KCl"
		x[toupper(x) == "UREA"] <- "urea"
		x[toupper(x) == "DAP"] <- "DAP"
		x[toupper(x) == "ZINC SULPHATE"] <- "ZnSO4"
		x
	}
	p1 <- prod(r3$Rabi_Fertilizer.1.Application_Product.used)[ifr]
	p2 <- prod(r3$Fertilizer.2.Application_Product.used)[ifr]
	p3 <- prod(r3$Fertilizer.3.Application_Product.used)[ifr]
	p4 <- prod(r3$Fertilizer.4.Application_Product.used)[ifr]
	p5 <- prod(r3$Fertilizer.5.Application_Product.used)[ifr]
	fertilizer_type <- apply(cbind(p1, p2, p3, p4, p5), 1, function(z) {
		z <- unique(z[!is.na(z)])
		if (length(z) == 0) NA_character_ else paste(z, collapse=";")
	})

	yn <- grep("Year$", names(r4), value=TRUE)[1]
	r4 <- r4[!is.na(r4[[yn]]), ]
	r4$Year <- r4[[yn]]
	datecols <- grep("Date.of.irrigation", names(r4), value=TRUE)
	r4$irrigated <- FALSE
	for (dc in datecols) {
		r4$irrigated <- r4$irrigated | !is.na(r4[[dc]])
	}
	ii <- match(key(r1), key(r4))

	variety <- trimws(as.character(r1$Variety))
	variety[toupper(variety) == "LOCAL"] <- "local"

	d1 <- data.frame(
		crop = crop_name(r1$Crop),
		variety = variety,
		treatment = trimws(as.character(r1$Cropping.System)),
		crop_rotation = rotation(r1$Cropping.System),
		location = carobiner::fix_name(r1$Node, "title"),
		irrigation_number = irr$irrigation_number,
		irrigation_amount = irr$irrigation_amount,
		plot_id = trimws(as.character(r1$Site.No)),
		rep = as.integer(as.numeric(r1$Site.No)),
		planting_date = as_date(r1$Date.of.seeding.dd.mm.yy),
		harvest_date = as_date(r1$Datw.of.harvest.dd.mm.yy),
		yield = as.numeric(r2$GY.ton.ha[ig]) * 1000,
		seed_weight = as.numeric(r2$TGW[ig]),
		N_fertilizer = as.numeric(r3$N.kg.ha[ifr]),
		P_fertilizer = as.numeric(r3$P.kg.ha[ifr]) / 2.29,
		K_fertilizer = as.numeric(r3$K.kg.ha[ifr]) / 1.2051,
		fertilizer_type = fertilizer_type,
		irrigated = r4$irrigated[ii],
		season_label = trimws(as.character(r1$Year))
	)

	f2 <- ff[basename(ff) == "Rabi crops ACST 2016-17-All node-Malda.xlsx"]
	r5 <- carobiner::read.excel(f2, sheet="Crop Parameter", fix_names=TRUE)
	r5 <- r5[!is.na(r5$Crop), ]
	r6 <- carobiner::read.excel(f2, sheet="Crop Management", fix_names=TRUE)
	r6 <- r6[!is.na(r6$Crop), ]
	r7 <- carobiner::read.excel(f2, sheet="stat", fix_names=TRUE)
	r7 <- r7[!is.na(r7$year), ]
	k2 <- paste(trimws(toupper(as.character(r5$Farmer.s.name))), trimws(toupper(as.character(r5$Tmnt))), trimws(as.character(r5$Year)))
	ks <- paste(trimws(toupper(as.character(r7$far))), trimws(toupper(as.character(r7$sys))), trimws(as.character(r7$year)))
	isn <- match(k2, ks)
	kcm <- paste(trimws(toupper(as.character(r6$Farmer.s.name))), trimws(toupper(as.character(r6$Tmnt))), trimws(as.character(r6$Year)), tolower(trimws(as.character(r6$Crop))))
	kcp <- paste(k2, tolower(trimws(as.character(r5$Crop))))
	icm <- match(kcp, kcm)

	# Crop Management stores harvest day as an Excel serial in a text column.
	# 29-02-2017 is not a real date.
	doh <- trimws(as.character(r6$DOH))
	doh[doh == "29-02-2017"] <- NA_character_
	variety2 <- trimws(as.character(r5$Variety))
	variety2[toupper(variety2) == "LOCAL"] <- "local"

	d2 <- data.frame(
		crop = crop_name(r5$Crop),
		variety = variety2,
		treatment = trimws(as.character(r5$Tmnt)),
		crop_rotation = rotation(r5$Tmnt),
		location = carobiner::fix_name(r7$Node[isn], "title"),
		plot_id = trimws(as.character(r5$Site.No)),
		rep = as.integer(as.numeric(r5$Site.No)),
		planting_date = as_date(r5$DOS),
		harvest_date = as_date(as.numeric(doh[icm])),
		yield = as.numeric(r5$Yield.q.ha) * 100,
		seed_weight = as.numeric(NA),
		N_fertilizer = as.numeric(NA),
		P_fertilizer = as.numeric(NA),
		K_fertilizer = as.numeric(NA),
		fertilizer_type = as.character(NA),
		irrigated = as.logical(NA),
		season_label = trimws(as.character(r5$Year)),
		row_spacing = as.numeric(r5$Spacing.m) * 100,
		plot_area = as.numeric(r6$Plot.size.m2[icm])
	)

	d <- carobiner::bindr(d1, d2)
	d$location[d$location == "0"] <- NA_character_
	d$country <- "India"
	d$adm1 <- "West Bengal"
	d$adm2 <- "Malda"
	d$latitude <- 25.011
	d$longitude <- 88.141
	d$season <- "rabi"
	d$trial_id <- as.character(as.integer(as.factor(paste(d$location, d$season_label))))
	d$season_label <- NULL
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$geo_from_source <- FALSE
	d$yield_part <- ifelse(d$crop %in% c("wheat", "rice"), "grain", "seed")
	d$yield_part[d$crop == "black cumin"] <- "seed"

	d$geo_uncertainty <- ifelse(d$geo_from_source, NA_real_, 15000)
	d$geo_source <- ifelse(d$geo_from_source, NA_character_, "gazetteer")
	carobiner::write_files(path, meta, d)
}
