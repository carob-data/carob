# R script for "carob"
# license: GPL (>=3)

## NOTES
# Long-term rabi trials at Sunsari, Nepal. The site-sheet country cell is Nepal and the district cell is Sunsari. The dataset title also names Nepal.
# Grain yield columns are t/ha of air-dry grain and are stored as kg/ha. yield_isfresh is FALSE. Moisture percent is not given.
# P2O5.kg.ha and K2O.kg.ha are oxides and are converted to elemental P and K. N.kg.ha is elemental.
# The crop is taken from the column whose values are crop names. File names supply the crop when that column is a place name.
# Three 2016-17 wheat workbooks use a grain-harvest sheet numbered 13. Latitude and longitude were not filled in on the site sheets that were checked.

## ISSUES
# No coordinates in the site sheets that were checked.
# Plot area is 400 to 440 m2, above the usual plot-area range. The values are kept.
# Harvest cells that are not dates in 2010-2020 are left empty.
# Gypsum and zinc sulphate are product rates, and the hydrate is not stated, so they are not stored as nutrient rates.
# Some site and treatment rows are repeated, and some grain-yield cells are empty.
# One district cell says Sunsaril. It is stored as Sunsari.

## NOT PROCESSED
# Rainfall, land preparation, irrigation, ponding, pesticides, weeds, biomass samples, soil analysis, and prices.
# Farmer names.
# Gypsum.kg.ha and ZnSO4.kg.ha.
# Straw and total biomass. The sheets do not say whether those weights are fresh or dry.


carob_script <- function(path) {

"
2.6-Rabi (winter) crops-all nodes-Long term trial (LT)-Sunsari-Nepal

Farmers’ participatory researchers managed long-term trails aimed at improving the productivity, profitability, and sustainability of smallholder agriculture in the EGP by addressing the following objectives: 
1.	Understand farmer circumstances with respect to cropping systems, natural and economic resources base, livelihood strategies, and capacity to bear risk and undertake technological innovation. 
2.	Develop with farmers more productive and sustainable technologies that are resilient to climate risks and profitable for small holders. 
3.	Facilitate widespread adoption of sustainable, resilient, and more profitable farming systems.
"

	uri <- "hdl:11529/10548382"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		project = "SRFSI",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "land_prep_method",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 72,
		carob_effort = 0
	)

	read_rain <- function(files, country, adm1, adm2, lat, lon, unc = 15000) {
		mon_map <- c(jan=1, feb=2, mar=3, apr=4, may=5, jun=6, jul=7, aug=8, sep=9, oct=10, nov=11, dec=12)
		out <- list()
		for (f in files) {
			bn <- basename(f)
			m2 <- regmatches(bn, regexpr("20[0-9]{2}-[0-9]{2}", bn))
			if (length(m2) && nzchar(m2)) {
				y1 <- as.integer(substr(m2, 1, 4))
				y2 <- as.integer(paste0("20", substr(m2, 6, 7)))
				is_rabi <- TRUE
			} else {
				m1 <- regmatches(bn, regexpr("20[0-9]{2}", bn))
				if (!length(m1) || !nzchar(m1)) next
				y1 <- as.integer(m1); y2 <- y1; is_rabi <- FALSE
			}
			sh <- readxl::excel_sheets(f)
			rsh <- sh[grepl("daily\\s*rain|dialy\\s*rain", sh, ignore.case=TRUE)]
			for (s in rsh) {
				r <- as.data.frame(carobiner::read.excel(f, sheet=s, col_names=FALSE, col_types="text"))
				if (nrow(r) < 8 || ncol(r) < 5) next
				r1 <- trimws(as.character(unlist(r[1, ])))
				ni <- grep("Community|Node", r1, ignore.case=TRUE)
				loc <- NA_character_
				if (length(ni)) {
					rest <- r1[(ni[1] + 1):length(r1)]
					rest <- rest[!is.na(rest) & nzchar(rest) & rest != "0"]
					if (length(rest)) loc <- carobiner::fix_name(rest[1], "title")
				}
				if (is.na(loc) || tolower(loc) == "aaa") loc <- adm2
				hrow <- which(apply(r[1:min(10, nrow(r)), , drop=FALSE], 1, function(z) any(grepl("^Date$", trimws(z), ignore.case=TRUE))))
				if (!length(hrow)) next
				hrow <- hrow[1]
				hdr <- trimws(as.character(unlist(r[hrow, ])))
				dstr <- trimws(as.character(r[[1]]))
				ok_d <- which(dstr %in% as.character(1:31) & seq_len(nrow(r)) > hrow)
				if (!length(ok_d)) next
				days <- as.integer(dstr[ok_d])
				for (j in 2:min(ncol(r), length(hdr))) {
					hj <- hdr[j]
					if (is.na(hj) || !nzchar(hj)) next
					mon <- NA_integer_; yr <- NA_integer_
					if (nchar(hj) == 5 && !grepl("[^0-9]", hj)) {
						dt0 <- as.Date(as.numeric(hj), origin="1899-12-30")
						mon <- as.integer(format(dt0, "%m"))
						yr <- as.integer(format(dt0, "%Y"))
					} else {
						mk <- tolower(substr(hj, 1, 3))
						if (mk %in% names(mon_map)) {
							mon <- mon_map[[mk]]
							if (is_rabi) yr <- if (mon >= 10) y1 else y2 else { if (mon >= 10) next; yr <- y1 }
						}
					}
					if (is.na(mon) || is.na(yr)) next
					rawv <- trimws(as.character(r[ok_d, j]))
					rawv <- gsub("\\.\\.+", ".", gsub(",", ".", rawv))
					rawv[rawv %in% c("", "-", "NA", "na", "X", "x")] <- NA_character_
					keep <- !is.na(rawv)
					if (!any(keep)) next
					dts <- as.Date(sprintf("%04d-%02d-%02d", yr, mon, days[keep]), format="%Y-%m-%d")
					ok_dt <- !is.na(dts)
					if (!any(ok_dt)) next
					out[[length(out) + 1]] <- data.frame(
						country = country, adm1 = adm1, adm2 = adm2, location = loc,
						latitude = lat, longitude = lon, geo_from_source = FALSE,
						geo_uncertainty = unc, geo_source = "gazetteer",
						date = as.character(dts[ok_dt]), prec = as.numeric(rawv[keep][ok_dt])
					)
				}
			}
		}
		if (!length(out)) return(NULL)
		w <- do.call(rbind, out)
		w[!duplicated(w[, c("location", "date")]), ]
	}

	header_value <- function(cells, label) {
		i <- which(cells == label)
		if (!length(i)) return(NA_character_)
		rest <- cells[(i[1] + 1):length(cells)]
		rest <- rest[!is.na(rest) & nzchar(rest)]
		if (!length(rest)) return(NA_character_)
		rest[1]
	}
	num <- function(x) {
		if (is.null(x)) return(rep(NA_real_, 1))
		if (is.numeric(x)) return(x)
		x <- trimws(as.character(x))
		x[x %in% c("", "-", "NA")] <- NA_character_
		x[grepl("[A-Za-z]", x)] <- NA_character_
		as.numeric(x)
	}
	sheets_of <- function(f) {
		tmp <- tempfile()
		dir.create(tmp)
		utils::unzip(f, files="xl/workbook.xml", exdir=tmp)
		xml <- paste(readLines(file.path(tmp, "xl", "workbook.xml"), warn=FALSE), collapse="")
		unlink(tmp, recursive=TRUE)
		m <- gregexpr('name="[^"]+"', xml)
		hit <- sub('^name="([^"]+)"$', "\\1", unlist(regmatches(xml, m)))
		gsub("&amp;", "&", hit, fixed=TRUE)
	}
	read_block <- function(f, sheet) {
		r1 <- carobiner::read.excel(f, sheet=sheet, n_max=12, col_names=FALSE, col_types="text")
		first <- trimws(as.character(r1[[1]]))
		i <- which(first == "Year")[1]
		if (length(i) == 0 || is.na(i)) i <- 5
		sk <- i - 1
		if (sk < 2) sk <- 2
		carobiner::read.excel.hdr(f, sheet=sheet, skip=sk, hdr=2, col_types="text")
	}
	col_one <- function(x, pattern) {
		nm <- grep(pattern, names(x), value=TRUE)
		if (!length(nm)) return(rep(NA, nrow(x)))
		nm <- nm[order(nchar(nm))]
		x[[nm[1]]]
	}
	norm_crop <- function(x) {
		x <- tolower(trimws(as.character(x)))
		x[is.na(x) | x %in% c("", "na", "0", "-")] <- NA_character_
		x[x %in% c("kidney bean", "kidneybean")] <- "kidney bean"
		x[x %in% c("chick pea", "chickpea")] <- "chickpea"
		x[x %in% c("paddy", "aman rice", "aman")] <- "rice"
		x
	}
	known <- c("rice", "wheat", "maize", "lentil", "kidney bean", "chickpea", "mustard", "mung bean", "potato")
	pick_crop <- function(x) {
		nm <- grep("Crop", names(x), value=TRUE)
		nm <- nm[!grepl("System|sequence|rotation", nm, ignore.case=TRUE)]
		best <- rep(NA_character_, nrow(x))
		bestn <- 0
		for (k in nm) {
			v <- norm_crop(x[[k]])
			n <- sum(v %in% known, na.rm=TRUE)
			if (n > bestn) {
				best <- v
				bestn <- n
			}
		}
		best
	}
	pick_tmnt <- function(x) {
		nm <- grep("Tmnt", names(x), value=TRUE)
		nm <- nm[!grepl("No", nm)]
		if (!length(nm)) nm <- grep("Tmnt", names(x), value=TRUE)
		if (!length(nm)) return(rep(NA_character_, nrow(x)))
		best <- nm[1]
		bestn <- -1
		for (k in nm) {
			v <- trimws(as.character(x[[k]]))
			v <- v[!is.na(v) & nzchar(v)]
			n <- length(unique(v))
			if (n > bestn && n < max(nrow(x), 1)) {
				best <- k
				bestn <- n
			}
		}
		trimws(as.character(x[[best]]))
	}
	as_date <- function(x) {
		if (is.null(x)) return(NA_character_)
		if (inherits(x, "POSIXt") || inherits(x, "Date")) {
			out <- as.character(as.Date(x))
		} else if (is.numeric(x)) {
			out <- as.character(as.Date(x, origin="1899-12-30"))
		} else {
			x <- trimws(as.character(x))
			x[!nzchar(x) | x %in% c("-", "NA")] <- NA_character_
			out <- rep(NA_character_, length(x))
			iso <- !is.na(x) & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}", x)
			if (any(iso)) out[iso] <- substr(x[iso], 1, 10)
			ser <- !is.na(x) & grepl("^[0-9]+(\\.[0-9]+)?$", x)
			if (any(ser)) {
				v <- as.numeric(x[ser])
				ok <- v > 20000 & v < 80000
				out[which(ser)[ok]] <- as.character(as.Date(v[ok], origin="1899-12-30"))
			}
		}
		bad <- !is.na(out) & (out < "2010-01-01" | out > "2020-12-31")
		out[bad] <- NA_character_
		out
	}
	crop_from_name <- function(bn) {
		bn <- tolower(bn)
		if (grepl("rice", bn)) return("rice")
		if (grepl("wheat", bn)) return("wheat")
		if (grepl("maize", bn)) return("maize")
		if (grepl("lentil", bn)) return("lentil")
		if (grepl("kidney", bn)) return("kidney bean")
		NA_character_
	}

	one <- function(f) {
		sh <- sheets_of(f)
		gs <- sh[grepl("Grain Harvest", sh)]
		ps <- sh[grepl("Stand counts", sh)]
		fs <- sh[grepl("Fertilizer amount", sh)]
		if (!length(gs) || !length(ps)) return(NULL)
		gh <- read_block(f, gs[1])
		ph <- read_block(f, ps[1])
		ft <- NULL
		if (length(fs)) ft <- read_block(f, fs[1])
		r2 <- carobiner::read.excel(f, sheet=sh[grepl("Site information", sh)][1], col_names=FALSE)
		cells <- trimws(as.character(unlist(r2[1, ])))
		cells[is.na(cells)] <- ""
		raw_country <- header_value(cells, "Country:")
		country <- raw_country
		adm1 <- NA_character_
		if (!is.na(raw_country) && grepl("India", raw_country)) {
			country <- "India"
			if (grepl("Bihar", raw_country)) adm1 <- "Bihar"
		}
		gh$crop <- pick_crop(gh)
		if (all(is.na(gh$crop))) gh$crop <- pick_crop(ph)[seq_len(nrow(gh))]
		if (all(is.na(gh$crop))) gh$crop <- crop_from_name(basename(f))
		gh$tmnt <- pick_tmnt(gh)
		gh$site <- as.character(col_one(gh, "^Site"))
		gh$year <- as.character(col_one(gh, "^Year"))
		gh$season <- as.character(col_one(gh, "^Season"))
		gh$trial_code <- as.character(col_one(gh, "Trial.Code"))
		add_seq <- function(s, t) ave(seq_along(s), s, t, FUN=seq_along)
		gh$seq <- add_seq(gh$site, gh$tmnt)
		ycol <- grep("yield", names(gh), ignore.case=TRUE, value=TRUE)
		ycol <- ycol[grepl("t.ha|t/ha", ycol, ignore.case=TRUE)]
		pref <- ycol[grepl("Grain|Sun.dry|Calculation", ycol)]
		if (length(pref)) ycol <- pref
		ycol <- ycol[!grepl("Straw|Biomass|HI", ycol)]
		yield <- rep(NA_real_, nrow(gh))
		if (length(ycol)) yield <- num(gh[[ycol[1]]])
		ok <- yield[!is.na(yield)]
		if (length(ok) && median(ok) < 40) yield <- yield * 1000
		nfer <- rep(NA_real_, nrow(gh))
		pfer <- nfer
		kfer <- nfer
		if (!is.null(ft)) {
			ft$tmnt <- pick_tmnt(ft)
			ft$site <- as.character(col_one(ft, "^Site"))
			ft$year <- as.character(col_one(ft, "^Year"))
			ft$seq <- add_seq(ft$site, ft$tmnt)
			keyg <- paste(gh$site, gh$tmnt, gh$year, gh$seq)
			keyf <- paste(ft$site, ft$tmnt, ft$year, ft$seq)
			ix <- match(keyg, keyf)
			nc <- grep("N\\.kg\\.ha", names(ft), value=TRUE)
			pc <- grep("P2O5\\.kg\\.ha", names(ft), value=TRUE)
			kc <- grep("K2O\\.kg\\.ha", names(ft), value=TRUE)
			if (length(nc)) nfer <- num(ft[[nc[1]]][ix])
			if (length(pc)) pfer <- num(ft[[pc[1]]][ix]) / 2.29
			if (length(kc)) kfer <- num(ft[[kc[1]]][ix]) / 1.2051
		}
		ph$tmnt <- pick_tmnt(ph)
		ph$site <- as.character(col_one(ph, "^Site"))
		ph$seq <- add_seq(ph$site, ph$tmnt)
		ixp <- match(paste(gh$site, gh$tmnt, gh$seq), paste(ph$site, ph$tmnt, ph$seq))
		variety <- as.character(col_one(ph, "^Variety"))[ixp]
		variety <- trimws(variety)
		variety[!nzchar(variety) | variety %in% c("NA", "0")] <- NA_character_
		season <- tolower(trimws(gh$season))
		season[grepl("kharif|monsoon", season)] <- "kharif"
		season[grepl("rabi|winter", season)] <- "rabi"
		season[!season %in% c("kharif", "rabi")] <- NA_character_
		crop <- norm_crop(gh$crop)
		part <- ifelse(crop %in% c("rice", "wheat", "maize"), "grain", "seed")
		data.frame(
			country = country,
			adm1 = "Koshi",
			adm2 = header_value(cells, "District:"),
			location = header_value(cells, "Community/Node:"),
			latitude = 26.628,
			longitude = 87.175,
			year = gh$year,
			season = season,
			trial_code = gh$trial_code,
			plot_id = paste(gh$site, gh$tmnt, gh$seq, sep="_"),
			treatment = gh$tmnt,
			crop = crop,
			variety = variety,
			yield = yield,
			yield_part = part,
			plot_area = num(col_one(gh, "Plot.size")),
			row_spacing = num(col_one(ph, "Row.spacing")[ixp]),
			seed_rate = num(col_one(ph, "Seedrate|Seed.rate")[ixp]),
			planting_date = as_date(col_one(ph, "Date.of.seeding")[ixp]),
			harvest_date = as_date(col_one(ph, "Datw.of.harvest|Date.of.harvest")[ixp]),
			anthesis_days = num(col_one(ph, "anthesis.DAS")[ixp]),
			maturity_days = num(col_one(ph, "maturity.DAS")[ixp]),
			N_fertilizer = nfer,
			P_fertilizer = pfer,
			K_fertilizer = kfer
		)
	}

	parts <- lapply(ff[basename(ff) %in% c(
		"Kidneybean 2015-16-LT-Saalbani-Sunsari.xlsx",
		"Kidneybean 2016-17-LT-Saalbani-Sunsari.xlsx",
		"Lentil 2014-15-LT-Simariya-Sunsari.xlsx",
		"Lentil 2015-16-LT-Bhaluwa-Sunsari.xlsx",
		"Maize 2014-15-LT-Bhokraha-Sunsari.xlsx",
		"Maize 2014-15-LT-Saalbani-Sunsari.xlsx",
		"Maize 2015-16-LT-Bhokraha-Sunsari.xlsx",
		"Maize 2015-16-LT-Saalbani-Sunsari.xlsx",
		"Maize 2016-17-LT-Bhokraha-Sunsari.xlsx",
		"Wheat 2014-15-LT-Bhaluwa-Sunsari.xlsx",
		"Wheat 2014-15-LT-Bhokraha-Sunsari.xlsx",
		"Wheat 2014-15-LT-Kaptanganj-Sunsari.xlsx",
		"Wheat 2014-15-LT-Simariya-Sunsari.xlsx",
		"Wheat 2015-16-Bhokraha-Sunsari.xlsx",
		"Wheat 2015-16-LT-Bhaluwa-Sunsari.xlsx",
		"Wheat 2015-16-LT-Kaptanganj-Sunsari.xlsx",
		"Wheat 2015-16-LT-Simariya-Sunsari.xlsx",
		"Wheat 2016-17-LT-Bhaluwa-Sunsari.xlsx",
		"Wheat 2016-17-LT-Bhokraha-Sunsaril.xlsx",
		"Wheat 2016-17-LT-Kaptanganj-Sunsari.xlsx",
		"Wheat 2016-17-LT-Simaria-Sunsari.xlsx"
	)], one)
	parts <- parts[!vapply(parts, is.null, logical(1))]
	d <- do.call(rbind, parts)
	d <- d[!is.na(d$treatment) & nzchar(d$treatment) & !is.na(d$crop), ]
	d$adm2 <- carobiner::fix_name(d$adm2, "title")
	d$adm2[d$adm2 %in% c("Susari", "Sunsaril")] <- "Sunsari"
	d$location <- carobiner::fix_name(d$location, "title")
	d$variety <- carobiner::fix_name(d$variety, "title")
	d$trial_id <- paste(d$location, d$year, d$season, sep="_")
	d$year <- NULL
	d$trial_code <- NULL
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$geo_from_source <- FALSE
	d$yield_isfresh <- FALSE
	d <- unique(d)

	d$land_prep_method <- ifelse(grepl("-CT", d$treatment), "conventional", ifelse(grepl("-ZT|-RL|-Relay", d$treatment), "none", NA_character_))
	d$geo_uncertainty <- 15000
	d$geo_source <- "gazetteer"
	wth <- read_rain(ff, "Nepal", NA_character_, "Sunsari", 26.628, 87.185)
	carobiner::write_files(path, meta, d, wth=wth)
}
