# R script for "carob"
# license: GPL (>=3)

## NOTES
# Yield is already kg/ha at 14% moisture. Nitrogen is total N when that column is present, otherwise the planting rate.
# Each Data sheet is one site. Planting date, variety, tillage, and irrigation come from the matching column of Variable Description.
# A rainfed irrigation cell is stored as not irrigated. A date in that cell is an irrigation date. Several irrigation dates are joined with "; ".
# Tillage is stored as conventional when the description says conventional.
# Harvest population in plants/m2 is stored as plants/ha when the site median is below 100.
# NDVI header cells are Excel serials or calendar dates. 15-Aug style dates are read as day, month, year.
# The title names Oaxaca, so the country is Mexico and adm1 is Oaxaca. Approximate municipality coordinates are imputed with geo_from_source = FALSE.
# The Huixtepec sheet is San Pablo Huixtepec in the variable description.
# TSP (19.23% elemental P) and KCl (49.8% elemental K) product rates from Variable Description are converted to elemental P and K; Treatment 8 in 2013 received neither P nor K (0). Zaachila 2013 omits the numeric rate for non-T8 plots (left NA).
# Daily weather from the Wheather sheets in both 2012 (Huixtepec, Sinaxtla) and 2013 (Cienega de Zimatlan, Tamazulapan del Progreso, Sinaxtla) is included in wth.
# Zaachila in 2013 was rainfed. The note says treatments 1 and 6 in replicate 3 were replanted.
# San Andrés Sinaxtla 2013 has one irrigation date.

## ISSUES
# Coordinates are approximate municipality centroids (geo_from_source = FALSE).
# Zaachila 2013 P and K rates omit the numeric dose before "kg/ha", so non-T8 rows have NA P_fertilizer and K_fertilizer.

## NOT PROCESSED
# Map sheet and phenology stage dates in Variable Description.


carob_script <- function(path) {

"
Maize experiment with increasing rates of nitrogen to develop a calibration for the GreenSeeker in Oaxaca.

The experiments were established with different rates of nitrogen in order to generate a wide range of values for NDVI and grain yield in order to develop a calibration model for the GreenSeeker in Oaxaca.
"

	uri <- "hdl:11529/10548679"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=2,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "N_fertilizer",
		response_vars = "yield;NDVI",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	num <- function(x) {
		x <- trimws(as.character(x))
		x[x %in% c("", "NA", "-", ".")] <- NA_character_
		bad <- !is.na(x) & (grepl("[A-Za-z]", x) | grepl("/", x))
		x[bad] <- NA_character_
		as.numeric(x)
	}
	n_rate <- function(x) {
		x0 <- trimws(as.character(x))
		trip <- !is.na(x0) & grepl("^[0-9]+(\\s*-\\s*[0-9]+){2}$", x0)
		x0[trip] <- sub("\\s*-.*", "", x0[trip])
		num(x0)
	}

	parse_one <- function(v, dmy) {
		v <- trimws(gsub("[\r\n]", " ", as.character(v)))
		if (is.na(v) || !nzchar(v) || v %in% c("NA", "-")) return(NA_character_)
		lead <- substr(v, 1, 5)
		if (nchar(v) >= 5 && gsub("[^0-9]", "", lead) == lead) {
			return(as.character(as.Date(as.numeric(lead), origin="1899-12-30")))
		}
		if (grepl("[A-Za-z]", v)) {
			p <- strsplit(v, "-")[[1]]
			if (length(p) != 3) return(NA_character_)
			mon <- match(tolower(substr(p[2], 1, 3)), c("jan","feb","mar","apr","may","jun","jul","aug","sep","oct","nov","dec"))
			if (is.na(mon)) return(NA_character_)
			day <- as.numeric(p[1])
			yr <- as.numeric(p[3])
			if (is.na(day) || is.na(yr)) return(NA_character_)
			if (yr < 100) yr <- yr + 2000
			return(sprintf("%04d-%02d-%02d", yr, mon, day))
		}
		p <- strsplit(v, "/")[[1]]
		if (length(p) != 3) return(NA_character_)
		a <- as.numeric(p[1])
		b <- as.numeric(p[2])
		yr <- as.numeric(p[3])
		if (any(is.na(c(a, b, yr)))) return(NA_character_)
		if (yr < 100) yr <- yr + 2000
		if (yr < 1990 || yr > 2030) return(NA_character_)
		if (a > 12) {
			day <- a
			mon <- b
		} else if (b > 12) {
			day <- b
			mon <- a
		} else if (isTRUE(dmy)) {
			day <- a
			mon <- b
		} else if (isFALSE(dmy)) {
			day <- b
			mon <- a
		} else {
			return(NA_character_)
		}
		if (mon < 1 || mon > 12 || day < 1 || day > 31) return(NA_character_)
		sprintf("%04d-%02d-%02d", yr, mon, day)
	}

	parse_date <- function(x, dmy) {
		vapply(x, parse_one, character(1), dmy=dmy, USE.NAMES=FALSE)
	}

	day_order <- function(x) {
		a <- c()
		b <- c()
		for (v in x) {
			p <- strsplit(as.character(v), "/")[[1]]
			if (length(p) != 3) next
			a <- c(a, as.numeric(p[1]))
			b <- c(b, as.numeric(p[2]))
		}
		if (length(a) == 0) return(NA)
		if (any(a > 12, na.rm=TRUE) && !any(b > 12, na.rm=TRUE)) return(TRUE)
		if (any(b > 12, na.rm=TRUE) && !any(a > 12, na.rm=TRUE)) return(FALSE)
		NA
	}

	site_key <- function(x) {
		x <- tolower(trimws(as.character(x)))
		x <- chartr("áéíóúñü", "aeiounu", x)
		x <- sub(" 20[0-9]{2}$", "", x)
		x <- sub("^data[- ]*", "", x)
		x <- sub("^el ", "", x)
		gsub("[^a-z0-9]", "", x)
	}

	fert_kg <- function(txt, trt, mult) {
		txt <- txt[1]
		if (is.na(txt) || !nzchar(txt) || txt == "-") return(rep(NA_real_, length(trt)))
		hit <- regexpr("[0-9]+(\\.[0-9]+)?", txt)
		rate <- if (hit >= 1) as.numeric(substr(txt, hit, hit + attr(hit, "match.length") - 1)) * mult else NA_real_
		out <- rep(rate, length(trt))
		if (grepl("treatment\\s*8\\s*without", txt, ignore.case=TRUE)) {
			out[!is.na(trt) & trt == 8] <- 0
		}
		out
	}

	site_info <- function(f) {
		r1 <- carobiner::read.excel(f, sheet="Variable Description", col_names=FALSE)
		name_at <- which(!is.na(as.character(unlist(r1[1, ]))))
		out <- list()
		for (j in name_at) {
			site <- trimws(as.character(r1[1, j]))
			if (!nzchar(site) || site == "NA") next
			if (j + 2 > ncol(r1)) next
			labs <- as.character(r1[[j + 1]])
			vals <- trimws(as.character(r1[[j + 2]]))
			getv <- function(label) {
				i <- which(labs == label)
				if (length(i) == 0) return(NA_character_)
				paste(vals[i], collapse=" | ")
			}
			irr_i <- grep("irrigation", labs, ignore.case=TRUE)
			k_i <- grep("^potassium", labs, ignore.case=TRUE)
			out[[site]] <- list(
				planting = getv("Planting Date"),
				variety = getv("Hibrid/Company"),
				tillage = getv("Tillage"),
				irrigation = if (length(irr_i) == 0) NA_character_ else vals[irr_i],
				p_txt = getv("Phosphorus fertilizer rate"),
				k_txt = if (length(k_i) == 0) NA_character_ else paste(vals[k_i], collapse=" | ")
			)
		}
		out
	}

	lookup_site <- function(loc, info) {
		keys <- names(info)
		if (length(keys) == 1) return(info[[keys]])
		want <- site_key(loc)
		keyed <- vapply(keys, site_key, character(1))
		hit <- keys[keyed == want]
		if (length(hit) == 1) return(info[[hit]])
		inside <- vapply(keyed, function(k) {
			nzchar(want) && nzchar(k) && (grepl(want, k, fixed=TRUE) || grepl(k, want, fixed=TRUE))
		}, logical(1))
		hit <- keys[inside]
		if (length(hit) == 1) return(info[[hit]])
		pref <- substr(want, 1, 7)
		hit <- keys[substr(keyed, 1, 7) == pref]
		if (length(hit) == 1) return(info[[hit]])
		NULL
	}

	books <- list(
		"GreenSeeker-Oaxaca 2012.xlsx" = c("Data-Huixtepec", "Data- San Andres Sinaxtla"),
		"GreenSeeker-Oaxaca 2013.xlsx" = c("Data-Ayoquezco de Aldama", "Data-Chocani,Tejupan", "Data-Santa Catarina Quiane", "Data-San Andrés Sinaxtla", "Data-Zaachila")
	)

	d_list <- list()
	long_list <- list()
	id0 <- 0L
	for (bn in names(books)) {
		f <- ff[basename(ff) == bn]
		yrs <- regmatches(bn, gregexpr("20[0-9]{2}", bn))[[1]]
		year <- paste(yrs, collapse="-")
		r1 <- site_info(f)
		sheets <- books[[bn]]
		headers <- unlist(lapply(sheets, function(s) {
			r <- carobiner::read.excel(f, sheet=s, col_names=FALSE)
			hdr <- as.character(unlist(r[1, ]))
			unit <- as.character(unlist(r[2, ]))
			unit[hdr == "NDVI"]
		}))
		dmy <- day_order(headers)
		for (s in sheets) {
			r <- carobiner::read.excel(f, sheet=s, col_names=FALSE)
			hdr <- trimws(as.character(unlist(r[1, ])))
			unit <- as.character(unlist(r[2, ]))
			r <- r[-(1:2), ]
			r <- r[!is.na(r[[1]]), ]
			if (nrow(r) == 0) next
			loc <- trimws(sub("^Data[- ]*", "", s))
			meta_s <- lookup_site(loc, r1)
			n_col <- if ("Total N" %in% hdr) which(hdr == "Total N")[1] else which(hdr == "N at Planting")[1]
			y_col <- which(hdr == "Yield at 14% hum")[1]
			p_col <- which(hdr == "Plot size")
			h_col <- which(hdr == "Harvest Pop.")
			if (length(n_col) == 0 || is.na(n_col) || length(y_col) == 0 || is.na(y_col)) next
			n_fert <- n_rate(r[[n_col]])
			keep <- !is.na(n_fert)
			r <- r[keep, ]
			n_fert <- n_fert[keep]
			if (nrow(r) == 0) next
			pop <- if (length(h_col) == 0) rep(NA_real_, nrow(r)) else num(r[[h_col[1]]])
			if (length(h_col) >= 1 && isTRUE(grepl("m", unit[h_col[1]])) && is.finite(stats::median(pop, na.rm=TRUE)) && stats::median(pop, na.rm=TRUE) < 100) {
				pop <- pop * 10000
			}
			till <- if (is.null(meta_s)) NA_character_ else meta_s$tillage
			land <- rep(NA_character_, nrow(r))
			if (!is.na(till) && grepl("conventional", tolower(till))) land[] <- "conventional"
			irr_txt <- if (is.null(meta_s)) NA_character_ else meta_s$irrigation
			saw_rain <- FALSE
			dates <- character()
			if (length(irr_txt) > 0) {
				for (cell in irr_txt) {
					if (is.na(cell) || !nzchar(cell) || cell %in% c("-", "NA")) next
					if (grepl("rain", cell, ignore.case=TRUE)) {
						saw_rain <- TRUE
						next
					}
					dt <- parse_one(cell, dmy)
					if (!is.na(dt)) dates <- c(dates, dt)
				}
			}
			irrigated <- NA
			if (length(dates) > 0) irrigated <- TRUE
			else if (saw_rain) irrigated <- FALSE
			irrigation_dates <- if (length(dates) == 0) NA_character_ else paste(unique(dates), collapse="; ")
			trt_col <- which(hdr %in% c("TRT", "Trt"))[1]
			trt_no <- if (!is.na(trt_col)) as.integer(num(r[[trt_col]])) else rep(NA_integer_, nrow(r))
			p_rate <- if (is.null(meta_s)) rep(NA_real_, nrow(r)) else fert_kg(meta_s$p_txt, trt_no, 0.1923)
			k_rate <- if (is.null(meta_s)) rep(NA_real_, nrow(r)) else fert_kg(meta_s$k_txt, trt_no, 0.498)
			d <- data.frame(
				crop = "maize",
				country = "Mexico",
				adm1 = "Oaxaca",
				location = loc,
				trial_id = paste(loc, year, sep="_"),
				plot_id = as.character(r[[which(hdr == "Plot")[1]]]),
				rep = as.integer(num(r[[which(hdr == "Rep")[1]]])),
				treatment = as.character(n_fert),
				N_fertilizer = n_fert,
				P_fertilizer = p_rate,
				K_fertilizer = k_rate,
				plot_area = if (length(p_col) == 0) NA_real_ else num(r[[p_col[1]]]),
				plant_density = pop,
				yield = num(r[[y_col]]),
				yield_moisture = 14,
				yield_part = "grain",
				variety = if (is.null(meta_s)) NA_character_ else meta_s$variety,
				land_prep_method = land,
				planting_date = if (is.null(meta_s)) NA_character_ else parse_one(meta_s$planting, dmy),
				irrigated = irrigated,
				irrigation_dates = irrigation_dates,
				on_farm = NA,
				is_survey = FALSE,
				geo_from_source = FALSE
			)
			d$record_id <- id0 + seq_len(nrow(d))
			id0 <- id0 + nrow(d)
			ndvi_cols <- which(hdr == "NDVI")
			ndvi_dates <- parse_date(unit[ndvi_cols], dmy)
			long <- NULL
			for (i in seq_along(ndvi_cols)) {
				x <- data.frame(
					record_id = d$record_id,
					date = ndvi_dates[i],
					NDVI = num(r[[ndvi_cols[i]]])
				)
				long <- if (is.null(long)) x else rbind(long, x)
			}
			if (!is.null(long)) long <- long[!is.na(long$NDVI) & !is.na(long$date), ]
			d_list[[length(d_list) + 1]] <- d
			long_list[[length(long_list) + 1]] <- long
		}
	}

	d <- do.call(rbind, d_list)
	# Approximate municipality coordinates in Oaxaca (geo_from_source = FALSE).
	k <- site_key(d$location)
	d$latitude <- NA_real_
	d$longitude <- NA_real_
	d$latitude[grepl("huixtepec", k)] <- 16.826
	d$longitude[grepl("huixtepec", k)] <- -96.783
	d$latitude[grepl("sinaxtla", k)] <- 17.468
	d$longitude[grepl("sinaxtla", k)] <- -97.284
	d$latitude[grepl("ayoquezco", k)] <- 16.680
	d$longitude[grepl("ayoquezco", k)] <- -96.835
	d$latitude[grepl("chocani|tejupan", k)] <- 17.664
	d$longitude[grepl("chocani|tejupan", k)] <- -97.468
	d$latitude[grepl("quiane", k)] <- 16.885
	d$longitude[grepl("quiane", k)] <- -96.785
	d$latitude[grepl("zaachila", k)] <- 16.950
	d$longitude[grepl("zaachila", k)] <- -96.750
	d$geo_uncertainty <- 10000
	d$geo_source <- "gazetteer"
	if (all(is.na(d$P_fertilizer))) d$P_fertilizer <- NULL
	if (all(is.na(d$K_fertilizer))) d$K_fertilizer <- NULL
	if (all(is.na(d$land_prep_method))) d$land_prep_method <- NULL
	if (all(is.na(d$irrigation_dates))) d$irrigation_dates <- NULL
	if (all(is.na(d$planting_date))) d$planting_date <- NULL

	# Daily weather from Wheather sheets (2012 and 2013)
	rd_wth_blk <- function(rw, cols, loc, lat, lon, has_rain) {
		sub <- rw[-(1:4), cols, drop=FALSE]
		dt <- parse_date(sub[[1]], dmy=TRUE)
		ok <- !is.na(dt)
		if (!any(ok)) return(NULL)
		if (has_rain == "first") {
			prec <- num(sub[[2]][ok]); tmax <- num(sub[[3]][ok]); tmin <- num(sub[[4]][ok])
		} else if (has_rain == "last") {
			tmax <- num(sub[[2]][ok]); tmin <- num(sub[[3]][ok]); prec <- num(sub[[4]][ok])
		} else {
			tmax <- num(sub[[2]][ok]); tmin <- num(sub[[3]][ok]); prec <- rep(NA_real_, sum(ok))
		}
		w <- data.frame(
			country = "Mexico",
			adm1 = "Oaxaca",
			location = loc,
			latitude = lat,
			longitude = lon,
			geo_from_source = FALSE,
			geo_uncertainty = 10000,
			geo_source = "gazetteer",
			date = dt[ok],
			tmax = tmax,
			tmin = tmin,
			prec = prec
		)
		w[!(is.na(w$tmax) & is.na(w$tmin) & is.na(w$prec)), ]
	}
	rw12 <- carobiner::read.excel(ff[basename(ff) == "GreenSeeker-Oaxaca 2012.xlsx"], sheet="Wheather", col_names=FALSE)
	rw13 <- carobiner::read.excel(ff[basename(ff) == "GreenSeeker-Oaxaca 2013.xlsx"], sheet="Wheather", col_names=FALSE)
	wth <- do.call(rbind, list(
		rd_wth_blk(rw12, 2:5, "San Pablo Huixtepec", 16.826, -96.783, "first"),
		rd_wth_blk(rw12, 8:11, "San Andres Sinaxtla", 17.468, -97.284, "last"),
		rd_wth_blk(rw13, 2:4, "Cienega de Zimatlan", 16.899, -96.766, "none"),
		rd_wth_blk(rw13, 8:10, "Tamazulapan del Progreso", 17.674, -97.573, "none"),
		rd_wth_blk(rw13, 13:15, "San Andres Sinaxtla", 17.468, -97.284, "none")
	))
	wth <- unique(wth)

	long <- do.call(rbind, long_list)
	if (is.null(long) || nrow(long) == 0) {
		d$record_id <- NULL
		carobiner::write_files(path, meta, d, wth=wth)
	} else {
		carobiner::write_files(path, meta, d, long=long, wth=wth)
	}
}
