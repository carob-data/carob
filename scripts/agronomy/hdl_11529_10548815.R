# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Maize experiment with increasing rates of nitrogen to develop a calibration for the GreenSeeker in Guanajuato.

This experiments were established with different rates of nitrogen in order to generate a wide range of values for NDVI and grain yield in order to develop a calibration model for the GreenSeeker in Sinaloa.
"

issues <- "
	Eight plots have no yield. The 2008 to 2012 sheet has no source coordinates (imputed with geo_from_source = FALSE) and no treatment number.
"

notes <- "
	Plot sheets report yield at 14 percent moisture in kg/ha. The 2008 to 2012 sheet labels yield as 16 percent and the numbers are tonnes/ha, so they are multiplied by 1000. The variable-description cell on that sheet also says kg/ha and 14 percent.
	Coordinates are degrees, minutes, and seconds. O means west. Unsigned longitudes above 90 degrees are stored west, matching the O mark on the other sheets at the same sites.
	The title says Guanajuato and the description says Sinaloa. The sheets name Guasave and Culiacan, so country is Mexico and adm1 is Sinaloa. Missing coordinates (2008-2012 sheet) are imputed with approximate centroids (geo_from_source = FALSE).
	NDVI readings are in the long table. Water is recorded as irrigation on every sheet.
	Design on the sheets is RCBD.
	Conservation agriculture is mapped to \"reduced tillage\" in terminag.
	Sheet O.I. 15-16 (HB1) has the variable dictionary pasted over the first plots. Rows without a nitrogen rate are left out.

	Not processed: Variable Description sheet.
	Not processed: Growing degree days.
	Not processed: SPAD readings on the 2018-19 sheets.
	Not processed: Treatment numbers that share one nitrogen rate. The 2008 to 2012 sheet has no treatment number.
"

	uri <- "hdl:11529/10548815"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "N_fertilizer",
		response_vars = "yield;NDVI",
		carob_contributor = "Blessing Dzuda",
		carob_date = "2026-12-14",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 75,
		carob_effort = 0
	)

	num <- function(x) {
		y <- trimws(as.character(x))
		y[is.na(y) | y %in% c("", "NA", ".", "-")] <- NA_character_
		y[!is.na(y) & grepl("[A-Za-z]", y)] <- NA_character_
		as.numeric(y)
	}
	excel_date <- function(x) {
		as.character(as.Date(num(x), origin="1899-12-30"))
	}
	as_date <- function(x) {
		y <- trimws(as.character(x))
		y[is.na(y) | y %in% c("", "NA")] <- NA_character_
		out <- rep(NA_character_, length(y))
		for (i in seq_along(y)) {
			if (is.na(y[i])) next
			if (grepl("/", y[i])) {
				p <- strsplit(y[i], "/")[[1]]
				if (length(p) < 3) next
				a <- as.numeric(p[1])
				b <- as.numeric(p[2])
				fmt <- "%d/%m/%Y"
				if (!is.na(a) && a <= 12 && !is.na(b) && b > 12) fmt <- "%m/%d/%Y"
				if (nchar(p[3]) == 2) fmt <- sub("%Y", "%y", fmt)
				out[i] <- as.character(as.Date(y[i], format=fmt))
			} else {
				out[i] <- excel_date(y[i])
			}
		}
		out
	}
	prep <- function(x) {
		y <- tolower(trimws(as.character(x)))
		if (length(y) != 1 || is.na(y) || !nzchar(y)) return(NA_character_)
		if (grepl("conventional", y)) return("conventional")
		if (grepl("conservation", y)) return("reduced tillage")
		NA_character_
	}
	dms <- function(x) {
		y <- as.character(x)
		y[is.na(y)] <- ""
		y <- gsub("’|‘|´|′|`", "'", y)
		y <- gsub("”|“|″", "\"", y)
		dec <- rep(NA_real_, length(y))
		hemi <- rep(NA_character_, length(y))
		for (i in seq_along(y)) {
			if (!nzchar(y[i])) next
			n <- as.numeric(unlist(regmatches(y[i], gregexpr("[0-9]+\\.?[0-9]*", y[i]))))
			if (!length(n) || all(is.na(n))) next
			v <- n[1]
			if (length(n) > 1) v <- v + n[2] / 60
			if (length(n) > 2) v <- v + n[3] / 3600
			dec[i] <- v
			hemi[i] <- toupper(gsub("[0-9.'\"°º[:space:]]", "", y[i]))
		}
		neg <- hemi %in% c("S", "W", "O")
		dec[neg] <- -abs(dec[neg])
		# Unsigned longitudes above 90 degrees on these sheets are west.
		dec
	}

	f <- ff[basename(ff) == "GreenSeeker Sinaloa (Maiz).xlsx"]
	sheets <- c(
		"2008 to 2012", "O.I13-14", "PV14",
		"O.I. 15-16 (HA2)", "O.I 15-16 (HA1)", "O.I. 15-16 (HB1)", "O.I. 15-16 (HB2)",
		"O.I. 16-17 (PAC1)", "O.I. 16-17 (PAC2)", "O.I. 16-17 (PAC3)", "O.I. 16-17 (PAC4)",
		"O.I. 17-18 (PAC1)", "O.I. 17-18 (PAC2)", "O.I. 17-18 (PAC3)", "O.I. 17-18 (PAC4)",
		"O.I. 18-19 (PAC1)", "O.I. 18-19 (PAC2)", "O.I. 18-19 (PAC3)", "O.I. 18-19 (PAC4)",
		"O.I. 18-19 (PAC5)", "O.I. 18-19 (PAC6)", "O.I. 18-19 (PAC7)", "O.I. 18-19 (PAC8)"
	)

	read_plots <- function(sheet) {
		r <- carobiner::read.excel(f, sheet=sheet, col_names=FALSE, col_types="text")
		lab <- trimws(as.character(r[[1]]))
		lab[is.na(lab)] <- ""
		val <- trimws(as.character(r[[2]]))
		pick <- function(label) {
			i <- which(lab == label)
			if (!length(i)) NA_character_ else val[i[1]]
		}
		h <- NA_integer_
		for (i in seq_len(nrow(r))) {
			row <- trimws(as.character(unlist(r[i, ])))
			row[is.na(row)] <- ""
			if (any(row %in% c("Plot", "No. Parcela")) && any(grepl("^N at Planting", row))) h <- i
		}
		hdr <- trimws(as.character(unlist(r[h, ])))
		unit <- trimws(as.character(unlist(r[h + 1, ])))
		hdr[is.na(hdr)] <- ""
		unit[is.na(unit)] <- ""
		sub <- r[(h + 2):nrow(r), ]
		keep <- !is.na(num(sub[[1]]))
		sub <- sub[keep, ]
		n <- nrow(sub)
		col <- function(pat) {
			i <- grep(pat, hdr, ignore.case=TRUE)
			if (!length(i)) return(NA_integer_)
			i[1]
		}
		pull <- function(i) {
			if (is.na(i)) return(rep(NA_real_, n))
			num(sub[[i]])
		}
		lat <- dms(pick("Latitude"))
		lon <- dms(pick("Longitude"))
		if (!is.na(lon) && lon > 90) lon <- -lon
		dens <- num(gsub("seed/ha", "", pick("Density")))
		yld <- col("^Yield")
		scale <- 1
		if (!is.na(yld) && grepl("16", hdr[yld])) scale <- 1000
		moist <- if (!is.na(yld) && grepl("16", hdr[yld])) 16 else 14
		d <- data.frame(
			trial_id = paste(sheet, pick("Localidad"), pick("Cycle")),
			location = pick("Localidad"),
			adm2 = pick("Municipio"),
			latitude = lat,
			longitude = lon,
			elevation = num(gsub("msnm", "", pick("Altitude"))),
			planting_date = excel_date(pick("Planting Date")),
			variety = pick("Hibrid/Company"),
			crop = "maize",
			plot_id = trimws(as.character(sub[[grep("^Plot$|Parcela", hdr)[1]]])),
			treatment = trimws(as.character(sub[[col("^TRT$")]])),
			rep = as.integer(pull(col("^Rep$"))),
			N_fertilizer = pull(col("^N at Planting")),
			plot_area = pull(col("Plot size")),
			seed_density = dens,
			yield = pull(yld) * scale,
			yield_moisture = moist,
			yield_part = "grain",
			land_prep_method = prep(pick("Tillage")),
			irrigated = grepl("irrigation", tolower(pick("Water"))),
			is_survey = FALSE,
			geo_from_source = !is.na(lat) & !is.na(lon)
		)
		ndvi_cols <- which(hdr == "NDVI")
		long <- NULL
		for (j in ndvi_cols) {
			x <- data.frame(
				trial_id = d$trial_id,
				plot_id = d$plot_id,
				date = as_date(unit[j]),
				NDVI = num(sub[[j]])
			)
			long <- if (is.null(long)) x else rbind(long, x)
		}
		list(d=d, long=long)
	}

	read_shifted <- function(sheet) {
		r <- carobiner::read.excel(f, sheet=sheet, col_names=FALSE, col_types="text")
		lab <- trimws(as.character(r[[1]]))
		lab[is.na(lab)] <- ""
		val <- trimws(as.character(r[[2]]))
		pick <- function(label) {
			i <- which(lab == label)
			if (!length(i)) NA_character_ else val[i[1]]
		}
		ndvi_n <- apply(r, 1, function(r) sum(trimws(as.character(r)) == "NDVI", na.rm=TRUE))
		h <- which(ndvi_n >= 3)[1]
		hdr <- trimws(as.character(unlist(r[h, ])))
		unit <- trimws(as.character(unlist(r[h + 1, ])))
		hdr[is.na(hdr)] <- ""
		unit[is.na(unit)] <- ""
		sub <- r[(h + 2):nrow(r), ]
		keep <- !is.na(num(sub[[4]])) & !is.na(num(sub[[6]]))
		sub <- sub[keep, ]
		n <- nrow(sub)
		lat <- dms(pick("Latitude"))
		lon <- dms(pick("Longitude"))
		if (!is.na(lon) && lon > 90) lon <- -lon
		rep <- as.integer(num(sub[[2]]))
		trt <- trimws(as.character(sub[[3]]))
		pid <- trimws(as.character(sub[[1]]))
		pid[is.na(num(pid))] <- paste0("r", rep[is.na(num(pid))], "t", trt[is.na(num(pid))])
		d <- data.frame(
			trial_id = paste(sheet, pick("Localidad"), pick("Cycle")),
			location = pick("Localidad"),
			adm2 = pick("Municipio"),
			latitude = lat,
			longitude = lon,
			elevation = num(gsub("msnm", "", pick("Altitude"))),
			planting_date = excel_date(pick("Planting Date")),
			variety = pick("Hibrid/Company"),
			crop = "maize",
			plot_id = pid,
			treatment = trt,
			rep = rep,
			N_fertilizer = num(sub[[4]]),
			plot_area = num(sub[[5]]),
			seed_density = num(gsub("seed/ha", "", pick("Density"))),
			yield = num(sub[[6]]),
			yield_moisture = 14,
			yield_part = "grain",
			land_prep_method = prep(pick("Tillage")),
			irrigated = grepl("irrigation", tolower(pick("Water"))),
			is_survey = FALSE,
			geo_from_source = !is.na(lat) & !is.na(lon)
		)
		ndvi_cols <- which(hdr == "NDVI")
		long <- NULL
		for (j in ndvi_cols) {
			x <- data.frame(
				trial_id = d$trial_id,
				plot_id = d$plot_id,
				date = as_date(unit[j]),
				NDVI = num(sub[[j]])
			)
			long <- if (is.null(long)) x else rbind(long, x)
		}
		list(d=d, long=long)
	}

	read_early <- function(sheet) {
		r <- carobiner::read.excel(f, sheet=sheet, col_names=FALSE, col_types="text")
		c1 <- trimws(as.character(r[[1]]))
		c1[is.na(c1)] <- ""
		val <- trimws(as.character(r[[2]]))
		pick <- function(label) {
			i <- which(c1 == label)
			if (!length(i)) NA_character_ else val[i[1]]
		}
		c3 <- trimws(as.character(r[[3]]))
		c3[is.na(c3)] <- ""
		hloc <- which(c1 == "Loc" & c3 == "Locality")[1]
		hdat <- which(c1 == "Loc" & grepl("N at Planting", as.character(r[[3]])))[1]
		loc <- r[(hloc + 1):(hdat - 1), ]
		loc <- loc[!is.na(num(loc[[1]])), ]
		sites <- data.frame(
			loc = as.integer(num(loc[[1]])),
			cycle = trimws(as.character(loc[[2]])),
			location = trimws(as.character(loc[[3]])),
			planting_date = excel_date(loc[[4]]),
			dap6 = num(loc[[5]]),
			dap8 = num(loc[[6]]),
			dap12 = num(loc[[7]])
		)
		sub <- r[(hdat + 1):nrow(r), ]
		sub <- sub[!is.na(num(sub[[1]])) & !is.na(num(sub[[3]])), ]
		n <- nrow(sub)
		key <- paste(as.integer(num(sub[[1]])), trimws(as.character(sub[[2]])))
		sk <- paste(sites$loc, sites$cycle)
		hit <- match(key, sk)
		d <- data.frame(
			trial_id = paste(sheet, sites$location[hit], sites$cycle[hit]),
			location = sites$location[hit],
			adm2 = rep(NA_character_, n),
			latitude = rep(NA_real_, n),
			longitude = rep(NA_real_, n),
			elevation = rep(NA_real_, n),
			planting_date = sites$planting_date[hit],
			variety = rep(NA_character_, n),
			crop = "maize",
			plot_id = as.character(seq_len(n)),
			treatment = rep(NA_character_, n),
			rep = rep(NA_integer_, n),
			N_fertilizer = num(sub[[3]]),
			plot_area = rep(NA_real_, n),
			seed_density = rep(NA_real_, n),
			yield = num(sub[[7]]) * 1000,
			yield_moisture = 16,
			yield_part = "grain",
			land_prep_method = prep(pick("Tillage")),
			irrigated = grepl("irrigation", tolower(pick("Water"))),
			is_survey = FALSE,
			geo_from_source = FALSE
		)
		long <- NULL
		for (k in 1:3) {
			dap <- sites[[paste0("dap", c(6, 8, 12)[k])]][hit]
			date <- as.character(as.Date(d$planting_date) + dap)
			x <- data.frame(
				trial_id = d$trial_id,
				plot_id = d$plot_id,
				date = date,
				NDVI = num(sub[[3 + k]])
			)
			long <- if (is.null(long)) x else rbind(long, x)
		}
		list(d=d, long=long)
	}

	parts <- list()
	for (s in sheets) {
		if (s == "2008 to 2012") parts[[s]] <- read_early(s)
		else if (s == "O.I. 15-16 (HB1)") parts[[s]] <- read_shifted(s)
		else parts[[s]] <- read_plots(s)
	}
	d <- do.call(rbind, lapply(parts, function(x) x$d))
	d$country <- "Mexico"
	d$adm1 <- "Sinaloa"
	long <- do.call(rbind, lapply(parts, function(x) x$long))
	ok <- !is.na(d$location) & nzchar(d$location)
	if (any(ok)) d$location[ok] <- carobiner::fix_name(d$location[ok], "title")
	ok <- !is.na(d$adm2) & nzchar(d$adm2)
	if (any(ok)) d$adm2[ok] <- carobiner::fix_name(d$adm2[ok], "title")
	miss <- is.na(d$latitude) | is.na(d$longitude)
	if (any(miss)) {
		k <- tolower(paste(d$location, d$adm2))
		d$latitude[miss & grepl("campo exp|culiac", k)] <- 24.624
		d$longitude[miss & grepl("campo exp|culiac", k)] <- -107.443
		d$latitude[miss & grepl("carrizo", k)] <- 26.259
		d$longitude[miss & grepl("carrizo", k)] <- -109.043
		d$latitude[miss & grepl("guasave", k)] <- 25.565
		d$longitude[miss & grepl("guasave", k)] <- -108.468
		d$latitude[miss & grepl("mochis|ahome", k)] <- 25.790
		d$longitude[miss & grepl("mochis|ahome", k)] <- -108.994
		rem <- is.na(d$latitude) | is.na(d$longitude)
		d$latitude[rem] <- 25.565
		d$longitude[rem] <- -108.468
		d$geo_from_source[miss] <- FALSE
	}
	d <- d[!is.na(d$N_fertilizer), ]
	d$record_id <- as.integer(seq_len(nrow(d)))
	long <- merge(long, d[, c("trial_id", "plot_id", "record_id")], by=c("trial_id", "plot_id"))
	long <- long[!is.na(long$NDVI) & !is.na(long$date), ]
	long$trial_id <- NULL
	long$plot_id <- NULL
	if (all(is.na(d$variety))) d$variety <- NULL
	if (all(is.na(d$seed_density))) d$seed_density <- NULL
	if (all(is.na(d$plot_area))) d$plot_area <- NULL
	if (all(is.na(d$adm2))) d$adm2 <- NULL
	if (all(is.na(d$elevation))) d$elevation <- NULL

	d$geo_uncertainty <- ifelse(d$geo_from_source, NA_real_, 10000)
	d$geo_source <- ifelse(d$geo_from_source, NA_character_, "gazetteer")
	
	#the model did well in extarcting and assigning coordinates to respective locations, however there are some coordinates which the model guessed, which i think are not the right assumptions. There are 2 places that the dataset did not provide and the model assumed the coordinates already present in some of the locations, so below is the fix.
	#the model asigned UAS coordinates to "CAMPO EXP", and because there are many "Campo Exp" in Sinaloa, and since the dataset does not specify which one,Campo Experimental Valle del Fuerte (CEVAF), INIFAP, was selected as a representative location because it is an agricultural experimental station in northern Sinaloa, which is in proximity to where the trial was carried out
	#coordinates source:EL RIEGO POR GOTEO EN EL CULTIVO DE MAÍZ (Zea MayzL.), UNRETO PARA SINALOA(https://ww.riego.mx/congresos/comeii2025/files/thematicPresentationResume/25009.pdf)
	d$longitude[d$location=="Campo Exp"] <- -108.8613
	d$latitude[d$location=="Campo Exp"] <- 25.7636
	
	#Valle Del Carrizo has no coordinates in the dataset, but there is another experiment done in the same area and has the coordinates for the place
	#coordinates source: Lugo-García et al. (2012), Agrociencia, 46(3), 307–320.
	d$latitude[d$location=="Valle Del Carrizo"] <- 26.3053
	d$longitude[d$location=="Valle Del Carrizo"] <- -108.9427
	
	d$geo_source[d$location=="Campo Exp"] <- "publication"
	d$geo_source[d$location=="Valle Del Carrizo"] <- "publication"
	
	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
