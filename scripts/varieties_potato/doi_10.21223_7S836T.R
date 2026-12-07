# R script for "carob"
# license: GPL (>=3)

## ISSUES
# No yield, plot size, fertilizer, or irrigation information.


carob_script <- function(path) {

"
Dataset for:Analysis of Minerals and Vitamin C in Varieties of the B3C1 Population in Muqui, Junin

Laboratory assessments of minerals and vitamin C were carried out on raw samples with peel, based on dry weight, for the B3C1 population group planted in the Muqui locality in Jauja, Junin. The analysis methodology involved the use of chemical spectrophotometry. Eleven clones from the B3C1 population were analyzed with three replications following a Completely Randomized Design (CRD) during the year 2004.
"

	uri <- "doi:10.21223/7S836T"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "CRD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield_moisture;tuber_Fe;tuber_Zn;vitamin_C",
		notes = NA,
		carob_contributor = "Maryam Yahya",
		carob_date = "2026-12-02",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 2
	)

	read_txt <- function(f) {
		raw <- readBin(f, "raw", file.info(f)$size)
		if (length(raw) && raw[length(raw)] != as.raw(10L)) raw <- c(raw, as.raw(10L))
		txt <- iconv(rawToChar(raw), from="Latin1", to="UTF-8")
		r1 <- read.delim(text=txt, check.names=FALSE,
			sep="\t", quote="", comment.char="", na.strings=c("", "NA", "-"))
		names(r1) <- gsub("\\s+", " ", trimws(names(r1)))
		r1
	}
	col_one <- function(x, pattern) {
		hit <- grep(pattern, names(x))
		if (length(hit) != 1) return(rep(NA_real_, nrow(x)))
		z <- trimws(as.character(x[[hit]]))
		# Below-detection results (e.g. "< 0.2") are approximated as 0.
		z[grepl("^<", z)] <- "0"
		as.numeric(z)
	}
	add_minerals <- function(x) {
		elements <- c("Fe","Mn","B","Cu","Zn","Ca","Mg","K","P","S","Na","Al","Ti","Cr","Se","Pb","Cd","Mo","Co","Ni")
		out <- list()
		for (el in elements) {
			dw <- paste0("^", el, " \\(mg/kg, ?DW\\)?$")
			if (length(grep(dw, names(x))) == 1) out[[paste0("tuber_", el)]] <- col_one(x, dw) / 1000
		}
		as.data.frame(out)
	}

	f1 <- ff[basename(ff) == "01_Fieldbook_TMIN200312_MUQUI_B3C1_RanchaI.txt"]
	f2 <- ff[basename(ff) == "02_Fieldbook_TVIT_MUQUI_B3C1_Rancha_VitaminC.txt"]
	f3 <- ff[basename(ff) == "TMIN200312_MUQUI_B3C1_RanchaI.xls"]
	m <- read_txt(f1)
	v <- read_txt(f2)
	r2 <- carobiner::read.excel(f3, sheet="Minimal")
	meta_val <- function(nm) {
		hit <- r2$Value[trimws(as.character(r2$Factor)) == nm]
		r1 <- hit[1]
		if (inherits(r1, "POSIXt") || inherits(r1, "Date")) return(format(r1, "%Y-%m-%d"))
		trimws(as.character(r1))
	}

	instn <- trimws(as.character(m$INSTN))
	acc <- trimws(as.character(m[["Accession name"]]))
	acc[!nzchar(acc) | acc == "-"] <- NA_character_
	variety <- instn

	country <- trimws(as.character(m$Country))
	country[country %in% c("Perú", "Peru")] <- "Peru"
	adm1 <- trimws(as.character(m$Departament))
	adm1[adm1 == "Junin"] <- "Junín"

	d <- data.frame(
		variety_code = instn,
		variety = variety,
		variety_population = acc,
		treatment = variety,
		rep = as.integer(m$REP),
		country = country,
		adm1 = adm1,
		adm2 = trimws(as.character(m$Province)),
		adm3 = trimws(as.character(m$District)),
		location = trimws(as.character(m$Locality)),
		# Identification sheet of TMIN200312_MUQUI_B3C1_RanchaI.xls
		elevation = 3366,
		latitude = -11.8336,
		longitude = -75.4343,
		geo_from_source = TRUE,
		planting_date = meta_val("Begin date"),
		harvest_date = meta_val("End date"),
		trial_id = "Muqui_B3C1_2003",
		yield_moisture = 100 - col_one(m, "^Percentage Dry matter"),
		key = paste(instn, as.integer(m$REP))
	)
	mins <- add_minerals(m)
	d <- cbind(d, mins)

	vinst <- trimws(as.character(v$INSTN))
	vv <- data.frame(
		key = paste(vinst, as.integer(v$REP)),
		vitamin_C = col_one(v, "Ascorbic acid.*FW")
	)
	vv <- vv[!duplicated(vv$key), ]
	d <- merge(d, vv, by="key", all.x=TRUE)
	d$key <- NULL
	d <- d[!is.na(d$variety) & nzchar(d$variety), ]
	rownames(d) <- NULL
	d$crop <- "potato"
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d)
}
