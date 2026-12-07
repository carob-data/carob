# R script for "carob"
# license: GPL (>=3)

## ISSUES
# No yield, plot size, fertilizer, or irrigation information.
# Values below the detection limit (e.g. "< 0.2") are set to 0.

carob_script <- function(path) {

"
Dataset for: Analysis of Minerals and Vitamin C in virus-resistant clones in Muqui, Junin

An analysis of micronutrient concentration, including minerals and vitamin C, was conducted using 10 virus-resistant clones in the Muqui area of Junin during 2004, following a completely randomized design (CRD) with 3 replications.
"

	uri <- "doi:10.21223/OZYBNZ"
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
		carob_date = "2026-12-04",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 1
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

	f1 <- ff[basename(ff) == "01_Fieldbook_TMIN200312_MUQUI_Virus.txt"]
	f2 <- ff[basename(ff) == "02_Fieldbook_TVIT200312_MUQUI_Virus.txt"]
	f3 <- ff[basename(ff) == "TMIN200312_MUQUI_Virus.xls"]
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
	variety <- instn

	country <- trimws(as.character(m$Country))
	country[country %in% c("Perú", "Peru")] <- "Peru"
	adm1 <- trimws(as.character(m$Departament))
	adm1[adm1 == "Junin"] <- "Junín"

	d <- data.frame(
		variety_code = instn,
		variety = variety,
		treatment = variety,
		rep = as.integer(m$REP),
		country = country,
		adm1 = adm1,
		adm2 = trimws(as.character(m$Province)),
		adm3 = trimws(as.character(m$District)),
		location = trimws(as.character(m$Locality)),
		# Identification sheet of TMIN200312_MUQUI_Virus.xls
		elevation = 3366,
		latitude = -11.8336,
		longitude = -75.4343,
		geo_from_source = TRUE,
		planting_date = meta_val("Begin date"),
		harvest_date = meta_val("End date"),
		trial_id = "Muqui_virus_2003",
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
