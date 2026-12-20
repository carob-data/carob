# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: Late blight resistant varieties adapted to humid highland sub-tropical agro-ecologies in SSA

Yield data of nine selected clones in Rwanda 2014B-2016A
"

	issues <- "
	Nyabihu Summary lists Plot size = 2.1 with 3 rows and 30 tubers/plot; confirm whether 2.1 m2 is full plot or one row (yields reach 87 t/ha with 2.1 m2).
	Bugeshi has no Plot size, so yield in kg/ha cannot be computed from TTWP (kg/plot).
	No fertilizer, irrigation, or yield moisture reported.
	"

	notes <- "
	yield = TTWP * 10000 / plot_area for the 4 sites with Plot size; Bugeshi lacks Plot size (yield NA).
	Site coordinates are degrees + decimal minutes from Minimal/Summary sheets; Bugeshi coordinates are from gazetteer (geo_from_source = FALSE).
	Not processed: Bugeshi TTWP (kg/plot without plot area); 4034_Summary_yield2014.xlsx (site means without stated unit), 4034_Summary_minerals2013_2014.xlsx (means without clean units), Map sheets, DataDictionary files.
	"

	uri <- "doi:10.21223/B2TD15"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 80,
		carob_effort = 0
	)

	chr <- function(x) {
		x <- trimws(as.character(x))
		x[!nzchar(x) | x %in% c("NA", "-", "----")] <- NA_character_
		x
	}
	num <- function(x) as.numeric(chr(x))
	as_date <- function(x) {
		x <- chr(x)
		if (is.na(x)) return(NA_character_)
		if (grepl("^[0-9]{1,2}-[0-9]{1,2}-[0-9]{4}$", x)) {
			return(as.character(as.Date(x, "%d-%m-%Y")))
		}
		if (grepl("^[0-9]+$", x)) {
			return(as.character(as.Date(as.numeric(x), origin="1899-12-30")))
		}
		NA_character_
	}
	dms <- function(x) {
		x <- chr(x)
		if (is.na(x)) return(NA_real_)
		x <- gsub("°", " ", x, fixed=TRUE)
		x <- gsub("'", "", x, fixed=TRUE)
		p <- strsplit(trimws(x), "\\s+")[[1]]
		hem <- substr(p[1], 1, 1)
		if (grepl("^[NSEW][0-9]", p[1])) {
			deg <- as.numeric(substr(p[1], 2, nchar(p[1])))
			minutes <- as.numeric(p[2])
		} else {
			deg <- as.numeric(p[2])
			minutes <- as.numeric(p[3])
		}
		v <- deg + minutes / 60
		if (hem %in% c("S", "W")) v <- -v
		v
	}
	elev <- function(x) {
		x <- chr(x)
		if (is.na(x)) return(NA_real_)
		x <- trimws(sub("[mM].*$", "", x))
		if (!grepl("^[0-9.]+$", x)) return(NA_real_)
		as.numeric(x)
	}
	books <- data.frame(
		file = c("4034_Bugeshi.xlsx", "4034_Burera.xlsx", "4034_Gihonga.xlsx", "4034_Muhoza.xlsx", "4034_Nyabihu.xlsx"),
		meta = c("Minimal", "Burera Summary", "Gihonga Summary", "Minimal", "Nyabihu Summary"),
		fieldbook = c("Bugeshi Fieldbook", "Burera Fieldbook", "Gihonga Fieldbook", "Muhoza Fieldbook", "Nyabihu Fieldbook")
	)
	parts <- lapply(seq_len(nrow(books)), function(i) {
		f <- ff[basename(ff) == books$file[i]]
		r1 <- carobiner::read.excel(f, sheet=books$meta[i])
		val <- function(key) {
			hit <- which(r1[[1]] == key)
			if (!length(hit)) NA_character_ else chr(r1[[2]][hit[1]])
		}
		r <- carobiner::read.excel(f, sheet=books$fieldbook[i])
		ps <- num(val("Plot size"))
		ttwp <- num(r$TTWP)
		data.frame(
			variety = chr(r$INSTN),
			treatment = chr(r$INSTN),
			rep = as.integer(num(r$REP)),
			plot_area = ps,
			yield = if (!is.na(ps) && ps > 0) ttwp * 10000 / ps else NA_real_,
			country = val("Country"),
			adm1 = val("Admin1"),
			adm2 = trimws(sub("\\s+District$", "", val("Admin2"))),
			adm3 = trimws(sub("Sector$", "", val("Admin3"))),
			location = trimws(sub("\\s+village$", "", val("Locality"), ignore.case=TRUE)),
			elevation = elev(val("Elevation")),
			latitude = dms(val("Latitude")),
			longitude = dms(val("Longitude")),
			planting_date = as_date(val("Planting_date")),
			harvest_date = as_date(val("Harvest date"))
		)
	})
	d <- do.call(rbind, parts)
	d <- d[!is.na(d$variety), ]
	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$yield_isfresh <- TRUE
	d$trial_id <- paste(d$location, d$planting_date)
	d$is_survey <- FALSE
	d$geo_from_source <- !is.na(d$latitude) & !is.na(d$longitude)
	# Bugeshi sector, Rubavu District, Rwanda
	bug <- is.na(d$latitude) & grepl("Bugeshi", d$adm3, ignore.case=TRUE)
	d$latitude[bug] <- -1.583
	d$longitude[bug] <- 29.400
	d$geo_uncertainty <- ifelse(d$geo_from_source, NA_real_, 5000)
	d$geo_source <- ifelse(d$geo_from_source, NA_character_, "gazetteer")

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
