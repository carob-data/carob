# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# productivity_score: productivity of the crop, as rated by the farmer from 1 (low) to 5 (high)
# field_productivity_score: productivity of the field, as rated by the farmer from 1 (low) to 5 (high)

carob_script <- function(path) {

"Rapid Characterization of Farming Systems in Africa RISING- Tanzania

This data study contains household and community survey data in support of Africa RISING farming systems analysis.

About the project   Project title: Africa RISING- Sustainable Intensification of Maize-Legume-Livestock Integrated Farming Systems in East and Southern Africa   Project abstract   Sustainable intensification of mixed crop livestock systems is a key pathway towards better food security, improved livelihoods and a healthy environment. As part of the US government's Feed the Future initiative to address hunger and food security issues in sub-Saharan Africa, the US Agency for International Development (USAID) is supporting three multi-stakeholder agricultural research projects to sustainably intensify key African farming systems. In East and Southern Africa the project is being implemented in Tanzania and Malawi, and Zambia. In Tanzania the project is being implemented in Babati and Kongwa districts in the Manyara region of northern Tanzania and Kiteto district in Dodoma region, central Tanzania. The action sites were selected to acknowledge agroecological differences, allow appropriate targeting of technologies and strategies, and complement the development efforts of another USAID-supported program, the Tanzania Staples Value Chain (NAFAKA) project. In Malawi, the project is being implemented in Ntechu and Dedza districts in central Malawi where maize-based productions systems are dominant. Agroecological considerations guided the identification of research action sites. The pilot site for the study will be Eastern and Lusaka Provinces in Zambia.  Project website:  http://africa-rising.net   Project start date: 01/04/2013    Project end date : 01/04/2014
"

issues <- "
	The date of the survey is not in the data. The year is that in which the spreadsheets were created (2013).
	The code list has 30 as \"other pulses and nuts\", but comments in many of the forms say that 30 is sunflower. It was used as sunflower in all forms.
"

notes <- "
	The data are 126 forms (Excel files), one for each household, in six villages in Babati, one in Kiteto and four in Kongwa. There is one record for each main crop on each field, or part of a field.
	The data have no yields. The farmers rated the productivity of fields and crops with a score from 1 to 5.
	field_size is the area of the field, multiplied by the percentage of the field that has the crop. It is up to 150 ha (three fields of 300 to 370 acres). It is NA if the area has no unit, or if more than one main crop is listed for the same part of a field.
	The variety, variety_type, productivity_score, percentage_sold and use of fertilizer and manure are reported per crop, not per field. They are the same for all fields of a household with that crop.
	percentage_sold is for the main product (grain, seed or roots). It is 0 if only home consumption was reported.
	Crops only known as \"other vegetables\" or \"other crops\", and other land use such as pasture and fallow, were removed.
	The coordinates are the centroids of the districts.
	NOT PROCESSED: names and amounts of fertilizer, manure and pesticides, which are in free text with local units; labour; cultivation cost; prices; use of the residues.
	NOT PROCESSED: household members, animals, manure management, tools, buildings, imports.
"

	uri <- "doi:10.7910/dvn/2bsyup"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "WUR; IITA",
		publication = NA,
		project = "Africa RISING",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "productivity_score",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6; Claude Opus 5.6",
		carob_completion = 65
	)

	# one file per household; the name of the folder has the village
	f <- grep("\\.xlsx?$", ff, value=TRUE)

	# codes on the form (sheet J). Some forms have the name of the crop
	codes <- c(
		"11"="maize", "12"="wheat", "13"="pearl millet", "14"="sorghum", "15"="finger millet", "16"="rice",
		"21"="common bean", "22"="soybean", "23"="pigeon pea", "24"="chickpea", "25"="cowpea", "26"="pea",
		"27"="groundnut", "28"="bambara groundnut", "29"="bambara groundnut", "30"="sunflower",
		"31"="cabbage", "32"="tomato", "33"="amaranth", "34"="pumpkin", "35"="okra",
		"41"="onion", "42"="potato", "43"="sweetpotato", "44"="garlic", "45"="cassava",
		"51"="avocado", "52"="banana", "53"="mango", "54"="orange", "55"="papaya", "56"="coconut",
		"57"="oil palm", "58"="sugarcane", "61"="cotton",
		"ground nuts"="groundnut", "groundnuts"="groundnut", "maize"="maize", "pearl millet"="pearl millet", "peral millet"="pearl millet",
		"pigeon pea"="pigeon pea", "sorghum"="sorghum", "sorhum"="sorghum", "sunflower"="sunflower"
	)
	get_crop <- function(x) {
		x <- tolower(trimws(x))
		x <- ifelse(grepl("^[0-9]{2}", x), substr(x, 1, 2), x)
		unname(codes[x])
	}

	# the sheets have different names in the two sets of forms
	read_form <- function(f, sheet) {
		i <- grep(sheet, readxl::excel_sheets(f), ignore.case=TRUE)[1]
		r <- carobiner::read.excel(f, sheet=i, col_names=FALSE, col_types="text")
		names(r) <- paste0("x", 1:ncol(r))
		r[] <- lapply(r, trimws)
		r$hhid <- tools::file_path_sans_ext(basename(f))
		r$village <- basename(dirname(f))
		r[, c("hhid", "village", paste0("x", 1:11), if (sheet == "crop") "x22")]
	}
	# r1: fields; r2: crops
	r1 <- do.call(rbind, lapply(f, read_form, sheet="field"))
	r2 <- do.call(rbind, lapply(f, read_form, sheet="crop"))

	# fields: one block of 17 rows for each field, starting with a header (3 rows)
	r1$block <- cumsum(grepl("^Field name", r1$x1))
	r1 <- r1[r1$block > 0, ]
	r1$row <- stats::ave(r1$block, r1$block, FUN=seq_along)
	r1 <- r1[r1$row %in% 3:17, ]
	area <- r1[r1$row == 3, c("block", "x2", "x5")]
	names(area) <- c("block", "area", "field_productivity_score")
	area$field_id <- as.character(stats::ave(area$block, r1$hhid[r1$row == 3], FUN=seq_along))
	area$unit <- gsub("[0-9. ]", "", tolower(area$area))
	area$area <- as.numeric(gsub("[^0-9.]", "", area$area))
	# acre to ha
	area$area <- ifelse(area$unit %in% c("acre", "acres"), area$area * 0.404686, NA)
	area$unit <- NULL
	area$field_productivity_score <- as.integer(area$field_productivity_score)

	# the whole field, or up to four parts, each with three rows for crops
	r1$part <- (r1$row - 3) %/% 3
	pct <- r1[grepl("^\\(%", r1$x6), c("block", "part", "x6")]
	pct$fraction <- as.numeric(gsub("[^0-9.]", "", pct$x6)) / 100
	d <- r1[, c("block", "part", "hhid", "village", "x8", "x10")]
	d$crop <- get_crop(d$x8)
	d <- d[!is.na(d$crop), ]
	d <- merge(d, area, by="block")
	d <- merge(d, pct[, c("block", "part", "fraction")], by=c("block", "part"), all.x=TRUE)
	d$fraction[d$part == 0] <- 1
	d$field_size <- d$area * d$fraction
	# more than one main crop on the same (part of a) field
	n <- stats::ave(d$block, d$block, d$part, FUN=length)
	d$field_size[n > 1] <- NA

	# intercrops, one or more codes, sometimes with a name
	ic <- lapply(regmatches(d$x10, gregexpr("[0-9]{2}|sunflower", d$x10, ignore.case=TRUE)), get_crop)
	d$intercrops <- sapply(seq_along(ic), \(i) paste(setdiff(stats::na.omit(ic[[i]]), d$crop[i]), collapse=";"))
	d$intercropped <- !is.na(d$x10) & !(tolower(d$x10) %in% "x")
	d$intercrops[d$intercrops == ""] <- ifelse(d$intercropped[d$intercrops == ""], "unknown", "none")

	# crops: one block for each crop, starting with a header
	r2$block <- cumsum(r2$x1 %in% "QC1")
	r2 <- r2[r2$block > 0, ]
	v <- r2[!is.na(get_crop(r2$x1)), ]
	v$crop <- get_crop(v$x1)
	v <- v[!duplicated(v$block), c("block", "hhid", "crop", "x2", "x3", "x9", "x11", "x22")]
	names(v)[4:8] <- c("variety", "variety_type", "productivity_score", "home", "percentage_sold")
	# text about fertilizer, on the rows below "Fertilizers used"
	fert <- r2[stats::ave(grepl("^Fertilizers used", r2$x1), r2$block, FUN=cumsum) > 0, ]
	fert <- fert[!grepl("^Fertilizers used", fert$x1), ]
	fert$text <- apply(fert[, paste0("x", 1:8)], 1, \(x) paste(stats::na.omit(x[!(x %in% c("FYM?", "FYM", "QC7", "QC8", "QC9", "NA"))]), collapse=" "))
	fert <- stats::aggregate(text ~ block, fert, paste, collapse=" ")
	v <- merge(v, fert, by="block", all.x=TRUE)
	v$text <- tolower(trimws(v$text))
	v$text[v$text == "" | grepl("candidate crops|applied where", v$text)] <- NA

	# "as above" refers to the previous crop
	v <- v[order(v$block), ]
	for (i in 2:nrow(v)) {
		if (v$hhid[i] == v$hhid[i-1]) {
			for (n in c("variety", "variety_type", "text")) {
				if (grepl("^as +above|^same field", tolower(v[[n]][i]))) v[[n]][i] <- v[[n]][i-1]
			}
		}
	}
	# manure and fertilizer. "No fertilizer" says nothing about manure
	no <- grepl("^no |^no$|^none|^nil|not use|donot", v$text)
	organic <- grepl("manure|fym|fyn|compost|organic", v$text)
	v$OM_used <- ifelse(organic & !no, TRUE, ifelse((no & organic) | grepl("^none|^nil", v$text), FALSE, NA))
	v$fertilizer_used <- ifelse(grepl("^urea", v$text), TRUE, ifelse(grepl("no fertilizer|not use any fertilizer|^none|^nil", v$text), FALSE, NA))

	v$variety_type <- ifelse(grepl("^(i|improve|improved|impove)\\*?$", tolower(v$variety_type)), "improved", ifelse(tolower(v$variety_type) %in% "t", "landrace", NA))
	v$variety[grepl("^local$|^no name|^unknown|above|mixed", tolower(v$variety))] <- NA
	x <- toupper(gsub("[. ]", "", v$variety))
	vars <- c("SC627"="SC627", "SC513"="SC513", "H614"="H614", "PAN691"="PAN691", "DK38"="DK38", "DK8031"="DK8031", "SEEDCO"="Seed Co", "SUPA"="Supa", "SUPER"="Super", "KILIMA"="Kilima", "RONGAI"="Rongai", "LUGUGU"="Lugugu", "ZEBRA"="Zebra", "RECORD"="Record", "RECODE"="Record", "STAR"="Star", "STUKA"="Situka", "SITUKA"="Situka", "SHITUKA"="Situka", "AMERICA"="America", "MERICA"="America", "PANA"="Pannar", "PANNAR"="Pannar", "SIMBA"="Simba", "MALI"="Mali", "ILONGA"="Ilonga", "MACIA"="Macia")
	v$variety <- ifelse(x %in% names(vars), vars[x], v$variety)
	v$productivity_score <- as.integer(ifelse(v$productivity_score %in% as.character(1:5), v$productivity_score, NA))
	v$home <- as.numeric(ifelse(grepl("^[0-9.]+$", v$home), v$home, NA))
	v$percentage_sold <- as.numeric(ifelse(grepl("^[0-9.]+$", v$percentage_sold), v$percentage_sold, NA))
	v$percentage_sold[is.na(v$percentage_sold) & !is.na(v$home)] <- 0
	v$percentage_sold[v$percentage_sold > 100] <- NA
	# two forms can have two varieties for the same crop
	v <- v[!duplicated(v[, c("hhid", "crop")]), ]

	d <- merge(d, v[, c("hhid", "crop", "variety", "variety_type", "productivity_score", "percentage_sold", "OM_used", "fertilizer_used")], by=c("hhid", "crop"), all.x=TRUE)

	d$location <- sub("^.*- *|^Village [0-9]+ +", "", d$village)
	d$adm2 <- ifelse(grepl("^Village", d$village), "Babati", ifelse(grepl("Kiteto", d$village), "Kiteto", "Kongwa"))
	d$trial_id <- paste(d$hhid, d$field_id, d$part + 1, sep="_")
	d <- d[, c("hhid", "trial_id", "field_id", "adm2", "location", "crop", "intercropped", "intercrops", "variety", "variety_type", "field_size", "field_productivity_score", "productivity_score", "percentage_sold", "OM_used", "fertilizer_used")]
	d$country <- "Tanzania"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$date <- "2013"
	d$survey_year <- 2013L

	# GADM 4.1 district centroids
	geo <- data.frame(
		adm1 = c("Manyara", "Manyara", "Dodoma"),
		adm2 = c("Babati", "Kiteto", "Kongwa"),
		longitude = c(35.9115, 36.8266, 36.6104),
		latitude = c(-4.0256, -5.1963, -5.9767),
		geo_uncertainty = c(83867, 91673, 60925),
		geo_source = "GADM 4.1, adm2",
		geo_from_source = FALSE
	)
	d <- merge(d, geo, by="adm2", all.x=TRUE)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
