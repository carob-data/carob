# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# color_score: hedonic color score 1-3 (1 = too clear/pale, 2 = as I like, 3 = too dark).
# sweetness_score: hedonic sweetness score 1-3.
# firmness_score: hedonic firmness score 1-3.
# mealiness_score: hedonic mealiness score 1-3.
# liked_variety: potato product the consumer liked most.
# disliked_variety: potato product the consumer disliked most.
# nationality: consumer nationality (Uganda / other / free text).

carob_script <- function(path) {

"
Dataset for: Sensory attributes and consumer acceptance of sweetpotato and potato genotypes in East Africa

Sensory attributes and consumer acceptance of sweetpotato and potato genotypes in East Africa
"

	issues <- "
	No field yield, fertilizer, irrigation, or planting dates (consumer survey).
	Town coordinates are approximate district/town centres (geo_from_source = FALSE).
	Check-all-that-apply sensory descriptors were not reshaped.
	"

	notes <- "
	Consumer sensory tests of sweetpotato (Kamwenge, Lira) and potato (Rakai, Kabale) in Uganda.
	Sweetpotato Color/Sweetness/Firmness/Mealiness are 1-3 hedonic scores (dictionary); reshaped to one row per consumer x genotype.
	Potato workbooks record most-liked and most-disliked product only (no hedonic score columns).
	Country of the trial is Uganda; residence/nationality codes from the sweetpotato dictionary ([1] country = Uganda).
	Missing: yield, yield_moisture, yield_part, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, planting_date, harvest_date (survey).
	Not processed: Check-all-that-apply descriptor columns in the sweetpotato workbooks.
	Not processed: 05/06 data dictionary workbooks (codebooks only).
	"

	uri <- "doi:10.21223/IU4LC1"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 55,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "01_Sweetpotato_Kamwenge_data (Dataset_for_Sensory_attributes_and_consumer_accept...).xlsx"]
	f2 <- ff[basename(ff) == "02_Sweetpotato_Lira_data (Dataset_for_Sensory_attributes_and_consumer_accept...).xlsx"]
	f3 <- ff[basename(ff) == "03_Potato_Rakai_data (Dataset_for_Sensory_attributes_and_consumer_accept...).xlsx"]
	f4 <- ff[basename(ff) == "04_Potato_Kabale_data (Dataset_for_Sensory_attributes_and_consumer_accept...).xlsx"]

	r1 <- carobiner::read.excel(f1)
	r2 <- carobiner::read.excel(f2)
	r3 <- carobiner::read.excel(f3)
	r4 <- carobiner::read.excel(f4)

	chr <- function(x) {
		x <- trimws(as.character(x))
		x[!nzchar(x) | x == "NA"] <- NA_character_
		x
	}

	# sweetpotato: reshape Color-* columns to long consumer x variety
	sweet_long <- function(r, place) {
		color_cols <- grep("^Color-|^Colour-", names(r), value=TRUE)
		parts <- lapply(color_cols, function(cn) {
			suffix <- sub("^Colou?r-\\s*", "", cn)
			sw <- grep(paste0("^Sweetness-\\s*", gsub("([\\(\\)])", "\\\\\\1", suffix)), names(r), value=TRUE)
			fi <- grep(paste0("^Firmness-\\s*", gsub("([\\(\\)])", "\\\\\\1", suffix)), names(r), value=TRUE)
			me <- grep(paste0("^Mealiness-\\s*", gsub("([\\(\\)])", "\\\\\\1", suffix)), names(r), value=TRUE)
			# variety name without trailing parenthetical code when present
			vname <- trimws(sub("\\s*\\([0-9]+\\)\\s*$", "", suffix))
			g <- chr(r$Gender)
			g <- ifelse(g == "1", "female", ifelse(g == "2", "male", tolower(g)))
			nat <- chr(r$Nationality)
			nat <- ifelse(nat == "1", "Uganda", ifelse(nat == "2", "other", nat))
			data.frame(
				hhid = chr(r[[1]]),
				location = place,
				farmer_gender = g,
				nationality = nat,
				variety = vname,
				treatment = vname,
				color_score = as.numeric(r[[cn]]),
				sweetness_score = if (length(sw)) as.numeric(r[[sw[1]]]) else NA_real_,
				firmness_score = if (length(fi)) as.numeric(r[[fi[1]]]) else NA_real_,
				mealiness_score = if (length(me)) as.numeric(r[[me[1]]]) else NA_real_,
				crop = "sweetpotato",
				stringsAsFactors = FALSE
			)
		})
		do.call(rbind, parts)
	}

	potato_rows <- function(r, place) {
		g <- chr(r[["P1. Respodent's gender"]])
		g <- tolower(g)
		data.frame(
			hhid = chr(r[["Respondent ID"]]),
			location = place,
			farmer_gender = g,
			nationality = chr(r[["P2. Nationality"]]),
			variety = NA_character_,
			treatment = NA_character_,
			color_score = NA_real_,
			sweetness_score = NA_real_,
			firmness_score = NA_real_,
			mealiness_score = NA_real_,
			liked_variety = chr(r[["P6.3A Which Potato do you like the most"]]),
			disliked_variety = chr(r[["P6.2A. Which Potato do you dislike the most"]]),
			crop = "potato",
			stringsAsFactors = FALSE
		)
	}

	d1 <- sweet_long(r1, "Kamwenge")
	d2 <- sweet_long(r2, "Lira")
	d1$liked_variety <- NA_character_
	d1$disliked_variety <- NA_character_
	d2$liked_variety <- NA_character_
	d2$disliked_variety <- NA_character_

	d <- carobiner::bindr(d1, d2, potato_rows(r3, "Rakai"), potato_rows(r4, "Kabale"))

	geo <- data.frame(
		location = c("Kamwenge", "Lira", "Rakai", "Kabale"),
		adm1 = c("Kamwenge", "Lira", "Rakai", "Kabale"),
		latitude = c(0.187, 2.250, -0.707, -1.249),
		longitude = c(30.454, 32.900, 31.404, 29.989),
		geo_uncertainty = c(15000, 15000, 15000, 10000),
		stringsAsFactors = FALSE
	)
	d <- merge(d, geo, by="location", all.x=TRUE)
	d$country <- "Uganda"
	d$geo_from_source <- FALSE
	d$geo_source <- "approximate town/district centre"
	d$is_survey <- TRUE
	d$on_farm <- FALSE
	d$trial_id <- paste(d$location, d$crop, sep="_")

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
