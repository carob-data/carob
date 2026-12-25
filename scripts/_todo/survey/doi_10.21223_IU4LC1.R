# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# overall_liking: score for how much the consumer liked the product (1 = dislike extremely, 9 = like extremely).
# color_score: opinion about the color (1 = too pale, 2 = as I like, 3 = too dark).
# sweetness_score: opinion about the sweetness (1 = not sweet enough, 2 = as I like, 3 = too sweet).
# firmness_score: opinion about the firmness (1 = not firm enough, 2 = as I like, 3 = too hard).
# mealiness_score: opinion about the mealiness (1 = not mealy enough, 2 = as I like, 3 = too mealy).
# sensory_descriptors: terms selected by the consumer to describe the product.
# preference: most liked, most disliked, or neither, among the products tasted.
# wealth_status: wealth of the consumer (rich, moderate or poor).
# ethnicity: ethnic group of the consumer.
# consumption_frequency: how often the consumer eats the boiled or steamed crop.

carob_script <- function(path) {

"
Dataset for: Sensory attributes and consumer acceptance of sweetpotato and potato genotypes in East Africa

Sensory attributes and consumer acceptance of sweetpotato and potato genotypes in East Africa
"

issues <- "
	There are no field data; the dataset has consumer tests of boiled or steamed roots and tubers.
	The interview dates of the sweetpotato tests are not known.
	Occupation code 7 is not in the sweetpotato codebook; farmer is assumed, as for potato.
	Descriptors are blank or 1; blank is taken as not selected.
"

notes <- "
	Each record is one consumer and one product; every consumer tasted four products.
	The Kamwenge file includes 60 consumers in Masaka, and the Lira file 60 in Kampala.
	The Rakai file includes 62 consumers in Kyotera.
	For potato only the most liked and the most disliked product were recorded.
	Potato products are those that at least one consumer liked or disliked most.
	The scores for color, sweetness, firmness and mealiness have 2 as the best value.
	MISSING: yield and all crop management, as there was no field trial.
	NOT PROCESSED: consumption forms and occasions, and comments explaining the preference.
	NOT PROCESSED: which product looks like the one that is usually consumed.
"

	uri <- "doi:10.21223/IU4LC1"
	group <- "survey"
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
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 90
	)

	f1 <- ff[grepl("^01_Sweetpotato_Kamwenge", basename(ff))]
	f2 <- ff[grepl("^02_Sweetpotato_Lira", basename(ff))]
	f3 <- ff[grepl("^03_Potato_Rakai", basename(ff))]
	f4 <- ff[grepl("^04_Potato_Kabale", basename(ff))]

	r1 <- carobiner::read.excel(f1, na=c("NA", ""))
	r2 <- carobiner::read.excel(f2, na=c("NA", ""))
	r3 <- carobiner::read.excel(f3, na=c("NA", ""))
	r4 <- carobiner::read.excel(f4, na=c("NA", ""))

	ages <- c("18-25", "26-35", "36-45", "46-55", ">55")
	jobs <- c("student", "artisan", "civil service", "trader", "employed", "unemployed", "farmer")
	civil <- c("single", "married", "widowed", "living with parents")
	wealth <- c("rich", "moderate", "poor")
	frequency <- c("every day", "several times a week", "once a week", "several times a month", "once a month")

	## sweetpotato: one set of columns for each product, identified by a three-digit code
	sweetpotato <- function(r, trial, code, variety) {
		x <- data.frame(
			crop = "sweetpotato",
			trial_id = trial,
			hhid = paste(trial, r$Consumers, sep="_"),
			location = r$`Location/ Name of Village/Town/City...2`,
			sex = c("female", "male")[r$Gender],
			age = r$Age,
			age_group = ages[r$`Age range`],
			ethnicity = r$Ethnicity,
			occupation = jobs[r$Occupation],
			civil_status = civil[r$`Marital status`],
			wealth_status = wealth[r$`Wealth Status`],
			consumption_frequency = frequency[r$`Consumption frequency`],
			variety = variety,
			variety_code = code
		)
		r <- r[, grepl(code, names(r))]
		attribute <- function(name) r[[grep(paste0("^", name, "-"), names(r))]]
		x$color_score <- attribute("Colou?r")
		x$sweetness_score <- attribute("Sweetness")
		x$firmness_score <- attribute("Firmness")
		x$mealiness_score <- attribute("Mealiness")

		# column names like "537 - Bad after taste"
		cata <- r[, grepl(paste0("^", code), names(r))]
		terms <- tolower(gsub(paste0("^", code, " *- *"), "", names(cata)))
		x$sensory_descriptors <- apply(cata, 1, function(i) paste(terms[which(i == 1)], collapse="; "))
		x$sensory_descriptors[x$sensory_descriptors == ""] <- NA

		# the remaining column has the overall liking
		liking <- setdiff(names(r), names(cata))
		liking <- liking[!grepl("^(Colou?r|Sweetness|Firmness|Mealiness)-", liking)]
		x$overall_liking <- r[[liking]]
		x
	}

	d1 <- rbind(
		sweetpotato(r1, "sweetpotato_1", "537", "Kiribwa mukwe"),
		sweetpotato(r1, "sweetpotato_1", "246", "NASPOT 8"),
		sweetpotato(r1, "sweetpotato_1", "387", "Nderera baana"),
		sweetpotato(r1, "sweetpotato_1", "912", "Otandibata"),
		sweetpotato(r2, "sweetpotato_2", "760", "Araka Araka"),
		sweetpotato(r2, "sweetpotato_2", "699", "NASPOT 8"),
		sweetpotato(r2, "sweetpotato_2", "545", "Okonynedo"),
		sweetpotato(r2, "sweetpotato_2", "178", "Otada")
	)

	# one consumer has no scores for one product
	d1 <- d1[!is.na(d1$overall_liking), ]

	## potato: most liked and most disliked product
	potato <- function(r, trial) {
		x <- data.frame(
			crop = "potato",
			trial_id = trial,
			hhid = paste(trial, r$`Respondent ID`, sep="_"),
			interview_date = as.character(as.Date(r$`Interview date (DD-MM-YYYY)`, "%d-%m-%Y")),
			location = r$`Location/ Name of Village/Town/City...4`,
			sex = tolower(r$`P1. Respodent's gender`),
			age = r$`P5. Age (years) / age range`,
			age_group = ages[r[[grep("^Age (group|range)", names(r))]]],
			ethnicity = r$`P4. Ethnic group`,
			occupation = jobs[r$`P6. Occupation (formal or informal)`],
			civil_status = civil[r$`P7. Marital status`],
			wealth_status = wealth[r$`P8. Wealth status`],
			consumption_frequency = tolower(r$`P2.1 How often do you consume steamed/boiled Potato`),
			liked = r$`P6.3A Which Potato do you like the most`,
			disliked = r$`P6.2A. Which Potato do you dislike the most`
		)
		x <- merge(x, data.frame(product = unique(c(x$liked, x$disliked))))
		x$preference <- ifelse(x$product == x$liked, "most liked", ifelse(x$product == x$disliked, "most disliked", "neither"))
		x$liked <- x$disliked <- NULL
		x
	}

	d2 <- rbind(potato(r3, "potato_1"), potato(r4, "potato_2"))
	# product names like "KASUMALI- Rakai (513)"
	d2$variety <- tools::toTitleCase(tolower(trimws(gsub("-.*|\\(.*", "", d2$product))))
	d2$variety_code <- gsub(".*\\(|\\)", "", d2$product)
	d2$product <- NULL

	d <- carobiner::bindr(d1, d2)
	d$treatment <- d$variety
	d$location <- gsub("Kyotera town", "Kyotera Town", gsub("\\(rural\\)", "Rural", d$location))

	geo <- data.frame(
		location = c("Kamwenge Rural", "Kamwenge Town", "Masaka Town", "Lira Rural", "Lira Town", "Kampala Kawempe", "Kyotera Town", "Rakai Rural", "Kabale City", "Kabale Rural"),
		adm1 = c("Kamwenge", "Kamwenge", "Masaka", "Lira", "Lira", "Kampala", "Kyotera", "Rakai", "Kabale", "Kabale"),
		latitude = c(0.187, 0.187, -0.333, 2.250, 2.250, 0.379, -0.617, -0.707, -1.249, -1.249),
		longitude = c(30.454, 30.454, 31.734, 32.900, 32.900, 32.557, 31.533, 31.404, 29.989, 29.989),
		geo_uncertainty = c(15000, 5000, 5000, 15000, 5000, 3000, 5000, 15000, 5000, 15000)
	)
	d <- merge(d, geo, by="location", all.x=TRUE)
	d$country <- "Uganda"
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"
	d$is_survey <- TRUE
	d$on_farm <- FALSE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
