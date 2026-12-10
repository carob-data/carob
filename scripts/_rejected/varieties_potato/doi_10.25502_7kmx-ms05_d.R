# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Varieties are blinded as tricot options A, B, and C without a package-to-variety randomization key in the dataset, so the variety treatment cannot be identified.

## NOTES
# Varieties are blinded (A, B, C) with no package-to-variety key in the download.
# Spacing units are unstated; values (70-90 rows, 25-40 plants) are treated as cm, and sample harvest yield (2-6 plants) is scaled to kg/ha.
# Estimated (non-weighed) tuber weights and March 2021 form timestamps were not used as yield or planting/harvest dates.

## ISSUES
# Blinded variety codes (A/B/C) lack a randomization key; 120 of 150 packages lack weighed yield or in-row spacing (yield NA).
# Package 116 option B has row spacing 30 (likely plant spacing entered as row spacing), left as recorded.
# District centroids from gazetteer (GPS columns empty); no fertilizer, irrigation, or planting/harvest dates.

## NOT PROCESSED
# Farmer estimated weights and estimated marketable / non-marketable weights (the weighed kg was used).
# Non-marketable tuber counts and weights, sample plant counts (used as denominator to compute yield), except marketable kg used for yield_marketable.
# Preference, dormancy, taste, bacterial-wilt and storage questions (option names, not rates).
# Telephone, consent, device id, empty GPS columns on the registration form.
# data_dictionary.csv (used to name the abbreviated columns).

## NEW VARIABLES
# package_id_: tricot package code.


carob_script <- function(path) {

"
Results from the second season of analysis for 11 potato varieties

A challenge observed is the nature of RTB crops which demand more strategic logistics as the ‘seed’ of RTB crops are not grains but cuttings, suckers or vines. These are bulkier and can be stored for a limited amount of time. Because of this also less pronounced seed systems exist for RTB crops, which can also be considered an advantage to use tricot as an extra important variety dissemination strategy when compared to the approach within grain crops. Participatory variety evaluation efforts have sometimes failed in the past because of their failure to work within established research and extension systems. A main challenge for the project will be to forge lasting collaborations between research and extension around the tricot approach, and to embed the tricot approach in work routines. This means that to the extension system we need to demonstrate that tricot facilitates their work and provides them with tools to generate recommendation domains. It also means we need to demonstrate to research institutes the scientific value of the results (data quality, representation of target population environments, validity of the results).
"

	uri <- "doi:10.25502/7kmx-ms05/d"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA; CIP",
		publication = NA,
		project = NA,
		design = "tricot",
		data_type = "on-farm experiment",
		treatment_vars = "variety",
		response_vars = "yield;yield_marketable",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 55,
		carob_effort = 0,
		notes = NA
	)

	f <- ff[basename(ff) == "report_data_pot21b.csv"]
	r <- read.csv(f, na.strings=c("", "NA", "None"), check.names=FALSE)

	num <- function(x) as.numeric(trimws(as.character(x)))
	adm2 <- trimws(r$Whais)
	adm2[adm2 == "Gucumbi"] <- "Gicumbi"
	adm3 <- trimws(r$Whaisthfadi)
	adm3[adm3 == "Burihukiro"] <- "Buruhukiro"

	opt <- c("A", "B", "C")
	row_cm <- list(num(r$WhaisA), num(r$WhaisthdiberoofthhaplfoyimeofOpB), num(r$WhaisthdiberoofthhaplfoyimeofOpC))
	plt_cm <- list(num(r$WhaisthdiberoofthhaplfoyimeofOpofOpA), num(r$WhaisthdibeplinliofthhaplfoyimeofOpB), num(r$WhaisthdibeplinliofthhaplfoyimeofOpC))
	nplant <- list(num(r$Howmathdibeplinliofthhaplfoyime), num(r$HowmaplhayohafoyidaofOpA), num(r$HowmaplhayohafoyidaofOpB))
	kg <- list(num(r$WhaisthfaesweofOpCanweOpA), num(r$WhaisthacweinkgofeaofthvaUsabaanweOpB), num(r$WhaisthacweinkgofeaofthvaUsabaanweOpC))
	mkt <- list(num(r$WhaisthfaesweweofnomatuofOpCweOpA), num(r$WhaisthacyiinkgofmatuofUsabaanweOpB), num(r$WhaisthacyiinkgofmatuofUsabaanweOpC))

	parts <- list()
	for (i in 1:3) {
		area <- nplant[[i]] * (row_cm[[i]] / 100) * (plt_cm[[i]] / 100)
		parts[[i]] <- data.frame(
			package_id_ = as.character(r$Package_code),
			adm2 = adm2,
			adm3 = adm3,
			variety = opt[i],
			treatment = opt[i],
			row_spacing = row_cm[[i]],
			plant_spacing = plt_cm[[i]],
			plant_density = 1e8 / (row_cm[[i]] * plt_cm[[i]]),
			yield = kg[[i]] / area * 10000,
			yield_marketable = mkt[[i]] / area * 10000
		)
	}
	d <- do.call(rbind, parts)
	# District centroid coordinates from gazetteer
	geo <- data.frame(
		adm2 = c("Nyabihu", "Nyamagabe", "Gicumbi"),
		adm1 = c("Western Province", "Southern Province", "Northern Province"),
		latitude = c(-1.653, -2.467, -1.617),
		longitude = c(29.507, 29.567, 30.067),
		geo_uncertainty = 15000,
		geo_source = "gazetteer",
		geo_from_source = FALSE
	)
	d <- merge(d, geo, by="adm2", all.x=TRUE, sort=FALSE)
	d$country <- "Rwanda"
	d$location <- d$adm3
	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$yield_isfresh <- TRUE
	d$trial_id <- paste0("POT21B_", d$package_id_)
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	rownames(d) <- NULL

	carobiner::write_files(path, meta, d)
}
