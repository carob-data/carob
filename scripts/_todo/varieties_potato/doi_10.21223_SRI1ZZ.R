# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: 100 promising diploid clones from biofortification cycle III selected and assessed in Ethiopia

Summary of selected genotypes from cycle III bio-fortified genotypes at Holetta/Ethiopia  during 2015 irrigation season. Based on Fe-Zn content 40 clones were selected, of which 5 were also comparatively high yielding
"

issues <- "
	The coordinates in the source are more than 20 km west of Holetta; kept as reported.
	Begin_date (2015-09-03) is after End_date (2015-07-15), so no planting date is given.
	CIP311108.20 is not in the material list; possibly a typing error.
"

notes <- "
	The iron and zinc content of 100 genotypes are from two sheets of 4029_2015_Minerals.xlsx. 'Summary' has 98 clones and the check Belete, 'Minerals_2015' has 63 clones with dry matter. The values are the same for the clones that are in both.
	Clones that were selected by the authors are marked in variety_traits.
	MISSING: yield, plot size, fertilizer, planting date.

	NOT PROCESSED
	4029_PTYield2015_Hole_Harvesting_parameters.xlsx, sheet \"Yield\": weight and number of tubers per plot and per plant, and number of plants and insects, for 444 plots; the plot size and spacing are not given.
"

	uri <- "doi:10.21223/SRI1ZZ"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield_moisture;tuber_Fe;tuber_Zn",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "4029_2015_Minerals.xlsx"]
	f2 <- ff[basename(ff) == "4029_PTYield2015_Hole_Harvesting_parameters.xlsx"]

	# iron, zinc and dry matter for 63 clones
	r1a <- carobiner::read.excel(f1, sheet="Minerals_2015")
	# iron and zinc for 99 genotypes
	r1b <- carobiner::read.excel(f1, sheet="Summary")
	# parents
	r2 <- carobiner::read.excel(f2, sheet="Material_list")

	d1a <- data.frame(
		variety = r1a$ACCENUMB,
		yield_moisture = 100 - r1a$DM,
		tuber_Fe = r1a$FeDW / 1000,
		tuber_Zn = r1a$ZnDw / 1000
	)
	d1b <- data.frame(
		variety = r1b$ACCENUMB,
		tuber_Fe = as.numeric(r1b$FeDW) / 1000,
		tuber_Zn = as.numeric(r1b$ZnDw) / 1000,
		variety_traits = ifelse(r1b$selected_at_harvesting_and_minerals %in% 1, "selected for Fe, Zn and yield",
					ifelse(r1b$Selected_by_minerals %in% 1, "selected for Fe and Zn", NA))
	)
	# remove the notes below the table
	d1b <- d1b[!is.na(d1b$variety) & !is.na(d1b$tuber_Fe), ]
	d1b$variety_traits[d1b$variety == "Belete"] <- "check"

	d <- merge(d1a[, c("variety", "yield_moisture")], d1b, by="variety", all=TRUE)
	# one clone is not in the summary
	i <- d$variety == "CIP311389.530"
	j <- d1a$variety == "CIP311389.530"
	d$tuber_Fe[i] <- d1a$tuber_Fe[j]
	d$tuber_Zn[i] <- d1a$tuber_Zn[j]

	d2 <- unique(data.frame(
		variety = r2$Accession_Number,
		female_parent = r2$Female_AcceNumb,
		male_parent = r2$Male_AcceNumb,
		variety_population = r2$Population
	))
	d <- merge(d, d2, by="variety", all.x=TRUE)

	d$treatment <- d$variety
	d$variety_type <- ifelse(d$variety == "Belete", NA, "diploid clone")
	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$irrigated <- TRUE
	d$harvest_date <- "2015-07-15"
	d$country <- "Ethiopia"
	d$adm1 <- "Oromia"
	d$adm2 <- "Mirab Shewa"
	d$adm3 <- "Walmara"
	d$location <- "Holetta"
	d$elevation <- 2400
	d$latitude <- 8.88333
	d$longitude <- 38.38333
	d$geo_from_source <- TRUE
	d$geo_uncertainty <- 25000
	d$trial_id <- "Holetta_2015"
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
