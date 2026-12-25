# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# sample_size: number of farmers (fields) that a mean value is based on
# yield_top10: mean yield of the 10% of the fields with the highest yield (kg/ha)

carob_script <- function(path) {

"
Replication Data for: Yield gap survey

To assess on-farm yield and yield gap for rice in sub-Saharan Africa
"

issues <- "
	The data are means by site, year and production system, not records of single farmers or fields. sample_size is the number of farmers.
	The source of most coordinates is not known. Some are far from the town with the same name in GeoNames: Sikasso (133 km), Tillabery (99 km), Nasarawa (59 km) and Glazoue (22 km). They may refer to the surveyed area.
	Kinshasa, Bas-Congo and Bandundu (DR Congo) are reported as one site.
"

notes <- "
	Yield was measured with crop cuts and adjusted to 14% moisture (Rodenburg et al., 2020, https://gala.gre.ac.uk/id/eprint/28886/, which describes eight of the sites).
	There is no hhid because the data are means of several farmers.
	A trial_id is a site and year.
	The coordinates of Ambohibary were those of a village with the same name in Analamanga, 100 km away. They were replaced with those of the commune in Vakinankaratra, the region of the other site in Madagascar.
"

	uri <- "doi:10.7910/DVN/3LBXE8"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "AfricaRice",
		publication = "doi:10.1016/j.fcr.2017.02.014;doi:10.1016/j.eja.2016.12.010",
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;yield_top10",
		carob_contributor = "Cedric Ngakou",
		carob_date = "2026-06-24",
		carob_completion = 100,
		carob_effort = 2,
		carob_LLM = "Claude Opus 5.6"
	)

	f1 <- ff[basename(ff) == "YGS.xlsx"]
	r1 <- carobiner::read.excel(f1)

	d <- data.frame(
		trial_id = paste(r1$Site, r1$Year, sep="-"),
		date = as.character(r1$Year),
		survey_year = as.integer(r1$Year),
		country = r1$Country,
		location = r1$Site,
		# IL: irrigated lowland, RL: rainfed lowland, RU: rainfed upland
		irrigated = r1$PS == "IL",
		landscape_position = ifelse(r1$PS == "RU", "upland", "lowland"),
		sample_size = as.integer(r1$N),
		# t/ha to kg/ha
		yield = r1$YIELD * 1000,
		yield_top10 = r1$YIELD10 * 1000,
		yield_moisture = 14,
		crop_cut = TRUE,
		on_farm = TRUE,
		is_survey = TRUE,
		crop = "rice",
		yield_part = "grain"
	)

	geo <- data.frame(
		country = c("Benin", "Cameroun", "Côte d'Ivoire", "Ethiopia", "Ghana", "Ghana", "Ghana", "Madagascar", "Madagascar", "Mali", "Niger", "Nigeria", "Senegal", "Sierra Leone", "Gambia", "Gambia", "Benin", "Burkina Faso", "Burkina Faso", "Cameroun", "Côte d'Ivoire", "Ghana", "Guinea", "Niger", "Togo", "Togo", "Chad", "Congo, the Democratic Republic of the", "Mali", rep("Rwanda", 2), "Sierra Leone", rep("Tanzania, United Republic of", 2), "Uganda"),
		location = c("Glazoue", "Lagdo", "Gagnoa", "Fogera", "Kumasi", "Navrongo", "Savelugu", "Ambohibary", "Ankazomiriotra", "Sikasso", "Tillabery", "Nasarawa", "Dagana", "Bo & Kenema", "Central River", "West Coast", "Malanville", "Cascades", "Hauts-bassins", "Ndop", "Man", "Afife", "Haute Guinée", "Gaya", "Région des Plateaux", "Région Maritime", "Tandjilé-Est", "Kinshasa, Bas-Congo, Bandundu", "Kouroumari", "Rugeramigozi (Gikonko II)", "Rwasave (Gikonko I)", "Tormabum", "Kahama", "Kilombero", "Eastern Uganda (Doho)"),
		longitude = c(2.229, 13.665, -5.951, 37.586, -1.623, -1.088, -0.826, 47.146, 46.533, -6.866, 2.067, 8.238, -15.507, -11.347, -14.780, -16.500, 3.386, -4.435, -4.041, 10.436, -7.550, 0.909, -9.884, 3.460, 1.089, 1.205, 15.876, 15.394, -6.039, 29.8239, 29.8234, -12.006, 32.5929, 36.455, 34.0028),
		latitude = c(8.168, 9.057, 6.133, 11.949, 6.699, 10.893, 9.626, -19.617, -19.660, 11.530, 13.549, 8.439, 16.517, 7.936, 13.575, 13.259, 11.862, 10.307, 11.389, 5.989, 7.410, 6.064, 10.674, 11.885, 7.451, 6.518, 9.589, -4.425, 14.9073, -2.585, -2.586, 7.419, -3.837, -8.142, 0.937),
		geo_from_source = FALSE,
		geo_source = "source not recorded"
	)
	geo$geo_source[geo$location == "Ambohibary"] <- "https://en.wikipedia.org/wiki/Ambohibary,_Antsirabe_II"

	d <- merge(d, geo, by=c("country", "location"), all.x=TRUE)

	d$country[d$country == "Tanzania, United Republic of"] <- "Tanzania"
	d$country[d$country == "Congo, the Democratic Republic of the"] <- "Democratic Republic of the Congo"
	d$country[d$country == "Cameroun"] <- "Cameroon"

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
