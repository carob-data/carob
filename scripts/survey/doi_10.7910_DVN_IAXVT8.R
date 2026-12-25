# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# port_distance: distance class to the nearest port (less or more than 400 km)
# grain_origin: imported or local
# grain_processing: white milled or parboiled
# grain_moisture: moisture content of the grain (%)
# grain_impurities: foreign matter in the sample (%)
# head_rice: grains that are intact (%)
# grain_length_width_ratio: length / width of the grain (-)
# grain_chalkiness: chalky area of the grain (%)
# grain_color_L, grain_color_a, grain_color_b: color of the grain, CIE L*a*b* (-)
# alkali_spreading_value: score (1-7) for the spreading of grains in KOH, high if the gelatinization temperature is low
# viscosity_peak, viscosity_breakdown, viscosity_final: from the Rapid Visco Analyzer (cP)
# grain_amylose: apparent amylose content (%)
# cooking_time: time needed to cook the grain (minutes)
# swelling_ratio: volume of cooked / volume of uncooked grain (-)
# water_uptake_ratio: increase in mass during cooking (-)

carob_script <- function(path) {

"
The origin, quality and market price of rice in three sub-Saharan African Countries

The study was conducted in three SSA countries – Benin, Cameroon, and Ghana – where local partners were willing to collect data and rice samples in selected sites. Each country was mapped into geographical zones or administrative districts within which representative markets (either urban or rural) were selected. Each market was considered close to the port when the distance of the market to the nearest port was  400 km. The markets in Benin were from the northern (far from the port) to the southern (close to the port) part of the country. Those in Cameroon were only from the southern (close to the port) part of the country, while those from Ghana were only from the northern (far from the port) part of the country. The northern parts of these countries that are far from the ports are also major rice production zones, while the southern parts have major cities with higher purchasing power. Thirty-three (33) markets (19 rural and 14 urban) were surveyed in Benin, four in Cameroon (1 rural and 3 urban), and eight in Ghana (3 rural and 5 urban). The structured questionnaire in Table 1 was prepared for interviewing rice retailers in the markets randomly selected using the snowball sampling method. In addition to the information on rice types and origin in Table 2, name, age and sex, level of education, and number of years as a rice retailer were also recorded. At the end of the interview and assessment of all rice brands retailed, 300 g of each rice type was bought and appropriately labeled (See Table 1) and taken to the national laboratory for moisture content measurement and coding. Coded samples were then properly packaged and shipped to Africa Rice Center, Cotonou Benin (now Africa Rice Station) for laboratory analysis.A total of 637 (146 local and 491 imported) rice samples were received for quality analyses. The moisture content of samples at the time of purchase was measured with an electronic moisture meter and expressed as a percentage. Impurities were evaluated through manual selection and weighing of foreign matter in 200 g of each sample and expressed as a percentage. The proportion of intact grains (head rice) in 100 g of each sample was separated with a rice grader and expressed as a percentage. Grain dimensions was measured using the S21 Rice Statistical Analyzer (LKL Technologia Brazil) according to Graham-Acquaah, Manful, Ndindeng, and Tchatcha (2015. Color (Lightness (L) green-red (a) values, blue-yellow (b) values) measurements of 20 g grains per sample were done using a color meter (CR-400, Minolta Co., Ltd., Tokyo, Japan). Color intensity was computed by taking the square root of the sum of squares of absolute a and b values. Alkali spreading value (of six intact grains); an indicator of gelatinization temperature was determined in 1.7% KOH solution incubated at 30 ᵒC for 23hrs (Little, Hilder, and Dawson, 1958). Peak Viscosity, Breakdown viscosity, and final viscosity were determined using a Rapid Visco Analyzer (RVA) model super4 (Newport Scientific, Warriewood, Australia) and Thermocline for Windows (TCW3) software (Ndindeng et al, 2015). Apparent amylose content was determined following the standard iodine colorimetric method ISO 6647-2-2011 with an Auto Analyzer 3 (Seal Analytical, Germany) according to Ndindeng et al (2015). Cooking time was measured by cooking grains to obtain translucent endosperms when gently pressed between two petri dishes. Swelling ratio which defines volume increase and water uptake ratio which defines mass increase when grains are cooked using the pre-determined cooking time were respectively evaluated in 8 g and 5 g of grains for each sample. Details on the step by step execution of the analytical methods are found in Graham-Acquaah et al (2015), and Ndindeng et al (2015).
"

issues <- "
	The metadata have 637 samples (491 imported, 146 local). There are 610 records (464 imported, 146 local).
	The method to convert prices to USD is not given.
	Three samples from Bolgatanga (Ghana) have 55 to 59% impurities; the next highest value is 28%. Kept as reported.
	The market of Buea (Cameroon) is rural for 5 records and urban for 19. Kept as reported.
	The source of the coordinates of Come is not recorded.
"

notes <- "
	A record is a sample of rice bought from a retailer. trial_id is a market and year. There are no households or fields.
	sex is that of the retailer.
	The coordinates in the source are those of the markets. Those of Come (6.4 N, 1.717 E) were replaced because they are 18 km west of the town.
	For markets in Ghana the source has the district capital Wa as the community for Bussie, Jirapa and Tumu. Here, location is the town of the market. The communities in Cameroon are departments (adm2).
	Set to NA (impossible values): length/width ratio 0.654, swelling ratio 11.19, water uptake ratio -1.40, and two alkali spreading values above 7 (9.08 and 7.33).
	Amylose was not determined for the 90 samples from Cameroon.
	NOT PROCESSED
	Intensity: color intensity is computed from a and b.
	Graintype: always 'Whole'.
"

	uri <- "doi:10.7910/DVN/IAXVT8"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "AfricaRice",
		publication = NA,
		project = NA,
		carob_date = "2025-11-13",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "crop_price",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 100,
		carob_LLM = "Claude Opus 5.6"
	)

	f <- ff[basename(ff) == "Origin, quality and market price of rice in Benin, Cameroon and Ghana.xls"]
	r <- carobiner::read.excel(f)

	region <- gsub("Sothwest", "Southwest", r$Region)

	d <- data.frame(
		record_id = 1:nrow(r),
		trial_id = paste(r$Market, r$Year, sep="-"),
		date = as.character(r$Year),
		country = r$Country,
		region = ifelse(r$Country == "Benin", region, NA),
		adm1 = ifelse(r$Country == "Benin", NA, region),
		adm2 = ifelse(r$Country == "Cameroon", r$Comty, NA),
		location = ifelse(r$Country == "Ghana", r$Market, r$Comty),
		market_name = r$Market,
		market_type = tolower(r$Type),
		port_distance = c(Near="less than 400 km", Far="more than 400 km")[r$Port],
		longitude = carobiner::dms_to_dd(r$Longitude, default_hem="E"),
		latitude = carobiner::dms_to_dd(r$Latitude, default_hem="N"),
		geo_from_source = TRUE,
		geo_source = NA,
		sex = c(F="female", M="male")[r$Gender],
		crop = "rice",
		grain_origin = tolower(r$Origin),
		grain_processing = tolower(r$Process),
		crop_price = r$Price,
		currency = "USD",
		grain_moisture = r$Moisture,
		grain_impurities = r$Impurities,
		# the highest value is 100.02
		head_rice = pmin(r$HeadRice, 100),
		grain_length_width_ratio = r$LWR,
		grain_chalkiness = r$Chalk,
		grain_color_L = r$L,
		grain_color_a = r$a,
		grain_color_b = r$b,
		alkali_spreading_value = r$ASV,
		viscosity_peak = r$PV,
		viscosity_breakdown = r$BDV,
		viscosity_final = r$FV,
		grain_amylose = as.numeric(r$Amylose),
		cooking_time = r$sCT,
		swelling_ratio = r$SR,
		water_uptake_ratio = r$WUR,
		on_farm = FALSE,
		is_survey = TRUE,
		yield_part = "none"
	)

	d$location[d$location == "Bolga"] <- "Bolgatanga"
	towns <- c("Lékié"="Obala", "Mfoundi"="Yaounde", "Wouri"="Douala", "Fako"="Buea")
	i <- d$country == "Cameroon"
	d$location[i] <- towns[d$location[i]]

	# the coordinates in the source are 18 km west of the town
	i <- d$location == "Come"
	d$longitude[i] <- 1.886
	d$latitude[i] <- 6.4101
	d$geo_from_source[i] <- FALSE
	d$geo_source[i] <- "source not recorded"

	# impossible values, see notes
	d$grain_length_width_ratio[d$grain_length_width_ratio < 1] <- NA
	# the highest score is 7
	d$alkali_spreading_value[d$alkali_spreading_value > 7] <- NA
	d$swelling_ratio[d$swelling_ratio > 10] <- NA
	d$water_uptake_ratio[d$water_uptake_ratio < 0] <- NA

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
