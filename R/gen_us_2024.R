#' gen_us_24
#'
#' Generate a weighting target (technically, a weights::wpct() object) for a specified variable in the US population. Run the function without any specification to see your options. This function is updated with ACS5 2024 5 year information on the US population.
#'
#' @param target_variable A character argument indicating for which variable to specify the weighting target. The default "options" will just print the possible variables you can choose.
#' @param .moving_average Numeric, whole numbers only, 1 by default. Indicating how many of the past quarters to average over when getting weights for partyid, with proportions provided from Gallup.
#' @param .gallup_url The input URL needed to get to the quarterly ratings - it is necessary to contact Gallup to get the URL.
#' @param .partyid_type Different options for how to weight partyid - "pulse_26" matching our MRP-driven 2026 pulse estimate, "gallup" - takes specific date of gallup data, "gallup_26_fixed" the first 3 quarters of 2026 from Gallup, "pew_26_fixed" from 2026 Pew NPORS, "combo" a 4:6 ratio of fixed Gallup and Pew NPORS
#' @param partyid_as_ind_other If TRUE, partyid will be percentages based on collapsing other parties and don't know responses into Independent. If FALSE, it will work with only Democrat, Independent, and Other specifically and you must code all other responses as NA.
#' @param show_levels If TRUE (the default), print the expected levels of the variable to be weighted. Your levels in your data must match these or later weighting stages will not work. If FALSE, it will not print these levels.
#' @param .stop_date Defaults to NULL, i.e., using the most recent available data. Character string of the form 'YYYY QQ': the date at which to stop the partyid collection, if e.g., you want to weight for data from Q2 2023 then '2023 Q2'.

#' @export

gen_us_2024 <- function(target_variable = "options",
                        .moving_average = 1,
                        .partyid_type = c("pulse_26", "gallup", "gallup_26_fixed", "pew_26_fixed", "combo"),
                        .gallup_url = "insert your gallup URL",
                        .stop_date = NULL,
                        partyid_as_ind_other = TRUE,
                        show_levels = TRUE) {

  if(target_variable == "options") {
    print(glue::glue('Your variable weighting options are...'))
    print(glue::glue('From the ACS5 2024: "education", "education_collapse", "sex", "male", "race", "race_collapse", "age", "age_fine", "income_ces"/"income", "region", "division" (division is not recommended)'))
    print(glue::glue('From Gallup: "partyid"'))
    print(glue::glue('From the GSS: "spanking", "trust", "bible", "polviews", "conmedic", "consci"'))
    print(glue::glue('From misc sources: "urban_rural_suburban"'))
    print(glue::glue('From Pew National Public Opinion Reference Survey (NPORS): "partyid", "intfreq", "intfreq_collapse"'))
    print(glue::glue('From the Federal Election Commission and US Elections Project: "vote_2020", "vote_2020_reduced", "vote_2020_reduced_2"'))
    print(glue::glue('From Pew 2023-2024 American\' Social Media Use report: "socplat_reddit", "age_reddit", "socplat_youtube", "socplat_reddit_younger", "socplat_youtube_younger", "socplat_reddit_older", "socplat_youtube_older"'))
  }

  # Targets: ACS 5-year 2020-2024, adults 18+, weighted by n
  # Income targets exclude 'Unclassified' (3.1% of adults, likely group quarters)

  if(target_variable == "education") {

    education_weights <- weights::wpct(c('Less than high school', 'Graduated from high school', 'Some college, no degree', 'Graduated from college', 'Completed graduate school'),
                                       c(.105, .272, .293, .205, .125))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c('Less than high school', 'Graduated from high school', 'Some college, no degree', 'Graduated from college', 'Completed graduate school'), collapse = ', ')}"))
    }

    return(education_weights)

  }

  else if(target_variable == "education_collapse") {

    education_collapse_weights <- weights::wpct(c('High school or less', 'Some college, no degree', 'Graduated from college', 'Completed graduate school'),
                                                c(.377, .293, .205, .125))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c('High school or less', 'Some college, no degree', 'Graduated from college', 'Completed graduate school'), collapse = ', ')}"))
    }

    return(education_collapse_weights)

  }

  else if(target_variable == "sex") {

    sex_weights <- weights::wpct(c('Male', 'Female'),
                                 c(.490, .510))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c('Male', 'Female'), collapse = ', ')}"))
    }

    return(sex_weights)

  }

  else if(target_variable == "male") {

    male_weights <- weights::wpct(c(.5, -.5),
                                  c(.490, .510))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c(.5, -.5), collapse = ', ')}"))
    }

    return(male_weights)

  }

  else if(target_variable == "race") {

    race_weights <- weights::wpct(c('Asian or Asian American', 'Black or African American', 'Hispanic or Latino', 'White or Caucasian', 'Other'),
                                  c(.061, .117, .174, .603, .046))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c('Asian or Asian American', 'Black or African American', 'Hispanic or Latino', 'White or Caucasian', 'Other'), collapse = ', ')}"))
    }

    return(race_weights)

  }

  else if(target_variable == "race_collapse") {

    race_collapse_weights <- weights::wpct(c('Black or African American', 'Hispanic or Latino', 'White or Caucasian', 'Other'),
                                           c(.117, .174, .603, .107))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c('Black or African American', 'Hispanic or Latino', 'White or Caucasian', 'Other'), collapse = ', ')}"))
    }

    return(race_collapse_weights)

  }

  else if(target_variable == "age") {

    age_weights <- weights::wpct(c("18-24", "25-44", "45-64", "65+"),
                                 c(.117, .344, .318, .220))

    if(show_levels == TRUE) {
      print(glue::glue('Levels for {target_variable}: {paste(c("18-24", "25-44", "45-64", "65+"), collapse = "; ")}'))
    }

    return(age_weights)

  }

  else if(target_variable == "age_fine") {

    age_weights <- weights::wpct(c("18-24", "25-34", "35-44", "45-64", "65+"),
                                 c(.117, .175, .169, .318, .220))

    if(show_levels == TRUE) {
      print(glue::glue('Levels for {target_variable}: {paste(c("18-24", "25-34", "35-44", "45-64", "65+"), collapse = "; ")}'))
    }

    return(age_weights)

  }

  else if(target_variable == "income" | target_variable == "income_ces") {

    income_ces_weights <- weights::wpct(c('Under $20,000', 'Between $20,000 and $49,999', 'Between $50,000 and $79,999', 'Between $80,000 and $99,999', 'Between $100,000 and $150,000', 'Over $150,000'),
                                        c(.076, .161, .173, .103, .199, .288))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c('Under $20,000', 'Between $20,000 and $49,999', 'Between $50,000 and $79,999', 'Between $80,000 and $99,999', 'Between $100,000 and $150,000', 'Over $150,000'), collapse = ', ')}"))
    }

    return(income_ces_weights)

  }

  else if(target_variable == "income_hilo") {

    # High = $100,000+ (Between $100,000 and $150,000 + Over $150,000)
    income_hilo_weights <- weights::wpct(c('Low', 'High'),
                                         c(.513, .487))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c('Low', 'High'), collapse = ', ')}"))
    }

    return(income_hilo_weights)

  }

  else if(target_variable == "region") {

    region_weights <- weights::wpct(c('Midwest', 'Northeast', 'South', 'West'),
                                    c(.205, .175, .383, .236))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c('Midwest', 'Northeast', 'South', 'West'), collapse = ', ')}"))
    }

    return(region_weights)

  }

  else if(target_variable == "division") {

    division_weights <- weights::wpct(c('East North Central', 'East South Central', 'Mid Atlantic', 'Mountain', 'New England', 'Pacific', 'South Atlantic', 'West North Central', 'West South Central'),
                                      c(.141, .058, .128, .076, .047, .160, .204, .064, .121))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c('East North Central', 'East South Central', 'Mid Atlantic', 'Mountain', 'New England', 'Pacific', 'South Atlantic', 'West North Central', 'West South Central'), collapse = ', ')}"))
    }

    return(division_weights)

  }
  else if(target_variable == "trust") {

    gss_trust_2018_weights <-
      weights::wpct(c("Can trust people", "Can't be too careful"),
                    c(.331, .669))

    if(show_levels == TRUE) {
      print(glue::glue('Levels for {target_variable}: {paste(c("Can trust people", "Can\'t be too careful"), collapse = "; ")}'))
    }

    return(gss_trust_2018_weights)

  }
  else if(target_variable == "spanking") {

    gss_spanking_2021_weights <-
      weights::wpct(c('Strongly disagree','Disagree', 'Agree', 'Strongly agree'),
                    c(.170, .308, .364, .158))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c('Strongly disagree','Disagree', 'Agree', 'Strongly agree'), collapse = ', ')}"))
    }

    return(gss_spanking_2021_weights)

  }
  else if(target_variable == "bible") {

    gss_bible_2018_weights <-
      weights::wpct(c('Word of God', 'Inspired word', 'Book of fables'),
                    c(.310, .473, .217))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c('Word of God', 'Inspired word', 'Book of fables'), collapse = ', ')}"))
    }

    return(gss_bible_2018_weights)

  }
  else if(target_variable == "polviews" | target_variable == "lib_con" | target_variable == "left_right" | target_variable == "libcon") {

    gss_polviews_2021_weights <-
      weights::wpct(c('Conservative', 'Moderate', 'Liberal'),
                    c(.320, .347, .333))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c('Conservative', 'Moderate', 'Liberal'), collapse = ', ')}"))
    }

    return(gss_polviews_2021_weights)

  }
  else if(grepl("urban", target_variable) | grepl("rural", target_variable)) {

    urban_suburban_rural_weights <-
      weights::wpct(c('Urban', 'Suburban', 'Rural'),
                    c(.31, .55, .14))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c('Urban', 'Suburban', 'Rural'), collapse = ', ')}"))
    }

    return(urban_suburban_rural_weights)

  }
  else if(target_variable == "intfreq") {

    intfreq_weights <-
      weights::wpct(c('Almost constantly', 'Several times a day', 'Daily or several times a week', 'Less than several times a week'),
                    c(.418, .429, .092, .061))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c('Almost constantly', 'Several times a day', 'Daily or several times a week', 'Less than several times a week'), collapse = ', ')}"))
    }

    return(intfreq_weights)

  }
  else if(target_variable == "intfreq_collapse") {

    intfreq_collapse_weights <-
      weights::wpct(c('Almost constantly', 'Several times a day', 'Once a day or less'),
                    c(.414, .434, .152))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c('Almost constantly', 'Several times a day', 'Once a day or less'), collapse = ', ')}"))
    }

    return(intfreq_collapse_weights)

  }
  else if(target_variable == "conmedic" | grepl("medicine", target_variable)) {

    gss_conmedic_2021_weights <-
      weights::wpct(c('Hardly any', 'Only some', 'A great deal'),
                    c(.0924, .506, .402))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c('Hardly any', 'Only some', 'A great deal'), collapse = ', ')}"))
    }

    return(gss_conmedic_2021_weights)

  }
  else if(target_variable == "consci" | grepl("science", target_variable)) {

    gss_consci_2021_weights <-
      weights::wpct(c("Hardly any", "Only some", "A great deal"),
                    c(.0663, .430, .504))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c('Hardly any', 'Only some', 'A great deal'), collapse = ', ')}"))
    }

    return(gss_consci_2021_weights)

  }

  # we have some variations for partyid
  else if(target_variable == "partyid") {

    if(.partyid_type == "gallup") {
      print(glue::glue("Using the get_gallup() function to retrieve the latest party identification numbers, averaging over the last {.moving_average} quarters..."))

      partyid_tibble <-
        jimbilben::get_gallup(.moving_average, gallup_url = .gallup_url, stop_date = .stop_date)

      if(partyid_as_ind_other == TRUE) {
        partyid_weights <-
          weights::wpct(c('Republican', 'Independent', 'Democrat'),
                        c(partyid_tibble[[1, "prop_rep_other"]], partyid_tibble[[1, "prop_ind_other"]], partyid_tibble[[1, "prop_dem_other"]]))
      }
      else {

        print("For partyid, make sure that anything the user did not directly specify as Republican, Independent, or Democrat, is categorised as NA.")

        partyid_weights <- # to use this, you would need to make anything other than these options an NA
          weights::wpct(c("Republican", "Independent", "Democrat"),
                        c(partyid_tibble[[1, "prop_rep"]], partyid_tibble[[1, "prop_ind"]], partyid_tibble[[1, "prop_dem"]]))
      }

      if(show_levels == TRUE) {
        print(glue::glue("Levels for {target_variable}: {paste(c('Republican', 'Independent', 'Democrat'), collapse = ', ')}"))
      }

      return(partyid_weights)

    }

    else if(.partyid_type == "pulse_26") { # estimated using MRP extension from Pulse 2026 and a weight on partyid using the combo values
      print("Fold other/not selected into independent")
      partyid_weights <-
        weights::wpct(c('Republican', 'Independent', 'Democrat'),
                      c(.279, .430, .291))

      if(show_levels == TRUE) {
        print(glue::glue("Levels for {target_variable}: {paste(c('Republican', 'Independent', 'Democrat'), collapse = ', ')}"))
      }
      return(partyid_weights)
    }
    else if(.partyid_type == "gallup_26_fixed") { # first 3 quarters of 2026 from Gallup, averaged
      print("Fold other/not selected into independent")
      partyid_weights <-
        weights::wpct(c('Republican', 'Independent', 'Democrat'),
                      c(.246, .442, .306))

      if(show_levels == TRUE) {
        print(glue::glue("Levels for {target_variable}: {paste(c('Republican', 'Independent', 'Democrat'), collapse = ', ')}"))
      }
      return(partyid_weights)
    }
    else if(.partyid_type == "pew_26_fixed") { # from Pew 2026 NPORS data
      print("Fold other/not selected into independent")
      partyid_weights <-
        weights::wpct(c('Republican', 'Independent', 'Democrat'),
                      c(.277, .436, .287))

      if(show_levels == TRUE) {
        print(glue::glue("Levels for {target_variable}: {paste(c('Republican', 'Independent', 'Democrat'), collapse = ', ')}"))
      }
      return(partyid_weights)
    }
    else if(.partyid_type == "combo") { # .6 NPORS and .4 Gallup
      print("Fold other/not selected into independent")
      partyid_weights <-
        weights::wpct(c('Republican', 'Independent', 'Democrat'),
                      c(.265, .44, .295))

      if(show_levels == TRUE) {
        print(glue::glue("Levels for {target_variable}: {paste(c('Republican', 'Independent', 'Democrat'), collapse = ', ')}"))
      }
      return(partyid_weights)
    }
  }

  else if(target_variable == "vote_2020") {

    vote_weights <- weights::wpct(c('Biden', 'Trump', "Other", "Did not vote"),
                                  c(.342, .312, .012, .334))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c('Biden', 'Trump', 'Other', 'Did not vote'), collapse = ', ')}"))
      print("Remember that people who would not have been old enough to vote should not be given NA")
      "https://www.electproject.org/2020g"
      "https://www.fec.gov/resources/cms-content/documents/federalelections2020.pdf"
    }

    return(vote_weights)

  }

  else if(target_variable == "vote_2020_reduced") {

    vote_weights <- weights::wpct(c('Biden', 'Trump', "Other or Did not vote"),
                                  c(.342, .312, .346))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c('Biden', 'Trump', 'Other or Did not vote'), collapse = ', ')}"))
      print("Remember that people who would not have been old enough to vote should not be given NA")
      "https://www.electproject.org/2020g"
      "https://www.fec.gov/resources/cms-content/documents/federalelections2020.pdf"
    }

    return(vote_weights)

  }

  else if(target_variable == "vote_2020_reduced_2") {

    vote_weights <- weights::wpct(c('Biden', 'Trump', "Did not vote"),
                                  c(.346, .316, .338))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c('Biden', 'Trump', 'Other or Did not vote'), collapse = ', ')}"))
      print("Remember that people who would not have been old enough to vote should not be given NA")
      "https://www.electproject.org/2020g"
      "https://www.fec.gov/resources/cms-content/documents/federalelections2020.pdf"
    }

    return(vote_weights)

  }

  else if(target_variable == "age_reddit") {

    age_reddit_weights <- weights::wpct(c("yes_1829", "no_1829", "yes_3049", "no_3049", "yes_5064", "no_5064", "yes_65", "no_65"),
                                        c(.09, .12, .10, .23, .03, .22, .01, .20))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c(0, 1), collapse = ', ')}"))
    }

    return(age_reddit_weights)

  }

  else if(target_variable == "age_pew") {

    age_pew_weights <- weights::wpct(c("18-29", "30-49", "50-64", "65+"),
                                     c(.21, .33, .25, .21))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c(0, 1), collapse = ', ')}"))
    }

    return(age_pew_weights)

  }

  else if(target_variable == "socplat_reddit") {

    socplat_reddit_weights <- weights::wpct(c(0, 1),
                                            c(.78, .22))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c(0, 1), collapse = ', ')}"))
    }

    return(socplat_reddit_weights)

  }

  else if(target_variable == "socplat_youtube") {

    socplat_youtube_weights <- weights::wpct(c(0, 1),
                                             c(.17, .83))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c(0, 1), collapse = ', ')}"))
    }

    return(socplat_youtube_weights)

  }

  else if(target_variable == "socplat_reddit_younger") {

    socplat_reddit_younger_weights <- weights::wpct(c(0, 1),
                                                    c(.64, .36))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c(0, 1), collapse = ', ')}"))
    }

    return(socplat_reddit_younger_weights)

  }

  else if(target_variable == "socplat_youtube_younger") {

    socplat_youtube_younger_weights <- weights::wpct(c(0, 1),
                                                     c(.924, .076))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c(0, 1), collapse = ', ')}"))
    }

    return(socplat_youtube_younger_weights)

  }

  else if(target_variable == "socplat_reddit_older") {

    socplat_reddit_older_weights <- weights::wpct(c(0, 1),
                                                  c(.927, .073))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c(0, 1), collapse = ', ')}"))
    }

    return(socplat_reddit_older_weights)

  }

  else if(target_variable == "socplat_youtube_older") {

    socplat_youtube_older_weights <- weights::wpct(c(0, 1),
                                                   c(.276, .724))

    if(show_levels == TRUE) {
      print(glue::glue("Levels for {target_variable}: {paste(c(0, 1), collapse = ', ')}"))
    }

    return(socplat_youtube_older_weights)

  }

}
