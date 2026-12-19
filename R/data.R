#' Plant spacing data - 4 x 3
#'
#' A small dataset for testing PsyR functionality. Data has plant yield
#' as the DV, and comes from a 4 (group) x 3 (spacing) mixed design.
#'
#' @format ## `spacing`
#' A data frame with 48 rows and 4 columns:
#' \describe{
#'   \item{subj}{subject}
#'   \item{group}{between subjects factor - 1:4}
#'   \item{spacing}{within subjects factor - TWENTY, FORTY, or SIXTY}
#'   \item{yield}{number of plants yielded}
#'   ...
#' }
#' @source <https://www.unsw.edu.au/science/our-schools/psychology/our-research/research-tools/psy-statistical-program>
"spacing"
#' Experience of therapist data - 3 x 4
#'
#' The `experience` dataframe contains the results of a between-subjects
#' experiment on N = 132 participants examining the interaction between years
#' of experience held by a therapist (10, 3, or less than 1) and type of therapy
#' (Behavioural, Cognitive, Psychotherapy and Group). A higher score on the
#' dependent variable (therapy outcome) is indicative of improved mental health.
#'
#' @format ## `experience`
#' A data frame with 132 rows and 5 columns:
#' \describe{
#'   \item{Experience}{Years experience of therapist: 10, 3, or <1}
#'   \item{Therapy}{Therapy type: Behavioural, Cognitive, Psychotherapy or Group}
#'   \item{GrpNum}{Group number: 1-12}
#'   \item{Outcome}{Patient wellbeing score: higher indicates greater wellbeing}
#'   \item{SubjID}{Subject ID}
#'   ...
#' }
#' @source Dr. Melanie Gleitzman, UNSW Sydney.
"experience"
#' Priming lexical decision task data - (3 x 3)
#'
#' The `priming` dataframe contains the results of a lexical decision-making
#' task used to investigate automatic activation of stereotypes through priming.
#' N = 15 participants were subliminally primed with a social category label
#' (e.g., "unemployed" or "elderly") before responding to target words. The
#' target words were either stereotypical attributes, atypical attributes, or
#' neutral words, such that there are 3 levels of the independent variable. The
#' dependent variable is reaction time (in tenths of a second), where a faster
#' reaction time is indicative of a greater priming effect.
#'
#' @format ## `priming`
#' A data frame with 45 rows and 3 columns:
#' \describe{
#'   \item{Subject}{Subject ID}
#'   \item{Prime}{Within-subjects condition: Stereotypical, Atypical, or Neutral}
#'   \item{ReactionTime}{Reaction time in tenths of a second, lower = faster RT}
#' }
#' @source Dr. Melanie Gleitzman, UNSW
"priming"
#' depression data - 3 x (3)
#'
#' The `depression` dataframe contains the results of a longitudinal study
#' examining the impact of treatments for depression on N = 15 patients.
#' Patients were randomly assigned to one of 3 treatment conditions
#' (Treatment 1, Treatment 2, or a waitlist Control), and their happiness was
#' measured at 3 occasions (pre-treatment, immediately post-treatment, and at a
#' follow-up). The dependent variable is happiness, with a higher score being
#' indicative of greater happiness.
#'
#' @format ## `depression`
#' A data frame with 45 rows and 5 columns:
#' \describe{
#'   \item{Group}{Treatment Group: Tmt1, Tmt2, Ctrl}
#'   \item{GrpNum}{Numerical version of Group (1, 2 , or 3)}
#'   \item{Time}{Timepoint of happiness measurement - Pre, Post, FU}
#'   \item{Happiness}{Happiness score: higher indicates greater happiness}
#'   \item{Subject}{Subject number}
#'   ...
#' }
#' @source Dr. Melanie Gleitzman, UNSW Sydney.
"depression"
#' kevin_within data - single-factor within-subjects
#'
#' The `kevin_within` dataframe contains data from a fictional single-factor within-subjects experiment
#' which assessed the impact of a new treatment on patient wellbeing.
#' N = 5 participants were recruited, and their wellbeing was measured on
#' 3 occasions: pre-treatment, post-treatment, and at a 6 month follow-up.
#'
#' @format ## `kevin_within`
#' A data frame with 5 rows and 4 columns:
#' \describe{
#'   \item{Subject}{Subject Number: 1-5}
#'   \item{Pre}{Wellbeing score at Pre}
#'   \item{Post}{Wellbeing score at Post}
#'   \item{FU}{Wellbeing score at 6 month follow-up (FU)}
#'   ...
#' }
#' @source Bird, K. D. (2004). \emph{Analysis of Variance via Confidence Intervals}. Sage Publications.
"kevin_within"
#' social_anxiety data - 3 x (4)
#'
#' The `social_anxiety` dataframe contains the results of a 3 x (4) between-subjects
#' by within-subjects factorial experiment that assessed a new treatment for social
#' anxiety. Here, *N* = 90 participants were randomly allocated to one of three
#' levels of the treatment type factor: a minimum contact control condition, a
#' standard treatment, or a new treatment. All participants were then measured
#' on four occasions: immediately before treatment, immediately after treatment,
#' at a 3 month follow-up, and at a 6 month follow-up. The dependent variable is
#' a social anxiety rating, where a lower score is indicative of lower social anxiety.
#'
#' @format ## `social_anxiety`
#' A longform data frame with 360 rows and 4 columns:
#' \describe{
#'   \item{Group}{Treatment Type: 1 = New, 2 = Standard, 3 = MinContact}
#'   \item{Subject}{Subject Number: 1-90}
#'   \item{Session}{Session: Pre, Post, 3 month follow-up (FU1), 6 month follow-up (FU2)}
#'   \item{Score}{Score on Social Anxiety Measure, lower = less social anxiety}
#'   ...
#' }
#' @source Bird, K. D. (2004). \emph{Analysis of Variance via Confidence Intervals}, Chapter 7. Sage Publications.
"social_anxiety"
#' Drive sleepy data - 2 x 2
#'
#' The `drive_sleepy` dataframe contains the results of a between-subjects
#' experiment examining the impact of sleep deprivation and vehicle noise,
#' vibration and harshness (NVH) on driving performance. Sleep deprivation has
#' 2 levels (twelve or zero hours of sleep deprivation), and NVH has 2 levels
#' (high or low NVH). The dependent variable is driving performance, as
#' operationalised by a driving errors score where a higher score is indicative
#' of poorer performance.
#'
#' @format ## `drive_sleepy`
#' A data frame with 100 rows and 5 columns:
#' \describe{
#'   \item{group}{group number: 1-4. 1 = high ~ 12; 2 = low ~ 12; 3 = high ~ 0; 4 = low ~ 0}
#'   \item{performance}{driving performance score: higher indicates poorer performance}
#'   \item{subID}{subject ID number}
#'   \item{sleep_deprivation}{sleep deprivation condition: 12 = 12 hours, 0 = 0 hours}
#'   \item{nvh}{noise, vibration, harshness condition: high vs low}
#'   ...
#' }
#' @source Bird, K. D. (2004). \emph{Analysis of Variance via Confidence Intervals}, Chapter 4. Sage Publications.
"drive_sleepy"
#' Distraction data - (3 x 3)
#'
#' The `distraction` dataframe contains the results of a (3 x 3) within-subjects
#' factorial design. Here, N = 10 participants were asked to respond within a
#' period of time to the presentation of a target stimulus viewed under three
#' levels of auditory distraction (low, medium, high) and three levels of visual
#' distraction (none, dissimilar, similar). The dependent variable is the number
#' of trials upon which participants responded within the required time period
#' to the target stimulus, with a higher score indicating better performance.
#'
#' @format ## `distraction`
#' A data frame of simulated data containing 90 rows and 4 columns
#' \describe{
#'   \item{Subject}{Subject ID}
#'   \item{Auditory}{Level of Auditory distraction; Low, Medium, or High}
#'   \item{Visual}{Level of Visual distraction; None, Dissimilar, or Similar}
#'   \item{Performance}{DV: number of trials where participant successfully
#'         responded to stimulus within required time. Higher indicates better performance}
#'   ...
#' }
#' @source Dr. Melanie Gleitzman
"distraction"
#' Fatigue data - single-factor between-subjects
#'
#' A simulated data set containing the results of a between-subjects experiment
#' examining the impact of driver fatigue on driving errors, where a higher
#' score is indicative of poorer performance. Participants were randomly assigned to one
#' of 4 levels of driver fatigue: Alert, Mild, Moderate, and Extreme.
#'
#' @format ## `fatigue`
#' A data frame with 44 rows and 3 columns:
#' \describe{
#'   \item{Group}{Fatigue IV, where group: 1 = alert, 2 = mild, 3 = moderate, 4 = extreme}
#'   \item{Errors}{DV: Number of driving errors. A higher score indicates more errors}
#'   \item{id}{Subject ID}
#'   ...
#' }
#' @source Dr. Melanie Gleitzman, UNSW
"fatigue"

