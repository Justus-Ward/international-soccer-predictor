library(tibble)
library(ggplot2)
library(ggrepel)
library(dplyr)

### STEP 1: Find Prior 

qatar_text <- "ranking,country
1,Argentina
2,France
3,Croatia
4,Morocco
5,Netherlands
6,England
7,Brazil
8,Portugal
9,Japan
10,Senegal
11,Australia
12,Switzerland
13,Spain
14,USA
15,Poland
16,South Korea
17,Germany
18,Ecuador
19,Cameroon
20,Uruguay
21,Tunisia
22,Mexico
23,Belgium
24,Ghana
25,Saudi Arabia
26,Iran
27,Costa Rica
28,Denmark
29,Serbia
30,Wales
31,Canada
32,Qatar"

qatar_data <-read.csv(text=qatar_text)

elo_data <- read.csv("eloratings.csv")

elo_qatar_text <- "country,rating
Brazil,2149
France,2114
Argentina,2101
Belgium,2074
Spain,2036
England,2031
Italy,2030
Portugal,1972
Germany,1962
Denmark,1937
Switzerland,1933
Netherlands,1929
Colombia,1904
Croatia,1858
USA,1858
Ecuador,1849
Uruguay,1847
Serbia,1846
Mexico,1839
Iran,1837
Wales,1835
Poland,1769
Morocco,1764
Japan,1760
Australia,1735
South Korea,1788
Canada,1784
Saudi Arabia,1629
Costa Rica,1617
Cameroon,1607
Ghana,1600
Tunisia,1638
Qatar,1663
Senegal,1702"

elo_qatar <- read.csv(text=elo_qatar_text)

fifa_qatar_text <- "country,points
Brazil,1841.30
Belgium,1816.71
Argentina,1773.88
France,1759.78
England,1728.47
Netherlands,1694.51
Portugal,1676.56
Denmark,1666.57
Germany,1650.21
Croatia,1645.64
Mexico,1644.89
Uruguay,1638.71
Switzerland,1635.92
USA,1627.48
Senegal,1584.38
Wales,1569.82
Serbia,1563.62
Morocco,1563.50
Japan,1559.54
Poland,1548.59
South Korea,1530.30
Tunisia,1507.54
Costa Rica,1503.59
Australia,1488.72
Canada,1475.00
Cameroon,1471.44
Ecuador,1464.39
Qatar,1439.89
Saudi Arabia,1437.78
Ghana,1393.00
Iran,1564.61
Spain,1715.22"

value_qatar_text <- "country,value
England,1260
Brazil,1140
France,1080
Portugal,937
Spain,902
Germany,885.5
Argentina,633.2
Netherlands,587.25
Belgium,563.2
Uruguay,449.7
Croatia,377
Serbia,359.5
Denmark,353
Senegal,288
Switzerland,281
USA,277.4
Poland,255.6
Morocco,251.1
Ghana,216.9
Canada,187.3
Mexico,176.1
South Korea,164.48
Wales,160.15
Cameroon,155
Japan,154
Ecuador,146.5
Tunisia,62.4
Iran,59.53
Australia,38.34
Saudi Arabia,25.2
Qatar,14.9"

value_qatar <-read.csv(text=value_qatar_text)

fifa_qatar <- read.csv(text=fifa_qatar_text)

qatar <- merge(elo_qatar, qatar_data, by="country")
qatar_two <-merge(qatar, fifa_qatar, by="country")
qatar_three <-merge(qatar_two, value_qatar, by="country")

qatar_elo_lm <- lm(ranking ~ rating, data=qatar_two)

ggplot(data=qatar_two, aes(x=rating, y=ranking)) +
  geom_point() +
  geom_smooth(method="lm")
glance(qatar_elo_lm)

qatar_fifa_lm <-lm(ranking ~ points, data=qatar_two)

ggplot(data=qatar_two, aes(x=points, y=ranking)) +
  geom_point() +
  geom_smooth(method="lm")
glance(qatar_fifa_lm)

qatar_two <- qatar_two |>
  mutate(round = case_when(
    ranking < 2 ~ 5,
    ranking < 3 ~ 4,
    ranking < 5 ~ 3, 
    ranking < 9 ~ 2,
    ranking < 17 ~ 1,
    TRUE ~ 0
  ))

qatar_elo_round_lm <- lm(round ~ rating, data=qatar_two)

ggplot(data=qatar_two, aes(x=rating, y=round)) +
  geom_point() +
  geom_smooth(method="lm")
glance(qatar_elo_round_lm)


qatar_fifa_round_lm <- lm(round ~ points, data=qatar_two)

ggplot(data=qatar_two, aes(x=points, y=round)) +
  geom_point() +
  geom_smooth(method="lm")
glance(qatar_fifa_round_lm)

qatar_value_lm <- lm(ranking ~ value, data=qatar_three)

ggplot(data=qatar_three, aes(x=value, y=ranking, label=country)) +
  geom_point() +
  geom_smooth(method="lm") +
  geom_text_repel()
glance(qatar_value_lm)

qatar_value_round_lm <- lm(round ~ value, data=qatar_three)

ggplot(data=qatar_three, aes(x=value, y=round, label=country)) +
  geom_point() +
  geom_smooth(method="lm") +
  geom_text_repel()
glance(qatar_value_round_lm)
# adj r sq=.232, AIC=101


mean(c(AIC(qatar_value_round_lm), AIC(qatar_fifa_round_lm), AIC(qatar_elo_round_lm)))
mean(c(AIC(qatar_value_lm), AIC(qatar_fifa_lm), AIC(qatar_elo_lm)))

mean(c(glance(qatar_value_round_lm)$adj.r.squared, glance(qatar_fifa_round_lm)$adj.r.squared, glance(qatar_elo_round_lm)$adj.r.squared))
mean(c(glance(qatar_value_lm)$adj.r.squared, glance(qatar_fifa_lm)$adj.r.squared, glance(qatar_elo_lm)$adj.r.squared))

prior_model <- lm(round ~ value + points + rating, data=qatar_three)
glance(prior_model)
prior_model

m1 <- lm(round ~ value + points + rating, data=qatar_three)
m2 <- lm(round ~ value + points, data=qatar_three)
m3 <- lm(round ~ value + rating, data=qatar_three)
m4 <- lm(round ~ points + rating, data=qatar_three)
m5 <- lm(round ~ value, data=qatar_three)
m6 <- lm(round ~ points, data=qatar_three)
m7 <- lm(round ~ rating, data=qatar_three)
m8 <- lm(ranking ~ value + points + rating, data=qatar_three)
m9 <- lm(ranking ~ value + points, data=qatar_three)
m10 <- lm(ranking ~ value + rating, data=qatar_three)
m11 <- lm(ranking ~ points + rating, data=qatar_three)
m12 <- lm(ranking ~ value, data=qatar_three)
m13 <- lm(ranking ~ points, data=qatar_three)
m14 <- lm(ranking ~ rating, data=qatar_three)

prior_model <- m6
ggplot(data=prior_model, aes(x=points, y=round)) +
  geom_point() +
  geom_smooth(method="lm", se=FALSE)

results <- read.csv("results.csv") 

new_results <- results %>%
  filter(date >= as.Date("2022-01-01"))

current_rankings_txt <- "team,points
Argentina,1901.93
Spain,1912.34
France,1894.40
England,1829.82
Portugal,1766.74
Brazil,1772.01
Morocco,1769.98
Netherlands,1764.40
Belgium,1778.36
Germany,1760.46
Croatia,1711.48
Italy,1704.73
Colombia,1727.42
Mexico,1721.78
Senegal,1638.36
Uruguay,1649.96
United States,1690.33
Japan,1681.26
Switzerland,1654.94
Iran,1611.18
Denmark,1619.47
Turkey,1550.13
Ecuador,1558.35
Austria,1599.99
South Korea,1591.75
Nigeria,1585.02
Australia,1584.55
Algeria,1575.64
Egypt,1583.37
Canada,1571.34
Norway,1606.48
Ukraine,1549.29
Ivory Coast,1551.17
Panama,1489.05
Russia,1529.60
Poland,1526.18
Wales,1516.95
Sweden,1517.99
Hungary,1506.39
Czech Republic,1481.49
Paraguay,1517.39
Scotland,1504.41
Serbia,1502.13
Cameroon,1481.24
Tunisia,1437.69
DR Congo,1472.37
Slovakia,1473.66
Greece,1473.19
Venezuela,1469.18
Uzbekistan,1432.84
Chile,1458.20
Peru,1457.69
Costa Rica,1456.03
Romania,1455.89
Mali,1455.59
Qatar,1438.82
Iraq,1419.24
Republic of Ireland,1441.10
Slovenia,1441.09
South Africa,1418.21
Saudi Arabia,1426.71
Burkina Faso,1406.99
Jordan,1355.89
Bosnia and Herzegovina,1381.18
Honduras,1378.97
Albania,1376.03
Cape Verde,1401.77
United Arab Emirates,1370.47
North Macedonia,1369.16
Northern Ireland,1365.30
Jamaica,1357.84
Georgia,1355.26
Ghana,1398.57
Iceland,1342.77
Finland,1341.92
Israel,1333.90
Bolivia,1326.00
Kosovo,1319.12
Oman,1306.90
Montenegro,1301.98
Guinea,1295.60
Curaçao,1299.41
Haiti,1271.00
Syria,1283.05
New Zealand,1277.34
Gabon,1272.51
Bulgaria,1271.68
Angola,1265.58
Uganda,1264.09
Zambia,1255.82
China,1254.81
Bahrain,1254.41
Benin,1252.17
Thailand,1250.80
Palestine,1243.71
Belarus,1242.88
Guatemala,1238.74
Luxembourg,1232.82
Vietnam,1225.68
El Salvador,1225.34
Tajikistan,1224.19
Trinidad and Tobago,1219.59
Mozambique,1218.62
Madagascar,1202.69
Equatorial Guinea,1195.20
Kyrgyzstan,1192.16
Armenia,1189.63
Comoros,1187.91
Kenya,1185.08
Libya,1182.08
Kazakhstan,1180.78
Tanzania,1180.27
Mauritania,1176.68
Niger,1175.33
Lebanon,1172.22
Gambia,1159.64
Sudan,1157.22
Indonesia,1157.14
Togo,1152.76
North Korea,1151.05
Namibia,1148.84
Sierra Leone,1147.56
Faroe Islands,1136.59
Cyprus,1133.25
Suriname,1132.43
Azerbaijan,1132.00
Estonia,1130.64
Rwanda,1126.62
Malawi,1122.05
Zimbabwe,1119.78
Nicaragua,1114.63
Guinea-Bissau,1108.38
Kuwait,1106.47
Congo,1105.96
Philippines,1100.95
Malaysia,1086.22
Latvia,1085.66
India,1084.93
Central African Republic,1080.82
Liberia,1080.44
Turkmenistan,1078.65
Burundi,1078.01
Ethiopia,1077.52
Dominican Republic,1076.50
Yemen,1065.24
Lesotho,1064.29
Botswana,1063.63
Singapore,1057.95
Lithuania,1056.85
Guyana,1049.32
New Caledonia,1036.95
St Kitts and Nevis,1036.33
Solomon Islands,1031.89
Puerto Rico,1024.30
Fiji,1024.17
Hong Kong China,1024.16
Tahiti,1019.04
Myanmar,1010.91
Moldova,1008.24
Vanuatu,1002.53
Malta,992.79
Antigua and Barbuda,986.58
Grenada,981.82
Cuba,981.42
Eswatini,979.01
St Lucia,976.71
Bermuda,975.05
Papua New Guinea,974.90
Afghanistan,971.20
South Sudan,970.94
St Vincent and the Grenadines,968.27
Andorra,946.43
Maldives,943.92
Chinese Taipei,923.78
Cambodia,922.32
Montserrat,916.75
Nepal,914.54
Mauritius,911.49
Barbados,909.89
Belize,907.00
Bangladesh,902.93
Dominica,897.69
Chad,896.85
Eritrea,887.06
Laos,885.03
Cook Islands,877.53
Sri Lanka,876.86
Samoa,876.41
Aruba,875.61
Mongolia,874.47
American Samoa,871.61
Bhutan,870.81
Macau,858.03
Brunei Darussalam,857.73
São Tomé and Príncipe,855.44
Djibouti,853.58
Cayman Islands,850.06
Somalia,839.17
Pakistan,837.15
Tonga,835.64
Timor-Leste,831.00
Gibraltar,820.26
Guam,819.54
Seychelles,804.16
Turks and Caicos Islands,803.98
Liechtenstein,797.70
Bahamas,786.82
US Virgin Islands,779.76
British Virgin Islands,777.41
Anguilla,760.25
San Marino,721.20"

current_rankings <- read.csv(text=current_rankings_txt)


new_results <- new_results |>
  left_join(current_rankings |> select(team, points), by = c("home_team" = "team")) |>
  rename(home_rating = points) |>
  left_join(current_rankings |> select(team, points), by = c("away_team" = "team")) |>
  rename(away_rating = points)


home_games <- new_results |>
  group_by(team = home_team) |>
  summarise(games_played = n())

away_games <- new_results |>
  group_by(team = away_team) |>
  summarise(games_played = n())

games_played <- bind_rows(home_games, away_games) |>
  group_by(team) |>
  summarise(games_played = sum(games_played))

expected_wins <- bind_rows(
  new_results |>
    filter(home_score > away_score, home_rating > away_rating) |>
    select(team = home_team),
  new_results |>
    filter(away_score > home_score, away_rating > home_rating) |>
    select(team = away_team)
) |>
  group_by(team) |>
  summarise(expected_wins = n())

expected_losses <- bind_rows(
  new_results |>
    filter(home_score < away_score, home_rating < away_rating) |>
    select(team = home_team),
  new_results |>
    filter(away_score < home_score, away_rating < home_rating) |>
    select(team = away_team)
) |>
  group_by(team) |>
  summarise(expected_losses = n())

current_rankings <- current_rankings |>
  left_join(games_played,    by = "team") |>
  left_join(expected_wins,   by = "team") |>
  left_join(expected_losses, by = "team") |>
  mutate(
    across(c(games_played, expected_wins, expected_losses), \(x) replace_na(x, 0)),
    steady_pct = (expected_wins + expected_losses) / games_played
  ) |>
  arrange(desc(steady_pct))


team_results <- bind_rows(
  new_results |>
    filter(home_team %in% current_rankings$team) |>
    select(team = home_team, goals = home_score, opp_goals = away_score, opp_rating=away_rating),
  
  new_results |>
    filter(away_team %in% current_rankings$team) |>
    select(team = away_team, goals = away_score, opp_goals = home_score, opp_rating=home_rating)
)

##Example run
arg_results <- 
  team_results |>
  filter (team=="Argentina")

arg_lm <- lm(goals ~ opp_rating, data=arg_results)
arg_opp_lm <-lm(opp_goals ~ opp_rating, data=arg_results)

ggplot(data=arg_results, aes(x=opp_rating, y=goals)) +
  geom_point() +
  geom_smooth(method="lm", se=FALSE)

ggplot(data=arg_results, aes(x=opp_rating, y=opp_goals)) +
  geom_point() +
  geom_smooth(method="lm", se=FALSE)
  

library(purrr)

team_models <- team_results |>
  group_by(team) |>
  nest() |>
  mutate(
    goals_lm    = map(data, \(df) lm(goals ~ opp_rating, data = df)),
    opp_goals_lm = map(data, \(df) lm(opp_goals ~ opp_rating, data = df))
  )
library(broom)

team_coeffs <- team_models |>
  mutate(
    goals_coefs     = map(goals_lm,     \(m) tidy(m)),
    opp_goals_coefs = map(opp_goals_lm, \(m) tidy(m))
  ) |>
  mutate(
    goals_intercept  = map_dbl(goals_coefs,     \(df) df$estimate[df$term == "(Intercept)"]),
    goals_slope      = map_dbl(goals_coefs,     \(df) df$estimate[df$term == "opp_rating"]),
    opp_intercept    = map_dbl(opp_goals_coefs, \(df) df$estimate[df$term == "(Intercept)"]),
    opp_slope        = map_dbl(opp_goals_coefs, \(df) df$estimate[df$term == "opp_rating"])
  ) |>
  select(team, goals_intercept, goals_slope, opp_intercept, opp_slope)

team_coeffs


HOST_NATIONS <- c("USA", "Canada", "Mexico")
HOME_ADVANTAGE <- 1.15

predict_goals <- function(home_team, away_team, team_coeffs, rankings) {
  home <- team_coeffs |> filter(team == home_team)
  away <- team_coeffs |> filter(team == away_team)
  
  home_rating <- rankings$points[rankings$team == home_team]
  away_rating <- rankings$points[rankings$team == away_team]
  
  home_boost <- case_when(
    home_team %in% HOST_NATIONS ~ HOME_ADVANTAGE,        # host at home: boost them
    away_team %in% HOST_NATIONS ~ 1 / HOME_ADVANTAGE,   # host is away: suppress home
    TRUE ~ 1
  )
  away_suppression <- case_when(
    home_team %in% HOST_NATIONS ~ 1 / HOME_ADVANTAGE,   # host at home: suppress away
    away_team %in% HOST_NATIONS ~ HOME_ADVANTAGE,        # host is away: boost them
    TRUE ~ 1
  )
  
  lambda <- (home$goals_intercept + home$goals_slope * away_rating) * home_boost
  mu     <- (away$goals_intercept + away$goals_slope * home_rating) * away_suppression
  
  list(lambda = max(lambda, 0), mu = max(mu, 0))
}
scoreline_probs <- function(lambda, mu, max_goals = 8) {
  scores <- expand.grid(home_goals = 0:max_goals, away_goals = 0:max_goals)
  scores$prob <- dpois(scores$home_goals, lambda) * dpois(scores$away_goals, mu)
  scores
}

match_probs <- function(home_team, away_team, team_coeffs, rankings) {
  goals  <- predict_goals(home_team, away_team, team_coeffs, rankings)
  scores <- scoreline_probs(goals$lambda, goals$mu)
  
  list(
    home_win = sum(scores$prob[scores$home_goals >  scores$away_goals]),
    draw     = sum(scores$prob[scores$home_goals == scores$away_goals]),
    away_win = sum(scores$prob[scores$home_goals <  scores$away_goals]),
    lambda   = goals$lambda,
    mu       = goals$mu
  )
}

upcoming <- data.frame(
  home_team = c("Mexico"),
  away_team = c("South Africa")
)

predictions <- upcoming |>
  mutate(
    probs    = pmap(list(home_team, away_team), \(h, a) match_probs(h, a, team_coeffs, current_rankings)),
    home_win = probs$home_win,
    draw     = probs$draw,
    away_win = probs$away_win,
    lambda   = probs$lambda,
    mu       = probs$mu
  ) |>
  select(-probs)

match_probs("United States", "Turkey", team_coeffs, current_rankings)

goals <- predict_goals("United States", "Turkey", team_coeffs, current_rankings)
scores <- scoreline_probs(goals$lambda, goals$mu)

 matrix_view <- matrix(
         scores$prob,
         nrow = 9, ncol = 9,
         dimnames = list(
               paste("Home", 0:8),
               paste("Away", 0:8)
           )
     )
 
   round(matrix_view, 3)
   
#predictor equation
predict_goals("Croatia", "Ghana", team_coeffs, current_rankings)


