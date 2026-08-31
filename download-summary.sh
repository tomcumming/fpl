mkdir -p data/player-summary/
curl https://fantasy.premierleague.com/api/bootstrap-static/ \
  | jq \
  > data/player-summary/2026.json

# mkdir -p data/team-summary/
# curl 'https://sdp-prem-prod.premier-league-prod.pulselive.com/api/v2/competitions/8/teams/stats/leaderboard?season=2025&_limit=1000' \
#   | jq \
#   > data/team-summary/2026.json
