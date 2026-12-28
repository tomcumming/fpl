mkdir -p data/player-summary/
curl https://fantasy.premierleague.com/api/bootstrap-static/ \
  | jq \
  > data/player-summary/2026.json

mkdir data/fixtures/
curl https://fantasy.premierleague.com/api/fixtures/ \
  | jq \
  > data/fixtures/2026.json
