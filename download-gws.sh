set -o pipefail

LAST_GW=17
SEASON=2026

mkdir -p "./data/gws/$SEASON"

for gw in $(seq 1 "$LAST_GW"); do
  p="./data/gws/$SEASON/$gw.json"
  [[ -s "$p" ]] && continue

  curl -fsSL "https://fantasy.premierleague.com/api/event/$gw/live/" \
    | jq \
    > "$p"
  sleep 1
done
