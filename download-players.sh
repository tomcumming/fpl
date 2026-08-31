mkdir -p data/players/2026
seq 1 9999 | while read player_id; do
  wget -O "data/players/2026/$player_id.json" "https://fantasy.premierleague.com/api/element-summary/$player_id/" \
    || { rm "data/players/2026/$player_id.json"; break; }
  sleep 1s
done
