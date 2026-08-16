mkdir -p data/players
seq 1 9999 | while read player_id; do
  wget -O "data/players/$player_id.json" "https://fantasy.premierleague.com/api/element-summary/$player_id/" \
    || { rm "data/players/$player_id.json"; break; }
  sleep 1s
done
