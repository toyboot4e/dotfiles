#!/bin/bash

# Set auth
# $ gh auth refresh -s notifications

# Get gh in PATH
export PATH="/etc/profiles/per-user/$USER/bin:$PATH"
COUNT=$(gh search prs --review-requested=@me --state=open --json url --jq 'length' 2>/dev/null)

# nf-oct-git_pull_request; /bin/bash 3.2 has no \u escapes
ICON="$(printf '\357\220\207')"

BAR_DEFAULT=0xFFABDBDB  # mint
MUTED=0xff606060
ON_PILL=0xffffffff

if [ -z "$COUNT" ]; then
  sketchybar --set "$NAME" icon="$ICON" icon.color=$MUTED \
             label="?" label.color=$MUTED background.drawing=off \
             icon.padding_left=4 label.padding_right=4 \
             --bar color=$BAR_DEFAULT
elif [ "$COUNT" -gt 0 ]; then
  case "$COUNT" in
    1) BAR_COLOR=0xFFDBC0B0; PILL=0xffc0603a ;;
    2) BAR_COLOR=0xFFDBAFAF; PILL=0xffc0503a ;;
    3) BAR_COLOR=0xFFDB9E9E; PILL=0xffb8403a ;;
    4) BAR_COLOR=0xFFDB8D8D; PILL=0xffb0303a ;;
    *) BAR_COLOR=0xFFDB7C7C; PILL=0xffa0203a ;;
  esac
  [ "$COUNT" -eq 1 ] && NOUN=review || NOUN=reviews
  sketchybar --set "$NAME" icon="$ICON" icon.color=$ON_PILL \
             label="$COUNT $NOUN" label.color=$ON_PILL \
             background.color=$PILL background.drawing=on \
             icon.padding_left=8 label.padding_right=8 \
             --bar color=$BAR_COLOR
else
  sketchybar --set "$NAME" icon="$ICON" icon.color=$MUTED \
             label="0" label.color=$MUTED background.drawing=off \
             icon.padding_left=4 label.padding_right=4 \
             --bar color=$BAR_DEFAULT
fi
