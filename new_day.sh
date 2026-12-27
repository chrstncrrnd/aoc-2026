#!/usr/bin/env sh

if [[ "$1" == "--help" || "$1" == "" ]]; then
  echo "Advent of Code 2026 New Day Creator!"
  echo "Creates a new dune exe for the given day."
  echo "Usage: $0 [day_number]"
  exit
fi

day="day$1"

dune init exe "$day" "days/$day"
dune build
