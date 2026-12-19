#!/usr/bin/env sh

if [[ "$1" == "--help" || "$1" == "" ]]; then
  echo "Advent of Code 2026 Runner!"
  echo "Usage: $0 [day_number] [input_file]"
  echo "If input_file is not passed, we use inputs/day[day_number].txt"
  exit
fi

day="day$1"

if [ "$2" != "" ]; then
  input="$2"
else
  input="inputs/$day.txt"
fi


if ! [ -f "$input" ]; then
  echo "WARNING running without input"
  dune exec --profile release "days/$day/$day.exe"
else
  dune exec --profile release "days/$day/$day.exe" < "$input"
fi
