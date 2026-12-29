#!/bin/sh
# Usage: ./fee FILE. Prints the fee for each line of FILE, by `Parking class >> main:`.
cd "$(dirname "$0")" && beamtalk run Parking main: "$1"
