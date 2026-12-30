// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// The Playwright to use: $LOOK_PLAYWRIGHT, a folder that has it in node_modules, or else the
// one node finds from here. It has to have both browsers (`npx playwright install webkit`).

const { createRequire } = require("node:module")
const path = require("node:path")

function load() {
  const folder = process.env.LOOK_PLAYWRIGHT
  const from = folder ? createRequire(path.resolve(folder, "package.json")) : require
  return from("playwright")
}

module.exports = { load }
