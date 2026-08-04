#!/usr/bin/env node
/* Node wrapper for the Example.OpenAi Platform.worker: builds the worker,
 * loads .env, polyfills XMLHttpRequest (elm/http needs it under Node), runs
 * one prompt against the OpenAI API and prints the answer.
 *
 * Usage:
 *   cp example.env .env          # then put your real OPENAI_API_KEY in .env
 *   node ask-openai.js "What is a Pregel superstep? One sentence."
 *
 * Environment (via .env or the shell):
 *   OPENAI_API_KEY    required — your OpenAI key
 *   OPENAI_MODEL      optional — defaults to gpt-5-mini
 *   OPENAI_BASE_URL   optional — point at an emulation endpoint instead of
 *                     the real API, e.g. http://localhost:9000/openai/v1
 */
const fs = require("fs");
const path = require("path");
const { execSync } = require("child_process");

// elm/http drives XMLHttpRequest, which Node lacks; xhr2 supplies it.
global.XMLHttpRequest = require("xhr2");

// Load .env (KEY=VALUE lines; shell environment wins; no dependency needed).
const envFile = path.join(__dirname, ".env");
if (fs.existsSync(envFile)) {
  for (const line of fs.readFileSync(envFile, "utf8").split("\n")) {
    const m = line.match(/^\s*([A-Za-z_][A-Za-z0-9_]*)\s*=\s*(.*?)\s*$/);
    if (m && !line.trim().startsWith("#") && !(m[1] in process.env)) {
      process.env[m[1]] = m[2];
    }
  }
}

const apiKey = process.env.OPENAI_API_KEY;
if (!apiKey || apiKey.startsWith("sk-your-")) {
  console.error(
    "OPENAI_API_KEY is not set — copy example.env to .env and put your real key in it."
  );
  process.exit(2);
}

// (Re)build the worker; incremental elm make is fast enough to always run.
const artifact = path.join(__dirname, "build", "openai-worker.js");
try {
  execSync(
    `../node_modules/.bin/elm make src/Example/OpenAi.elm --output=${JSON.stringify(artifact)}`,
    { cwd: path.join(__dirname, "examples"), stdio: ["ignore", "pipe", "pipe"] }
  );
} catch (err) {
  console.error(String(err.stdout || "") + String(err.stderr || ""));
  process.exit(2);
}

// The compiled worker warns about DEV mode on require; keep output clean.
const warn = console.warn;
console.warn = () => {};
const { Elm } = require(artifact);
console.warn = warn;

const app = Elm.Example.OpenAi.init({
  flags: {
    apiKey,
    model: process.env.OPENAI_MODEL || "gpt-5-mini",
    prompt:
      process.argv.slice(2).join(" ") ||
      "In one sentence, what is a Pregel superstep?",
    baseUrl: process.env.OPENAI_BASE_URL || null,
  },
});

app.ports.done.subscribe(({ ok, output }) => {
  (ok ? console.log : console.error)(output);
  process.exit(ok ? 0 : 1);
});
