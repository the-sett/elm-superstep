#!/usr/bin/env node
/* End-to-end check for Example.Host: drives the built app in headless
 * chromium against a running mock-llm-server.py, once per provider in the
 * wire-format matrix — the same research workflow through the mock, OpenAI,
 * Anthropic, Gemini, Bedrock Converse, Cohere and watsonx wire protocols.
 *
 * Prerequisites (what host.sh starts, plus the build):
 *   (cd examples && ../node_modules/.bin/elm make src/Example/Host.elm --output=../build/host/index.html)
 *   python3 mock-llm-server.py            # port 9000
 *   python3 -m http.server 8080 --directory build/host
 *
 * Usage: node e2e-host.js [screenshot-dir]
 *
 * With EXPECT_RETRIES=1 (run against a FAIL_FIRST=1 mock server), also
 * asserts that every effect failed once and was retried by the engine —
 * for every provider in the matrix.
 */
const puppeteer = require("puppeteer-core");

const APP = "http://localhost:8080";
const SHOTS = process.argv[2] || null;
const EXPECT_RETRIES = process.env.EXPECT_RETRIES === "1";

const PROVIDERS = [
  "mock",
  "openai",
  "anthropic",
  "google_genai",
  "bedrock_converse",
  "cohere",
  "ibm",
];

function fail(msg) {
  console.error("FAIL: " + msg);
  process.exit(1);
}

async function clickButton(page, label) {
  const ok = await page.evaluate((wanted) => {
    const btn = [...document.querySelectorAll("button")].find(
      (b) => b.textContent.trim() === wanted
    );
    if (btn) {
      btn.click();
      return true;
    }
    return false;
  }, label);
  if (!ok) fail(`no button labelled "${label}"`);
}

function bodyIncludes(text) {
  return `document.body.innerText.includes(${JSON.stringify(text)})`;
}

async function runProvider(page, provider) {
  await page.select("select#provider", provider);
  await page.waitForFunction(bodyIncludes(`Currently using: ${provider}:`), {
    timeout: 5000,
  });

  // 1. Kick off the run.
  await clickButton(page, "Start");

  // 2. The workflow must reach the human-in-the-loop interrupt, having
  //    already gone around the revision loop (draft v1 scored 55).
  await page.waitForFunction(bodyIncludes("Approval required"), { timeout: 30000 });
  const atInterrupt = await page.evaluate(() => document.body.innerText);
  if (!atInterrupt.includes("Draft v2"))
    fail(`${provider}: approval panel does not show the revised draft`);
  if (
    !atInterrupt.includes("web: primary source") ||
    !atInterrupt.includes("docs: internal design note")
  )
    fail(`${provider}: findings from the two parallel searches were not both merged`);

  // 3. Approve and wait for publication.
  await clickButton(page, "Approve");
  await page.waitForFunction(bodyIncludes("Status: completed"), { timeout: 30000 });
  const done = await page.evaluate(() => document.body.innerText);
  for (const expected of [
    "Published at: http://localhost:9000/publications/1",
    "Drafts written: 2",
    "Review score: 72",
    "Approved: yes",
    "execution completed",
  ]) {
    if (!done.includes(expected)) fail(`${provider}: final page is missing "${expected}"`);
  }

  const trace = await page.evaluate(() => document.querySelector("pre").innerText);

  // 4. In retry mode, the trace must show classified failures followed by
  //    engine-driven second attempts (":a2" effect ids).
  if (EXPECT_RETRIES) {
    for (const expected of ["simulated LLM outage", "failed", ":a2"]) {
      if (!trace.includes(expected))
        fail(`${provider}: retry-mode trace is missing "${expected}"`);
    }
  }

  if (SHOTS)
    await page.screenshot({ path: `${SHOTS}/host-${provider}.png`, fullPage: true });

  console.log(
    `${provider}: completed and published` +
      (EXPECT_RETRIES ? " (with a retry per effect)" : "")
  );
  return trace;
}

async function main() {
  const browser = await puppeteer.launch({
    executablePath: "/usr/bin/chromium",
    args: ["--no-sandbox", "--disable-dev-shm-usage"],
  });
  try {
    const page = await browser.newPage();
    await page.goto(APP, { waitUntil: "networkidle0" });

    let lastTrace = "";
    for (const provider of PROVIDERS) {
      lastTrace = await runProvider(page, provider);
    }

    console.log("--- trace (last provider) ---\n" + lastTrace);
    console.log(`PASS (${PROVIDERS.length} providers)`);
  } finally {
    await browser.close();
  }
}

main().catch((err) => fail(err.message));
