// Developer-only integration test. Uses a running local app and synthetic fixtures.
// NODE_PATH must expose playwright; no Node dependency is required by facilitators.
const { chromium } = require("playwright");
const fs = require("node:fs");
const path = require("node:path");
const assert = require("node:assert/strict");

(async () => {
  const qa = process.env.REALISE_QA_DIR;
  if (!qa) throw new Error("Set REALISE_QA_DIR to the synthetic QA fixture directory.");
  const browser = await chromium.launch({ executablePath: process.env.REALISE_CHROME || undefined,
    headless: true, args: ["--no-sandbox", "--disable-dev-shm-usage"] });
  const context = await browser.newContext({ viewport: { width: 1440, height: 1000 }, acceptDownloads: true });
  const errors = [];
  const url = process.env.REALISE_TEST_URL || "http://127.0.0.1:8765";
  const logs = [];
  function record(text) { logs.push(text); console.log(text); }
  async function open() {
    const p = await context.newPage();
    p.on("pageerror", error => errors.push(error.message));
    p.on("dialog", dialog => dialog.accept());
    await p.goto(url);
    await p.locator("#identity_summary code").waitFor();
    return p;
  }
  async function nav(p, tab) { await p.locator(`a[data-value="${tab}"]`).click(); }
  async function resumed(p) {
    await p.waitForFunction(() => !document.querySelector("#recovery_status")?.textContent.includes("Restoring"));
    assert(!await p.locator(".shiny-output-error").count(), "No Shiny output errors");
  }
  async function savePath(p, old = "") {
    await p.waitForFunction(previous => {
      const text = document.querySelector("#last_saved_path")?.textContent || "";
      return text.includes("Last Box save:") && text !== previous;
    }, old);
    const text = await p.locator("#last_saved_path").innerText();
    return { text, directory: text.replace(/^Last Box save:\s*/, "").trim() };
  }
  async function load(p, filename) {
    await nav(p, "start");
    await p.locator("#resume_json").setInputFiles(filename);
    await p.waitForFunction(() => document.querySelector("#resume_json_progress")?.textContent.includes("Upload complete"));
    await p.locator("#resume_uploaded").click();
    await p.locator("#confirm_resume").click();
    await p.waitForFunction(() => document.querySelector("#session_code")?.value === "EXP-TEST-001");
    await resumed(p);
  }
  try {
    const p = await open();
    await p.locator("#facilitator_initials").fill("FAC-QA");
    await p.locator("#save_settings").click();
    await p.getByText("Computer settings saved.", { exact: false }).waitFor();
    await load(p, path.join(qa, "fixture.json"));
    const uuid = await p.locator("#identity_summary code").innerText();
    assert.equal(await p.locator("#p1_assessment_point_value").inputValue(), "24");
    assert.equal(await p.locator('#product_components_1 input[value="L"]').isChecked(), true);
    record("JSON restoration, custom component and numeric fields verified.");

    await nav(p, "conditions");
    const threshold = "<20 copies/mL or assay-specific LoD — expert wording";
    await p.locator("#p1_remission_threshold").fill(threshold);
    await nav(p, "effectiveness");
    await p.locator("#effectiveness_definition_1").getByText(threshold, { exact: true }).waitFor();
    await p.screenshot({ path: path.join(qa, "effectiveness.png"), fullPage: false });
    await p.locator("#p1_prob_remission_p50").fill("5");
    await nav(p, "review");
    await p.locator("#save_checkpoint").click();
    const draft = await savePath(p);
    const draftData = JSON.parse(fs.readFileSync(path.join(draft.directory, "session.json")));
    assert.equal(draftData.metadata.record_status, "draft");
    assert.equal(draftData.metadata.session_uuid, uuid);
    assert(fs.existsSync(path.join(draft.directory, "COMPLETE.json")));
    await p.locator("#final_acknowledged").check();
    await p.locator("#finalization_note").fill("QA mock: remaining questions intentionally unanswered.");
    await p.locator("#finalize_interview").click();
    await p.getByText("Resolve validation errors or save a draft.", { exact: false }).waitFor();
    record("Draft save and invalid-percentile finalization block verified.");

    await nav(p, "effectiveness");
    await p.locator("#p1_prob_remission_p50").fill("50");
    await nav(p, "review");
    await p.locator("#finalize_interview").click();
    const final = await savePath(p, draft.text);
    await p.waitForFunction(() => document.querySelector("#recovery_status").textContent.includes("FINAL"));
    assert.equal(await p.locator("#session_code").isDisabled(), true);
    const finalData = JSON.parse(fs.readFileSync(path.join(final.directory, "session.json")));
    assert.equal(finalData.metadata.save_revision, 2);
    assert.equal(finalData.metadata.parent_save_id, draftData.metadata.save_id);
    assert.equal(finalData.products[0].deep_dive.outcome_definition.remission_hiv_rna_threshold_text, threshold);
    for (const filename of fs.readdirSync(final.directory).filter(f => f.endsWith(".csv"))) {
      const header = fs.readFileSync(path.join(final.directory, filename), "utf8").split("\n")[0];
      assert(header.includes('"session_uuid"') && header.includes('"session_code"') && header.includes('"facilitator_id"'));
    }
    await p.screenshot({ path: path.join(qa, "final-review.png"), fullPage: false });
    record("Final lock, immutable revision linkage and all CSV identifiers verified.");

    const second = await open();
    const secondUuid = await second.locator("#identity_summary code").innerText();
    assert.notEqual(uuid, secondUuid);
    await second.locator("#session_code").fill("QA-SECOND");
    await second.locator("#facilitator_initials").fill("FAC-02");
    await nav(second, "review");
    await second.locator("#save_checkpoint").click();
    const secondSave = await savePath(second);
    assert.notEqual(path.dirname(final.directory), path.dirname(secondSave.directory));
    assert.equal(await p.locator("#session_code").inputValue(), "EXP-TEST-001");
    record("Two simultaneous browser sessions have isolated UUIDs, fields and save folders.");

    await p.close({ runBeforeUnload: false });
    const recovered = await open();
    await recovered.locator("#refresh_recovery").click();
    const choices = await recovered.locator("#recovery_file option").evaluateAll(nodes => nodes.map(n => n.value));
    const snapshot = choices.find(value => value.includes(uuid));
    assert(snapshot, "A recovery snapshot exists after browser closure.");
    await recovered.locator("#recovery_file").selectOption(snapshot, { force: true });
    await recovered.locator("#resume_local").click();
    await recovered.locator("#confirm_resume").click();
    await recovered.waitForFunction(() => document.querySelector("#session_code").value === "EXP-TEST-001");
    await resumed(recovered);
    assert.equal(await recovered.locator("#p1_remission_threshold").inputValue(), threshold);
    assert.equal(await recovered.locator("#identity_summary code").innerText(), uuid);
    await recovered.locator("#revision_reason").fill("QA recovery and correction check");
    await nav(recovered, "review");
    await recovered.locator("#save_checkpoint").click();
    const corrected = await savePath(recovered);
    const correctedData = JSON.parse(fs.readFileSync(path.join(corrected.directory, "session.json")));
    assert.equal(correctedData.metadata.save_revision, 3);
    assert.equal(correctedData.metadata.parent_save_id, finalData.metadata.save_id);
    assert.equal(JSON.parse(fs.readFileSync(path.join(final.directory, "session.json"))).metadata.record_status, "final");
    record("Browser-close recovery and correction provenance verified; previous final preserved.");

    const legacy = await open();
    await load(legacy, path.join(qa, "legacy-v0.3.json"));
    assert.equal(await legacy.locator("#p1_remission_threshold").inputValue(), "<50 copies/mL or below the assay limit of detection");
    record("Original v0.3 JSON restored through the browser.");
    assert.deepEqual(errors, []);
    fs.writeFileSync(path.join(qa, "browser-results.json"), JSON.stringify({ passed: true, checks: logs }, null, 2));
  } catch (error) {
    for (const p of context.pages()) {
      console.error("PAGE", (await p.locator("body").innerText().catch(() => "")).slice(-8000));
    }
    throw error;
  } finally { await browser.close(); }
})().catch(error => { console.error(error); process.exitCode = 1; });
