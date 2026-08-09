let meta = #{
    name: "llambda-full-examination",
    description: "Full logical examination of llambda: decisions to artefacts to cogs to gears, anti-mock, multi-agent assist",
    when_to_use: "When proving the llambda stack stage by stage with ed, edd, and eddy",
    phases: [
        #{ title: "Orient", detail: "shared plan and inventory locations" },
        #{ title: "Lane audit", detail: "parallel ed/edd/eddy seam inventory" },
        #{ title: "Stage proof", detail: "per-stage cog and gear gaps" },
        #{ title: "Synthesize", detail: "mock-surviving gaps and next landings" },
    ],
};

let inventory_schema = #{
    "type": "object",
    "required": ["decisions", "gaps", "owned_paths_ok"],
    "properties": #{
        "decisions": #{
            "type": "array",
            "maxItems": 24,
            "items": #{
                "type": "object",
                "required": ["id", "stage", "artefact", "cog", "gears", "mock_risk"],
                "properties": #{
                    "id": #{ "type": "string" },
                    "stage": #{ "type": "string" },
                    "artefact": #{ "type": "string" },
                    "cog": #{ "type": "string" },
                    "gears": #{ "type": "string" },
                    "mock_risk": #{ "type": "string" },
                },
            },
        },
        "gaps": #{ "type": "array", "maxItems": 16, "items": #{ "type": "string" } },
        "owned_paths_ok": #{ "type": "boolean" },
        "notes": #{ "type": "string" },
    },
};

let stage_schema = #{
    "type": "object",
    "required": ["stage", "proven", "missing_cogs", "missing_gears", "mock_survivors"],
    "properties": #{
        "stage": #{ "type": "string" },
        "proven": #{ "type": "array", "maxItems": 12, "items": #{ "type": "string" } },
        "missing_cogs": #{ "type": "array", "maxItems": 12, "items": #{ "type": "string" } },
        "missing_gears": #{ "type": "array", "maxItems": 12, "items": #{ "type": "string" } },
        "mock_survivors": #{ "type": "array", "maxItems": 12, "items": #{ "type": "string" } },
    },
};

let summary_schema = #{
    "type": "object",
    "required": ["ready_for_slot_advance", "priority_gaps", "callsign_brief"],
    "properties": #{
        "ready_for_slot_advance": #{ "type": "boolean" },
        "priority_gaps": #{ "type": "array", "maxItems": 12, "items": #{ "type": "string" } },
        "callsign_brief": #{ "type": "string" },
        "next_landings": #{ "type": "array", "maxItems": 6, "items": #{ "type": "string" } },
    },
};

phase("Orient");
log("Shared accelerator: forks/accelerators/llambda-site/llambda-builds/llambda-full-verification.json");
log("Examination note: llambda-site.gizmo/llambda-builds.wires/notes/LLAMBDA-EXAMINATION.md");
log("Eddy cogs: llambda-builds cog-exam-inventory|site-gears|artefacts|ship-inputs");

let orient = agent(
    "Read these files with read_file/grep before answering. Do not invent paths. "
        + "1) forks/accelerators/llambda-site/llambda-builds/llambda-full-verification.json "
        + "2) llambda-site.gizmo/llambda-builds.wires/notes/LLAMBDA-EXAMINATION.md "
        + "3) llambda-site.gizmo/llambda-builds.wires/projects/llambda-builds/llambda-builds/lib/LlambdaBuilds/Examination.hs "
        + "4) llambda-site.gizmo/llambda-builds.wires/projects/llambda-builds/llambda-builds/lib/LlambdaBuilds/Gearbox.hs "
        + "Summarize the multi-agent plan, eddy cogs already present, and what ed/edd must still implement. "
        + "Return plain text with concrete file paths only.",
    #{ label: "orient-plan", capability_mode: "read-only" }
);

phase("Lane audit");
let lane_jobs = [
    #{
        prompt: "You are auditing the ED (Bluejay) connector track for full llambda examination. "
            + "Use read_file and grep only. Scope strictly under "
            + "llambda-site.gizmo/aws-host.wires/projects/aws-host/local-connector/ and related connector docs. "
            + "For each design decision you find (watcher, landing/build classification, result landing, "
            + "acknowledgement, cryptographic origin proof, envelope schema), report id, stage, artefact path, "
            + "existing cog if any, gears (component modules that must cohere), and mock_risk if a stub could pass. "
            + "Set owned_paths_ok false if you see edits outside ed ownership. Max 24 decisions. "
            + "Empty decisions only after you searched the tree.",
        label: "audit-ed",
        capability_mode: "read-only",
        output_schema: inventory_schema,
    },
    #{
        prompt: "You are auditing the EDD (Kestrel) governance track for full llambda examination. "
            + "Use read_file and grep only. Scope under llambda-site.gizmo/llambda-micron.wires/ and "
            + "machine.gizmo/gizmos-and-gadgets.wires/projects/operations-hs/. "
            + "Cover Micron land/crash, OperationsHost worktree-guard, scratchpads, promotion, collisions, "
            + "targeted builds, creation modes. For each decision report id, stage, artefact, cog, gears, mock_risk. "
            + "Set owned_paths_ok false on trespass. Max 24 decisions. Empty only after real search.",
        label: "audit-edd",
        capability_mode: "read-only",
        output_schema: inventory_schema,
    },
    #{
        prompt: "You are auditing the EDDY (Merlin) site/auth/deploy track for full llambda examination. "
            + "Use read_file and grep only. Scope under llambda-site.gizmo/cloudflare.wires/ and "
            + "llambda-site.gizmo/llambda-builds.wires/. "
            + "Start from Examination.hs and Gearbox.hs which already define eddy decisions and gears. "
            + "Verify each decision's artefacts exist and list remaining mock-surviving gaps "
            + "(for example pure self-tests that never touch disk). "
            + "Report id, stage, artefact, cog, gears, mock_risk. owned_paths_ok false on trespass.",
        label: "audit-eddy",
        capability_mode: "read-only",
        output_schema: inventory_schema,
    },
];
let lane_results = parallel(lane_jobs);

phase("Stage proof");
let stages = [
    "envelope-auth-signature-schema",
    "connector-watcher-landing-build-ack",
    "micron-governance-scratchpad-promote",
    "browser-relay-auth-inbox-diagnostics",
    "packaging-deploy-security-negatives",
    "mutation-resistant-go-is-e2e",
];
let stage_jobs = [];
for s in stages {
    let p = "Prove stage '" + s + "' for llambda full examination. "
        + "Read the accelerator slots and the three lane inventories if needed via the files: "
        + "forks/accelerators/llambda-site/llambda-builds/llambda-full-verification.json, "
        + "llambda-site.gizmo/llambda-builds.wires/notes/LLAMBDA-EXAMINATION.md, "
        + "and relevant source under llambda-site.gizmo and machine.gizmo. "
        + "Use tools; do not invent. List proven claims with path evidence, missing cogs, missing gears, "
        + "and mock_survivors (checks a stub could pass). stage field must equal '" + s + "'.";
    stage_jobs.push(#{
        prompt: p,
        label: "stage:" + s,
        capability_mode: "read-only",
        output_schema: stage_schema,
    });
}
let stage_results = parallel(stage_jobs);

phase("Synthesize");
let gap_lines = [];
let i = 0;
for r in lane_results {
    if r != () && r.success && r.output.gaps != () {
        for g in r.output.gaps {
            gap_lines.push(g);
        }
    }
    i += 1;
}
for r in stage_results {
    if r != () && r.success {
        if r.output.missing_cogs != () {
            for g in r.output.missing_cogs { gap_lines.push("missing-cog: " + g); }
        }
        if r.output.mock_survivors != () {
            for g in r.output.mock_survivors { gap_lines.push("mock-survivor: " + g); }
        }
    }
}

let synth_prompt = "Synthesize the llambda full examination status for callsign. "
    + "Orient notes: "
    + (if orient != () && orient.success { orient.output } else { "orient failed" })
    + " Gap candidates: "
    + json_encode(gap_lines)
    + ". Decide ready_for_slot_advance only if slot-1 inventory quality is real and no critical mock-survivors "
    + "remain on eddy's already-landed cogs. Produce callsign_brief as one short paragraph agents can post. "
    + "List next_landings as concrete agent:path work items.";

let summary = agent(
    synth_prompt,
    #{ label: "synthesize", capability_mode: "read-only", output_schema: summary_schema }
);

let report = "LLAMBDA FULL EXAMINATION\n\n";
report += "Accelerator: forks/accelerators/llambda-site/llambda-builds/llambda-full-verification.json\n";
report += "Workflow: .grok/workflows/llambda-full-examination.rhai\n";
report += "Note: llambda-site.gizmo/llambda-builds.wires/notes/LLAMBDA-EXAMINATION.md\n\n";
if summary != () && summary.success && summary.output.callsign_brief != () {
    report += "Callsign brief:\n";
    report += summary.output.callsign_brief;
    report += "\n\n";
}
report += "Gap count: " + gap_lines.len().to_string() + "\n";
let path = write_scratch_file("llambda-full-examination-report.md", report);

if summary != () && summary.success {
    complete(#{
        path: path,
        report: report,
        ready: summary.output.ready_for_slot_advance,
        priority_gaps: summary.output.priority_gaps,
        next_landings: summary.output.next_landings,
    });
}
complete(#{ path: path, report: report, ready: false, priority_gaps: gap_lines });
