% ============================================================================
% CONSTRAINT STORY: software_control_legitimacy__pragmatic_openness_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_software_control_legitimacy__pragmatic_openness_reading, []).

:- use_module(constraint_indexing).
:- use_module(domain_priors).
:- use_module(narrative_ontology).

% --- Constraint Identity Rule (DP-001: ε-Invariance) ---
% Each constraint story must have a single, stable base extractiveness (ε).
% If changing the observable used to evaluate this constraint would change ε,
% you are looking at two distinct constraints. Write separate .pl files for
% each, link them with affects_constraint/2, and document the relationship
% in both files' narrative context sections.
%
% The context tuple is CLOSED at arity 4: (P, T, E, S).
% Do not add measurement_basis, beneficiary/victim, or any other arguments.
% Linter Rule 23 enforces context/4.
%
% See: epsilon_invariance_principle.md

% --- Namespace Hooks (Required for loading) ---
:- multifile
    domain_priors:base_extractiveness/2,
    domain_priors:suppression_score/2,
    domain_priors:theater_ratio/2,
    domain_priors:requires_active_enforcement/1,
    narrative_ontology:has_sunset_clause/1,
    narrative_ontology:interval/3,
    narrative_ontology:measurement/5,
    narrative_ontology:constraint_metric/3,
    narrative_ontology:constraint_beneficiary/2,
    narrative_ontology:constraint_victim/2,
    narrative_ontology:constraint_claim/2,
    narrative_ontology:affects_constraint/2,
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:omega_variable/3,
    narrative_ontology:cs_story_uid/2,
    narrative_ontology:cs_kernel_codification/2,
    narrative_ontology:cs_authority_grounding/2,
    narrative_ontology:cs_interpretation_layer_present/1,
    narrative_ontology:cs_kernel_id/2,
    narrative_ontology:cs_reading_relation/3,
    narrative_ontology:cs_axiom/3,
    narrative_ontology:cs_axiom_status/2,
    narrative_ontology:cs_axiom_grounding/3,
    narrative_ontology:cs_reference_frame/2,
    narrative_ontology:cs_drift_state/3,
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: software_control_legitimacy__pragmatic_openness_reading
 *   human_readable: Software Control as Methodology Choice (Pragmatic Openness Reading)
 *   domain: software_engineering/political_economy_of_technology/intellectual_property
 *
 * SUMMARY:
 *   This constraint is one reading of the software_control_legitimacy kernel.
 *   The pragmatic openness reading holds that control over software is a
 *   development-methodology choice: open development is preferred where peer
 *   review, reuse, and transparent defect finding produce better software,
 *   while proprietary development is a legitimate alternative where exclusive
 *   rights sustain investment, support, and product integration. On this
 *   reading the licensing regime is a coordination framework that settles,
 *   once per project, who may use, modify, and redistribute code and under
 *   what obligations, so that strangers can build on the same codebase and
 *   firms can charge for what they build. The reading accepts coexistence of
 *   the models, which is why it declares no victim class and estimates low
 *   extraction. Sibling readings of the same kernel (freedom imperative,
 *   property rights, commons) are separate constraints with their own
 *   extraction estimates and beneficiary/victim structures; this story is
 *   authored as a clean single reading and does not average across them.
 *
 * KEY AGENTS:
 *   - software_developers: beneficiaries (moderate/constrained) - gain reusable code, review, and paid work, but are bound by dependency licenses and employer assignment terms
 *   - software_users: beneficiaries (organized/constrained) - get working software and competition between models, but bear migration and switching costs
 *   - proprietary_vendors: agenda setters and beneficiaries (institutional/mobile) - set license terms and fund development from the revenue those terms protect, with wide freedom to change strategy
 *   - open_source_maintainers: agenda setters and beneficiaries (moderate/constrained) - set contribution and license rules, gain reuse and reputation, carry unpaid maintenance
 *   - license_steward_organizations: agenda setters (organized/constrained) - define what counts as open source and hold the vocabulary courts and projects use
 *   - locked_device_owners: excluded (powerless/constrained) - cannot exercise control over software on their devices regardless of the license
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(software_control_legitimacy__pragmatic_openness_reading, 0.2).
domain_priors:suppression_score(software_control_legitimacy__pragmatic_openness_reading, 0.18).
domain_priors:theater_ratio(software_control_legitimacy__pragmatic_openness_reading, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(software_control_legitimacy__pragmatic_openness_reading, extractiveness, 0.2).
narrative_ontology:constraint_metric(software_control_legitimacy__pragmatic_openness_reading, suppression_requirement, 0.18).
narrative_ontology:constraint_metric(software_control_legitimacy__pragmatic_openness_reading, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(software_control_legitimacy__pragmatic_openness_reading, accessibility_collapse, 0.28).
narrative_ontology:constraint_metric(software_control_legitimacy__pragmatic_openness_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(software_control_legitimacy__pragmatic_openness_reading, rope).
narrative_ontology:human_readable(software_control_legitimacy__pragmatic_openness_reading, "Software Control as Methodology Choice (Pragmatic Openness Reading)").
narrative_ontology:topic_domain(software_control_legitimacy__pragmatic_openness_reading, "software_engineering/political_economy_of_technology/intellectual_property").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(software_control_legitimacy__pragmatic_openness_reading, 'cda362f3-d23e-4ba4-bf8f-c8a3c4528059').
narrative_ontology:cs_kernel_codification('cda362f3-d23e-4ba4-bf8f-c8a3c4528059', formalized).
narrative_ontology:cs_authority_grounding('cda362f3-d23e-4ba4-bf8f-c8a3c4528059', practice).
narrative_ontology:cs_interpretation_layer_present('cda362f3-d23e-4ba4-bf8f-c8a3c4528059').
narrative_ontology:cs_reading_relation('cda362f3-d23e-4ba4-bf8f-c8a3c4528059', software_control_legitimacy__freedom_imperative_reading, influences).
narrative_ontology:cs_reading_relation('cda362f3-d23e-4ba4-bf8f-c8a3c4528059', software_control_legitimacy__property_rights_reading, coexists_with).
narrative_ontology:cs_reading_relation('cda362f3-d23e-4ba4-bf8f-c8a3c4528059', software_control_legitimacy__commons_reading, coexists_with).
narrative_ontology:cs_axiom('cda362f3-d23e-4ba4-bf8f-c8a3c4528059', foundational, control_legitimacy_tracks_quality_outcomes).
narrative_ontology:cs_axiom_status(control_legitimacy_tracks_quality_outcomes, holdable).
narrative_ontology:cs_axiom_grounding('cda362f3-d23e-4ba4-bf8f-c8a3c4528059', control_legitimacy_tracks_quality_outcomes, instrumental).
narrative_ontology:cs_axiom('cda362f3-d23e-4ba4-bf8f-c8a3c4528059', foundational, proprietary_and_open_models_are_both_permissible).
narrative_ontology:cs_axiom_status(proprietary_and_open_models_are_both_permissible, holdable).
narrative_ontology:cs_axiom_grounding('cda362f3-d23e-4ba4-bf8f-c8a3c4528059', proprietary_and_open_models_are_both_permissible, conventional).
narrative_ontology:cs_reference_frame('cda362f3-d23e-4ba4-bf8f-c8a3c4528059', quality_arbitrated_methodology_pluralism).
narrative_ontology:cs_drift_state('cda362f3-d23e-4ba4-bf8f-c8a3c4528059', post_cloud_consolidation, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('cda362f3-d23e-4ba4-bf8f-c8a3c4528059', '').
narrative_ontology:cs_kernel_id(software_control_legitimacy__pragmatic_openness_reading, software_control_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(software_control_legitimacy__pragmatic_openness_reading, software_developers).
narrative_ontology:constraint_beneficiary(software_control_legitimacy__pragmatic_openness_reading, software_users).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(software_control_legitimacy__pragmatic_openness_reading, proprietary_vendors).
narrative_ontology:constraint_beneficiary(software_control_legitimacy__pragmatic_openness_reading, open_source_maintainers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Write and maintain code, usually as employees or contractors, and draw on libraries, documentation, and review from projects they did not build. They can choose among employers and among licenses for their own work, but the code they depend on binds them: a dependency's license decides what they may ship, and an employer's assignment terms decide what they may publish. Under either model they get paid work and reusable building blocks.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__pragmatic_openness_reading, software_developers, beneficiary,
    moderate, biographical, constrained, global).

% Use software as individuals and as organizations that adopt it at scale. They get working tools, competition between vendors and projects, and in the open case the option to inspect the code or hire someone to modify it. Leaving a product means migrating data, retraining people, and accepting incompatibility, so their choice is real but costly.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__pragmatic_openness_reading, software_users, beneficiary,
    organized, biographical, constrained, global).

% Write license terms, decide what to publish and what to keep closed, and fund development from the revenue those terms protect. They can relicense their own code, open components, or move to subscription and hosted models, so they have more room to maneuver than any other seat. They answer to customers and to courts when terms are judged unfair or anticompetitive.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__pragmatic_openness_reading, proprietary_vendors, agenda_setter,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(software_control_legitimacy__pragmatic_openness_reading, proprietary_vendors, beneficiary).

% Decide contribution rules and the license a project carries, review patches, and answer users. They gain reusable code, reputation, and sometimes employment from their projects, and they carry review, release, and support work that is often unpaid. Relicensing is hard for them: contributor rights and downstream expectations limit what they can change unilaterally.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__pragmatic_openness_reading, open_source_maintainers, agenda_setter,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(software_control_legitimacy__pragmatic_openness_reading, open_source_maintainers, beneficiary).

% Define and certify what counts as open source, publish standard license texts, and maintain the vocabulary that projects and courts rely on. They set norms without enforcing them directly: a project that ignores their definitions can still distribute source code, so they argue publicly about definitions rather than simply ruling.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__pragmatic_openness_reading, license_steward_organizations, agenda_setter,
    organized, generational, constrained, global).

% Own phones, appliances, and computers whose boot loaders or application channels are locked by the manufacturer. Even where the software is open, they cannot install a modified version, so the license debate does not reach them. They would argue that control is decided at the device rather than at the license, but they are not part of the conversation.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__pragmatic_openness_reading, locked_device_owners, excluded,
    powerless, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(software_control_legitimacy__pragmatic_openness_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Software licensing settles, once per project rather than once per pair of parties, who may use, modify, and redistribute a codebase and under what obligations. It lets thousands of unrelated developers and firms build on the same code without bilateral negotiation, and it gives commercial developers a mechanism to recover the cost of writing code through exclusive rights.
% TRANSFER_FUNCTION: Moves the value of software labor. License fees and subscriptions flow from users and adopters to the parties holding exclusive rights; code, fixes, and review flow from contributors into projects under open terms; employment and reputation flow back to maintainers who release openly. Under this reading these are trades rather than exactions, because each party can decline and use an alternative model.
% ABSENT_VOICES: Owners of locked devices, users of abandoned proprietary products, and contributors without legal resources to contest a license change would have things to say but are not in the methodology conversation. They appear only as edge cases in license terms or as a footnote in foundation policy debates.
% DISAPPEARANCE_RATIONALE: Without enforceable control norms, the funding models that pay for proprietary development and the contribution norms that sustain open projects would not survive unchanged: firms could not exclude free riders, projects could not enforce attribution or copyleft, and adopters would face uncertain provenance for the code they ship. Software would still be written, but the division of labor between open and proprietary development, and the commercial sustainability of both, would reorganize.
% FOUNDING_PROBLEM: Software is expensive to write and cheap to copy. Some mechanism had to let developers recover the cost of writing it, and some mechanism had to let many parties share and improve a common codebase without losing track of authorship and obligations.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting parties by historians of computing (the shift from public-domain code sharing to proprietary licensing in the 1970s and 1980s and the free-software reaction that followed), empirical software-engineering research on open participation and defect discovery, legal scholarship on license enforcement, and the observable behavior of adopters who audit licenses before shipping. The record is distributed across courts, researchers, and project archives rather than asserted by any single party.
narrative_ontology:disappearance_verdict(software_control_legitimacy__pragmatic_openness_reading, world_rearranges).
narrative_ontology:founding_problem_status(software_control_legitimacy__pragmatic_openness_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(software_control_legitimacy__pragmatic_openness_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(software_control_legitimacy__pragmatic_openness_reading, 'none', 1).
narrative_ontology:epsilon_provenance(software_control_legitimacy__pragmatic_openness_reading, 0.2, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(software_control_legitimacy__pragmatic_openness_reading_tests).
:- end_tests(software_control_legitimacy__pragmatic_openness_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claim and the metrics are authored independently. The claimed type is rope because the arrangement's persistence is explained by mutual benefit and by the absence of a coerced class: every seat that bears cost can choose another model, even when that choice is expensive. The metrics describe residual friction rather than frictionless coordination. Extractiveness is low but not zero (0.20 at the end of the interval, rising from 0.10): lock-in, license fees decoupled from marginal cost, and the difficulty of reimplementation keep some rent inside the arrangement. Suppression is low (0.18): license terms are contractual, alternatives are legally available, and courts enforce terms rather than compel use; the exception is device-level locking, which is recorded in the excluded seat rather than as suppression because the licensing regime does not administer it. Accessibility collapse is low (0.28) because forks, permissive alternatives, dual licensing, and clean-room reimplementation remain available. Resistance is moderate (0.35): relicensing disputes, license proliferation, and copyleft-versus-permissive conflict are real and recurring. Theater is moderate (0.22) and rising: open-washing, compliance rituals, and quality claims that outrun the evidence. The measurement series runs on one shared time grid, so both tracked metrics are authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   The seats should not compute the same way. A vendor experiences the regime as a market with enforceable returns and considerable freedom to change terms. A maintainer experiences it as a gift economy where contribution rules bind and review work is often unpaid. A user experiences it as a choice among products with real switching costs. A developer experiences it as a set of dependency constraints that decide what can be shipped. The locked-device owner experiences none of it, because the license is not the operative control on their hardware. The pragmatic reading can hold all of these at once, which is what a low-extraction coordination story looks like when seats differ in power but not in fundamental interest.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are software developers and software users: developers get reusable code, review, and paid work under either model; users get working software, competition between models, and, where code is open, the option to inspect it or pay someone to modify it. No victims are declared, because the reading treats both models as legitimate and holds that every seat bearing cost has an exit, though a costly one. Proprietary vendors and open-source maintainers are agenda setters: each sets terms for the code it controls. License steward organizations set the vocabulary projects and courts use. Locked-device owners are excluded rather than paying, since the licensing regime does not reach them. Costs that are real but not victimhood (maintainer burden, user switching costs) are recorded in the situation text and in omegas, not in the victim set.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question for this arrangement is whether it still solves the problem it was built for. The founding problem has two halves: recovering the cost of writing software, and sharing a codebase among many parties without losing authorship or obligations. Both halves recur in every generation of software, so the founding problem is marked live rather than dead and the arrangement is not treated as an outlived mandate. The quality-evidence omega is where the reading could be falsified: if open development carried no general quality advantage, the reading would collapse into mere coexistence of models; and if unpaid maintenance were shown to transfer value systematically from maintainers to commercial adopters, the no-victim declaration would be wrong and the arrangement would need a payer seat moved into the victim set.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its siblings located - in the structure of the licensing regime, or only in the normative premise used to justify it?',
    'Compare the justifying premise each reading uses for the same licensing machinery: quality outcomes (this reading), user freedom, creator property, collective governance. Check whether any sibling denies the machinery itself rather than its justification.',
    'If all readings endorse the same machinery and differ only in justification, the kernel is a legitimacy dispute about grounds and the readings coexist as live positions. If a sibling denies the machinery, that pair forecloses rather than coexists.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'One reading of the software_control_legitimacy kernel; where the readings differ.').

omega_variable(
    quality_evidence_underdetermination,
    'Does open development actually produce better software than proprietary development, or is the quality advantage context-dependent?',
    'Matched comparisons of defect density, security-response time, and maintainability across projects of both models; study of projects that switched models through relicensing events.',
    'If the quality advantage is not general, the reading''s central justification weakens and the arrangement reduces to mere coexistence of models. If it is general, this reading converges with the openness-preferring siblings on outcomes while keeping its own justification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(quality_evidence_underdetermination, empirical, 'Whether the peer-review quality claim holds generally.').

omega_variable(
    maintainer_burden_without_victim_status,
    'Is uncompensated maintenance labor in open projects a cost absorbed by willing participants, or a transfer that the no-victim framing hides?',
    'Measure time and income of maintainers of critical projects against the value their code delivers to commercial adopters; follow post-exit trajectories of maintainers who stop.',
    'If maintainers systematically bear costs that commercial adopters capture, the arrangement is a hybrid of coordination and extraction rather than pure coordination, and the maintainer seat belongs in the victim set rather than only in the situation text.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(maintainer_burden_without_victim_status, conceptual, 'Whether unpaid maintenance is a hidden payer class.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(software_control_legitimacy__pragmatic_openness_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(soft_tr_t0, software_control_legitimacy__pragmatic_openness_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(soft_tr_t6, software_control_legitimacy__pragmatic_openness_reading, theater_ratio, 6, 0.13).
narrative_ontology:measurement(soft_tr_t12, software_control_legitimacy__pragmatic_openness_reading, theater_ratio, 12, 0.15).
narrative_ontology:measurement(soft_tr_t18, software_control_legitimacy__pragmatic_openness_reading, theater_ratio, 18, 0.18).
narrative_ontology:measurement(soft_tr_t24, software_control_legitimacy__pragmatic_openness_reading, theater_ratio, 24, 0.2).
narrative_ontology:measurement(soft_tr_t30, software_control_legitimacy__pragmatic_openness_reading, theater_ratio, 30, 0.22).

% Extraction over time
narrative_ontology:measurement(soft_be_t0, software_control_legitimacy__pragmatic_openness_reading, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(soft_be_t6, software_control_legitimacy__pragmatic_openness_reading, base_extractiveness, 6, 0.12).
narrative_ontology:measurement(soft_be_t12, software_control_legitimacy__pragmatic_openness_reading, base_extractiveness, 12, 0.14).
narrative_ontology:measurement(soft_be_t18, software_control_legitimacy__pragmatic_openness_reading, base_extractiveness, 18, 0.16).
narrative_ontology:measurement(soft_be_t24, software_control_legitimacy__pragmatic_openness_reading, base_extractiveness, 24, 0.18).
narrative_ontology:measurement(soft_be_t30, software_control_legitimacy__pragmatic_openness_reading, base_extractiveness, 30, 0.2).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(software_control_legitimacy__pragmatic_openness_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(software_control_legitimacy__pragmatic_openness_reading, resource_allocation).
narrative_ontology:affects_constraint(software_control_legitimacy__pragmatic_openness_reading, software_control_legitimacy__freedom_imperative_reading).
narrative_ontology:affects_constraint(software_control_legitimacy__pragmatic_openness_reading, software_control_legitimacy__property_rights_reading).
narrative_ontology:affects_constraint(software_control_legitimacy__pragmatic_openness_reading, software_control_legitimacy__commons_reading).

% DUAL FORMULATION NOTE:
% The software_control_legitimacy kernel decomposes into four readings that share the licensing machinery but differ in the normative ground of control: quality outcomes (this reading), user freedom, creator property, and collective commons governance. Each reading carries its own extraction estimate and beneficiary/victim structure; this one has the lowest extraction estimate because it accepts both development models as legitimate.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
