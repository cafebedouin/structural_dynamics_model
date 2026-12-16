% ============================================================================
% CONSTRAINT STORY: kodashim_obligation__study_as_archive
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_kodashim_obligation__study_as_archive, []).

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
    narrative_ontology:constraint_vindicates/2,
    narrative_ontology:affects_constraint/2,
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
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
 *   constraint_id: kodashim_obligation__study_as_archive
 *   human_readable: Kodashim Study as Archive: Historical Preservation and Identity Maintenance
 *   domain: religious/legal/textual-preservation
 *
 * SUMMARY:
 *   This constraint is the study_as_archive reading of the kernel
 *   kodashim_obligation. It treats the order Kodashim as documentation of a
 *   system that no longer operates: the sacrificial service is historically
 *   defunct, its restoration is structurally impossible or undesired, and
 *   study of its laws is a curatorial practice that preserves a textual
 *   record and maintains communal identity rather than discharging a legal
 *   obligation or performing a cosmic function. What survives is a genuine
 *   coordination good (a shared corpus, hermeneutic discipline, and
 *   liturgical content for a dispersed community) welded to an institutional
 *   apparatus whose authority is reproduced by keeping the archive at the
 *   center of the curriculum. Extraction is moderate and diffuse: lifetimes
 *   of intellectual labor and communal funding go into an inoperative corpus
 *   while live legal questions compete for the same limited attention. The
 *   reading is one of three: study_as_performance holds that study enacts the
 *   cult itself; study_as_preparation holds that the law remains binding and
 *   study preserves knowledge for messianic restoration.
 *
 * KEY AGENTS:
 *   - rabbinic_academy_leadership: agenda setter and beneficiary (institutional/constrained) - administers the curriculum and collects continuity-legitimacy
 *   - diaspora_jewish_communities: beneficiary (organized/constrained) - receives identity continuity and liturgical content
 *   - kodashim_talmudists: payer and incidental beneficiary (moderate/constrained) - spend their working lives on the corpus
 *   - applied_halacha_consumers: payer (powerless/constrained) - need decisor attention that the archive competes for
 *   - academic_talmud_historians: observer and professional beneficiary (moderate/mobile) - confirm the archive reading in universities
 *   - temple_restoration_advocates: excluded (organized/constrained) - would argue the study is preparation, not curation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(kodashim_obligation__study_as_archive, 0.52).
domain_priors:suppression_score(kodashim_obligation__study_as_archive, 0.3).
domain_priors:theater_ratio(kodashim_obligation__study_as_archive, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(kodashim_obligation__study_as_archive, extractiveness, 0.52).
narrative_ontology:constraint_metric(kodashim_obligation__study_as_archive, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(kodashim_obligation__study_as_archive, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(kodashim_obligation__study_as_archive, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(kodashim_obligation__study_as_archive, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(kodashim_obligation__study_as_archive, tangled_rope).
narrative_ontology:human_readable(kodashim_obligation__study_as_archive, "Kodashim Study as Archive: Historical Preservation and Identity Maintenance").
narrative_ontology:topic_domain(kodashim_obligation__study_as_archive, "religious/legal/textual-preservation").

domain_priors:requires_active_enforcement(kodashim_obligation__study_as_archive).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(kodashim_obligation__study_as_archive, 'd521c8bf-903b-43c6-8b1c-ca1890df45b6').
narrative_ontology:cs_kernel_codification('d521c8bf-903b-43c6-8b1c-ca1890df45b6', fixed_text).
narrative_ontology:cs_authority_grounding('d521c8bf-903b-43c6-8b1c-ca1890df45b6', lineage).
narrative_ontology:cs_interpretation_layer_present('d521c8bf-903b-43c6-8b1c-ca1890df45b6').
narrative_ontology:cs_reading_relation('d521c8bf-903b-43c6-8b1c-ca1890df45b6', kodashim_obligation__study_as_performance, coexists_with).
narrative_ontology:cs_reading_relation('d521c8bf-903b-43c6-8b1c-ca1890df45b6', kodashim_obligation__study_as_preparation, influences).
narrative_ontology:cs_axiom('d521c8bf-903b-43c6-8b1c-ca1890df45b6', foundational, temple_cult_defunct_and_non_restorable).
narrative_ontology:cs_axiom_status(temple_cult_defunct_and_non_restorable, holdable).
narrative_ontology:cs_axiom_grounding('d521c8bf-903b-43c6-8b1c-ca1890df45b6', temple_cult_defunct_and_non_restorable, empirically_contingent).
narrative_ontology:cs_axiom('d521c8bf-903b-43c6-8b1c-ca1890df45b6', foundational, kodashim_study_is_identity_maintenance).
narrative_ontology:cs_axiom_status(kodashim_study_is_identity_maintenance, holdable).
narrative_ontology:cs_axiom_grounding('d521c8bf-903b-43c6-8b1c-ca1890df45b6', kodashim_study_is_identity_maintenance, instrumental).
narrative_ontology:cs_reference_frame('d521c8bf-903b-43c6-8b1c-ca1890df45b6', archive_of_defunct_cult).
narrative_ontology:cs_drift_state('d521c8bf-903b-43c6-8b1c-ca1890df45b6', contemporary_institutional_orthodoxy, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('d521c8bf-903b-43c6-8b1c-ca1890df45b6', '').
narrative_ontology:cs_kernel_id(kodashim_obligation__study_as_archive, kodashim_obligation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(kodashim_obligation__study_as_archive, diaspora_jewish_communities).
narrative_ontology:constraint_beneficiary(kodashim_obligation__study_as_archive, rabbinic_academy_leadership).
narrative_ontology:constraint_victim(kodashim_obligation__study_as_archive, kodashim_talmudists).
narrative_ontology:constraint_victim(kodashim_obligation__study_as_archive, applied_halacha_consumers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(kodashim_obligation__study_as_archive, kodashim_talmudists).
narrative_ontology:constraint_beneficiary(kodashim_obligation__study_as_archive, academic_talmud_historians).
narrative_ontology:constraint_vindicates(kodashim_obligation__study_as_archive, historical_critical_talmud_reading).
narrative_ontology:constraint_vindicates(kodashim_obligation__study_as_archive, diaspora_continuity_without_sacrifice).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the curriculum in which Kodashim is taught, assigns faculty, and grants ordination. Its authority is continuity-legitimacy: it presents itself as the living custodian of a system that no longer operates, so its standing rests on preserving rather than on deciding live law. It collects communal funding and the prestige of mastery, and it would bear the cost of any curriculum change. Exit means leaving an institution whose whole value is that it has not changed.
narrative_ontology:constraint_stakeholder(kodashim_obligation__study_as_archive, rabbinic_academy_leadership, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(kodashim_obligation__study_as_archive, rabbinic_academy_leadership, beneficiary).

% Receive continuity, shared memory, and liturgical content from the practice: the Avodah recitation on Yom Kippur and the study of the offerings are woven into ordinary congregational life. Their identity is carried across generations by this corpus, and no equivalent vehicle is available to a dispersed community without a cult. Exit means giving up the transmission channel they actually have, not merely one option among many.
narrative_ontology:constraint_stakeholder(kodashim_obligation__study_as_archive, diaspora_jewish_communities, beneficiary,
    organized, civilizational, constrained, global).

% Spend years, often decades, mastering tractates with no operative output. They receive stipends, communal respect, and the identity of being scholars, and they bear the opportunity cost: the same hours could have gone to Hullin, Niddah, or civil law, all of which are applicable. Leaving the field forfeits the status they have accumulated in it, so their exit is constrained more by sunk identity than by any formal barrier.
narrative_ontology:constraint_stakeholder(kodashim_obligation__study_as_archive, kodashim_talmudists, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(kodashim_obligation__study_as_archive, kodashim_talmudists, beneficiary).

% Households and individuals with live practical questions: kashrut, shechita, vows, damages, family law. They depend on a limited pool of decisors whose attention competes with archival study, and they have no voice in the curriculum that allocates that attention. Their cost is marginal and diffuse, and their exit is constrained because the questions do not go away if they leave.
narrative_ontology:constraint_stakeholder(kodashim_obligation__study_as_archive, applied_halacha_consumers, payer,
    powerless, biographical, constrained, local).

% Study Kodashim as a historical and philological corpus in universities. They confirm the archive reading professionally: publications, careers, and methods depend on treating the material as a document of a past system. Unlike the yeshiva seats they are mobile, are not committed to the corpus's normative authority, and can move to another corpus if this one loses funding.
narrative_ontology:constraint_stakeholder(kodashim_obligation__study_as_archive, academic_talmud_historians, observer,
    moderate, biographical, mobile, global).
narrative_ontology:stakeholder_secondary_role(kodashim_obligation__study_as_archive, academic_talmud_historians, beneficiary).

% Maintain that the sacrificial service remains obligatory and prepare for its restoration: vessels, genealogical records, trained priests. The archive reading treats their project as structurally impossible or undesired, so they sit outside the conversation that defines what Kodashim study means. If seated, they would argue that the study is preparation and that the archive framing naturalizes an abandonment.
narrative_ontology:constraint_stakeholder(kodashim_obligation__study_as_archive, temple_restoration_advocates, excluded,
    organized, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(kodashim_obligation__study_as_archive, rabbinic_academy_leadership).
narrative_ontology:fixing_cost_class(kodashim_obligation__study_as_archive, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared trans-generational textual and hermeneutic framework for a dispersed community that has no sovereign territory, no functioning cult, and no single legal authority: it hands each generation the same corpus, the same interpretive discipline, and the same liturgical content, and it coordinates the credentialing of the scholars who transmit it.
% TRANSFER_FUNCTION: Moves years of intellectual labor and communal funding from students and donors into the continuity-legitimacy of the academies and the identity capital of the community; at the margin it moves attention away from applicable legal questions toward an inoperative corpus.
% ABSENT_VOICES: Temple restoration advocates, who hold the cult to be obligatory and the archive framing a naturalization of its abandonment, and the households whose live legal questions compete for decisor attention. Women, historically barred from the seats that defined the archive's meaning, were absent from the conversation for most of the interval.
% DISAPPEARANCE_RATIONALE: Nothing operative would change: no sacrifice would begin or cease, since the system is already defunct. But yeshiva curricula, ordination requirements, the Avodah liturgy, scholarly employment, and the identity-transmission apparatus that carries the corpus would all reorganize within a generation, and the community would have to find another vehicle of continuity.
% FOUNDING_PROBLEM: After the destruction of the Temple, the sacrificial order could no longer be performed; the study of its laws preserved knowledge of a lost system and gave a dispersed community a shared discipline in which its identity could be carried.
% FOUNDING_PROBLEM_CORROBORATION: Academic historians of rabbinic Judaism corroborate that the cult has not been restored and that sacrificial discourse was absorbed into study, liturgy, and law. The Temple restoration movement attests the opposite from outside the benefiting set, but it is marginal to actual practice. The yeshivot attest that the problem is still live, but they are the beneficiaries of its persistence. No party outside the benefiting set attests that the legal or cosmic problem is being solved.
narrative_ontology:disappearance_verdict(kodashim_obligation__study_as_archive, world_rearranges).
narrative_ontology:founding_problem_status(kodashim_obligation__study_as_archive, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(kodashim_obligation__study_as_archive, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(kodashim_obligation__study_as_archive, 'none', 1).
narrative_ontology:epsilon_provenance(kodashim_obligation__study_as_archive, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(kodashim_obligation__study_as_archive_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(kodashim_obligation__study_as_archive, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(kodashim_obligation__study_as_archive_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.52): the corpus is studied for real reasons (continuity, scholarship, liturgy) but has no operative output, and the resources it absorbs are the same scarce ones live legal questions draw on. Suppression is low (0.30) because nothing is coerced; the hold is employment, ordination requirements, communal expectation, and the cost of forfeiting accumulated status. Accessibility collapse is 0.38: alternatives (studying only applicable law, secular scholarship, exit) remain open and visible. Resistance is 0.30: restoration advocates, curriculum critics, and historical critics all contest the practice's meaning. Theater is 0.42: much of the study is genuine philological and legal work, but a substantial share is ritual continuity performance that would not change if the corpus were declared closed. Claim and metrics are authored independently: the structural claim is tangled_rope (a coordination function welded to asymmetric extraction); the metrics are what I believe is descriptively true. The temporal series runs on one shared grid of seven points in years CE (70 = destruction of the Temple; 2026 = present): extractiveness rises as the operative system recedes and the archive's share of the curriculum grows, and theater rises as study becomes an identity ritual rather than an urgent preservation of living memory.
 *
 * PERSPECTIVAL GAP:
 *   The same structure computes differently by seat. From the academy leadership it is a coordination service: they maintain a curriculum, a liturgy, and a continuity no other institution carries. From the students' seat it is a costly commitment with real status returns and a delayed opportunity cost. From the households with live legal questions it is a diversion of the decisor attention they depend on. From the restoration advocates it is the naturalization of an abandonment. From the academic historians it is a historical fact they can study without normative commitment. The engine computes each seat's type from power and exit options; the authored claim does not adjudicate the divergence.
 *
 * DIRECTIONALITY LOGIC:
 *   diaspora_jewish_communities and rabbinic_academy_leadership collect from the arrangement (identity continuity, liturgical content, continuity-legitimacy) and sit toward the beneficiary end; both are organized or institutional, and the communities' exit is constrained by the absence of an equivalent vehicle of transmission. kodashim_talmudists pay in years and receive in status, keeping them near the middle with a targetward tilt: constrained exit, biographical horizon. applied_halacha_consumers are powerless and local; they bear the marginal diversion without any voice in setting the curriculum, so they sit nearest the full-target end. Academic historians are mobile and professionally rewarded by the archive framing; they sit near neutral with arbitrage-grade exit. Temple restoration advocates are excluded: they have organized power and no access to the conversation that defines what the study means.
 *
 * MANDATROPHY ANALYSIS:
 *   The archive reading is itself a claim that mandate and function have drifted apart: the founding problem (performing and preserving an operative cult) is declared dead while the institution persists for identity maintenance. The classification prevents two mislabels. It prevents 'rope' by naming the diverted-resource victims and the active maintenance persistence requires: the practice does not survive on participant preference alone. It prevents 'snare' by conceding the genuine coordination good: identity continuity for a dispersed community is real, and participants are not simply dupes. The R5 record makes the drift explicit: founding_problem_status dead with disappearance_verdict world_rearranges (socially) is the capture signature the mismatch consumer reads, cross-checked against moderate theater and moderate extraction. If the identity function proves coincidental (omega identity_maintenance_efficacy), the reading collapses toward snare; if the diversion counterfactual fails (omega diverted_attention_counterfactual), it collapses toward rope.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where exactly does the study_as_archive reading of kodashim_obligation disagree with its siblings study_as_performance and study_as_preparation?',
    'Set the three constraints side by side: if they differ only in beneficiary/victim structure and epsilon, the contest is about what the standing arrangement does; if they differ in claimed type or disappearance verdict, the contest is about whether anything operative depends on the practice.',
    'If the performance reading holds, this archive reading misclassifies a live cultic function as a museum and its victim set is spurious; if the archive reading holds, the siblings legitimate a defunct system by attributing function to it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'The disagreement is located in the beneficiary/victim structure and the disappearance verdict: archive names communal identity as beneficiary and diverted attention as victim; performance denies any victim and locates the benefit in the cult itself; preparation names the future restored cult as deferred beneficiary.').

omega_variable(
    identity_maintenance_efficacy,
    'Does Kodashim study actually sustain communal identity, or does it merely accompany an identity maintained by other means?',
    'Compare communities that discontinued archival study with those that maintained it, controlling for liturgy, family practice, and other transmission channels.',
    'If identity persists without it, the coordination function is weaker than claimed and the constraint moves toward pure extraction; if identity measurably depends on it, the tangled-rope characterization is supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(identity_maintenance_efficacy, empirical, 'Whether the identity-maintenance function is real or coincidental.').

omega_variable(
    diverted_attention_counterfactual,
    'Would the intellectual resources spent on Kodashim have gone to applicable law if the archive had not been maintained?',
    'Observe what scholars actually do when Kodashim study is reduced or when they leave the field: move to Hullin, Niddah, and civil law, or to unrelated employment?',
    'If the counterfactual fails, the victim set is empty and the constraint is closer to rope; if it holds, the diversion is a real cost to those who need applicable law.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(diverted_attention_counterfactual, empirical, 'Whether the diversion victim is real or an artifact of the counterfactual.').

omega_variable(
    restoration_structurally_impossible,
    'Is Temple restoration structurally impossible and undesired, or a live deferred obligation whose exclusion from the conversation is an institutional choice?',
    'Survey halachic decisors on whether sacrificial law remains binding and on the status of restoration advocacy; ask whether the archive framing describes the world or is a policy of the academies.',
    'If restoration is a live obligation, the preparation reading gains and the archive reading''s ''desired'' claim weakens to a preference; if restoration is truly impossible, the preparation reading is a devotional variant of the archive.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(restoration_structurally_impossible, conceptual, 'Whether ''impossible'' is a structural fact or an institutional preference.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the constraint''s hold on its scholars structural (employment, status gates, communal expectation) or internalized (identity fused with the scholarly role)?',
    'Post-exit trajectory: if scholars who leave keep studying Kodashim privately or describe leaving as a self-loss, the hold is partly internalized.',
    'If internalized, effective suppression is higher than the structural measure and the practical exit option is identity_locked rather than constrained.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural vs internalized suppression mechanism.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(kodashim_obligation__study_as_archive, 70, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(koda_tr_t70, kodashim_obligation__study_as_archive, theater_ratio, 70, 0.1).
narrative_ontology:measurement(koda_tr_t500, kodashim_obligation__study_as_archive, theater_ratio, 500, 0.15).
narrative_ontology:measurement(koda_tr_t1000, kodashim_obligation__study_as_archive, theater_ratio, 1000, 0.22).
narrative_ontology:measurement(koda_tr_t1500, kodashim_obligation__study_as_archive, theater_ratio, 1500, 0.28).
narrative_ontology:measurement(koda_tr_t1800, kodashim_obligation__study_as_archive, theater_ratio, 1800, 0.34).
narrative_ontology:measurement(koda_tr_t1948, kodashim_obligation__study_as_archive, theater_ratio, 1948, 0.38).
narrative_ontology:measurement(koda_tr_t2026, kodashim_obligation__study_as_archive, theater_ratio, 2026, 0.42).

% Extraction over time
narrative_ontology:measurement(koda_be_t70, kodashim_obligation__study_as_archive, base_extractiveness, 70, 0.18).
narrative_ontology:measurement(koda_be_t500, kodashim_obligation__study_as_archive, base_extractiveness, 500, 0.26).
narrative_ontology:measurement(koda_be_t1000, kodashim_obligation__study_as_archive, base_extractiveness, 1000, 0.34).
narrative_ontology:measurement(koda_be_t1500, kodashim_obligation__study_as_archive, base_extractiveness, 1500, 0.4).
narrative_ontology:measurement(koda_be_t1800, kodashim_obligation__study_as_archive, base_extractiveness, 1800, 0.45).
narrative_ontology:measurement(koda_be_t1948, kodashim_obligation__study_as_archive, base_extractiveness, 1948, 0.5).
narrative_ontology:measurement(koda_be_t2026, kodashim_obligation__study_as_archive, base_extractiveness, 2026, 0.52).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(kodashim_obligation__study_as_archive, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(kodashim_obligation__study_as_archive, identity_coordination).
narrative_ontology:affects_constraint(kodashim_obligation__study_as_archive, kodashim_obligation__study_as_performance).
narrative_ontology:affects_constraint(kodashim_obligation__study_as_archive, kodashim_obligation__study_as_preparation).

% DUAL FORMULATION NOTE:
% The kernel kodashim_obligation decomposes into three readings, each a separate constraint because each yields a different epsilon: what changes epsilon is what the study is taken to DO. This file is the archive reading: study as curation of a defunct system, with a moderate epsilon from diverted attention and identity capture. The performance reading treats study as enacting the cult, which changes the victim set (no diversion, no victims) and the disappearance verdict. The preparation reading treats study as preserving technical knowledge for restoration, which changes the beneficiary (a future restored cult) while keeping the preservation function. They are linked, never merged: folding them into one story would average epsilon across incompatible referents.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
