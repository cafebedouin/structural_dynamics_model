% ============================================================================
% CONSTRAINT STORY: jewish_territorial_claim__cultural_zionism_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-26
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jewish_territorial_claim__cultural_zionism_reading, []).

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
 *   constraint_id: jewish_territorial_claim__cultural_zionism_reading
 *   human_readable: Cultural-Zionist Spiritual Center in Palestine
 *   domain: political_history/settler_colonialism/nationalism_studies
 *
 * SUMMARY:
 *   This story models the cultural-Zionist reading of the Jewish territorial
 *   claim: a Jewish spiritual and cultural center in Palestine that does not
 *   make political sovereignty or a Jewish demographic majority the defining
 *   requirement. Its institutions pursued Hebrew cultural regeneration,
 *   quality settlement, and in some formulations binational coexistence. The
 *   same institutions acquired land, controlled membership, and depended on
 *   Mandate legal privilege, and Palestinian tenants bore costs they did not
 *   choose. The story records both a real coordination function and
 *   asymmetric institutional extraction rather than resolving the contest in
 *   either direction.
 *
 * KEY AGENTS:
 *   - cultural_zionist_institutions
 *   - jewish_immigrant_community
 *   - hebrew_cultural_workers
 *   - diaspora_donors
 *   - palestinian_tenant_farmers
 *   - arab_intellectuals
 *   - british_mandate_authorities
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jewish_territorial_claim__cultural_zionism_reading, 0.54).
domain_priors:suppression_score(jewish_territorial_claim__cultural_zionism_reading, 0.48).
domain_priors:theater_ratio(jewish_territorial_claim__cultural_zionism_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jewish_territorial_claim__cultural_zionism_reading, extractiveness, 0.54).
narrative_ontology:constraint_metric(jewish_territorial_claim__cultural_zionism_reading, suppression_requirement, 0.48).
narrative_ontology:constraint_metric(jewish_territorial_claim__cultural_zionism_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jewish_territorial_claim__cultural_zionism_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(jewish_territorial_claim__cultural_zionism_reading, resistance, 0.56).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jewish_territorial_claim__cultural_zionism_reading, tangled_rope).
narrative_ontology:human_readable(jewish_territorial_claim__cultural_zionism_reading, "Cultural-Zionist Spiritual Center in Palestine").
narrative_ontology:topic_domain(jewish_territorial_claim__cultural_zionism_reading, "political_history/settler_colonialism/nationalism_studies").

domain_priors:requires_active_enforcement(jewish_territorial_claim__cultural_zionism_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jewish_territorial_claim__cultural_zionism_reading, 'ac3dc3f2-d8a9-4c3f-aedc-3fc4049c8bc7').
narrative_ontology:cs_kernel_codification('ac3dc3f2-d8a9-4c3f-aedc-3fc4049c8bc7', distributed).
narrative_ontology:cs_authority_grounding('ac3dc3f2-d8a9-4c3f-aedc-3fc4049c8bc7', practice).
narrative_ontology:cs_interpretation_layer_present('ac3dc3f2-d8a9-4c3f-aedc-3fc4049c8bc7').
narrative_ontology:cs_reading_relation('ac3dc3f2-d8a9-4c3f-aedc-3fc4049c8bc7', jewish_territorial_claim__political_zionism_reading, influences).
narrative_ontology:cs_reading_relation('ac3dc3f2-d8a9-4c3f-aedc-3fc4049c8bc7', jewish_territorial_claim__labor_zionism_reading, coexists_with).
narrative_ontology:cs_reading_relation('ac3dc3f2-d8a9-4c3f-aedc-3fc4049c8bc7', jewish_territorial_claim__revisionist_zionism_reading, forecloses).
narrative_ontology:cs_axiom('ac3dc3f2-d8a9-4c3f-aedc-3fc4049c8bc7', foundational, cultural_center_without_sovereignty).
narrative_ontology:cs_axiom_status(cultural_center_without_sovereignty, holdable).
narrative_ontology:cs_axiom_grounding('ac3dc3f2-d8a9-4c3f-aedc-3fc4049c8bc7', cultural_center_without_sovereignty, deontological).
narrative_ontology:cs_axiom('ac3dc3f2-d8a9-4c3f-aedc-3fc4049c8bc7', foundational, arab_presence_compatible_with_jewish_renewal).
narrative_ontology:cs_axiom_status(arab_presence_compatible_with_jewish_renewal, holdable).
narrative_ontology:cs_axiom_grounding('ac3dc3f2-d8a9-4c3f-aedc-3fc4049c8bc7', arab_presence_compatible_with_jewish_renewal, empirically_contingent).
narrative_ontology:cs_reference_frame('ac3dc3f2-d8a9-4c3f-aedc-3fc4049c8bc7', ahad_haam_spiritual_center).
narrative_ontology:cs_drift_state('ac3dc3f2-d8a9-4c3f-aedc-3fc4049c8bc7', post_statehood_consolidation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('ac3dc3f2-d8a9-4c3f-aedc-3fc4049c8bc7', '').
narrative_ontology:cs_kernel_id(jewish_territorial_claim__cultural_zionism_reading, jewish_territorial_claim).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jewish_territorial_claim__cultural_zionism_reading, cultural_zionist_institutions).
narrative_ontology:constraint_beneficiary(jewish_territorial_claim__cultural_zionism_reading, jewish_immigrant_community).
narrative_ontology:constraint_beneficiary(jewish_territorial_claim__cultural_zionism_reading, hebrew_cultural_workers).
narrative_ontology:constraint_beneficiary(jewish_territorial_claim__cultural_zionism_reading, diaspora_donors).
narrative_ontology:constraint_victim(jewish_territorial_claim__cultural_zionism_reading, palestinian_tenant_farmers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer Hebrew-language schools, publishing houses, cultural funds, and land-purchase bodies. They set the agenda for what counts as Jewish culture in Palestine, depend on diaspora donations and British Mandate permissions, and receive the bulk of donor capital and land control.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__cultural_zionism_reading, cultural_zionist_institutions, agenda_setter,
    institutional, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(jewish_territorial_claim__cultural_zionism_reading, cultural_zionist_institutions, beneficiary).

% Gains Hebrew-language education, cultural institutions, welfare networks, and a shared national vocabulary. Its members also bear economic insecurity, immigration restrictions, and the political risks of a minority settlement project.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__cultural_zionism_reading, jewish_immigrant_community, beneficiary,
    organized, generational, constrained, regional).

% Teachers, writers, artists, and scholars employed by cultural Zionist institutions. They gain cultural capital, employment, and national purpose, but depend on institutional patronage and have limited professional alternatives outside the Zionist cultural network.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__cultural_zionism_reading, hebrew_cultural_workers, beneficiary,
    moderate, biographical, constrained, local).

% Fund schools, land purchases, and cultural enterprises from outside Palestine. They receive philanthropic standing, ideological influence, and a share in the national projectâs prestige, while bearing little of the local risk or displacement.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__cultural_zionism_reading, diaspora_donors, beneficiary,
    organized, biographical, mobile, global).

% Live and work on land that passes into Jewish institutional ownership. They are not party to the purchase or governance decisions, face eviction or loss of livelihood, and have little legal or political recourse under the Mandate order.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__cultural_zionism_reading, palestinian_tenant_farmers, payer,
    powerless, generational, trapped, local).

% Would engage the binational idea, negotiate cultural coexistence, or contest settlement, but are excluded from Zionist institution governance. Some cooperate on civic and educational projects; most object to the framing of Palestine as a Jewish cultural center.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__cultural_zionism_reading, arab_intellectuals, excluded,
    moderate, biographical, constrained, regional).

% Hold the legal sovereign power over immigration, land transfer, and institutional charters. They balance the Balfour commitment, the Mandateâs civil obligations to the Arab population, and imperial interests, while collecting fees and strategic advantage from the arrangement.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__cultural_zionism_reading, british_mandate_authorities, agenda_setter,
    institutional, generational, arbitrage, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jewish_territorial_claim__cultural_zionism_reading, cultural_zionist_institutions).
narrative_ontology:fixing_cost_class(jewish_territorial_claim__cultural_zionism_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Preserves and transmits Jewish national culture in Palestine through Hebrew-language education, scholarship, arts, publishing, and spiritual institutions, and coordinates a voluntary diaspora-funded settlement project that does not assert state sovereignty or a Jewish demographic majority as its defining requirement.
% TRANSFER_FUNCTION: Moves philanthropic capital, cultural labor, and purchased land from diaspora donors and Palestinian sellers to cultural Zionist institutions and the Jewish immigrant community; in return it produces Hebrew cultural goods, educational access, and a shared national identity, while tenants on acquired land bear displacement costs.
% ABSENT_VOICES: Palestinian tenant farmers displaced by land purchases and Arab intellectuals excluded from Zionist institution governance are absent from the agenda-setting room. They would contest the land transfers and question whether a binational spirit can be realized when one party controls the institutions and the other does not.
% DISAPPEARANCE_RATIONALE: The cultural institutions, funding networks, land titles, and educational functions are concrete arrangements. If they vanished overnight, Hebrew cultural life in Palestine and the diaspora would reorganize around other bodies, land control would shift, and the political economy of the Jewish community would change substantially.
% FOUNDING_PROBLEM: The crisis of Jewish modernity: assimilation and antisemitism threatened Jewish collective continuity, and political Zionismâs state-first approach seemed to cultural Zionists unable to produce a living national culture. A spiritual and cultural center in Palestine was meant to regenerate Judaism without necessarily requiring sovereignty or a demographic majority.
% FOUNDING_PROBLEM_CORROBORATION: Cultural Zionist historians and Ahad Haâamâs writings attest the cultural-renewal problem. Palestinian historians and critical Zionist historians corroborate that the same institutions facilitated settlement and dispossession, a record the movementâs beneficiaries tend to minimize. No single outside source attests the readingâs binational self-understanding as realized practice.
narrative_ontology:disappearance_verdict(jewish_territorial_claim__cultural_zionism_reading, world_rearranges).
narrative_ontology:founding_problem_status(jewish_territorial_claim__cultural_zionism_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jewish_territorial_claim__cultural_zionism_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jewish_territorial_claim__cultural_zionism_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jewish_territorial_claim__cultural_zionism_reading, 0.54, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jewish_territorial_claim__cultural_zionism_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(jewish_territorial_claim__cultural_zionism_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(jewish_territorial_claim__cultural_zionism_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is tangled_rope because the arrangement simultaneously produced Hebrew cultural coordination and concentrated land and institutional control. Extractiveness is moderate at 0.54: cultural goods and educational services are real, but land acquisition and institutional exclusivity transfer resources from tenants and exclude Arab participation. Suppression is 0.48 because persistence relied on Mandate legal structures, land markets, and communal gatekeeping rather than mass coercion alone. Theater is 0.38 because binational rhetoric was partly performative relative to settlement practice. Accessibility collapse is 0.52 because alternatives such as Arab-led institutions, binational governance, or non-settlement cultural revival narrowed but did not vanish. Resistance is 0.56 from Arab opposition, Orthodox Jewish objections, and internal Zionist critiques. All temporal metrics share one grid at 0, 8, 16, 24, 32, 40, and 48.
 *
 * PERSPECTIVAL GAP:
 *   The institutions experience donor-funded cultural construction and legal purchase; tenant farmers experience eviction and lost livelihood; Arab intellectuals experience exclusion from governance; Mandate authorities experience arbitration among imperial commitments. Per-seat classifications should diverge because exits differ sharply: donors are mobile, institutions are constrained by funding and Mandate permissions, tenants are trapped, and authorities can shift policy.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries map toward the beneficiary end: institutions, immigrant community, cultural workers, and diaspora donors receive cultural goods, status, or material control. Palestinian tenant farmers map toward the target end because they bear costs with trapped exit. Arab intellectuals and Mandate authorities are not in the beneficiary or victim arrays, so their directionality is less determined and depends on power and exit fallbacks. No override is declared because the structural declarations already capture the well-attested asymmetry, and finer overrides would assert more than the record supports.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem of cultural renewal is contested, and the disappearance verdict is world_rearranges. Because the status is contested rather than dead, the dead-plus-world_rearranges zombie flag is not triggered. The tangled-rope classification prevents two errors: treating the cultural project as pure extraction would ignore genuine Hebrew cultural goods and participants, while treating it as pure coordination would ignore tenant dispossession and institutional exclusion.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the structural disagreement between the cultural_zionism_reading and its sibling readings located?',
    'Compare the sibling constraint stories on three structural elements: whether political sovereignty is a necessary condition, whether a Jewish demographic majority is a goal, and whether Arab presence is treated as an existential threat.',
    'If the readings differ only in rhetoric, this constraintâs epsilon is not distinct and it should be merged; if they differ on those structural elements, the family decomposition is warranted.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-frame location of this reading within the jewish_territorial_claim kernel.').

omega_variable(
    binational_intent_versus_settlement_practice,
    'Did cultural Zionismâs non-majoritarian and binational rhetoric constrain settlement practice, or did land acquisition and immigration proceed on the same dispossessive path as other Zionist readings?',
    'Archival comparison of land-transfer records, tenant-protection policies, and institutional membership rules across cultural-Zionist, labor-Zionist, and political-Zionist bodies.',
    'If cultural institutions protected tenants and shared governance more than siblings, extractiveness should be lower and the coordination component stronger; if practice converged, the binational rhetoric is partly theater and the extraction component is higher.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(binational_intent_versus_settlement_practice, empirical, 'Whether the readingâs binational self-understanding shaped practice.').

omega_variable(
    cultural_function_separability,
    'Is the Hebrew cultural-renewal function separable from institutional exclusivity and land acquisition?',
    'Examine cultural Zionist institutions that either avoided land purchase or admitted Arab participation; compare their cultural output and survival against institutions that combined culture with settlement.',
    'If separable, the extraction is contingent and the constraint could be reformed toward the readingâs own non-majoritarian promise; if inseparable, the cultural function is structurally bound to settlement.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(cultural_function_separability, conceptual, 'Separability of cultural coordination from settlement extraction.').

omega_variable(
    suppression_authority_source,
    'Did the arrangement persist primarily by cultural persuasion or by British Mandate legal privilege and communal gatekeeping?',
    'Counterfactual comparison of cultural Zionist institutions in Mandate Palestine with those in diaspora settings lacking sovereign-backed land and immigration regimes.',
    'If Mandate privilege was decisive, suppression is higher than the voluntary-donation picture suggests; if cultural persuasion was decisive, the arrangement is closer to a coordination norm.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_authority_source, empirical, 'Source of the arrangementâs persistence.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jewish_territorial_claim__cultural_zionism_reading, 0, 48).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(jewi_tr_t0, jewish_territorial_claim__cultural_zionism_reading, theater_ratio, 0, 0.16).
narrative_ontology:measurement(jewi_tr_t8, jewish_territorial_claim__cultural_zionism_reading, theater_ratio, 8, 0.19).
narrative_ontology:measurement(jewi_tr_t16, jewish_territorial_claim__cultural_zionism_reading, theater_ratio, 16, 0.23).
narrative_ontology:measurement(jewi_tr_t24, jewish_territorial_claim__cultural_zionism_reading, theater_ratio, 24, 0.27).
narrative_ontology:measurement(jewi_tr_t32, jewish_territorial_claim__cultural_zionism_reading, theater_ratio, 32, 0.31).
narrative_ontology:measurement(jewi_tr_t40, jewish_territorial_claim__cultural_zionism_reading, theater_ratio, 40, 0.35).
narrative_ontology:measurement(jewi_tr_t48, jewish_territorial_claim__cultural_zionism_reading, theater_ratio, 48, 0.38).

% Extraction over time
narrative_ontology:measurement(jewi_be_t0, jewish_territorial_claim__cultural_zionism_reading, base_extractiveness, 0, 0.26).
narrative_ontology:measurement(jewi_be_t8, jewish_territorial_claim__cultural_zionism_reading, base_extractiveness, 8, 0.31).
narrative_ontology:measurement(jewi_be_t16, jewish_territorial_claim__cultural_zionism_reading, base_extractiveness, 16, 0.36).
narrative_ontology:measurement(jewi_be_t24, jewish_territorial_claim__cultural_zionism_reading, base_extractiveness, 24, 0.42).
narrative_ontology:measurement(jewi_be_t32, jewish_territorial_claim__cultural_zionism_reading, base_extractiveness, 32, 0.47).
narrative_ontology:measurement(jewi_be_t40, jewish_territorial_claim__cultural_zionism_reading, base_extractiveness, 40, 0.51).
narrative_ontology:measurement(jewi_be_t48, jewish_territorial_claim__cultural_zionism_reading, base_extractiveness, 48, 0.54).

% Suppression requirement over time
narrative_ontology:measurement(jewi_su_t0, jewish_territorial_claim__cultural_zionism_reading, suppression_requirement, 0, 0.18).
narrative_ontology:measurement(jewi_su_t8, jewish_territorial_claim__cultural_zionism_reading, suppression_requirement, 8, 0.23).
narrative_ontology:measurement(jewi_su_t16, jewish_territorial_claim__cultural_zionism_reading, suppression_requirement, 16, 0.28).
narrative_ontology:measurement(jewi_su_t24, jewish_territorial_claim__cultural_zionism_reading, suppression_requirement, 24, 0.34).
narrative_ontology:measurement(jewi_su_t32, jewish_territorial_claim__cultural_zionism_reading, suppression_requirement, 32, 0.39).
narrative_ontology:measurement(jewi_su_t40, jewish_territorial_claim__cultural_zionism_reading, suppression_requirement, 40, 0.44).
narrative_ontology:measurement(jewi_su_t48, jewish_territorial_claim__cultural_zionism_reading, suppression_requirement, 48, 0.48).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jewish_territorial_claim__cultural_zionism_reading, identity_coordination).
narrative_ontology:affects_constraint(jewish_territorial_claim__cultural_zionism_reading, jewish_territorial_claim__political_zionism_reading).
narrative_ontology:affects_constraint(jewish_territorial_claim__cultural_zionism_reading, jewish_territorial_claim__labor_zionism_reading).
narrative_ontology:affects_constraint(jewish_territorial_claim__cultural_zionism_reading, jewish_territorial_claim__revisionist_zionism_reading).

% DUAL FORMULATION NOTE:
% This constraint is one member of the jewish_territorial_claim family. Each reading fixes a different epsilon because sovereignty requirement, demographic-majority goal, and Arab-presence threat assessment are structurally distinct claims, not observer angles on one claim.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
