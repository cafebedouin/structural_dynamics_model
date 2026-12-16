% ============================================================================
% CONSTRAINT STORY: refugee_convention_text__procedural_integrity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-28
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_refugee_convention_text__procedural_integrity_reading, []).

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
 *   constraint_id: refugee_convention_text__procedural_integrity_reading
 *   human_readable: 1951 Refugee Convention as Procedural Safeguard (Procedural-Integrity Reading)
 *   domain: international_law/migration_governance/human_rights
 *
 * SUMMARY:
 *   The 1951 Convention relating to the Status of Refugees read through its
 *   procedural-integrity reading: the treaty's operative guarantee is that a
 *   person claiming protection receives a fair, individualized assessment;
 *   the protection threshold may flex with a state's definitional choices,
 *   but process integrity is non-negotiable and outcome is secondary to
 *   procedure. This constraint is one reading of the refugee_convention_text
 *   kernel, generated as a clean epsilon-invariant constraint; its siblings
 *   (restrictive_sovereignty_reading, expansive_humanitarian_reading) are
 *   separate constraints, not part of this one. The interval is indexed 0-70
 *   years from entry into force (1954-2024). Under this reading the victim
 *   set depends on procedural access: a claimant who cannot reach the
 *   procedure is outside the safeguard however generous the definition.
 *   Offshore processing is therefore permissible only with full procedural
 *   guarantees, and a state may narrow its definitions but may not eliminate
 *   substantive review.
 *
 * KEY AGENTS:
 *   - destination_state_executives: agenda setter and secondary beneficiary (institutional power, arbitrage exit) - administers the procedure and controls who reaches it
 *   - asylum_seekers_at_the_border: primary payer (powerless, trapped) - bears delay, detention, legal cost, and removal risk
 *   - offshore_processing_detainees: payer (powerless, trapped) - protected only if guarantees travel with the transfer
 *   - unhcr: agenda setter and secondary beneficiary (institutional power, constrained exit) - supervises but cannot enforce
 *   - first_asylum_host_states: payer (organized power, constrained exit) - absorb hosting costs without access decisions
 *   - immigration_adjudicators_and_rsd_officers: agenda setter (moderate power, constrained exit) - decide individual claims under deadline
 *   - stateless_persons_outside_any_procedure: excluded (powerless, trapped) - no forum under a persecuting-state model
 *   - domestic_asylum_courts: observer (institutional power, analytical exit) - can quash decisions but usually orders procedure, not protection
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(refugee_convention_text__procedural_integrity_reading, 0.58).
domain_priors:suppression_score(refugee_convention_text__procedural_integrity_reading, 0.7).
domain_priors:theater_ratio(refugee_convention_text__procedural_integrity_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(refugee_convention_text__procedural_integrity_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(refugee_convention_text__procedural_integrity_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(refugee_convention_text__procedural_integrity_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(refugee_convention_text__procedural_integrity_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(refugee_convention_text__procedural_integrity_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(refugee_convention_text__procedural_integrity_reading, tangled_rope).
narrative_ontology:human_readable(refugee_convention_text__procedural_integrity_reading, "1951 Refugee Convention as Procedural Safeguard (Procedural-Integrity Reading)").
narrative_ontology:topic_domain(refugee_convention_text__procedural_integrity_reading, "international_law/migration_governance/human_rights").

domain_priors:requires_active_enforcement(refugee_convention_text__procedural_integrity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(refugee_convention_text__procedural_integrity_reading, '2c60a9d8-0759-480c-9c92-8cd8fe1b5df0').
narrative_ontology:cs_kernel_codification('2c60a9d8-0759-480c-9c92-8cd8fe1b5df0', fixed_text).
narrative_ontology:cs_authority_grounding('2c60a9d8-0759-480c-9c92-8cd8fe1b5df0', practice).
narrative_ontology:cs_interpretation_layer_present('2c60a9d8-0759-480c-9c92-8cd8fe1b5df0').
narrative_ontology:cs_reading_relation('2c60a9d8-0759-480c-9c92-8cd8fe1b5df0', refugee_convention_text__expansive_humanitarian_reading, coexists_with).
narrative_ontology:cs_reading_relation('2c60a9d8-0759-480c-9c92-8cd8fe1b5df0', refugee_convention_text__restrictive_sovereignty_reading, influences).
narrative_ontology:cs_axiom('2c60a9d8-0759-480c-9c92-8cd8fe1b5df0', foundational, individualized_fair_assessment_is_non_negotiable).
narrative_ontology:cs_axiom_status(individualized_fair_assessment_is_non_negotiable, holdable).
narrative_ontology:cs_axiom_grounding('2c60a9d8-0759-480c-9c92-8cd8fe1b5df0', individualized_fair_assessment_is_non_negotiable, deontological).
narrative_ontology:cs_axiom('2c60a9d8-0759-480c-9c92-8cd8fe1b5df0', foundational, procedural_access_conditions_effective_protection).
narrative_ontology:cs_axiom_status(procedural_access_conditions_effective_protection, holdable).
narrative_ontology:cs_axiom_grounding('2c60a9d8-0759-480c-9c92-8cd8fe1b5df0', procedural_access_conditions_effective_protection, empirically_contingent).
narrative_ontology:cs_axiom('2c60a9d8-0759-480c-9c92-8cd8fe1b5df0', secondary, definitional_narrowing_cannot_eliminate_substantive_review).
narrative_ontology:cs_axiom_status(definitional_narrowing_cannot_eliminate_substantive_review, holdable).
narrative_ontology:cs_axiom_grounding('2c60a9d8-0759-480c-9c92-8cd8fe1b5df0', definitional_narrowing_cannot_eliminate_substantive_review, conventional).
narrative_ontology:cs_reference_frame('2c60a9d8-0759-480c-9c92-8cd8fe1b5df0', individualized_due_process_determination).
narrative_ontology:cs_drift_state('2c60a9d8-0759-480c-9c92-8cd8fe1b5df0', contemporary_externalization_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('2c60a9d8-0759-480c-9c92-8cd8fe1b5df0', '').
narrative_ontology:cs_kernel_id(refugee_convention_text__procedural_integrity_reading, refugee_convention_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(refugee_convention_text__procedural_integrity_reading, destination_state_executives).
narrative_ontology:constraint_beneficiary(refugee_convention_text__procedural_integrity_reading, unhcr).
narrative_ontology:constraint_victim(refugee_convention_text__procedural_integrity_reading, asylum_seekers_at_the_border).
narrative_ontology:constraint_victim(refugee_convention_text__procedural_integrity_reading, offshore_processing_detainees).
narrative_ontology:constraint_victim(refugee_convention_text__procedural_integrity_reading, first_asylum_host_states).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Runs the asylum procedure, decides who may reach it through visas, carrier sanctions, interception, and offshore transfer, and defends the resulting decisions in domestic courts. Collects the legitimacy of visible compliance with a shared protection norm while keeping practical discretion over how many people are admitted; when a court closes one route it can move processing to another jurisdiction.
narrative_ontology:constraint_stakeholder(refugee_convention_text__procedural_integrity_reading, destination_state_executives, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(refugee_convention_text__procedural_integrity_reading, destination_state_executives, beneficiary).

% Must reach a state's territory or procedure and then establish past persecution or a well-founded fear, often without counsel, in an unfamiliar legal language, while detained or dependent on state accommodation. They carry the waiting, the uncertainty, and the risk of removal if the claim fails; returning is not an option they can choose.
narrative_ontology:constraint_stakeholder(refugee_convention_text__procedural_integrity_reading, asylum_seekers_at_the_border, payer,
    powerless, biographical, trapped, global).

% Are moved to third-country or island facilities where a procedure may exist on paper while counsel, interpreters, independent appeal, and durable status are thin or absent. Whether they are protected depends entirely on whether the guarantees travel with them; where the guarantees do not, they sit formally inside the process and practically outside the safeguard.
narrative_ontology:constraint_stakeholder(refugee_convention_text__procedural_integrity_reading, offshore_processing_detainees, payer,
    powerless, biographical, trapped, regional).

% Supervises implementation, performs status determination where states decline to, publishes interpretive guidance, and depends on states for access, funding, and mandate renewal. The procedural framing strengthens its supervisory role and the arrangement sustains its institutional position, while its access to detention sites and offshore facilities remains discretionary.
narrative_ontology:constraint_stakeholder(refugee_convention_text__procedural_integrity_reading, unhcr, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(refugee_convention_text__procedural_integrity_reading, unhcr, beneficiary).

% Host the large majority of the world's refugees and have no voice in the destination-state access decisions that determine how many arrive. They carry camp, service, and political costs without proportional international contribution, and durable solutions for the people they host depend on other states' procedures.
narrative_ontology:constraint_stakeholder(refugee_convention_text__procedural_integrity_reading, first_asylum_host_states, payer,
    organized, generational, constrained, national).

% Decide individual claims under statutory deadlines and country guidance, with limited time per file and, in some systems, career incentives toward denial. They are the procedure's human face: they can honor it or reduce it to ritual, and they carry the professional risk of a wrong decision without the security that a positive decision confers.
narrative_ontology:constraint_stakeholder(refugee_convention_text__procedural_integrity_reading, immigration_adjudicators_and_rsd_officers, agenda_setter,
    moderate, biographical, constrained, national).

% Have no state that will admit them and often fall outside refugee determination because they cannot show persecution by a state actor or because no country will hear the claim. They would argue that a procedure built on a persecuting-state model leaves them without a forum; they are not in the room where the procedure is designed.
narrative_ontology:constraint_stakeholder(refugee_convention_text__procedural_integrity_reading, stateless_persons_outside_any_procedure, excluded,
    powerless, biographical, trapped, global).

% Review administrative refusals on the law and the record, can quash offshore transfers or unlawful detention, and interpret the Convention text in ways that bind the executive within their jurisdiction. Their reach is national and their remedy is usually procedural rather than substantive: they can order a new hearing without ordering protection.
narrative_ontology:constraint_stakeholder(refugee_convention_text__procedural_integrity_reading, domestic_asylum_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(refugee_convention_text__procedural_integrity_reading, destination_state_executives).
narrative_ontology:fixing_cost_class(refugee_convention_text__procedural_integrity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one shared, defined status-determination procedure so that a person fleeing persecution is not returned at a single officer's discretion, and so that protection duties are allocated by rule among states rather than improvised at each border.
% TRANSFER_FUNCTION: Moves the burden of proof and of waiting onto the claimant, who must reach a procedure, document fear, and absorb delay, detention, and legal cost, and moves protection obligations onto the examining state; destination states convert control over access into legitimacy while first-asylum states absorb hosting costs.
% ABSENT_VOICES: People intercepted at sea or pushed back before registering a claim; detainees offshore without counsel or appeal; stateless persons with no forum; claimants whose cases turn on country guidance they never see. They would argue that a procedure which cannot be reached is not a safeguard, and that process integrity measured at the hearing ignores the gate.
% DISAPPEARANCE_RATIONALE: If the Convention's procedural safeguard vanished overnight, destination states would fall back on unilateral discretion, domestic courts would lose the interpretive anchor for non-refoulement review, UNHCR would lose its supervisory mandate, and regional instruments (OAU 1969, Cartagena 1984, human-rights review) would carry the whole load. People now in procedure would face removal without a hearing, and the states would keep their borders but lose the legitimacy that makes the control governable.
% FOUNDING_PROBLEM: After 1945, millions of displaced people needed a status that no single state would grant unilaterally, and states wanted a common, non-arbitrary basis for deciding whom they must admit and whom they may turn away.
% FOUNDING_PROBLEM_CORROBORATION: UNHCR mandate reporting, domestic court judgments finding unlawful refoulement, and independent refugee-law scholarship outside the beneficiary set attest that arbitrary determination persists. Destination-state executives contest the scope, arguing the problem is now one of irregular movement rather than persecution, and restrictive readings of the same text assert the founding problem was European and historical.
narrative_ontology:disappearance_verdict(refugee_convention_text__procedural_integrity_reading, world_rearranges).
narrative_ontology:founding_problem_status(refugee_convention_text__procedural_integrity_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(refugee_convention_text__procedural_integrity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(refugee_convention_text__procedural_integrity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(refugee_convention_text__procedural_integrity_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(refugee_convention_text__procedural_integrity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(refugee_convention_text__procedural_integrity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(refugee_convention_text__procedural_integrity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. Extractiveness (0.58 at the interval end) is substantial because the arrangement's costs concentrate on claimants and host states while access is controlled by the same executives that adjudicate. Suppression (0.70) is higher still because persistence depends on interception, detention, carrier sanctions, and offshore transfer rather than on claimant preference. Theater (0.42) is moderate: hearings happen and courts do quash decisions, but country guidance, short interviews, and unreviewable access decisions make much procedural activity certification rather than examination. Accessibility collapse (0.50) is partial because regional instruments (OAU 1969, Cartagena 1984), human-rights review, and domestic constitutional law remain live alternatives; resistance (0.62) is substantial because claimants, advocates, courts, and host states contest the arrangement. The claimed type (tangled_rope) is my structural judgment, not a reconciliation with the metrics: there is a genuine coordination function and asymmetric extraction running through the same procedure. All temporal series share one grid (0, 14, 28, 42, 56, 70); suppression_requirement is tracked because the interval's story is precisely enforcement-capacity growth (detention, visas, externalization).
 *
 * PERSPECTIVAL GAP:
 *   From the destination-state executive's seat the arrangement is coordination it administers: a predictable procedure that protects against arbitrariness and shares burdens. From the claimant's seat the same procedure is the gate that decides whether there is any protection at all, and counsel, language, detention, and time are the operative variables. From the host state's seat it is an unfunded obligation. From UNHCR's seat it is a mandate it supervises but cannot enforce. From the court's seat it is an interpretive constraint that binds executive action but rarely reaches access. The engine computes these per-seat divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Destination-state executives and UNHCR are declared beneficiaries: the first collects legitimacy and practical control over access, the second collects mandate and operational standing. Claimants at the border and offshore detainees are declared victims: they bear the costs (delay, detention, legal expense, removal risk) and are trapped because return is not an available option. First-asylum host states are declared victims as well: they bear hosting costs with no voice in the access decisions that allocate them. Courts sit as observers with analytical exit; stateless persons outside any procedure are excluded rather than served. No directionality overrides are declared: the beneficiary/victim declarations plus exit options already encode the asymmetry, and a power-atom override would be too coarse to separate UNHCR's constrained institutional position from the destination executives' arbitrage.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification guards against two mislabels. Treating the Convention as a pure rope would read the coordination function (shared, non-arbitrary status determination) as the whole story and miss that the same procedure allocates access with costs falling on trapped claimants. Treating it as a pure snare would read access control as the whole story and miss that states genuinely give up discretion to adjudicators, courts do quash unlawful decisions, and protection is delivered at scale. Tangled rope holds both: coordination and extraction run through one structure that requires active enforcement. The theater ratio (0.42) marks piton-ward drift without claiming it: if procedural performance continued while substantive review disappeared, the arrangement would become inertial maintenance.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_delta_against_siblings,
    'This constraint is the procedural_integrity_reading of the refugee_convention_text kernel: what would a sibling reading change structurally?',
    'Compile all three readings of the kernel and compare their authored victim sets, beneficiary sets, and directionality for the same seats.',
    'The restrictive_sovereignty_reading would shift victim status toward those excluded by discretion and treat states as full beneficiaries; the expansive_humanitarian_reading would widen the protected class and reduce the threshold''s role. This reading keeps the victim set tied to procedural access and treats states as hybrid beneficiaries.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_delta_against_siblings, conceptual, 'The committer-axis delta between this reading and its siblings.').

omega_variable(
    process_versus_threshold,
    'Is the contested element of the Convention the definitional threshold of ''refugee'' or the integrity of the process that applies it?',
    'Compare outcomes across states with near-identical statutory definitions but different procedural quality (counsel, appeal, time to decision), and across states with different definitions but similar procedure.',
    'If procedure dominates, this reading''s access-dependent victim set is the right one and the sibling readings differ mainly in how they describe state discretion; if the threshold dominates, the expansive or restrictive readings describe the victim set better.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(process_versus_threshold, empirical, 'Locates this reading''s disagreement with its siblings on the process axis rather than the definitional axis.').

omega_variable(
    offshore_procedural_sufficiency,
    'Can externalized processing satisfy procedural integrity without territorial access to the adjudicating state''s courts?',
    'Case-level audit of offshore facilities against a fixed checklist (counsel, interpreter, independent decision-maker, appeal, non-refoulement safeguard, durable status) under UNHCR or supranational court supervision.',
    'Under this reading offshore processing is permissible only with full guarantees; if the guarantees are structurally unattainable offshore, the reading collapses into a territorial-access rule and the offshore detainee class is fully exposed rather than partially protected.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(offshore_procedural_sufficiency, conceptual, 'Whether procedural guarantees are portable to externalized processing.').

omega_variable(
    coordination_versus_legitimation_shell,
    'Is the state-run procedure a genuine coordination function (a shared answer to arbitrary refoulement) or a legitimacy shell over access control?',
    'Measure what the procedure changes: compare recognition and removal rates for claimants with and without counsel, and compare state conduct where courts actively review versus where they defer.',
    'If the procedure changes outcomes, the arrangement is closer to a coordination mechanism with real beneficiaries; if it mostly certifies decisions already taken at the border, the coordination story is cover and the extraction is closer to symmetric.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_versus_legitimation_shell, empirical, 'Whether the procedure does coordinating work or mainly certifies access decisions.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(refugee_convention_text__procedural_integrity_reading, 0, 70).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(refu_tr_t0, refugee_convention_text__procedural_integrity_reading, theater_ratio, 0, 0.14).
narrative_ontology:measurement(refu_tr_t14, refugee_convention_text__procedural_integrity_reading, theater_ratio, 14, 0.19).
narrative_ontology:measurement(refu_tr_t28, refugee_convention_text__procedural_integrity_reading, theater_ratio, 28, 0.25).
narrative_ontology:measurement(refu_tr_t42, refugee_convention_text__procedural_integrity_reading, theater_ratio, 42, 0.32).
narrative_ontology:measurement(refu_tr_t56, refugee_convention_text__procedural_integrity_reading, theater_ratio, 56, 0.38).
narrative_ontology:measurement(refu_tr_t70, refugee_convention_text__procedural_integrity_reading, theater_ratio, 70, 0.42).

% Extraction over time
narrative_ontology:measurement(refu_be_t0, refugee_convention_text__procedural_integrity_reading, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(refu_be_t14, refugee_convention_text__procedural_integrity_reading, base_extractiveness, 14, 0.41).
narrative_ontology:measurement(refu_be_t28, refugee_convention_text__procedural_integrity_reading, base_extractiveness, 28, 0.47).
narrative_ontology:measurement(refu_be_t42, refugee_convention_text__procedural_integrity_reading, base_extractiveness, 42, 0.52).
narrative_ontology:measurement(refu_be_t56, refugee_convention_text__procedural_integrity_reading, base_extractiveness, 56, 0.56).
narrative_ontology:measurement(refu_be_t70, refugee_convention_text__procedural_integrity_reading, base_extractiveness, 70, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(refu_su_t0, refugee_convention_text__procedural_integrity_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(refu_su_t14, refugee_convention_text__procedural_integrity_reading, suppression_requirement, 14, 0.38).
narrative_ontology:measurement(refu_su_t28, refugee_convention_text__procedural_integrity_reading, suppression_requirement, 28, 0.48).
narrative_ontology:measurement(refu_su_t42, refugee_convention_text__procedural_integrity_reading, suppression_requirement, 42, 0.57).
narrative_ontology:measurement(refu_su_t56, refugee_convention_text__procedural_integrity_reading, suppression_requirement, 56, 0.65).
narrative_ontology:measurement(refu_su_t70, refugee_convention_text__procedural_integrity_reading, suppression_requirement, 70, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:affects_constraint(refugee_convention_text__procedural_integrity_reading, refugee_convention_text__restrictive_sovereignty_reading).
narrative_ontology:affects_constraint(refugee_convention_text__procedural_integrity_reading, refugee_convention_text__expansive_humanitarian_reading).

% DUAL FORMULATION NOTE:
% Constraint family: the 1951 Convention is one kernel read three ways. This story (procedural_integrity_reading) locates the contested element in process; the restrictive_sovereignty_reading locates it in sovereign discretion over admission; the expansive_humanitarian_reading locates it in the breadth of the protected categories. Each has its own epsilon, victim set, and stakeholders, and each is a separate constraint rather than a measurement parameter of a single one.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
