% ============================================================================
% CONSTRAINT STORY: ihl_distinction_proportionality__outcomes_based_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ihl_distinction_proportionality__outcomes_based_reading, []).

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
    constraint_indexing:directionality_override/3,
    narrative_ontology:constraint_stakeholder/7,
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
 *   constraint_id: ihl_distinction_proportionality__outcomes_based_reading
 *   human_readable: Outcomes-Based IHL Compliance Standard for Autonomous Weapons (performance-parity reading)
 *   domain: international_humanitarian_law/military_ethics/technology_governance
 *
 * SUMMARY:
 *   This constraint is one reading of the contested kernel
 *   ihl_distinction_proportionality. IHL's distinction and proportionality
 *   obligations, codified in the Geneva Conventions and Additional Protocol
 *   I, must be applied to weapon systems that select and engage targets
 *   without further human involvement. The outcomes_based_reading holds that
 *   those obligations are satisfied whenever an autonomous system
 *   demonstrably achieves distinction and proportionality performance equal
 *   to or exceeding human operators: the law governs outcomes, not means, and
 *   the identity of the decision-maker is legally irrelevant if the
 *   protective result is at least as good. The reading is technology-neutral
 *   on its face, and that neutrality is its genuine coordination function: it
 *   gives states, review boards, and courts one yardstick that does not
 *   require prior agreement on a moral theory of machine decision-making. But
 *   the yardstick is not self-applying. It transfers interpretive authority
 *   from humanitarian-law custodians to the institutions that design,
 *   measure, and classify performance data, and it routes residual risk to
 *   the populations who live where the metrics turn out to be wrong. The
 *   constraint is one constraint with one stable epsilon: the contest among
 *   readings is located in the kernel, not inside this story.
 *
 * KEY AGENTS:
 *   - defense_autonomy_contractors: primary beneficiary (powerful/mobile) - builds the systems and much of the assessment tooling the certification depends on
 *   - military_operators: beneficiary (organized/constrained) - gains operational reach and reduced risk to personnel, bears field legal exposure
 *   - state_weapons_review_authorities: agenda setter (institutional/constrained) - administers the compliance threshold through classified determinations
 *   - humanitarian_law_custodians: primary target (organized/constrained) - holds interpretive authority for what distinction and proportionality mean, loses it to metric controllers
 *   - civilian_populations: primary target (powerless/trapped) - bears metric error with no standing in the review process and no exit
 *   - technology_poor_states: excluded (moderate/constrained) - cannot field or verify the measurement infrastructure the standard presupposes
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ihl_distinction_proportionality__outcomes_based_reading, 0.5).
domain_priors:suppression_score(ihl_distinction_proportionality__outcomes_based_reading, 0.42).
domain_priors:theater_ratio(ihl_distinction_proportionality__outcomes_based_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ihl_distinction_proportionality__outcomes_based_reading, extractiveness, 0.5).
narrative_ontology:constraint_metric(ihl_distinction_proportionality__outcomes_based_reading, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(ihl_distinction_proportionality__outcomes_based_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ihl_distinction_proportionality__outcomes_based_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(ihl_distinction_proportionality__outcomes_based_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ihl_distinction_proportionality__outcomes_based_reading, tangled_rope).
narrative_ontology:human_readable(ihl_distinction_proportionality__outcomes_based_reading, "Outcomes-Based IHL Compliance Standard for Autonomous Weapons (performance-parity reading)").
narrative_ontology:topic_domain(ihl_distinction_proportionality__outcomes_based_reading, "international_humanitarian_law/military_ethics/technology_governance").

domain_priors:requires_active_enforcement(ihl_distinction_proportionality__outcomes_based_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ihl_distinction_proportionality__outcomes_based_reading, '59fc0177-ce48-4207-b835-8b8188f08b16').
narrative_ontology:cs_kernel_codification('59fc0177-ce48-4207-b835-8b8188f08b16', fixed_text).
narrative_ontology:cs_authority_grounding('59fc0177-ce48-4207-b835-8b8188f08b16', expertise).
narrative_ontology:cs_interpretation_layer_present('59fc0177-ce48-4207-b835-8b8188f08b16').
narrative_ontology:cs_reading_relation('59fc0177-ce48-4207-b835-8b8188f08b16', ihl_distinction_proportionality__categorical_prohibition_reading, forecloses).
narrative_ontology:cs_reading_relation('59fc0177-ce48-4207-b835-8b8188f08b16', ihl_distinction_proportionality__human_agency_reading, influences).
narrative_ontology:cs_axiom('59fc0177-ce48-4207-b835-8b8188f08b16', foundational, ihl_governs_outcomes_not_means).
narrative_ontology:cs_axiom_status(ihl_governs_outcomes_not_means, holdable).
narrative_ontology:cs_axiom_grounding('59fc0177-ce48-4207-b835-8b8188f08b16', ihl_governs_outcomes_not_means, conventional).
narrative_ontology:cs_axiom('59fc0177-ce48-4207-b835-8b8188f08b16', foundational, demonstrated_performance_parity_satisfies_human_judgment_requirement).
narrative_ontology:cs_axiom_status(demonstrated_performance_parity_satisfies_human_judgment_requirement, holdable).
narrative_ontology:cs_axiom_grounding('59fc0177-ce48-4207-b835-8b8188f08b16', demonstrated_performance_parity_satisfies_human_judgment_requirement, empirically_contingent).
narrative_ontology:cs_reference_frame('59fc0177-ce48-4207-b835-8b8188f08b16', performance_parity_standard).
narrative_ontology:cs_drift_state('59fc0177-ce48-4207-b835-8b8188f08b16', contemporary_autonomy_debate, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('59fc0177-ce48-4207-b835-8b8188f08b16', '').
narrative_ontology:cs_kernel_id(ihl_distinction_proportionality__outcomes_based_reading, ihl_distinction_proportionality).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ihl_distinction_proportionality__outcomes_based_reading, defense_autonomy_contractors).
narrative_ontology:constraint_beneficiary(ihl_distinction_proportionality__outcomes_based_reading, military_operators).
narrative_ontology:constraint_victim(ihl_distinction_proportionality__outcomes_based_reading, humanitarian_law_custodians).
narrative_ontology:constraint_victim(ihl_distinction_proportionality__outcomes_based_reading, civilian_populations).
narrative_ontology:constraint_vindicates(ihl_distinction_proportionality__outcomes_based_reading, technology_neutrality_of_ihl).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Design, test, and sell autonomous weapon systems and much of the performance-assessment tooling that legal reviewers depend on. An outcome-based legal test rewards demonstrated metrics, so their products can be certified where a means-based rule would have barred them; they sit in the standards bodies that define thresholds and supply much of the data used in review. Exit is easy for them: capital can move to other defense markets or other jurisdictions.
narrative_ontology:constraint_stakeholder(ihl_distinction_proportionality__outcomes_based_reading, defense_autonomy_contractors, beneficiary,
    powerful, biographical, mobile, global).

% Plan and conduct operations, gaining reach and reduced risk to their own personnel when machines handle detection and engagement decisions that would otherwise expose human crews. They carry legal exposure if a metric fails in the field, and their careers depend on review decisions taken inside their own institutions. Leaving the arrangement means accepting a capability gap relative to peers.
narrative_ontology:constraint_stakeholder(ihl_distinction_proportionality__outcomes_based_reading, military_operators, beneficiary,
    organized, biographical, constrained, global).

% Article 36 legal reviewers and procurement offices who decide whether a system's demonstrated performance clears the legal threshold. They set the interpretation in practice through classified determinations that are rarely published. They depend on technical data supplied by developers and on operational judgment from the services, and they cannot readily reject a system the services have already committed to; their determinations are only as good as the metrics they inherit.
narrative_ontology:constraint_stakeholder(ihl_distinction_proportionality__outcomes_based_reading, state_weapons_review_authorities, agenda_setter,
    institutional, generational, constrained, national).

% The ICRC, treaty-interpretation bodies, and humanitarian-law scholars who hold interpretive authority for what distinction and proportionality mean. Under an outcomes test that authority is displaced to whoever controls the numbers; they can object in working-group sessions and journals but cannot compel disclosure of the data or block a determination. They cannot leave the conversation without abandoning the law's protective content.
narrative_ontology:constraint_stakeholder(ihl_distinction_proportionality__outcomes_based_reading, humanitarian_law_custodians, payer,
    organized, generational, constrained, global).

% Bear the consequences when a metric passes but the assessment is wrong: misclassified persons and objects, and proportionality estimates that undercount incidental harm. They have no access to the data that would let them contest a determination, no standing in the process that certifies the systems, and no exit from the areas where the systems operate.
narrative_ontology:constraint_stakeholder(ihl_distinction_proportionality__outcomes_based_reading, civilian_populations, payer,
    powerless, generational, trapped, global).

% Cannot field or independently verify the measurement infrastructure the outcomes test presupposes, so the equal-or-superior-to-human standard is in practice a standard only wealthy militaries can meet. They are present in the treaty forum but absent from the technical conversations where thresholds are set, and they would argue that a performance standard is a capability standard in disguise.
narrative_ontology:constraint_stakeholder(ihl_distinction_proportionality__outcomes_based_reading, technology_poor_states, excluded,
    moderate, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ihl_distinction_proportionality__outcomes_based_reading, defense_autonomy_contractors).
narrative_ontology:fixing_cost_class(ihl_distinction_proportionality__outcomes_based_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Sets one yardstick for legal review of any weapon system: a state, court, or review board can ask whether a system's demonstrated distinction and proportionality performance meets or exceeds what a human operator would achieve, without first agreeing on prohibited categories or on the moral status of machine decision-making. It also keeps the protective goal, civilian survival, as the measured quantity rather than a proxy for it.
% TRANSFER_FUNCTION: Moves interpretive authority over the meaning of distinction and proportionality from humanitarian-law custodians to the institutions that design, measure, and classify performance data; moves certification and market access to defense contractors; and moves the residual risk of metric error onto civilian populations, in exchange for military reach and reduced risk to soldiers.
% ABSENT_VOICES: Civilian populations in the areas where the systems operate have no standing in the review process that certifies them and no access to the data. Technology-poor states are in the treaty forum but not in the technical conversations where thresholds are set. Humanitarian-law custodians are present but not empowered. Those absent would argue that a passing metric is not consent, and that measuring protection is not the same as providing it.
% DISAPPEARANCE_RATIONALE: Weapons-review documentation, contractor test programs, procurement decisions, and state legal positions are organized around a performance-parity test. If it vanished overnight, states would have to fall back on means-based rules (human-control requirements or categorical exclusions), existing certifications would be void, and advantage would shift from autonomy developers toward states with large manned forces.
% FOUNDING_PROBLEM: How to apply IHL's existing distinction and proportionality obligations to weapons that select and engage targets without human involvement, without either prohibiting technologies as such or leaving a protective gap.
% FOUNDING_PROBLEM_CORROBORATION: States attest the problem through their Article 36 review obligations and their statements in multilateral deliberations; the ICRC and humanitarian-law scholars attest it from outside the benefiting set, arguing that it remains live but that the outcomes reading has redefined it as a measurability problem. The only attestation that the outcomes test SOLVES it comes from within the benefiting set (contractors and the militaries that would field the systems) via vendor-supplied performance data; no independent body attests that parity has been demonstrated.
narrative_ontology:disappearance_verdict(ihl_distinction_proportionality__outcomes_based_reading, world_rearranges).
narrative_ontology:founding_problem_status(ihl_distinction_proportionality__outcomes_based_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ihl_distinction_proportionality__outcomes_based_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ihl_distinction_proportionality__outcomes_based_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ihl_distinction_proportionality__outcomes_based_reading, 0.5, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ihl_distinction_proportionality__outcomes_based_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ihl_distinction_proportionality__outcomes_based_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ihl_distinction_proportionality__outcomes_based_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. claimed_type is tangled_rope because the structure contains both a genuine coordination function (one technology-neutral yardstick plus a protective-goal orientation) and asymmetric extraction running through that same structure: metric authority accrues to the parties being certified while interpretive authority and residual risk accrue to custodians and civilians, and the arrangement is held by active enforcement (classified legal review, procurement standards, certification pathways). The metrics are descriptive. Extractiveness 0.50 reflects a real coordination service delivered at a real transfer of authority and risk. Suppression 0.42 is moderate: the alternative readings remain legally live, but the data and the review process are not accessible to anyone outside the certifying institutions. Theater ratio 0.45 because a substantial share of compliance activity is documentation of performance claims rather than independent assessment of them. Accessibility collapse 0.45 because the human-agency and categorical readings are still publicly argued yet are structurally hard to operationalize inside a review process that has already adopted a metric. Resistance 0.55 because the ICRC, humanitarian-law scholars, and a number of states actively contest the reading. The temporal series for base_extractiveness and theater_ratio run on a single shared grid of six time points, so every tracked metric is authored at every examined point; both drift upward as the standard moved from a doctrinal argument to an institutionalized certification pathway. suppression_requirement is deliberately not authored: the enforcement picture is carried by the scalar suppression value, and this narrative does not track an enforcement-capacity change.
 *
 * PERSPECTIVAL GAP:
 *   From the certifying institution's seat the arrangement is a legal obligation being faithfully administered: the standard is technology-neutral, the data is the best available, and rejecting a system the services have already committed to is costly. From the contractor's seat it is a certification moat and a market. From the custodian's seat the same structure is a transfer of interpretive authority: the meaning of the law becomes whatever the metrics say, and the metrics are produced by the parties being judged. From the civilian's seat it is unaccountable risk with no standing to contest. The engine computes these per-seat classifications from power, exit options, and the beneficiary/victim declarations; the divergence is structural, not a matter of anyone's goodwill.
 *
 * DIRECTIONALITY LOGIC:
 *   defense_autonomy_contractors and military_operators are declared beneficiaries, so the constraint subsidizes them (low d, damped toward the beneficiary end): certification expands what they may field, and the standard is one their own data supports. humanitarian_law_custodians and civilian_populations are declared victims, so d sits near the target end: the constraint costs them interpretive standing and safety respectively, and their exits are constrained and trapped. technology_poor_states are excluded rather than targeted: they are neither declared beneficiaries nor victims, and their constrained exit reflects a capability barrier rather than an extraction relation. One override is used: state_weapons_review_authorities hold institutional power and administer the standard, but pure structural derivation from the agenda-setter position would place them near the beneficiary end (d of roughly 0.15); in fact they inherit metrics they cannot verify and cannot readily reject committed programs, so d is overridden upward to 0.35 to express partial capture.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two mislabelings. First, it prevents reading the outcomes test as a pure rope: the coordination function is real, but the beneficiaries are concentrated and the interpretive costs are borne by named parties, so a rope verdict would hide the extraction. Second, it prevents reading it as a pure snare: the test does put civilian protection at the center of the legal question, the alternative readings remain live and publicly argued, and the extraction runs through the coordination structure rather than around it. Whether the mandate has outlived its function is genuinely contested. The founding problem (how to assess the lawfulness of new weapons without categorical prohibition) is live, but the reading's operationalization has drifted from its stated premise (demonstrated performance parity) toward certification on vendor-supplied data. The R5 status is authored live with disappearance verdict world_rearranges, which is consistent: the arrangement organizes real institutions, and the founding problem it addresses has not been shown dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the kernel ihl_distinction_proportionality. Where exactly do the readings diverge structurally: at the level of the legal test itself, or only at the level of remedy and implementation?',
    'Generate the sibling readings (human_agency_reading, categorical_prohibition_reading) as separate constraints and compare their authored victim sets, beneficiary sets, and epsilon values against this one.',
    'If the divergence is at the level of what the legal test IS, the readings are genuinely distinct constraints with distinct epsilon values and must stay decomposed. If the divergence is only about implementation, they are one constraint with a policy parameter and should be merged.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: this constraint instantiates the outcomes_based_reading of kernel ihl_distinction_proportionality; siblings are human_agency_reading and categorical_prohibition_reading.').

omega_variable(
    metric_control_and_validation,
    'Who controls the performance metrics used to certify compliance, and can those metrics be independently validated by parties outside the certifying institutions?',
    'Public disclosure of Article 36 legal-review determinations and independent, non-vendor field testing of autonomous system performance against a defined human baseline.',
    'If metrics remain vendor-supplied and classified, effective extraction is higher than the moderate epsilon suggests and the arrangement tilts toward pure extraction. If independent validation is institutionalized, the coordination reading strengthens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(metric_control_and_validation, empirical, 'Whether the outcomes test is assessed with data the assessed parties do not control.').

omega_variable(
    human_baseline_underdetermination,
    'What is the human operator baseline against which parity is measured, and is it well-defined enough to be a legal threshold?',
    'Comparative studies of human targeting performance under controlled conditions, including error rates for misidentification and for incidental-harm estimation.',
    'If no validated human baseline exists, the outcomes test can neither be satisfied nor failed on its own terms, and the reading collapses back into a means-based test by default.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(human_baseline_underdetermination, empirical, 'Whether equal-or-superior-to-human is a measurable standard or an empty one.').

omega_variable(
    risk_transfer_valuation,
    'How should the residual risk of metric error borne by civilian populations be weighed against the military-efficiency and protective gains the same metrics deliver?',
    'Normative deliberation, not empirical measurement; it requires that the populations bearing the risk have some voice in the deliberation.',
    'Weighting civilian risk heavily places the arrangement nearer a snare; weighting expected protection gain heavily places it nearer a rope. The classification is genuinely open on this axis.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(risk_transfer_valuation, preference, 'Value question: how to trade civilian metric-error risk against military and protective gains.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ihl_distinction_proportionality__outcomes_based_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ihl__tr_t0, ihl_distinction_proportionality__outcomes_based_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(ihl__tr_t6, ihl_distinction_proportionality__outcomes_based_reading, theater_ratio, 6, 0.26).
narrative_ontology:measurement(ihl__tr_t12, ihl_distinction_proportionality__outcomes_based_reading, theater_ratio, 12, 0.32).
narrative_ontology:measurement(ihl__tr_t18, ihl_distinction_proportionality__outcomes_based_reading, theater_ratio, 18, 0.38).
narrative_ontology:measurement(ihl__tr_t24, ihl_distinction_proportionality__outcomes_based_reading, theater_ratio, 24, 0.42).
narrative_ontology:measurement(ihl__tr_t30, ihl_distinction_proportionality__outcomes_based_reading, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(ihl__be_t0, ihl_distinction_proportionality__outcomes_based_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(ihl__be_t6, ihl_distinction_proportionality__outcomes_based_reading, base_extractiveness, 6, 0.34).
narrative_ontology:measurement(ihl__be_t12, ihl_distinction_proportionality__outcomes_based_reading, base_extractiveness, 12, 0.4).
narrative_ontology:measurement(ihl__be_t18, ihl_distinction_proportionality__outcomes_based_reading, base_extractiveness, 18, 0.44).
narrative_ontology:measurement(ihl__be_t24, ihl_distinction_proportionality__outcomes_based_reading, base_extractiveness, 24, 0.48).
narrative_ontology:measurement(ihl__be_t30, ihl_distinction_proportionality__outcomes_based_reading, base_extractiveness, 30, 0.5).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(ihl_distinction_proportionality__outcomes_based_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ihl_distinction_proportionality__outcomes_based_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(ihl_distinction_proportionality__outcomes_based_reading, ihl_distinction_proportionality__human_agency_reading).
narrative_ontology:affects_constraint(ihl_distinction_proportionality__outcomes_based_reading, ihl_distinction_proportionality__categorical_prohibition_reading).

% DUAL FORMULATION NOTE:
% Constraint family: ihl_distinction_proportionality decomposes into three readings of one kernel (outcomes_based, human_agency, categorical_prohibition). Each reading is a separate constraint with its own epsilon, victim set, and type; they are linked rather than averaged into one story. The outcomes reading influences the human-agency reading's legitimacy conditions by reframing human control as a means question, and it forecloses the categorical reading's core premise that performance can never justify what is per se prohibited.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(ihl_distinction_proportionality__outcomes_based_reading, institutional, 0.35).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
