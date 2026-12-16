% ============================================================================
% CONSTRAINT STORY: state_commitment_installation_mechanism__endogenous_climb_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_commitment_installation_mechanism__endogenous_climb_reading, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: state_commitment_installation_mechanism__endogenous_climb_reading
 *   human_readable: Endogenous Fringe-to-Center Commitment Legitimation
 *   domain: historical_sociology/state_formation/cultural_authority
 *
 * SUMMARY:
 *   A legitimacy pathway in which new state commitments originate at
 *   institutional fringes, are tested through public demonstration, and are
 *   gradually adopted by apex authorities. The reading treats legitimacy as
 *   earned from the periphery rather than conferred from the center, while
 *   acknowledging that apex institutions retain certification power and often
 *   resist novel commitments until their superiority is established.
 *
 * KEY AGENTS:
 *   - fringe_commitment_advocates: primary beneficiary and validation-cost bearer (moderate/constrained) â carries new commitments from the margins.
 *   - grassroots_advocacy_networks: organized beneficiary (organized/constrained) â supplies coalition labor and public evidence.
 *   - apex_credentialing_institutions: agenda setter and gatekeeper (institutional/mobile) â certifies, resists, and can absorb commitments.
 *   - peripheral_publics_affected_by_commitments: excluded seat (powerless/trapped) â bears consequences without being part of the demonstration.
 *   - comparative_historical_sociologists: analytical observer (analytical/analytical) â reconstructs adoption sequences.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_commitment_installation_mechanism__endogenous_climb_reading, 0.28).
domain_priors:suppression_score(state_commitment_installation_mechanism__endogenous_climb_reading, 0.18).
domain_priors:theater_ratio(state_commitment_installation_mechanism__endogenous_climb_reading, 0.15).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_commitment_installation_mechanism__endogenous_climb_reading, extractiveness, 0.28).
narrative_ontology:constraint_metric(state_commitment_installation_mechanism__endogenous_climb_reading, suppression_requirement, 0.18).
narrative_ontology:constraint_metric(state_commitment_installation_mechanism__endogenous_climb_reading, theater_ratio, 0.15).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_commitment_installation_mechanism__endogenous_climb_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(state_commitment_installation_mechanism__endogenous_climb_reading, resistance, 0.65).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_commitment_installation_mechanism__endogenous_climb_reading, rope).
narrative_ontology:human_readable(state_commitment_installation_mechanism__endogenous_climb_reading, "Endogenous Fringe-to-Center Commitment Legitimation").
narrative_ontology:topic_domain(state_commitment_installation_mechanism__endogenous_climb_reading, "historical_sociology/state_formation/cultural_authority").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_commitment_installation_mechanism__endogenous_climb_reading, 'b3b5983c-6a35-4e6e-b5b6-0a1dab1b6606').
narrative_ontology:cs_kernel_codification('b3b5983c-6a35-4e6e-b5b6-0a1dab1b6606', distributed).
narrative_ontology:cs_authority_grounding('b3b5983c-6a35-4e6e-b5b6-0a1dab1b6606', practice).
narrative_ontology:cs_interpretation_layer_present('b3b5983c-6a35-4e6e-b5b6-0a1dab1b6606').
narrative_ontology:cs_reading_relation('b3b5983c-6a35-4e6e-b5b6-0a1dab1b6606', state_commitment_installation_mechanism__exogenous_imposition_reading, coexists_with).
narrative_ontology:cs_reading_relation('b3b5983c-6a35-4e6e-b5b6-0a1dab1b6606', state_commitment_installation_mechanism__hybrid_cascade_reading, influences).
narrative_ontology:cs_axiom('b3b5983c-6a35-4e6e-b5b6-0a1dab1b6606', foundational, peripheral_demonstration_is_the_legitimacy_source).
narrative_ontology:cs_axiom_status(peripheral_demonstration_is_the_legitimacy_source, holdable).
narrative_ontology:cs_axiom_grounding('b3b5983c-6a35-4e6e-b5b6-0a1dab1b6606', peripheral_demonstration_is_the_legitimacy_source, empirically_contingent).
narrative_ontology:cs_axiom('b3b5983c-6a35-4e6e-b5b6-0a1dab1b6606', secondary, gradual_adoption_outperforms_mandated_installation).
narrative_ontology:cs_axiom_status(gradual_adoption_outperforms_mandated_installation, holdable).
narrative_ontology:cs_axiom_grounding('b3b5983c-6a35-4e6e-b5b6-0a1dab1b6606', gradual_adoption_outperforms_mandated_installation, instrumental).
narrative_ontology:cs_created_at('b3b5983c-6a35-4e6e-b5b6-0a1dab1b6606', '').
narrative_ontology:cs_kernel_id(state_commitment_installation_mechanism__endogenous_climb_reading, state_commitment_installation_mechanism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_commitment_installation_mechanism__endogenous_climb_reading, fringe_commitment_advocates).
narrative_ontology:constraint_beneficiary(state_commitment_installation_mechanism__endogenous_climb_reading, grassroots_advocacy_networks).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(state_commitment_installation_mechanism__endogenous_climb_reading, fringe_commitment_advocates).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Carry new policy commitments from the margins into public argument. They gain a route to influence when their commitments demonstrate superiority, but they bear the costs of evidence-gathering, coalition-building, and waiting through gradual adoption. Leaving the pathway means abandoning the most legitimate route available to them.
narrative_ontology:constraint_stakeholder(state_commitment_installation_mechanism__endogenous_climb_reading, fringe_commitment_advocates, beneficiary,
    moderate, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(state_commitment_installation_mechanism__endogenous_climb_reading, fringe_commitment_advocates, payer).

% Supply coalition labor, local testimony, and public evidence for fringe commitments. They benefit when a commitment climbs into state practice, though their organizations often dissolve or are absorbed once adoption occurs. Their alternatives are local-only influence or exit into private advocacy.
narrative_ontology:constraint_stakeholder(state_commitment_installation_mechanism__endogenous_climb_reading, grassroots_advocacy_networks, beneficiary,
    organized, biographical, constrained, national).

% Control the gates through which novel commitments must pass. They resist unfamiliar commitments, demand evidence, and retain authority to certify, dilute, or absorb them. Their position lets them set the procedural terms of demonstration, though they cannot easily ignore a commitment that has already demonstrated superiority.
narrative_ontology:constraint_stakeholder(state_commitment_installation_mechanism__endogenous_climb_reading, apex_credentialing_institutions, agenda_setter,
    institutional, generational, mobile, national).

% Live with the commitments being validated. They are rarely seated in the demonstration or certification process; their objections are treated as local knowledge rather than as evidence of superiority. They bear consequences without an effective exit from the resulting arrangements.
narrative_ontology:constraint_stakeholder(state_commitment_installation_mechanism__endogenous_climb_reading, peripheral_publics_affected_by_commitments, excluded,
    powerless, biographical, trapped, local).

% Reconstruct adoption sequences across cases and compare endogenous, exogenous, and hybrid accounts. They see both the fringe-origin pattern and the apex gatekeeping that decides whether the pattern is certified. Their seat is analytical: neither collecting from nor paying the constraint.
narrative_ontology:constraint_stakeholder(state_commitment_installation_mechanism__endogenous_climb_reading, comparative_historical_sociologists, observer,
    analytical, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared evidentiary path for evaluating novel state commitments without requiring every adoption to rest on sovereign fiat; fringe actors generate and test commitments, apex institutions certify them.
% TRANSFER_FUNCTION: Moves legitimacy, evidence, and administrative authority from fringe advocates and grassroots networks toward apex credentialing institutions; the fringe supplies demonstration labor, the apex supplies certification and resources.
% ABSENT_VOICES: Peripheral publics affected by the commitments are largely absent from the demonstration and certification process. They would ask whose superiority is being measured and would object that local costs are excluded from the evidence.
% DISAPPEARANCE_RATIONALE: Without the climb pathway, novel commitments would depend on fiat, patronage, or coercion; fringe advocates would lose a legitimate route to influence, apex institutions would regain unchecked installation authority, and adoption would become more abrupt and less evidence-based.
% FOUNDING_PROBLEM: How can a state adopt novel commitments without either freezing on inherited arrangements or legitimizing every innovation by raw sovereign mandate?
% FOUNDING_PROBLEM_CORROBORATION: Comparative historical sociologists and archival studies of policy diffusion, outside the beneficiary set, document repeated fringe-to-center sequences in social insurance, suffrage, and environmental regulation. Apex institutions themselves attest the need for demonstrated superiority, though they dispute how much weight fringe validation should carry.
narrative_ontology:disappearance_verdict(state_commitment_installation_mechanism__endogenous_climb_reading, world_rearranges).
narrative_ontology:founding_problem_status(state_commitment_installation_mechanism__endogenous_climb_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_commitment_installation_mechanism__endogenous_climb_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(state_commitment_installation_mechanism__endogenous_climb_reading, 'none', 1).
narrative_ontology:epsilon_provenance(state_commitment_installation_mechanism__endogenous_climb_reading, 0.28, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_commitment_installation_mechanism__endogenous_climb_reading_tests).
:- end_tests(state_commitment_installation_mechanism__endogenous_climb_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed rope because the mechanism's primary function is coordinating how novel state commitments are evaluated and admitted: it supplies a shared evidentiary path that reduces arbitrary imposition. The metrics are moderately extractive (0.28) rather than pure coordination because the burden of demonstration falls unevenly on fringe advocates; suppression is low (0.18) because participation is not coerced; resistance is high (0.65) because apex incumbents defend existing arrangements; accessibility collapse is moderate (0.35) because alternative legitimating paths such as fiat, patronage, and coercive imposition remain available; theater is low (0.15) because the evidentiary function is mostly real, though it rises as certification procedures become ritualized. The measurement series use one shared time grid and show gradual adoption rather than a step change.
 *
 * PERSPECTIVAL GAP:
 *   From the fringe seat, the pathway is an opening: it converts marginal commitments into candidates for state adoption. From the apex seat, the same pathway is a legitimacy test that constrains arbitrary authority and may threaten incumbent commitments. From peripheral publics, it is a conversation about them conducted without them. The engine should compute these seats differently from the authored structural data: fringe advocates sit near the beneficiary end, apex institutions sit as agenda setters with mixed exposure, and peripheral publics are excluded rather than coordinated.
 *
 * DIRECTIONALITY LOGIC:
 *   Fringe commitment advocates and grassroots advocacy networks are declared beneficiaries because the pathway gives their commitments a route to state adoption; the advocates also bear validation costs, which is why their secondary role is payer. Apex credentialing institutions are agenda setters, not beneficiaries: they control certification and resist, but they do not collect legitimacy in the same way. Peripheral publics are excluded: they bear consequences without a seat. No directionality override is needed because the beneficiary declarations plus exit options already distinguish these positions.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem remains live: states still need non-arbitrary ways to adopt novel commitments. The pathway is not mandatrophic at this stage, but it has a drift risk: if demonstration becomes purely performative while apex institutions continue to install commitments by mandate, the constraint would move toward a piton-like shell. The rising theater series is a modest warning, not a verdict.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'Which installation mechanism actually governs state commitments: endogenous climb from the fringe, exogenous imposition from the apex, or hybrid cascade?',
    'Matched comparative process-tracing across state-commitment cases, coding where the commitment was first articulated, who supplied the evidence, and which seat certified it.',
    'If exogenous imposition dominates, the beneficiary structure reverses and apex institutions become the primary beneficiaries; this reading''s directionality assignments would need to be re-authored under the sibling reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'This constraint is one reading of kernel state_commitment_installation_mechanism; sibling readings are exogenous_imposition_reading and hybrid_cascade_reading.').

omega_variable(
    superiority_standard_capture,
    'Who defines demonstrated superiority in practice?',
    'Audit the evidentiary standards, peer-review venues, and certification criteria used to admit fringe commitments; compare the weights assigned to fringe-generated evidence versus apex-generated evidence.',
    'If apex institutions control the standard, fringe advocates may be payers who supply validation labor while apex institutions capture legitimacy; the constraint would move from rope toward tangled_rope or snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(superiority_standard_capture, empirical, 'Whether the superiority test is independent of apex gatekeeping.').

omega_variable(
    fringe_beneficiary_or_burden_bearer,
    'Are fringe actors net beneficiaries of the climb pathway or bearers of its validation costs?',
    'Longitudinal measurement of fringe advocates'' resource expenditure, policy success, and retention of authorship after adoption.',
    'If costs dominate and authorship is stripped, the beneficiary declaration understates extraction and the reading''s directionality for fringe actors should shift toward target.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(fringe_beneficiary_or_burden_bearer, empirical, 'Whether the fringe is served by the pathway or used by it.').

omega_variable(
    apex_resistance_or_cooptation,
    'Does apex resistance reflect genuine gatekeeping or eventual co-optation of fringe commitments?',
    'Trace adopted commitments after certification: whether they retain fringe design features or are diluted to match incumbent interests.',
    'Co-optation would support a capture reading in which apex institutions are the real beneficiaries; genuine gatekeeping would support a coordination reading.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(apex_resistance_or_cooptation, empirical, 'Whether apex resistance is overcome or merely reframed.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_commitment_installation_mechanism__endogenous_climb_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, state_commitment_installation_mechanism__endogenous_climb_reading, theater_ratio, 0, 0.04).
narrative_ontology:measurement(stat_tr_t6, state_commitment_installation_mechanism__endogenous_climb_reading, theater_ratio, 6, 0.06).
narrative_ontology:measurement(stat_tr_t12, state_commitment_installation_mechanism__endogenous_climb_reading, theater_ratio, 12, 0.09).
narrative_ontology:measurement(stat_tr_t18, state_commitment_installation_mechanism__endogenous_climb_reading, theater_ratio, 18, 0.11).
narrative_ontology:measurement(stat_tr_t24, state_commitment_installation_mechanism__endogenous_climb_reading, theater_ratio, 24, 0.13).
narrative_ontology:measurement(stat_tr_t30, state_commitment_installation_mechanism__endogenous_climb_reading, theater_ratio, 30, 0.15).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, state_commitment_installation_mechanism__endogenous_climb_reading, base_extractiveness, 0, 0.08).
narrative_ontology:measurement(stat_be_t6, state_commitment_installation_mechanism__endogenous_climb_reading, base_extractiveness, 6, 0.13).
narrative_ontology:measurement(stat_be_t12, state_commitment_installation_mechanism__endogenous_climb_reading, base_extractiveness, 12, 0.18).
narrative_ontology:measurement(stat_be_t18, state_commitment_installation_mechanism__endogenous_climb_reading, base_extractiveness, 18, 0.22).
narrative_ontology:measurement(stat_be_t24, state_commitment_installation_mechanism__endogenous_climb_reading, base_extractiveness, 24, 0.25).
narrative_ontology:measurement(stat_be_t30, state_commitment_installation_mechanism__endogenous_climb_reading, base_extractiveness, 30, 0.28).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(state_commitment_installation_mechanism__endogenous_climb_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(state_commitment_installation_mechanism__endogenous_climb_reading, identity_coordination).
narrative_ontology:affects_constraint(state_commitment_installation_mechanism__endogenous_climb_reading, state_commitment_installation_mechanism__exogenous_imposition_reading).
narrative_ontology:affects_constraint(state_commitment_installation_mechanism__endogenous_climb_reading, state_commitment_installation_mechanism__hybrid_cascade_reading).

% DUAL FORMULATION NOTE:
% Constraint family for state_commitment_installation_mechanism: this endogenous-climb reading is linked to the exogenous-imposition and hybrid-cascade readings because they share a kernel but assign different legitimacy sources, beneficiary structures, and epsilon values.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
