% ============================================================================
% CONSTRAINT STORY: digital_money_emergence_boundary__conceptualization_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_digital_money_emergence_boundary__conceptualization_reading, []).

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
 *   constraint_id: digital_money_emergence_boundary__conceptualization_reading
 *   human_readable: Digital Money Emergence Boundary (Conceptualization Reading)
 *   domain: economic/monetary/technological
 *
 * SUMMARY:
 *   Digital money's origin is a contested boundary rather than a datable
 *   event. This reading places emergence at the moment the thing became
 *   theoretically thinkable: the 1960s telecommunications advances that made
 *   value-bearing signals conceivable, and David Chaum's 1982-1985
 *   formalizations of blind signatures, digital cash, and untraceable
 *   payment. On this reading a monetary instrument exists as soon as its
 *   possibility space is described rigorously enough to support a research
 *   program, even if no one holds any of it. The constraint described here is
 *   the boundary criterion itself and the community that maintains it: the
 *   cryptography research community, whose priority claims are the concrete
 *   stake in fixing the boundary as early as possible. Its structural cost
 *   falls on payment systems engineers and commercial builders, whose work
 *   the boundary reclassifies as implementation rather than emergence.
 *
 * KEY AGENTS:
 *   - - academic_cryptography_community: primary collector of the boundary's benefits and its canon administrator (organized/constrained)
 *   - - monetary_history_establishment: canon keeper across journals, textbooks, and central bank histories (institutional/constrained)
 *   - - payment_systems_engineers: bear the cost, since their work is periodized as deployment rather than emergence (moderate/constrained)
 *   - - later_digital_currency_builders: inherit and market the lineage while being measured against it (powerful/mobile)
 *   - - unbanked_and_cash_dependent_populations: outside the conversation entirely (powerless/trapped)
 *   - - central_bank_monetary_authorities: analytical observers with their own stake in the chronology (institutional/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(digital_money_emergence_boundary__conceptualization_reading, 0.42).
domain_priors:suppression_score(digital_money_emergence_boundary__conceptualization_reading, 0.35).
domain_priors:theater_ratio(digital_money_emergence_boundary__conceptualization_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(digital_money_emergence_boundary__conceptualization_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(digital_money_emergence_boundary__conceptualization_reading, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(digital_money_emergence_boundary__conceptualization_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(digital_money_emergence_boundary__conceptualization_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(digital_money_emergence_boundary__conceptualization_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(digital_money_emergence_boundary__conceptualization_reading, tangled_rope).
narrative_ontology:human_readable(digital_money_emergence_boundary__conceptualization_reading, "Digital Money Emergence Boundary (Conceptualization Reading)").
narrative_ontology:topic_domain(digital_money_emergence_boundary__conceptualization_reading, "economic/monetary/technological").

domain_priors:requires_active_enforcement(digital_money_emergence_boundary__conceptualization_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(digital_money_emergence_boundary__conceptualization_reading, '0fb9fea9-63ad-45ff-9ea4-e1ff44f42167').
narrative_ontology:cs_kernel_codification('0fb9fea9-63ad-45ff-9ea4-e1ff44f42167', distributed).
narrative_ontology:cs_authority_grounding('0fb9fea9-63ad-45ff-9ea4-e1ff44f42167', expertise).
narrative_ontology:cs_interpretation_layer_present('0fb9fea9-63ad-45ff-9ea4-e1ff44f42167').
narrative_ontology:cs_reading_relation('0fb9fea9-63ad-45ff-9ea4-e1ff44f42167', digital_money_emergence_boundary__infrastructure_reading, influences).
narrative_ontology:cs_reading_relation('0fb9fea9-63ad-45ff-9ea4-e1ff44f42167', digital_money_emergence_boundary__consumer_holdings_reading, coexists_with).
narrative_ontology:cs_axiom('0fb9fea9-63ad-45ff-9ea4-e1ff44f42167', foundational, emergence_requires_conceivability_not_instantiation).
narrative_ontology:cs_axiom_status(emergence_requires_conceivability_not_instantiation, holdable).
narrative_ontology:cs_axiom_grounding('0fb9fea9-63ad-45ff-9ea4-e1ff44f42167', emergence_requires_conceivability_not_instantiation, conventional).
narrative_ontology:cs_axiom('0fb9fea9-63ad-45ff-9ea4-e1ff44f42167', secondary, potential_money_belongs_in_monetary_analysis).
narrative_ontology:cs_axiom_status(potential_money_belongs_in_monetary_analysis, holdable).
narrative_ontology:cs_axiom_grounding('0fb9fea9-63ad-45ff-9ea4-e1ff44f42167', potential_money_belongs_in_monetary_analysis, instrumental).
narrative_ontology:cs_reference_frame('0fb9fea9-63ad-45ff-9ea4-e1ff44f42167', conceptual_primacy_framework).
narrative_ontology:cs_drift_state('0fb9fea9-63ad-45ff-9ea4-e1ff44f42167', contemporary_crypto_native_era, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('0fb9fea9-63ad-45ff-9ea4-e1ff44f42167', '').
narrative_ontology:cs_kernel_id(digital_money_emergence_boundary__conceptualization_reading, digital_money_emergence_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(digital_money_emergence_boundary__conceptualization_reading, academic_cryptography_community).
narrative_ontology:constraint_beneficiary(digital_money_emergence_boundary__conceptualization_reading, later_digital_currency_builders).
narrative_ontology:constraint_victim(digital_money_emergence_boundary__conceptualization_reading, payment_systems_engineers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(digital_money_emergence_boundary__conceptualization_reading, later_digital_currency_builders).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Develops the formalisms (blind signatures, untraceable payment, digital cash) that this boundary treats as the moment of emergence, and administers the boundary through peer review, citation practice, and keynote circuits. Its concrete stake is priority: the earlier the boundary, the more of the subsequent history is credited to its ideas, and the more grant money and prestige flow toward theory rather than implementation.
narrative_ontology:constraint_stakeholder(digital_money_emergence_boundary__conceptualization_reading, academic_cryptography_community, beneficiary,
    organized, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(digital_money_emergence_boundary__conceptualization_reading, academic_cryptography_community, agenda_setter).

% Curates the chronology in journals, textbooks, central bank histories, and museum exhibits. It does not collect the priority itself; it adjudicates among competing periodizations and sustains the citation apparatus that keeps one of them canonical. Individual members could change fields, but the canon they teach binds their own work.
narrative_ontology:constraint_stakeholder(digital_money_emergence_boundary__conceptualization_reading, monetary_history_establishment, agenda_setter,
    institutional, generational, constrained, global).

% Build and operate the actual transfer systems (card networks, clearing houses, settlement software) that the boundary places on the deployment side of the line. They bear the credit cost of that placement: their work is legible as applied implementation of ideas attributed elsewhere, which shapes promotions, publications, and who is remembered.
narrative_ontology:constraint_stakeholder(digital_money_emergence_boundary__conceptualization_reading, payment_systems_engineers, payer,
    moderate, biographical, constrained, global).

% Operate the modern digital asset industry, which markets the lineage narrative while its flagship architecture rejects the trusted issuer the canonical formalization presupposed. They draw legitimacy from the early boundary and are also measured against it, since any claim to novelty must be positioned relative to 1985.
narrative_ontology:constraint_stakeholder(digital_money_emergence_boundary__conceptualization_reading, later_digital_currency_builders, beneficiary,
    powerful, biographical, mobile, global).
narrative_ontology:stakeholder_secondary_role(digital_money_emergence_boundary__conceptualization_reading, later_digital_currency_builders, payer).

% Live with the consequences of digital money's diffusion while appearing nowhere in its origin story: no seat in the historiography, no part in the priority claims, and little capacity to contest the narrative that describes their monetary future. Their daily experience of cash, remittances, and exclusion is the material the periodization silently organizes.
narrative_ontology:constraint_stakeholder(digital_money_emergence_boundary__conceptualization_reading, unbanked_and_cash_dependent_populations, excluded,
    powerless, biographical, trapped, local).

% Observe and periodically adopt the chronology in their own research on electronic money and central bank digital currency. They have a stake in which boundary is canonical: an early conceptual boundary keeps digital money inside a lineage of representational money that central banks already govern, while a holdings boundary describes a shift in who holds money that is less flattering to their authority. They can analyze and reframe but do not set the academic canon.
narrative_ontology:constraint_stakeholder(digital_money_emergence_boundary__conceptualization_reading, central_bank_monetary_authorities, observer,
    institutional, civilizational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(digital_money_emergence_boundary__conceptualization_reading, academic_cryptography_community).
narrative_ontology:fixing_cost_class(digital_money_emergence_boundary__conceptualization_reading, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a shared chronology and vocabulary for a genuinely ambiguous historical transition, so that cryptography, monetary economics, and financial history can refer to the same event and compare claims; it also fixes a causal baseline (concept, then prototype, then deployment) that later research and policy can build on.
% TRANSFER_FUNCTION: Moves priority, citation credit, prestige, and grant access toward the theoretical research community and its canonical figures, and moves the same goods away from applied builders and non-canonical contributors; in exchange it gives everyone else a usable timeline.
% ABSENT_VOICES: Unbanked and cash-dependent populations, whose experience of money is re-described by others; payment engineers, present only as an implementation category; and non-anglophone e-money developers, whose work sits outside the citation network. The first group has no seat at all in the origin literature.
% DISAPPEARANCE_RATIONALE: The technology and the payments themselves would not change at all, but the priority structure, textbook canon, anniversary and museum narratives, and the flow of grants and keynotes would reorganize within a decade: a different community would be credited, and the industry's lineage marketing would need a new story.
% FOUNDING_PROBLEM: By the early 1980s digital money was a scattered set of intuitions across cryptography, banking, and telecommunications, with no shared chronology or definition, so claims about 'the first digital money' could not be compared across fields and the intellectual preconditions of later systems were invisible in the historical record.
% FOUNDING_PROBLEM_CORROBORATION: Monetary historians and central bank researchers outside the cryptography community attest that the boundary is genuinely contested, since their own periodizations place it later; no party outside the benefiting set attests that 1985 marks emergence. The cryptography community's own account is the only source for the priority claim, which is precisely why it is not corroboration.
narrative_ontology:disappearance_verdict(digital_money_emergence_boundary__conceptualization_reading, world_rearranges).
narrative_ontology:founding_problem_status(digital_money_emergence_boundary__conceptualization_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(digital_money_emergence_boundary__conceptualization_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(digital_money_emergence_boundary__conceptualization_reading, 'none', 1).
narrative_ontology:epsilon_provenance(digital_money_emergence_boundary__conceptualization_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(digital_money_emergence_boundary__conceptualization_reading_tests).
:- end_tests(digital_money_emergence_boundary__conceptualization_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. The boundary criterion is claimed as tangled_rope: it performs a real coordination function (a shared chronology across cryptography, banking history, and economics) and it confers asymmetric priority benefits on the community that administers it, which requires active maintenance through peer review and canon formation. The metrics describe what the arrangement does rather than restating the claim. Extractiveness (0.42) is moderate: what transfers is prestige, citation credit, and grant access rather than material expropriation, but the transfer runs consistently one direction. Suppression (0.35) is modest: no one is coerced into a periodization, though a dissenting boundary meets real editorial and citation friction. Accessibility collapse (0.35) is low because a historian can adopt a different boundary in an afternoon. Resistance (0.55) is moderate-high because the sibling readings are live, publicly held positions with their own constituencies. Theater ratio (0.45) is elevated: anniversaries, 'father of digital cash' narratives, museum vitrines, and origin-story keynotes make up a large share of the visible activity of maintaining the boundary. Temporal series share one grid (0, 10, 20, 30, 40, 50, 60, running 1965-2025) so every tracked metric has an honest value at every examined point, and the final values coincide with the base_properties scalars. The coordination type is declared information_standard because the primary function is a shared classification; the identity function (who counts as a pioneer) is real but secondary and is handled by the priority analysis rather than by a second type.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is structural. From the cryptography community's position the boundary is a neutral description of intellectual history and the arrangement reads as coordination it built. From the payment engineer's position the identical boundary is a credit-allocation device that sorts their labor into a category defined by the absence of originality, so the same facts read as an imposed account. From the unbanked populations' position neither account is visible at all: they are not in the conversation, and their experience enters the literature only as aggregate. From the central bank's position the boundary is a policy-relevant framing to adopt or ignore. The engine computes these divergences from the declared power and exit data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The academic cryptography community (organized, constrained exit) and the later digital currency builders (powerful, mobile) collect from the arrangement and sit toward the beneficiary end, the builders nearer the middle because the lineage both legitimizes and constrains them. Payment systems engineers are the declared target: they bear the cost of being periodized as implementation and cannot exit the classification because it is embedded in the record of their profession. Unbanked populations are not in the derivation at all; they are excluded from the conversation, which is a different structural fact from being a payer. Central banks are analytical: they neither collect from nor pay for the boundary.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents a collapse in both directions. Reading the boundary as pure coordination would ignore the consistent priority gradient and the way the earliest boundary maximizes one community's share of the credit. Reading it as pure extraction would ignore that alternative periodizations are publicly held and have not been suppressed: the infrastructure and consumer readings are live, which is not what an extraction-only arrangement looks like. Tangled rope records both: a genuine coordination service and an asymmetric benefit riding on the same structure. If the priority gradient were shown to be doing the persistence work (see the priority_claim_capture omega), the extraction component would rise; if a multi-boundary convention were adopted and the canon did not resist it, the coordination side would dominate.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_boundary_underdetermination,
    'The kernel digital_money_emergence_boundary admits at least three defensible boundaries (thinkability, transfer infrastructure, consumer holdings); what evidence would select among them?',
    'Specify the analytical purpose the periodization serves (causal explanation of the technology, regulatory history, welfare history) and check which boundary serves it best; the sibling readings are the natural comparison set.',
    'If the purpose is causal explanation, this reading governs and the siblings describe diffusion; if the purpose is regulatory or welfare history, the holdings reading governs and this reading becomes prologue. The authored metrics for this story stand either way, but the reading''s authority over the kernel does not.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_boundary_underdetermination, conceptual, 'Which boundary of digital money emergence is correct depends on the purpose the periodization serves.').

omega_variable(
    potential_money_aggregate_membership,
    'Should ''potential money'' that is theoretically possible but not in circulation be counted in monetary aggregates (M4/M5), as this reading implies?',
    'Audit central bank aggregate construction: aggregates count instruments actually held by money holders, and research prototypes are excluded by construction. Compare how e-money and CBDC are treated in national aggregates.',
    'If potential money cannot belong in aggregates, this reading describes intellectual history rather than monetary history, which weakens its claim on the kernel and pushes the boundary later.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(potential_money_aggregate_membership, conceptual, 'Whether theoretical possibility counts as monetary existence for aggregate purposes.').

omega_variable(
    priority_claim_capture,
    'How much of the conceptualization boundary''s persistence is explained by the priority claims it assigns to a specific research community rather than by its analytical superiority?',
    'Compare periodizations adopted in fields with different priority structures (banking history, consumer finance, cryptography) and observe where the boundary shifts with funding and prestige rather than with evidence.',
    'If capture is high, the extraction component is larger than authored and the constraint moves toward snare; if low, it moves toward rope.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(priority_claim_capture, empirical, 'Whether the boundary is maintained by analysis or by priority capture.').

omega_variable(
    telecom_precondition_attribution,
    'Did 1960s telecommunications advances actually make digital money thinkable, or is that causal story retrofitted to give this reading a longer pedigree?',
    'Archival work on early electronic funds transfer and cryptography texts: which ideas were articulable before 1970 and which required later formalisms. Compare parallel developments in Japan and Europe.',
    'If the telecom claim is retrofitted, the boundary should move to 1982-1985 and the priority claim narrows; the authored metrics do not change, but the narrative legitimacy does.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(telecom_precondition_attribution, empirical, 'Whether the 1960s preamble is causal or retrospective.').

omega_variable(
    authority_framing_underdetermination,
    'Is the authority for this boundary best modeled as expertise (peer-reviewed scholarly consensus) or as distributed (multiple communities producing competing readings with no adjudicator)?',
    'Observe whether disputes over the boundary are actually settled by any body (a journal, an encyclopedia of money, a central bank history) or persist in parallel literatures.',
    'Under expertise framing with an interpretation layer, drift is absorbed quietly and the boundary looks stable; under distributed framing, the three readings are the normal state and the drift profile should read as contested rather than as repudiation pressure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(authority_framing_underdetermination, conceptual, 'Framing choice for the authority structure of the periodization.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(digital_money_emergence_boundary__conceptualization_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(digi_tr_t0, digital_money_emergence_boundary__conceptualization_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(digi_tr_t10, digital_money_emergence_boundary__conceptualization_reading, theater_ratio, 10, 0.14).
narrative_ontology:measurement(digi_tr_t20, digital_money_emergence_boundary__conceptualization_reading, theater_ratio, 20, 0.18).
narrative_ontology:measurement(digi_tr_t30, digital_money_emergence_boundary__conceptualization_reading, theater_ratio, 30, 0.24).
narrative_ontology:measurement(digi_tr_t40, digital_money_emergence_boundary__conceptualization_reading, theater_ratio, 40, 0.31).
narrative_ontology:measurement(digi_tr_t50, digital_money_emergence_boundary__conceptualization_reading, theater_ratio, 50, 0.38).
narrative_ontology:measurement(digi_tr_t60, digital_money_emergence_boundary__conceptualization_reading, theater_ratio, 60, 0.45).

% Extraction over time
narrative_ontology:measurement(digi_be_t0, digital_money_emergence_boundary__conceptualization_reading, base_extractiveness, 0, 0.18).
narrative_ontology:measurement(digi_be_t10, digital_money_emergence_boundary__conceptualization_reading, base_extractiveness, 10, 0.22).
narrative_ontology:measurement(digi_be_t20, digital_money_emergence_boundary__conceptualization_reading, base_extractiveness, 20, 0.26).
narrative_ontology:measurement(digi_be_t30, digital_money_emergence_boundary__conceptualization_reading, base_extractiveness, 30, 0.3).
narrative_ontology:measurement(digi_be_t40, digital_money_emergence_boundary__conceptualization_reading, base_extractiveness, 40, 0.34).
narrative_ontology:measurement(digi_be_t50, digital_money_emergence_boundary__conceptualization_reading, base_extractiveness, 50, 0.38).
narrative_ontology:measurement(digi_be_t60, digital_money_emergence_boundary__conceptualization_reading, base_extractiveness, 60, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(digi_su_t0, digital_money_emergence_boundary__conceptualization_reading, suppression_requirement, 0, 0.15).
narrative_ontology:measurement(digi_su_t10, digital_money_emergence_boundary__conceptualization_reading, suppression_requirement, 10, 0.18).
narrative_ontology:measurement(digi_su_t20, digital_money_emergence_boundary__conceptualization_reading, suppression_requirement, 20, 0.2).
narrative_ontology:measurement(digi_su_t30, digital_money_emergence_boundary__conceptualization_reading, suppression_requirement, 30, 0.22).
narrative_ontology:measurement(digi_su_t40, digital_money_emergence_boundary__conceptualization_reading, suppression_requirement, 40, 0.27).
narrative_ontology:measurement(digi_su_t50, digital_money_emergence_boundary__conceptualization_reading, suppression_requirement, 50, 0.31).
narrative_ontology:measurement(digi_su_t60, digital_money_emergence_boundary__conceptualization_reading, suppression_requirement, 60, 0.35).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(digital_money_emergence_boundary__conceptualization_reading, information_standard).
narrative_ontology:affects_constraint(digital_money_emergence_boundary__conceptualization_reading, digital_money_emergence_boundary__infrastructure_reading).
narrative_ontology:affects_constraint(digital_money_emergence_boundary__conceptualization_reading, digital_money_emergence_boundary__consumer_holdings_reading).

% DUAL FORMULATION NOTE:
% The three readings are a constraint family, not one constraint with a parameter. Each has its own extractiveness because each is about a different arrangement: this reading is about the priority-claim structure of a research community; the infrastructure reading is about the operational capability of payment networks; the holdings reading is about direct possession of digital instruments. Evidence for one is not evidence about the metrics of another; they are linked by affects_constraints so that contamination can propagate without averaging their scores.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
