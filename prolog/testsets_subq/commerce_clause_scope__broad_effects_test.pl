% ============================================================================
% CONSTRAINT STORY: commerce_clause_scope__broad_effects_test
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_commerce_clause_scope__broad_effects_test, []).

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
    narrative_ontology:stakeholder_non_agent/2,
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
 *   constraint_id: commerce_clause_scope__broad_effects_test
 *   human_readable: Commerce Clause Substantial-Effects Power (Broad Aggregation Reading)
 *   domain: constitutional_law/federalism/commerce_power
 *
 * SUMMARY:
 *   The Commerce Clause grants Congress power 'to regulate Commerce ... among
 *   the several States.' This constraint is the broad-effects reading of that
 *   grant: commerce covers any economic activity whose cumulative effect on
 *   interstate commerce is substantial, 'regulate' includes prohibition and
 *   comprehensive control over the whole activity, and intrastate conduct may
 *   be reached when aggregated with everyone else's. Its canonical statements
 *   run from Wickard v. Filburn (home-consumed wheat) through Heart of
 *   Atlanta and Katzenbach (public accommodations) and Perez (loan sharking)
 *   to Gonzales v. Raich (home-grown medical marijuana). The reading solves a
 *   real coordination problem: a national economy in which no state can
 *   internalize the aggregate of millions of local transactions, and in which
 *   the states are sometimes the excluding party. It also transfers
 *   regulatory authority from the states to the federal government on a scale
 *   no sibling reading matches, and that transfer is what the metrics
 *   measure. Claim and metrics are authored independently: I claim
 *   tangled_rope because both a coordination function and asymmetric
 *   extraction are structurally present; the engine computes per-seat types
 *   from the declared structural data, not from this claim.
 *
 * KEY AGENTS:
 *   - federal_congress: agenda setter (institutional/arbitrage) â enacts statutes, chooses whether to attach jurisdictional elements, makes effects findings
 *   - federal_judiciary: agenda setter and gatekeeper (institutional/analytical) â reviews the substantial-effects question and, under this reading, defers
 *   - federal_regulatory_agencies: primary beneficiary (institutional/constrained) â administers the regulations; jurisdiction scales with reach
 *   - civil_rights_enforcement_claimants: beneficiary (organized/constrained) â obtains federal remedies the states deny
 *   - national_interest_groups: beneficiary (organized/mobile) â gains uniform national rules over a state patchwork
 *   - state_governments: primary target (organized/constrained) â police powers displaced, no opt-out
 *   - local_economic_actors: primary target (moderate/constrained) â local non-commercial activity aggregated into federal jurisdiction
 *   - state_policy_experimentation: excluded, non-agent (powerless/trapped) â the lost option value, with no seat at the table
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(commerce_clause_scope__broad_effects_test, 0.71).
domain_priors:suppression_score(commerce_clause_scope__broad_effects_test, 0.75).
domain_priors:theater_ratio(commerce_clause_scope__broad_effects_test, 0.46).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(commerce_clause_scope__broad_effects_test, extractiveness, 0.71).
narrative_ontology:constraint_metric(commerce_clause_scope__broad_effects_test, suppression_requirement, 0.75).
narrative_ontology:constraint_metric(commerce_clause_scope__broad_effects_test, theater_ratio, 0.46).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(commerce_clause_scope__broad_effects_test, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(commerce_clause_scope__broad_effects_test, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(commerce_clause_scope__broad_effects_test, tangled_rope).
narrative_ontology:human_readable(commerce_clause_scope__broad_effects_test, "Commerce Clause Substantial-Effects Power (Broad Aggregation Reading)").
narrative_ontology:topic_domain(commerce_clause_scope__broad_effects_test, "constitutional_law/federalism/commerce_power").

domain_priors:requires_active_enforcement(commerce_clause_scope__broad_effects_test).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(commerce_clause_scope__broad_effects_test, '6177a07a-1814-4c5c-84a4-1e67f12f9d76').
narrative_ontology:cs_kernel_codification('6177a07a-1814-4c5c-84a4-1e67f12f9d76', fixed_text).
narrative_ontology:cs_authority_grounding('6177a07a-1814-4c5c-84a4-1e67f12f9d76', lineage).
narrative_ontology:cs_interpretation_layer_present('6177a07a-1814-4c5c-84a4-1e67f12f9d76').
narrative_ontology:cs_reading_relation('6177a07a-1814-4c5c-84a4-1e67f12f9d76', commerce_clause_scope__narrow_originalist, forecloses).
narrative_ontology:cs_reading_relation('6177a07a-1814-4c5c-84a4-1e67f12f9d76', commerce_clause_scope__intermediate_channels, influences).
narrative_ontology:cs_axiom('6177a07a-1814-4c5c-84a4-1e67f12f9d76', foundational, aggregate_effects_suffice_for_jurisdiction).
narrative_ontology:cs_axiom_status(aggregate_effects_suffice_for_jurisdiction, holdable).
narrative_ontology:cs_axiom_grounding('6177a07a-1814-4c5c-84a4-1e67f12f9d76', aggregate_effects_suffice_for_jurisdiction, empirically_contingent).
narrative_ontology:cs_axiom('6177a07a-1814-4c5c-84a4-1e67f12f9d76', secondary, congressional_effects_findings_bind_courts).
narrative_ontology:cs_axiom_status(congressional_effects_findings_bind_courts, holdable).
narrative_ontology:cs_axiom_grounding('6177a07a-1814-4c5c-84a4-1e67f12f9d76', congressional_effects_findings_bind_courts, conventional).
narrative_ontology:cs_reference_frame('6177a07a-1814-4c5c-84a4-1e67f12f9d76', plenary_national_economic_authority).
narrative_ontology:cs_drift_state('6177a07a-1814-4c5c-84a4-1e67f12f9d76', post_lopez_limiting_principle_era, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('6177a07a-1814-4c5c-84a4-1e67f12f9d76', '').
narrative_ontology:cs_kernel_id(commerce_clause_scope__broad_effects_test, commerce_clause_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(commerce_clause_scope__broad_effects_test, federal_regulatory_agencies).
narrative_ontology:constraint_beneficiary(commerce_clause_scope__broad_effects_test, national_interest_groups).
narrative_ontology:constraint_beneficiary(commerce_clause_scope__broad_effects_test, civil_rights_enforcement_claimants).
narrative_ontology:constraint_victim(commerce_clause_scope__broad_effects_test, state_governments).
narrative_ontology:constraint_victim(commerce_clause_scope__broad_effects_test, local_economic_actors).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Enacts the statutes that invoke the commerce power, decides whether to attach a jurisdictional element, and makes the effects findings that courts under this reading accept. It bears no direct cost from the constraint; every sustained exercise enlarges the class of activity over which its legislation is presumptively valid, and it may choose at will whether to occupy a field or leave it to the states.
narrative_ontology:constraint_stakeholder(commerce_clause_scope__broad_effects_test, federal_congress, agenda_setter,
    institutional, generational, arbitrage, national).

% Reviews whether the regulated activity substantially affects interstate commerce. Under this reading the question is treated as largely empirical and deferential: de minimis individual effects are aggregated, congressional findings are credited, and the inquiry reduces to whether the regulated class rationally could affect commerce. Individual judges bear no cost from the outcome, but the doctrine's stability is theirs to maintain or narrow.
narrative_ontology:constraint_stakeholder(commerce_clause_scope__broad_effects_test, federal_judiciary, agenda_setter,
    institutional, generational, analytical, national).
narrative_ontology:stakeholder_secondary_role(commerce_clause_scope__broad_effects_test, federal_judiciary, observer).

% Administers what the commerce power supports: agricultural marketing quotas, labor boards, equal-employment enforcement, drug scheduling, environmental permitting. Its jurisdiction, staffing and budget are a direct function of how far the predicate reaches; it loses ground when courts narrow the scope and gains when they defer. It is constrained because its authority is derivative of the statute, never its own.
narrative_ontology:constraint_stakeholder(commerce_clause_scope__broad_effects_test, federal_regulatory_agencies, beneficiary,
    institutional, generational, constrained, national).

% Use the commerce power when other constitutional predicates are unavailable or narrower: public accommodations, employment discrimination, economic coercion around voting. They obtain federal remedies that the states themselves deny them. Their access depends on the commerce predicate remaining available; they cannot command it, and they must litigate for it in the same courts where states contest it.
narrative_ontology:constraint_stakeholder(commerce_clause_scope__broad_effects_test, civil_rights_enforcement_claimants, beneficiary,
    organized, biographical, constrained, national).

% Industry associations, unions and advocacy federations that prefer one national rule to fifty. They lobby for federal legislation, defend it in court, and gain certainty plus reduced compliance fragmentation when the power reaches their field. They can shift forums, relocate, and survive a defeat in any single state, which the regulated local producer cannot.
narrative_ontology:constraint_stakeholder(commerce_clause_scope__broad_effects_test, national_interest_groups, beneficiary,
    organized, biographical, mobile, national).

% Lose the field whenever Congress legislates and the aggregate-effect rationale is accepted: their police powers are displaced, their policy choices become preempted or conditional on federal terms, and their only recourse is litigation in the federal courts that set the scope, or administration of federal programs. They keep regulating, but inside a space defined elsewhere, with no opt-out and no reciprocal power returned.
narrative_ontology:constraint_stakeholder(commerce_clause_scope__broad_effects_test, state_governments, payer,
    organized, generational, constrained, regional).

% The farmer growing wheat for his own consumption, the family restaurant serving neighbors, the small producer selling only intrastate: they are within federal reach because their individually trivial effects are aggregated with everyone else's. Compliance costs and criminal exposure fall on them, though no state line is crossed and the activity is not commercial in isolation. The only exit is to leave the regulated activity entirely.
narrative_ontology:constraint_stakeholder(commerce_clause_scope__broad_effects_test, local_economic_actors, payer,
    moderate, biographical, constrained, local).

% The option value of a hundred differing state regimes as laboratories is consumed by preemption, but it has no seat in any proceeding and cannot testify. It would object that a uniform national rule forecloses discovery of alternatives, but its interests are represented, if at all, by litigants who are themselves parties to the regulated economy.
narrative_ontology:constraint_stakeholder(commerce_clause_scope__broad_effects_test, state_policy_experimentation, excluded,
    powerless, generational, trapped, national).
narrative_ontology:stakeholder_non_agent(commerce_clause_scope__broad_effects_test, state_policy_experimentation).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(commerce_clause_scope__broad_effects_test, federal_congress).
narrative_ontology:fixing_cost_class(commerce_clause_scope__broad_effects_test, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Internalizes cross-state economic spillovers: when millions of individually local transactions jointly move national prices and supply, no single state can regulate the aggregate, and a state that regulates alone bears costs its neighbors escape. The arrangement also supplies a federal forum for market access where the states are themselves the excluding party (public accommodations, labor standards, agricultural supply management).
% TRANSFER_FUNCTION: Moves regulatory authority over economic activity from state governments to Congress and its agencies, and with it the residual sovereign discretion of the states plus the compliance costs of local producers. Secondary flows: enforcement resources and legal remedies to rights claimants; policy certainty and reduced fragmentation to national interest groups.
% ABSENT_VOICES: State legislatures and attorneys general appear as litigants but never as co-authors of the rule. Individual local producers appear only as named defendants, one at a time, and never as a class with bargaining power. Also absent: non-economic non-commercial activity that a purely economic-effects calculus does not represent, and the foreclosed option of state policy experimentation, which has no seat at all.
% DISAPPEARANCE_RATIONALE: If the broad effects test vanished overnight, thousands of federal statutes would lose their jurisdictional predicate at once: labor relations, environmental and food-safety regimes, securities law, public-accommodations enforcement, drug schedules. States would regain police powers over intrastate production and would diverge sharply; agencies would lose jurisdiction and budget; interest groups would litigate for reinstitution. The economy would fragment into a patchwork until new jurisdictional theories replaced it.
% FOUNDING_PROBLEM: State-level economic regulation produced beggar-thy-neighbor competition, protectionist barriers to interstate goods, and an inability to address national-scale economic failure. The Depression made the last acute when state-by-state regulation could not stabilize a collapsed national economy, and state-sanctioned racial exclusion blocked the movement of goods, labor, and travelers.
% FOUNDING_PROBLEM_CORROBORATION: Federal courts and Congress attest the problem remains live, citing national markets, drug enforcement, and price stability. Corroboration from outside the benefiting parties cuts the other way: state governments, federalism scholars, dissenting justices, and the narrow_originalist and intermediate_channels readings of the same kernel attest that the original economic-coordination problem is largely solved and the power now functions as a general police power. The reading's own beneficiaries are not independent corroborators of their own mandate.
narrative_ontology:disappearance_verdict(commerce_clause_scope__broad_effects_test, world_rearranges).
narrative_ontology:founding_problem_status(commerce_clause_scope__broad_effects_test, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(commerce_clause_scope__broad_effects_test, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(commerce_clause_scope__broad_effects_test, 'none', 1).
narrative_ontology:epsilon_provenance(commerce_clause_scope__broad_effects_test, 0.71, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(commerce_clause_scope__broad_effects_test_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(commerce_clause_scope__broad_effects_test, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(commerce_clause_scope__broad_effects_test_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.71: the power reaches activity that is neither commercial nor interstate in isolation, justified by an aggregate no individual defendant produces. Suppression 0.75: there is no exit from the jurisdiction for regulated parties and no opt-out for states; persistence requires active judicial and administrative enforcement rather than participant preference. Theater 0.46: the 'substantial effects' inquiry is nominally empirical but often ratifies findings after the conclusion is reached; post-Lopez there is more genuine review, so the ratio is high but not dominant. Accessibility collapse 0.65: once aggregation is understood, alternative forums largely vanish for economic activity, though non-economic activity and the taxing power leave residual routes. Resistance 0.55: states, dissenting justices, and federalism litigants actively contest. Temporal series share one grid (0, 13, 32, 58, 71, 88 = 1937, 1950, 1969, 1995, 2008, 2025): extractiveness rises to the post-Heart-of-Atlanta plateau, dips after Lopez and Morrison, recovers with Raich and the severability of the taxing power in NFIB, ending near its high; theater rises with deferential review; suppression tracks displacement of state police power, peaks in the Warren-Burger era, and stays high because preemption never receded. gain_flow names federal_congress because what is extracted is regulatory authority from state sovereignty, and Congress is the seat that holds it; agencies convert it into jurisdiction but hold it derivatively. fixing_cost is prohibitive: reversing the reading would unwind decades of statutory and regulatory infrastructure resting on the commerce predicate, for many actors at once.
 *
 * PERSPECTIVAL GAP:
 *   From the federal seat (Congress, agencies, courts) this is the ordinary exercise of plenary authority over a national economy, and the effects findings look like engineering. From the state-government seat it is a one-way transfer: every exercise is permanent, no reciprocal power returns, and the only appeal is to the court that defined the scope. From the local economic actor's seat it looks least like coordination: a person growing wheat or marijuana for their own use, or a restaurant serving neighbors, bears federal civil or criminal exposure because strangers' transactions added up. The engine should compute different per-seat types from these declared structures; the claimed type adjudicates nothing among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: federal regulatory agencies (jurisdiction and budget are a direct function of reach), civil rights enforcement claimants (obtain remedies unavailable from the state), national interest groups (uniform rules reduce fragmentation costs). Each is declared a beneficiary and none is trapped; agencies are constrained (authority is statutory), interest groups mobile, rights claimants constrained. Victims: state governments (organized power, constrained exit, regional scope) and local economic actors (moderate power, constrained exit, local scope). Both are declared victims and appear as payers. Congress and the judiciary are agenda setters, not beneficiaries: they administer the power rather than collect from it, which is why they are absent from the beneficiary array even though expansion serves their institutional authority. The derivation should place agencies and claimants toward the beneficiary end, states and local actors toward the target end, and the agenda setters near the symmetric middle. No directionality overrides are declared, because the power atoms are shared across seats with opposite positions (organized covers both state governments and interest groups), so any per-atom override would misassign one of them.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was the Depression-era inability of states to coordinate a national economy, plus state protectionism and racial exclusion. Whether the mandate still matches the function is ambiguous: founding_problem_status is contested while disappearance_verdict is world_rearranges. On the beneficiary account the coordination problem is live (national markets, drug enforcement, price stability). On the external account it is largely solved and the power has become a general police power, sustained because the cost of unwinding exceeds what any actor would bear rather than because the function persists. That combination is the capture/zombie signature the R5 mismatch check exists to surface as a flag for investigation, and I do not resolve it here: mandatrophy_resolved is declared false because both accounts are attested, and the extraction measurements are left to speak rather than tuned to a verdict. What the classification does prevent is the simple mislabel in either direction: it is not pure extraction, because the coordination function is real and demonstrable at the founding; and it is not pure rope, because the victims are identifiable and bear costs no coordination requires.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    aggregation_stopping_point,
    'What limits the aggregation principle once it is accepted? If a farmer''s home-consumed wheat can be aggregated into interstate commerce, what economic activity cannot be?',
    'Track the post-Lopez economic-activity requirement and its application in Raich and later cases; test whether any regulated class has failed the aggregate-effects showing.',
    'If aggregation has no principled stopping point, this reading collapses into a general federal police power and the coordination function is inseparable from the extraction. If aggregation is confined to economic activity, this reading converges on intermediate_channels and the victim set contracts.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(aggregation_stopping_point, empirical, 'Where the aggregation doctrine stops.').

omega_variable(
    cs_authority_lineage_or_extraction,
    'Is the authority of this reading best grounded in lineage (continuity with the founding text and Marshall''s commerce doctrine) or in extraction (the institutional benefit of preventing kernel revision)?',
    'Compare the Court''s stated rationales with the pattern of outcomes: if doctrinal scope tracks the regulated parties'' political power rather than the economic-effects findings, the extraction framing gains support.',
    'Under lineage, authority_grounding is lineage and the interpretation layer absorbs drift without surfacing revision. Under extraction, authority_grounding is extraction and the commitment system classifies into a different cs_pattern.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(cs_authority_lineage_or_extraction, conceptual, 'Framing under-determination for the commitment system''s authority grounding.').

omega_variable(
    coordination_extraction_separability,
    'Is the coordination function (internalizing interstate spillovers, enforcing market access) structurally separable from the breadth of the regulatory reach, or does it require plenary power?',
    'Natural experiment from eras or jurisdictions with narrower commerce predicates: measure whether spillover coordination and civil-rights enforcement were achievable under the intermediate_channels or narrow_originalist readings.',
    'If separable, the extraction measured above the coordination cost is surplus; if inseparable, much of the extraction is the price of coordination itself.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Whether coordination and extraction are separable in this constraint.').

omega_variable(
    state_experimentation_value,
    'How much is state policy experimentation worth relative to uniform national policy?',
    'Comparative policy outcomes across states under federalism regimes versus uniform federal regimes, weighted against local preference satisfaction.',
    'Determines how heavily the victim set''s losses count in the directionality derivation and whether preemption reads as extraction or as coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(state_experimentation_value, preference, 'Normative weight of state experimentation versus national uniformity.').

omega_variable(
    kernel_reading_disagreement_location,
    'Where is the disagreement among the readings of commerce_clause_scope located structurally?',
    'Compare the readings'' jurisdictional predicates: broad_effects_test aggregates any activity with substantial effect; intermediate_channels confines aggregation to economic activity and demands a jurisdictional element otherwise; narrow_originalist denies that production and consumption are ''commerce'' at all.',
    'If the disagreement is about the meaning of ''commerce'' (textual), the readings are logically foreclosing; if it is about the empirical magnitude of effects, they are empirically reconcilable and the relation should be coexists_with rather than forecloses.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_disagreement_location, conceptual, 'Location of the kernel disagreement among sibling readings.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(commerce_clause_scope__broad_effects_test, 0, 88).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(commerce_broad_effects_tr_t0, commerce_clause_scope__broad_effects_test, theater_ratio, 0, 0.22).
narrative_ontology:measurement(commerce_broad_effects_tr_t13, commerce_clause_scope__broad_effects_test, theater_ratio, 13, 0.29).
narrative_ontology:measurement(commerce_broad_effects_tr_t32, commerce_clause_scope__broad_effects_test, theater_ratio, 32, 0.38).
narrative_ontology:measurement(commerce_broad_effects_tr_t58, commerce_clause_scope__broad_effects_test, theater_ratio, 58, 0.45).
narrative_ontology:measurement(commerce_broad_effects_tr_t71, commerce_clause_scope__broad_effects_test, theater_ratio, 71, 0.44).
narrative_ontology:measurement(commerce_broad_effects_tr_t88, commerce_clause_scope__broad_effects_test, theater_ratio, 88, 0.46).

% Extraction over time
narrative_ontology:measurement(commerce_broad_effects_be_t0, commerce_clause_scope__broad_effects_test, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(commerce_broad_effects_be_t13, commerce_clause_scope__broad_effects_test, base_extractiveness, 13, 0.61).
narrative_ontology:measurement(commerce_broad_effects_be_t32, commerce_clause_scope__broad_effects_test, base_extractiveness, 32, 0.7).
narrative_ontology:measurement(commerce_broad_effects_be_t58, commerce_clause_scope__broad_effects_test, base_extractiveness, 58, 0.66).
narrative_ontology:measurement(commerce_broad_effects_be_t71, commerce_clause_scope__broad_effects_test, base_extractiveness, 71, 0.72).
narrative_ontology:measurement(commerce_broad_effects_be_t88, commerce_clause_scope__broad_effects_test, base_extractiveness, 88, 0.71).

% Suppression requirement over time
narrative_ontology:measurement(commerce_broad_effects_su_t0, commerce_clause_scope__broad_effects_test, suppression_requirement, 0, 0.58).
narrative_ontology:measurement(commerce_broad_effects_su_t13, commerce_clause_scope__broad_effects_test, suppression_requirement, 13, 0.66).
narrative_ontology:measurement(commerce_broad_effects_su_t32, commerce_clause_scope__broad_effects_test, suppression_requirement, 32, 0.8).
narrative_ontology:measurement(commerce_broad_effects_su_t58, commerce_clause_scope__broad_effects_test, suppression_requirement, 58, 0.73).
narrative_ontology:measurement(commerce_broad_effects_su_t71, commerce_clause_scope__broad_effects_test, suppression_requirement, 71, 0.77).
narrative_ontology:measurement(commerce_broad_effects_su_t88, commerce_clause_scope__broad_effects_test, suppression_requirement, 88, 0.75).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(commerce_clause_scope__broad_effects_test, enforcement_mechanism).
narrative_ontology:affects_constraint(commerce_clause_scope__broad_effects_test, commerce_clause_scope__intermediate_channels).
narrative_ontology:affects_constraint(commerce_clause_scope__broad_effects_test, commerce_clause_scope__narrow_originalist).

% DUAL FORMULATION NOTE:
% Constraint family commerce_clause_scope: broad_effects_test (this story), intermediate_channels, narrow_originalist. All three share one kernel (the Commerce Clause commitment) with the same referent, and differ in the reading: whether 'commerce' covers production and consumption, whether aggregation may reach non-economic activity, and whether 'regulate' includes prohibition. The readings are linked because each is cited as evidence against the others in litigation, so contamination between them is real.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
