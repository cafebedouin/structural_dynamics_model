% ============================================================================
% CONSTRAINT STORY: feudal_oath_reciprocity__lord_extraction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_feudal_oath_reciprocity__lord_extraction_reading, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: feudal_oath_reciprocity__lord_extraction_reading
 *   human_readable: Feudal Oath as Authorization for Lordly Extraction (Lord-Extraction Reading)
 *   domain: medieval political economy / legal history / institutional analysis
 *
 * SUMMARY:
 *   The feudal oath is a personal bond that is simultaneously a land
 *   conveyance, a military contract, and a jurisdictional grant. This story
 *   is the lord-extraction reading of that kernel: read from the lord's seat,
 *   the oath authorizes demand, and what actually caps demand is the vassal's
 *   capacity to render service and the risk that refusal becomes armed
 *   rebellion. The claimed type is snare, and the metrics are authored
 *   independently of that claim: the constraint does carry a real
 *   coordination function (muster, tenure, dispute settlement), but in this
 *   reading the coordination is the vehicle and the extraction is the
 *   operation. Vassals and the peasantry who fund them are the payer seats;
 *   the lord is the seat the gains accrue to.
 *
 * KEY AGENTS:
 *   - territorial_lords: agenda setter (institutional/arbitrage) â holds the court and collects the surplus
 *   - knightly_vassals: primary payer (moderate/constrained) â owes service and the incidents of succession
 *   - manorial_peasantry: payer (powerless/trapped) â renders the dues that fund the whole structure
 *   - ecclesiastical_ordinaries: excluded mediator (institutional/constrained) â sacramental voice without coercive power
 *   - royal_courts: analytical observer (institutional/analytical) â adjudicates limits and takes a cut of the same system
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(feudal_oath_reciprocity__lord_extraction_reading, 0.82).
domain_priors:suppression_score(feudal_oath_reciprocity__lord_extraction_reading, 0.7).
domain_priors:theater_ratio(feudal_oath_reciprocity__lord_extraction_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(feudal_oath_reciprocity__lord_extraction_reading, extractiveness, 0.82).
narrative_ontology:constraint_metric(feudal_oath_reciprocity__lord_extraction_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(feudal_oath_reciprocity__lord_extraction_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(feudal_oath_reciprocity__lord_extraction_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(feudal_oath_reciprocity__lord_extraction_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(feudal_oath_reciprocity__lord_extraction_reading, snare).
narrative_ontology:human_readable(feudal_oath_reciprocity__lord_extraction_reading, "Feudal Oath as Authorization for Lordly Extraction (Lord-Extraction Reading)").
narrative_ontology:topic_domain(feudal_oath_reciprocity__lord_extraction_reading, "medieval political economy / legal history / institutional analysis").

domain_priors:requires_active_enforcement(feudal_oath_reciprocity__lord_extraction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(feudal_oath_reciprocity__lord_extraction_reading, '84bffeb1-2437-4339-ad0e-ded23736a70c').
narrative_ontology:cs_kernel_codification('84bffeb1-2437-4339-ad0e-ded23736a70c', distributed).
narrative_ontology:cs_authority_grounding('84bffeb1-2437-4339-ad0e-ded23736a70c', extraction).
narrative_ontology:cs_interpretation_layer_present('84bffeb1-2437-4339-ad0e-ded23736a70c').
narrative_ontology:cs_reading_relation('84bffeb1-2437-4339-ad0e-ded23736a70c', feudal_oath_reciprocity__vassal_coordination_reading, forecloses).
narrative_ontology:cs_reading_relation('84bffeb1-2437-4339-ad0e-ded23736a70c', feudal_oath_reciprocity__ecclesiastical_mediation_reading, coexists_with).
narrative_ontology:cs_axiom('84bffeb1-2437-4339-ad0e-ded23736a70c', foundational, oath_authorizes_demand_to_capacity).
narrative_ontology:cs_axiom_status(oath_authorizes_demand_to_capacity, holdable).
narrative_ontology:cs_axiom_grounding('84bffeb1-2437-4339-ad0e-ded23736a70c', oath_authorizes_demand_to_capacity, conventional).
narrative_ontology:cs_axiom('84bffeb1-2437-4339-ad0e-ded23736a70c', secondary, sacramental_form_legitimates_rather_than_limits).
narrative_ontology:cs_axiom_status(sacramental_form_legitimates_rather_than_limits, holdable).
narrative_ontology:cs_axiom_grounding('84bffeb1-2437-4339-ad0e-ded23736a70c', sacramental_form_legitimates_rather_than_limits, theological).
narrative_ontology:cs_created_at('84bffeb1-2437-4339-ad0e-ded23736a70c', '').
narrative_ontology:cs_kernel_id(feudal_oath_reciprocity__lord_extraction_reading, feudal_oath_reciprocity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(feudal_oath_reciprocity__lord_extraction_reading, territorial_lords).
narrative_ontology:constraint_victim(feudal_oath_reciprocity__lord_extraction_reading, knightly_vassals).
narrative_ontology:constraint_victim(feudal_oath_reciprocity__lord_extraction_reading, manorial_peasantry).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(feudal_oath_reciprocity__lord_extraction_reading, royal_courts).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the fief and the seigneurial court, convene the oath, and set the aids, tallage, reliefs, wardship and marriage claims that the ceremony ratifies. The manor's surplus and the vassals' mounted service flow to them, and they can distrain, amerce, or forfeit a tenant who refuses. Their own options are wide: they can shift demands between manors, jurisdictions, and heirs, and can seek confirmation from the royal court or the church when a demand is challenged.
narrative_ontology:constraint_stakeholder(feudal_oath_reciprocity__lord_extraction_reading, territorial_lords, agenda_setter,
    institutional, generational, arbitrage, regional).

% Owe mounted service, castle guard, aids for the lord's ransom or the knighting of his eldest son, relief on inheritance, and submission to wardship or marriage of heirs where the lord claims them. Refusal risks distraint, forfeiture, or an expensive plea in the lord's own court. They can subinfeudate, transfer allegiance, or join a baronial coalition, but each of these costs land, honor, or armed risk; many bear the obligation while their sub-tenants render the labor that funds it.
narrative_ontology:constraint_stakeholder(feudal_oath_reciprocity__lord_extraction_reading, knightly_vassals, payer,
    moderate, biographical, constrained, regional).

% Render labor services, tallage, dues in kind, and manorial fees that fund the lord's household and the equipment of the vassals above them. They are not parties to the oath and are bound to the land; leaving means flight to a town or a religious house, with the risk of pursuit and legal recovery. Seigneurial courts, mills, and bakehouses make even the ordinary acts of subsistence depend on the lord's permissions.
narrative_ontology:constraint_stakeholder(feudal_oath_reciprocity__lord_extraction_reading, manorial_peasantry, payer,
    powerless, biographical, trapped, local).

% Hold the sacramental authority that makes the oath binding, preach that it is a religious act, and possess their own courts, tithes, and manors inside the same seigneurial order. They condemn unjust exaction from the pulpit and can impose penance, but they have no coercive power over the lord's lay court and often draw rents from the same tenants. Vassals appeal to them for mediation; lords cite them as witnesses to their own legitimacy.
narrative_ontology:constraint_stakeholder(feudal_oath_reciprocity__lord_extraction_reading, ecclesiastical_ordinaries, excluded,
    institutional, generational, constrained, regional).

% Hear pleas over wardship, default of service, disseisin, and the limits of aids, while also collecting relief, scutage, and wardship profits from the same tenurial system. Their seat lets them see the whole structure, and their judgments can cap one lord's demands when those demands threaten the crown's military capacity or breach the king's peace. They have little incentive to abolish the underlying extraction, since the crown draws on it.
narrative_ontology:constraint_stakeholder(feudal_oath_reciprocity__lord_extraction_reading, royal_courts, observer,
    institutional, generational, analytical, national).
narrative_ontology:stakeholder_secondary_role(feudal_oath_reciprocity__lord_extraction_reading, royal_courts, beneficiary).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(feudal_oath_reciprocity__lord_extraction_reading, territorial_lords).
narrative_ontology:fixing_cost_class(feudal_oath_reciprocity__lord_extraction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Bind armed men to land and service, and secure tenure and protection, in a society without a salaried army or a standing bureaucracy: the oath musters military force, settles disputes among the landholding class, and ties agricultural surplus to the upkeep of the mounted warrior.
% TRANSFER_FUNCTION: Moves labor, dues in kind, and money upward from the peasantry through knightly vassals to the territorial lord, and moves land tenure, court jurisdiction, and protection downward (nominally) in return; the incidents of wardship, relief, marriage, and escheat move land and money back up to the lord at every inheritance and succession.
% ABSENT_VOICES: The peasantry who render the surplus are not parties to the oath and have no standing to object within it; non-combatant household members, townsmen under seigneurial jurisdiction, and canonist critics of arbitrary exaction would object if they were heard. The ecclesiastical ordinaries can speak but cannot enforce. The only voice the lord must actually answer is an armed coalition of vassals.
% DISAPPEARANCE_RATIONALE: If the oath and its court enforcement vanished overnight, tenure claims, military service, wardship, reliefs, and manorial dues would have no legal frame. The landholding and the surplus would not disappear, but the claims over them, the duty to serve, and the protection exchange would be renegotiated or seized by whoever holds local force.
% FOUNDING_PROBLEM: After the collapse of central pay and administration, how to keep a mounted warrior class equipped, loyal, and disciplined while securing agricultural production and settling disputes among armed men.
% FOUNDING_PROBLEM_CORROBORATION: Lords' households and stewards attest that protection and military organization still require the surplus, and royal courts attest it by enforcing service. Outside the beneficiary set, vassal grievance records and baronial charter demands (the demands later fixed in Magna Carta's clauses on relief, wardship, and aids), canonist writing on unjust exaction, and chronicle accounts of rebellion attest that the service function had become a warrant for arbitrary demand. The peasantry leave no written attestation of their own; their flight and revolt are recorded by their lords.
narrative_ontology:disappearance_verdict(feudal_oath_reciprocity__lord_extraction_reading, world_rearranges).
narrative_ontology:founding_problem_status(feudal_oath_reciprocity__lord_extraction_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(feudal_oath_reciprocity__lord_extraction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(feudal_oath_reciprocity__lord_extraction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(feudal_oath_reciprocity__lord_extraction_reading, 0.82, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(feudal_oath_reciprocity__lord_extraction_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(feudal_oath_reciprocity__lord_extraction_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(feudal_oath_reciprocity__lord_extraction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.82 at the interval's end) because the lord's claims on service, aids, wardship, relief, and marriage are set in the lord's own court and grow as the economy monetizes and as service commutes to money. Suppression (0.70) is the coercion behind those claims: distraint, forfeiture, armed household force, and the presumption of the lord's court. Theater (0.48) is the share of oath ceremony and court formality that legitimates rather than limits; the ritual is real, but it is the lord's instrument. Accessibility collapse (0.55) and resistance (0.60) are moderate: flight, appeal to crown or church, and armed coalition all remain available at a cost. The three measurement series share one time grid (1000, 1075, 1150, 1225, 1300), so each tracked metric is asserted at every point; the drift shows extraction and enforcement both rising as seigneurial courts hardened and service was converted into cash obligations.
 *
 * PERSPECTIVAL GAP:
 *   From the lord's seat the oath is lawful order: protection, judgment, and the maintenance of mounted force against disorder. From the vassal's seat it is a bill that arrives at every succession and every marriage of an heir. From the peasant's seat it is simply the manorial court and the dues that fund both. The same words produce these different experiences because the rights and duties the oath fixes are not symmetric: the lord holds the court that interprets them.
 *
 * DIRECTIONALITY LOGIC:
 *   territorial_lords collect the surplus and set the demands: beneficiary, d near 0. knightly_vassals pay in service, money, and incidents with constrained exit: d toward 1. manorial_peasantry pay the dues that underwrite the whole structure and are attached to the land: trapped, d nearest 1. ecclesiastical_ordinaries neither collect from this constraint nor bear its coercion; their authority is invoked by both sides, so their seat is ambiguous. royal_courts are analytical observers who also take a beneficiary's cut from the same tenurial system.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the oath is coordination with extraction layered on it (tangled rope) or extraction carried on the back of a coordination story (snare). In this reading, the reciprocal protection the oath claims to secure is largely nominal at the level of the vassal's obligations: the lord's duty is adjudicated in the lord's own court, while the vassal's duty is enforced by forfeiture. That asymmetry is what separates snare from tangled rope; if the charter-enforcement reading were operative, the same facts would read as coordination with extraction rather than extraction with coordination.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of the feudal oath is structurally operative: charter-bounded reciprocity, sacramental limit on demand, or authorization of extraction up to service capacity?',
    'Compare charter concessions, vassal plea records, canonist treatises on the oath and on unjust exaction, and the enforcement record of seigneurial courts against lords; whichever limits were actually enforced is the operative reading.',
    'If vassal coordination is operative, epsilon collapses toward the coordination end and the constraint is at worst a tangled rope; if ecclesiastical mediation is operative, effective suppression runs through conscience rather than arms. The snare claim here is conditional on the lord-extraction reading being the operative one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Kernel-level contest over what the feudal oath authorizes.').

omega_variable(
    capacity_vs_rebellion_threshold,
    'Is lordly demand actually capped by vassal service capacity, or by the calculated risk of armed refusal?',
    'Read tallage rolls and household accounts against records of baronial coalitions and successful refusals to see where demand was resisted rather than merely exhausted.',
    'If rebellion risk is the binding cap, suppression is doing more work than extractiveness suggests, and vassals hold more bargaining power than the reading claims.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(capacity_vs_rebellion_threshold, empirical, 'What actually bounds the lord''s demand.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is vassal compliance enforced by arms and forfeiture, or internalized through the sacramental oath and honor?',
    'Track knights who broke their oath: whether they still sought absolution, submitted to penance, or returned to service after rebellion.',
    'If internalized, the suppression metric understates the constraint: the vassal carries the binding after leaving the lord''s reach.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural vs internalized suppression of vassal compliance.').

omega_variable(
    incidence_of_extraction,
    'Is the extraction''s true base the vassal layer, or the peasantry whose surplus funds both the vassal''s service and the lord''s household?',
    'Trace manorial tallage and labor dues through to knights'' equipment and the lord''s consumption in estate accounts.',
    'If the peasantry is the base, the vassals are partly intermediaries and the weight of the victim set shifts decisively downward.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(incidence_of_extraction, empirical, 'Where the extraction actually lands.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(feudal_oath_reciprocity__lord_extraction_reading, 1000, 1300).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(feud_tr_t1000, feudal_oath_reciprocity__lord_extraction_reading, theater_ratio, 1000, 0.18).
narrative_ontology:measurement(feud_tr_t1075, feudal_oath_reciprocity__lord_extraction_reading, theater_ratio, 1075, 0.26).
narrative_ontology:measurement(feud_tr_t1150, feudal_oath_reciprocity__lord_extraction_reading, theater_ratio, 1150, 0.33).
narrative_ontology:measurement(feud_tr_t1225, feudal_oath_reciprocity__lord_extraction_reading, theater_ratio, 1225, 0.41).
narrative_ontology:measurement(feud_tr_t1300, feudal_oath_reciprocity__lord_extraction_reading, theater_ratio, 1300, 0.48).

% Extraction over time
narrative_ontology:measurement(feud_be_t1000, feudal_oath_reciprocity__lord_extraction_reading, base_extractiveness, 1000, 0.6).
narrative_ontology:measurement(feud_be_t1075, feudal_oath_reciprocity__lord_extraction_reading, base_extractiveness, 1075, 0.67).
narrative_ontology:measurement(feud_be_t1150, feudal_oath_reciprocity__lord_extraction_reading, base_extractiveness, 1150, 0.73).
narrative_ontology:measurement(feud_be_t1225, feudal_oath_reciprocity__lord_extraction_reading, base_extractiveness, 1225, 0.78).
narrative_ontology:measurement(feud_be_t1300, feudal_oath_reciprocity__lord_extraction_reading, base_extractiveness, 1300, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(feud_su_t1000, feudal_oath_reciprocity__lord_extraction_reading, suppression_requirement, 1000, 0.5).
narrative_ontology:measurement(feud_su_t1075, feudal_oath_reciprocity__lord_extraction_reading, suppression_requirement, 1075, 0.55).
narrative_ontology:measurement(feud_su_t1150, feudal_oath_reciprocity__lord_extraction_reading, suppression_requirement, 1150, 0.6).
narrative_ontology:measurement(feud_su_t1225, feudal_oath_reciprocity__lord_extraction_reading, suppression_requirement, 1225, 0.65).
narrative_ontology:measurement(feud_su_t1300, feudal_oath_reciprocity__lord_extraction_reading, suppression_requirement, 1300, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(feudal_oath_reciprocity__lord_extraction_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(feudal_oath_reciprocity__lord_extraction_reading, feudal_oath_reciprocity__vassal_coordination_reading).
narrative_ontology:affects_constraint(feudal_oath_reciprocity__lord_extraction_reading, feudal_oath_reciprocity__ecclesiastical_mediation_reading).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
