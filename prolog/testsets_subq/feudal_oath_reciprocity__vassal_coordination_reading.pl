% ============================================================================
% CONSTRAINT STORY: feudal_oath_reciprocity__vassal_coordination_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_feudal_oath_reciprocity__vassal_coordination_reading, []).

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
 *   constraint_id: feudal_oath_reciprocity__vassal_coordination_reading
 *   human_readable: Chartered Reciprocal Obligation of the Feudal Oath (Vassal Coordination Reading)
 *   domain: medieval political economy / legal history / institutional analysis
 *
 * SUMMARY:
 *   The feudal oath of homage and fealty pairs a grant of land with a promise
 *   of service, and the charter text fixes what each party owes the other.
 *   This story takes the oath's operative content to be bounded reciprocity:
 *   the vassal owes defined service and defined incidents, the lord owes
 *   protection and justice, and either party can be held to the text in
 *   court. So read, the arrangement is a coordination mechanism rather than a
 *   pure extraction device: it makes landholding heritable and justiciable in
 *   a world without standing armies or salaried administration, and it
 *   converts a relationship of raw force into a bargain with a written floor.
 *   The metrics are authored independently of that claim: extractiveness sits
 *   well above the coordination floor because the incidents were real and the
 *   terms favored the lordship, while theater is moderate because the ritual
 *   of homage did legal work even as the courts did more of the binding over
 *   time.
 *
 * KEY AGENTS:
 *   - crown_lordship: paramount lord and agenda setter (institutional/constrained) - receives service and incidents, owes protection and justice
 *   - great_barons: powerful tenants-in-chief and lords in their own right (powerful/constrained) - charter claimants and incident collectors at once
 *   - knightly_vassals: principal counterparties of the oath (moderate/constrained) - owe service and incidents, hold heritable tenure
 *   - ecclesiastical_houses: corporate tenants with a canon-law forum (institutional/constrained) - charter beneficiaries and temporal lords
 *   - royal_justices_courts: adjudicating seat (institutional/constrained) - turns charter text into justiciable standards
 *   - unfree_peasantry: outside the oath (powerless/trapped) - fund the fief, cannot plead reciprocity
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(feudal_oath_reciprocity__vassal_coordination_reading, 0.32).
domain_priors:suppression_score(feudal_oath_reciprocity__vassal_coordination_reading, 0.38).
domain_priors:theater_ratio(feudal_oath_reciprocity__vassal_coordination_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(feudal_oath_reciprocity__vassal_coordination_reading, extractiveness, 0.32).
narrative_ontology:constraint_metric(feudal_oath_reciprocity__vassal_coordination_reading, suppression_requirement, 0.38).
narrative_ontology:constraint_metric(feudal_oath_reciprocity__vassal_coordination_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(feudal_oath_reciprocity__vassal_coordination_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(feudal_oath_reciprocity__vassal_coordination_reading, resistance, 0.38).

% --- Constraint claim ---
narrative_ontology:constraint_claim(feudal_oath_reciprocity__vassal_coordination_reading, rope).
narrative_ontology:human_readable(feudal_oath_reciprocity__vassal_coordination_reading, "Chartered Reciprocal Obligation of the Feudal Oath (Vassal Coordination Reading)").
narrative_ontology:topic_domain(feudal_oath_reciprocity__vassal_coordination_reading, "medieval political economy / legal history / institutional analysis").

domain_priors:requires_active_enforcement(feudal_oath_reciprocity__vassal_coordination_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(feudal_oath_reciprocity__vassal_coordination_reading, '0ae11106-baab-4a56-9d6c-25c9d51e13b3').
narrative_ontology:cs_kernel_codification('0ae11106-baab-4a56-9d6c-25c9d51e13b3', fixed_text).
narrative_ontology:cs_authority_grounding('0ae11106-baab-4a56-9d6c-25c9d51e13b3', practice).
narrative_ontology:cs_interpretation_layer_present('0ae11106-baab-4a56-9d6c-25c9d51e13b3').
narrative_ontology:cs_reading_relation('0ae11106-baab-4a56-9d6c-25c9d51e13b3', feudal_oath_reciprocity__lord_extraction_reading, coexists_with).
narrative_ontology:cs_reading_relation('0ae11106-baab-4a56-9d6c-25c9d51e13b3', feudal_oath_reciprocity__ecclesiastical_mediation_reading, influences).
narrative_ontology:cs_axiom('0ae11106-baab-4a56-9d6c-25c9d51e13b3', foundational, mutual_oath_binds_lord_and_vassal).
narrative_ontology:cs_axiom_status(mutual_oath_binds_lord_and_vassal, holdable).
narrative_ontology:cs_axiom_grounding('0ae11106-baab-4a56-9d6c-25c9d51e13b3', mutual_oath_binds_lord_and_vassal, deontological).
narrative_ontology:cs_axiom('0ae11106-baab-4a56-9d6c-25c9d51e13b3', foundational, charter_text_makes_bounds_justiciable).
narrative_ontology:cs_axiom_status(charter_text_makes_bounds_justiciable, holdable).
narrative_ontology:cs_axiom_grounding('0ae11106-baab-4a56-9d6c-25c9d51e13b3', charter_text_makes_bounds_justiciable, conventional).
narrative_ontology:cs_axiom('0ae11106-baab-4a56-9d6c-25c9d51e13b3', secondary, lords_court_is_final_forum).
narrative_ontology:cs_axiom_status(lords_court_is_final_forum, overridden).
narrative_ontology:cs_axiom_grounding('0ae11106-baab-4a56-9d6c-25c9d51e13b3', lords_court_is_final_forum, conventional).
narrative_ontology:cs_reference_frame('0ae11106-baab-4a56-9d6c-25c9d51e13b3', chartered_reciprocal_tenure).
narrative_ontology:cs_drift_state('0ae11106-baab-4a56-9d6c-25c9d51e13b3', contemporary_constitutional_era, gap(practice_drift, severe, true)).
narrative_ontology:cs_created_at('0ae11106-baab-4a56-9d6c-25c9d51e13b3', '').
narrative_ontology:cs_kernel_id(feudal_oath_reciprocity__vassal_coordination_reading, feudal_oath_reciprocity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(feudal_oath_reciprocity__vassal_coordination_reading, crown_lordship).
narrative_ontology:constraint_beneficiary(feudal_oath_reciprocity__vassal_coordination_reading, knightly_vassals).
narrative_ontology:constraint_beneficiary(feudal_oath_reciprocity__vassal_coordination_reading, great_barons).
narrative_ontology:constraint_beneficiary(feudal_oath_reciprocity__vassal_coordination_reading, ecclesiastical_houses).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(feudal_oath_reciprocity__vassal_coordination_reading, knightly_vassals).
narrative_ontology:constraint_vindicates(feudal_oath_reciprocity__vassal_coordination_reading, reciprocal_oath_enforceability).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the paramount lordship: sets the terms of enfeoffment, receives homage, military service, aids and the incidents of relief, wardship, marriage and escheat, and owes protection and justice in return. It administers the charter but is also bound by it: its capacity to demand beyond the fixed terms depends on the same court machinery and the same tenants whose service funds its wars, so it cannot simply walk away from the network it heads.
narrative_ontology:constraint_stakeholder(feudal_oath_reciprocity__vassal_coordination_reading, crown_lordship, agenda_setter,
    institutional, generational, constrained, national).

% Hold large fiefs from the crown and enfeoff knights in turn. They are both claimants of the charter's protections (fixed relief, limits on wardship, consent to extraordinary aids) and lords administering the same oath over their own tenants, collecting the same incidents. Their leverage came from being the seat on which the crown's military capacity depended, which is why the written bounds were extracted from them in a way the peasantry never could.
narrative_ontology:constraint_stakeholder(feudal_oath_reciprocity__vassal_coordination_reading, great_barons, beneficiary,
    powerful, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(feudal_oath_reciprocity__vassal_coordination_reading, great_barons, agenda_setter).

% Owe the military service, aids, relief and wardship incidents attached to their fiefs, and receive in exchange heritable tenure, the lord's protection, and standing to plead in the lord's court or the king's. Exit means surrendering the fief by escheat or taking the church's path; litigation is real but runs through courts staffed by the very lords they are suing, so the remedy is available without being cheap.
narrative_ontology:constraint_stakeholder(feudal_oath_reciprocity__vassal_coordination_reading, knightly_vassals, beneficiary,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(feudal_oath_reciprocity__vassal_coordination_reading, knightly_vassals, payer).

% Hold lands by frankalmoign and by lay fee, owe limited or commuted service, and collect the charter's liberties. Their alternative forum is canon law and appeal to the papacy, giving them more maneuver than a lay knight of equivalent holding, though their temporal estates remain exposed to royal wardship, taxation and the demands of lay patrons.
narrative_ontology:constraint_stakeholder(feudal_oath_reciprocity__vassal_coordination_reading, ecclesiastical_houses, beneficiary,
    institutional, generational, constrained, national).

% Administer the charter: hear possessory assizes and pleas that vassals bring against their lords, fix relief and wardship limits, and turn the written text into justiciable standards. Their jurisdiction grows precisely as the reciprocity is taken seriously, and they are appointed and paid by the crown whose incidents they adjudicate.
narrative_ontology:constraint_stakeholder(feudal_oath_reciprocity__vassal_coordination_reading, royal_justices_courts, agenda_setter,
    institutional, generational, constrained, national).

% Works the land that funds the fief and the service attached to it. They are not parties to the oath: their labor dues are set by manorial custom and the lord's will rather than by a reciprocal charter, and they have no standing to plead reciprocity in the court that enforces it. What the oath bounds for the free tenant is not bounded for them.
narrative_ontology:constraint_stakeholder(feudal_oath_reciprocity__vassal_coordination_reading, unfree_peasantry, excluded,
    powerless, biographical, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(feudal_oath_reciprocity__vassal_coordination_reading, crown_lordship).
narrative_ontology:fixing_cost_class(feudal_oath_reciprocity__vassal_coordination_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Converts a relationship of raw military power into a justiciable, inheritable bargain: it secures land tenure together with the military and administrative service attached to it, and gives each party a claim on the other that a court can enforce, in a world with no standing army, no salaried bureaucracy, and no state monopoly on force.
% TRANSFER_FUNCTION: Moves military service, counsel, extraordinary aids, relief, wardship, marriage rights and escheat from the vassal up to the lordship; moves protection, justice, heritable tenure and the charter's limits back down from the lordship to the tenant. The manorial surplus that funds the whole arrangement moves up from unfree tenants who are outside the oath.
% ABSENT_VOICES: The unfree peasantry, who fund the fief and cannot plead the charter; heirs and heiresses whose wardship and marriage are sold; and women of the tenant class, who hold interests in fiefs but are not parties to the homages that define them. They would press the reciprocity claim past the free male tenant class, and the same courts that enforce the oath would have to hear them.
% DISAPPEARANCE_RATIONALE: Tenure, military recruitment, court jurisdiction and aristocratic inheritance all run through the oath-charter structure in this period. If it vanished overnight, landholding would revert to possession backed by force, the royal courts would lose their principal business, and the manors that fund the system would reorganize around direct domination.
% FOUNDING_PROBLEM: How to secure military and administrative service and stable, heritable landholding when central government has neither a standing army nor a salaried administration, and how to restrain a lord's arbitrary dispossession of his tenants.
% FOUNDING_PROBLEM_CORROBORATION: The crown attests the service problem is still live, citing scutage demands and wardship revenues; the barons attest the restraint-of-arbitrary-power problem is live, citing the 1215 charter's clauses on relief, wardship and amercements; the peasantry is never asked. External corroboration comes from the plea rolls and from Glanvill and Bracton, whose treatises describe the customary bounds as operative law rather than aspiration.
narrative_ontology:disappearance_verdict(feudal_oath_reciprocity__vassal_coordination_reading, world_rearranges).
narrative_ontology:founding_problem_status(feudal_oath_reciprocity__vassal_coordination_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(feudal_oath_reciprocity__vassal_coordination_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(feudal_oath_reciprocity__vassal_coordination_reading, 'none', 1).
narrative_ontology:epsilon_provenance(feudal_oath_reciprocity__vassal_coordination_reading, 0.32, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(feudal_oath_reciprocity__vassal_coordination_reading_tests).
:- end_tests(feudal_oath_reciprocity__vassal_coordination_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.32: real service and incidents, but bounded by the text and offset by protection and heritable tenure - above the enforcement-mechanism coordination floor, below the range where the arrangement would be primarily extractive. Suppression 0.38: distraint and forfeiture are real, but exits exist (escheat, the church, royal justice), so coercion is moderate. Theater 0.38: homage is ritual and ritual does legal work, but by the end of the interval the court does most of the binding. Accessibility collapse 0.35: alternatives persisted (allodial tenure, church tenure, burgage tenure in towns). Resistance 0.38: vassals litigated, demanded charters and rebelled. The measurement series share one time grid (seven points on 0-120): extractiveness rises gently as incidents monetize and fiscal demands grow, and theater rises as the ritual outlives its constitutive function relative to the courts.
 *
 * PERSPECTIVAL GAP:
 *   From the lordship seat the oath is a service-and-tenure bargain it administers at cost; from the knightly seat the same charter is the only thing standing between a family and arbitrary dispossession; from the baronial seat it is protection against the crown and a tool over inferiors at the same time; from the peasantry's position it is an arrangement among others that fixes nothing for them. The engine computes these divergences from power and exit options, not from the authored claim.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are the four free seats: crown, barons, knights, church. Under this reading each is a net beneficiary of the coordination - service for the lordship, protection and heritable tenure for the tenants - so derived directionality for all four sits near the beneficiary end and effective extraction is damped. No victim class is declared: the manorial laborers who fund the fief are not parties to the oath and are listed as excluded rather than as victims, so they do not enter the beneficiary/victim derivation. No overrides are authored, because the derivation from the declarations matches the reading's structure. If the incidents are later shown to be rents rather than prices (see the incident_receipts_vs_reciprocal_outlay omega), the vassal seat moves toward the target end and the story trends toward tangled rope.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading separates the coordination component from the extraction component by asking what the charter actually enforced, not what the oath's ideology claims. If the reciprocal bounds were enforced only on parchment, the constraint degrades into the extraction pattern; if the oath's force were purely sacramental, it would be a different constraint entirely. Measuring extractiveness above the coordination floor while keeping suppression and theater moderate keeps both possibilities visible instead of resolving them by fiat. The charter form has outlived the tenure order, but its mandate - bounded, justiciable obligation between ruler and subject - has been generalized rather than exhausted, so this story does not declare mandatrophy resolved.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among readings of the feudal oath kernel actually sit: in the oath''s normative content, in its enforcement power, or in its sacramental grounding?',
    'Compare court records of vassal-versus-lord litigation against the incidents actually collected, and compare secular plea rolls against ecclesiastical court records for the same classes of dispute.',
    'If charter enforcement rarely ran against lords, this coordination reading describes the oath''s aspiration while the extraction reading describes its operation, and epsilon should be reassessed upward.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This story instantiates one reading of the kernel; sibling readings relocate the same text''s function to extraction or to sacramental mediation.').

omega_variable(
    reciprocity_enforceability_asymmetry,
    'Was the charter''s reciprocity actually enforceable against the lord, or did enforcement run only from vassal to lord?',
    'Plea-roll analysis of vassal claims against lords: how often were lords actually amerced, distrained, or ordered to render account in their own or the king''s courts?',
    'If enforcement was asymmetric, the effective directionality of the vassal seat moves toward full target and the constraint trends toward tangled rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reciprocity_enforceability_asymmetry, empirical, 'Whether the reciprocal bounds were justiciable in practice or only on parchment.').

omega_variable(
    referent_boundary_manorial_labor,
    'Does this constraint''s referent include the manorial labor order that funds the fief, or only the free-tenure oath among lords and vassals?',
    'Explicit referent declaration: model the manorial labor regime as a separate constraint and test whether peasant obligations move with the oath''s charter bounds or independently of them.',
    'If the manorial order is inside the referent, the constraint carries a structural victim class and the low-epsilon rope characterization applies only to the free tenant tier.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(referent_boundary_manorial_labor, conceptual, 'The boundary of what the oath constraint governs: free tenure alone, or the whole surplus-extraction order it rests on.').

omega_variable(
    incident_receipts_vs_reciprocal_outlay,
    'Do the incidents of relief, wardship, marriage and escheat represent rents captured by the lordship, or the price of the protection and justice it is obligated to provide?',
    'Account-level comparison of incident revenue against the lordship''s actual expenditure on protection, court administration and military obligation.',
    'If incident revenue substantially exceeds reciprocal outlay, the receipt surface concentrates at the lordship and the constraint''s extraction component should be reweighted upward.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(incident_receipts_vs_reciprocal_outlay, empirical, 'Whether the receipt of the oath''s extraction is matched by the lord''s reciprocal obligations.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(feudal_oath_reciprocity__vassal_coordination_reading, 0, 120).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(feud_tr_t0, feudal_oath_reciprocity__vassal_coordination_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(feud_tr_t20, feudal_oath_reciprocity__vassal_coordination_reading, theater_ratio, 20, 0.25).
narrative_ontology:measurement(feud_tr_t40, feudal_oath_reciprocity__vassal_coordination_reading, theater_ratio, 40, 0.28).
narrative_ontology:measurement(feud_tr_t60, feudal_oath_reciprocity__vassal_coordination_reading, theater_ratio, 60, 0.31).
narrative_ontology:measurement(feud_tr_t80, feudal_oath_reciprocity__vassal_coordination_reading, theater_ratio, 80, 0.34).
narrative_ontology:measurement(feud_tr_t100, feudal_oath_reciprocity__vassal_coordination_reading, theater_ratio, 100, 0.36).
narrative_ontology:measurement(feud_tr_t120, feudal_oath_reciprocity__vassal_coordination_reading, theater_ratio, 120, 0.38).

% Extraction over time
narrative_ontology:measurement(feud_be_t0, feudal_oath_reciprocity__vassal_coordination_reading, base_extractiveness, 0, 0.24).
narrative_ontology:measurement(feud_be_t20, feudal_oath_reciprocity__vassal_coordination_reading, base_extractiveness, 20, 0.26).
narrative_ontology:measurement(feud_be_t40, feudal_oath_reciprocity__vassal_coordination_reading, base_extractiveness, 40, 0.28).
narrative_ontology:measurement(feud_be_t60, feudal_oath_reciprocity__vassal_coordination_reading, base_extractiveness, 60, 0.29).
narrative_ontology:measurement(feud_be_t80, feudal_oath_reciprocity__vassal_coordination_reading, base_extractiveness, 80, 0.3).
narrative_ontology:measurement(feud_be_t100, feudal_oath_reciprocity__vassal_coordination_reading, base_extractiveness, 100, 0.31).
narrative_ontology:measurement(feud_be_t120, feudal_oath_reciprocity__vassal_coordination_reading, base_extractiveness, 120, 0.32).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(feudal_oath_reciprocity__vassal_coordination_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(feudal_oath_reciprocity__vassal_coordination_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(feudal_oath_reciprocity__vassal_coordination_reading, feudal_oath_reciprocity__lord_extraction_reading).
narrative_ontology:affects_constraint(feudal_oath_reciprocity__vassal_coordination_reading, feudal_oath_reciprocity__ecclesiastical_mediation_reading).

% DUAL FORMULATION NOTE:
% One kernel, three readings of the same oath-charter text. This story measures the standing arrangement as a bounded reciprocal obligation; the sibling readings assess the same text's incidents (extraction) or its sacramental sanction (ecclesiastical mediation). Epsilon differs across readings because each reading's referent emphasizes a different structural element of the same arrangement, not because the arrangement differs.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
