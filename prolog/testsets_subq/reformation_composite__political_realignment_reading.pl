% ============================================================================
% CONSTRAINT STORY: reformation_composite__political_realignment_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_reformation_composite__political_realignment_reading, []).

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
 *   constraint_id: reformation_composite__political_realignment_reading
 *   human_readable: Cuius Regio Eius Religio: Confessional Differentiation as Territorial Sovereignty
 *   domain: political/religious/historical
 *
 * SUMMARY:
 *   The political realignment reading holds that the Reformation is best
 *   understood as the assertion of territorial sovereignty against the
 *   universal claims of pope and emperor, with confessional differentiation
 *   as the instrument and cuius regio eius religio as the settlement that
 *   made the instrument law. On this reading the decisive actors are princes
 *   and city magistrates who redirected ecclesiastical jurisdiction,
 *   property, and appointments into territorial administration; the decisive
 *   losers are the Roman curia and the Habsburg imperial court, whose
 *   universal claims shrank to one confession among several; the decisive
 *   cost-bearers are subjects compelled into their ruler's confession and
 *   radicals persecuted by both confessions. The epsilon referent is the
 *   standing arrangement under contest as this reading identifies it: the
 *   confessional-territorial settlement and its enforcement apparatus,
 *   assessed by this reading's own lights, not the papal-imperial order it
 *   displaced (which would score higher from the princes' seat) and not the
 *   toleration alternative (which would score near zero). This is one reading
 *   of the reformation_composite kernel; it does not adjudicate among the
 *   readings.
 *
 * KEY AGENTS:
 *   - territorial_princes: agenda setters and primary beneficiaries (powerful/arbitrage) - receive church property, tithes, and jurisdiction
 *   - magisterial_reformers: beneficiaries (moderate/constrained) - supply theology and administration, depend on princely protection
 *   - roman_curia: payer (institutional/constrained) - loses revenue and universal jurisdiction
 *   - habsburg_imperial_court: payer (institutional/constrained) - loses jurisdiction and ecclesiastical resources
 *   - territorial_subjects: payers (powerless/constrained) - compelled confession, costly emigration
 *   - radical_dissidents: payers and excluded (powerless/trapped) - persecuted by both confessions
 *   - reformation_historians: analytical observers (analytical/analytical) - dispute causal weights
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(reformation_composite__political_realignment_reading, 0.62).
domain_priors:suppression_score(reformation_composite__political_realignment_reading, 0.68).
domain_priors:theater_ratio(reformation_composite__political_realignment_reading, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(reformation_composite__political_realignment_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(reformation_composite__political_realignment_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(reformation_composite__political_realignment_reading, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(reformation_composite__political_realignment_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(reformation_composite__political_realignment_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(reformation_composite__political_realignment_reading, tangled_rope).
narrative_ontology:human_readable(reformation_composite__political_realignment_reading, "Cuius Regio Eius Religio: Confessional Differentiation as Territorial Sovereignty").
narrative_ontology:topic_domain(reformation_composite__political_realignment_reading, "political/religious/historical").

domain_priors:requires_active_enforcement(reformation_composite__political_realignment_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(reformation_composite__political_realignment_reading, '1253fe12-c519-4b8b-abac-83c881419004').
narrative_ontology:cs_kernel_codification('1253fe12-c519-4b8b-abac-83c881419004', fixed_text).
narrative_ontology:cs_authority_grounding('1253fe12-c519-4b8b-abac-83c881419004', practice).
narrative_ontology:cs_interpretation_layer_present('1253fe12-c519-4b8b-abac-83c881419004').
narrative_ontology:cs_reading_relation('1253fe12-c519-4b8b-abac-83c881419004', reformation_composite__theological_fragmentation_reading, coexists_with).
narrative_ontology:cs_reading_relation('1253fe12-c519-4b8b-abac-83c881419004', reformation_composite__technological_mediation_reading, influences).
narrative_ontology:cs_axiom('1253fe12-c519-4b8b-abac-83c881419004', foundational, confession_is_a_jurisdictional_claim).
narrative_ontology:cs_axiom_status(confession_is_a_jurisdictional_claim, holdable).
narrative_ontology:cs_axiom_grounding('1253fe12-c519-4b8b-abac-83c881419004', confession_is_a_jurisdictional_claim, conventional).
narrative_ontology:cs_axiom('1253fe12-c519-4b8b-abac-83c881419004', foundational, princely_interest_shapes_the_confessional_map).
narrative_ontology:cs_axiom_status(princely_interest_shapes_the_confessional_map, holdable).
narrative_ontology:cs_axiom_grounding('1253fe12-c519-4b8b-abac-83c881419004', princely_interest_shapes_the_confessional_map, empirically_contingent).
narrative_ontology:cs_reference_frame('1253fe12-c519-4b8b-abac-83c881419004', confessional_territorial_sovereignty).
narrative_ontology:cs_drift_state('1253fe12-c519-4b8b-abac-83c881419004', contemporary_pluralist_constitutional_order, gap(axiom_overriding, substantial, true)).
narrative_ontology:cs_created_at('1253fe12-c519-4b8b-abac-83c881419004', '').
narrative_ontology:cs_kernel_id(reformation_composite__political_realignment_reading, reformation_composite).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(reformation_composite__political_realignment_reading, territorial_princes).
narrative_ontology:constraint_beneficiary(reformation_composite__political_realignment_reading, magisterial_reformers).
narrative_ontology:constraint_victim(reformation_composite__political_realignment_reading, roman_curia).
narrative_ontology:constraint_victim(reformation_composite__political_realignment_reading, habsburg_imperial_court).
narrative_ontology:constraint_victim(reformation_composite__political_realignment_reading, territorial_subjects).
narrative_ontology:constraint_victim(reformation_composite__political_realignment_reading, radical_dissidents).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer the confessional order inside their territories: they adopt or change the confession, appoint superintendents and consistories, redirect tithes and monastic property to territorial uses, and enforce uniformity through visitations and police ordinances. Their leverage is fiscal and military: the Empire needs their taxes and troops, so imperial restitution must be negotiated with them. Exit looks like switching confession or aligning with the emperor, both costly and both historically exercised.
narrative_ontology:constraint_stakeholder(reformation_composite__political_realignment_reading, territorial_princes, agenda_setter,
    powerful, generational, arbitrage, regional).
narrative_ontology:stakeholder_secondary_role(reformation_composite__political_realignment_reading, territorial_princes, beneficiary).

% Supply the theology and the administrative personnel of the princely settlements: they draft church ordinances, staff consistories and schools, and defend the confession at diets and disputations. They receive salaries, protection, and standing from the princes on whom they depend, and their doctrinal options are bounded by what their patrons will tolerate.
narrative_ontology:constraint_stakeholder(reformation_composite__political_realignment_reading, magisterial_reformers, beneficiary,
    moderate, biographical, constrained, regional).

% Loses annates, tithe shares, benefice provisions, and appellate jurisdiction across the reforming territories, and sees its universal pastoral claim reduced to one confession among several inside the Empire. It answers with Trent, with Catholic princes and religious orders, and with refusal to recognize the settlement. Its exit is constrained: it cannot abandon the claims without ceasing to be what it claims to be.
narrative_ontology:constraint_stakeholder(reformation_composite__political_realignment_reading, roman_curia, payer,
    institutional, civilizational, constrained, continental).

% Bears the loss of jurisdiction over reforming estates, of ecclesiastical revenues within them, and of the imperial church as a fiscal and administrative resource, while also using confessional consolidation in its own lands. Its exit is constrained by the imperial constitution, which requires negotiation with the estates, and its position shifts between enforcing restitution and accepting settlement.
narrative_ontology:constraint_stakeholder(reformation_composite__political_realignment_reading, habsburg_imperial_court, payer,
    institutional, generational, constrained, continental).

% Must conform to the confession their ruler adopts or emigrate, with emigration requiring sale of property and payment of an exit fee; they meet visitation protocols, catechism requirements, church discipline, and, in the war years, billeting and contributions. Their bargaining is local and indirect, through refusal, flight, petition, or quiet noncompliance.
narrative_ontology:constraint_stakeholder(reformation_composite__political_realignment_reading, territorial_subjects, payer,
    powerless, biographical, constrained, local).

% Anabaptists, spiritualists, peasants, and other radicals who reject the magisterial settlement are persecuted by both Catholic and Protestant authorities after 1525, with imprisonment, expulsion, and execution documented. They have no seat at the diets that define the settlement, and their communities survive at the margins with effectively closed exit.
narrative_ontology:constraint_stakeholder(reformation_composite__political_realignment_reading, radical_dissidents, payer,
    powerless, biographical, trapped, local).
narrative_ontology:stakeholder_secondary_role(reformation_composite__political_realignment_reading, radical_dissidents, excluded).

% Reconstruct the period from visitation records, consistory minutes, tax registers, correspondence, and printed polemic, and dispute the causal weight of theology, printing, and princely interest. They disagree about whether the settlement is confessionalization from above or a negotiated popular process, and they have no stake in the settlement's operation.
narrative_ontology:constraint_stakeholder(reformation_composite__political_realignment_reading, reformation_historians, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(reformation_composite__political_realignment_reading, territorial_princes).
narrative_ontology:fixing_cost_class(reformation_composite__political_realignment_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Replaces overlapping papal, imperial, episcopal, monastic, and municipal jurisdictions with one administered confession per territory, and provides a legal procedure for confessional coexistence inside the Empire (Augsburg 1555, Westphalia 1648) that bounded religious war and made property and jurisdiction disputes justiciable.
% TRANSFER_FUNCTION: Moves church lands, tithes, benefices, appointments, schools, and poor-relief institutions from the Roman curia and the imperial church to territorial princes and consistories, and moves the cost of confessional uniformity (conformity, emigration, discipline) onto subjects and radicals.
% ABSENT_VOICES: Radical reformers, Anabaptists, peasants, and women religious had no seat at the diets that defined the settlement; Catholic minorities in Protestant territories and Protestant minorities in Catholic ones had no standing under cuius regio eius religio; the Roman curia was not a party to the Peace of Augsburg. These voices would argue for toleration, communal consent, or a general council, and they were answered with persecution, or with emigration rights only after 1648.
% DISAPPEARANCE_RATIONALE: If the confessional settlement vanished overnight, the property map of the German church, the constitutional structure of the Empire, the post-Westphalian state system, and the confessional identities of millions would reorganize: church lands would return or be contested, imperial estates would lose their legal basis, and the settlement machinery that made religious war justiciable would have to be rebuilt or replaced.
% FOUNDING_PROBLEM: The late-medieval imperial church was a jurisdictional tangle (papal provisions and annates, episcopal and monastic immunities, imperial advocacy, municipal claims) that councils had failed to reform, and princes needed a legal basis for worship, schools, and poor relief within their own territories.
% FOUNDING_PROBLEM_CORROBORATION: Territorial chancelleries and the Gravamina nationis germanicae attest the fiscal-jurisdictional complaint from inside the German church; curial and imperial records attest the revenue claims; historians outside the benefiting parties (Schilling and Reinhard on confessionalization, Blickle on communal reform, Brady on princely interest) dispute whether the founding problem was theological or jurisdictional and whether it is now dead.
narrative_ontology:disappearance_verdict(reformation_composite__political_realignment_reading, world_rearranges).
narrative_ontology:founding_problem_status(reformation_composite__political_realignment_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(reformation_composite__political_realignment_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(reformation_composite__political_realignment_reading, 'none', 1).
narrative_ontology:epsilon_provenance(reformation_composite__political_realignment_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(reformation_composite__political_realignment_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(reformation_composite__political_realignment_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(reformation_composite__political_realignment_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as this reading sees the arrangement, independently of the claimed type. Extraction is substantial (0.62): church lands, tithes, and jurisdiction pass to princes and consistories, and subjects bear the costs of uniformity. Suppression is higher (0.68) because conformity is enforced by visitations, expulsion, and, in the war years, by billeting and contributions. Theater is moderate (0.34): confessional justification does real administrative work (schools, poor relief, courts) while legitimating a large transfer of property and power; it peaks in the war years, when the legitimating load is heaviest, and falls at Westphalia, when the settlement is re-functionalized. Accessibility collapse is moderate (0.55): alternatives (toleration, communal consent, a general council, biconfessional arrangements) persisted in the Netherlands, Poland-Lithuania, and several cities. Resistance is substantial (0.60) from curia, imperial court, radicals, and dissenting subjects. All three temporal series share one grid (1517=0, 1537=20, 1555=38, 1577=60, 1597=80, 1617=100, 1630=113, 1648=131); suppression_requirement is authored because the story traces enforcement capacity, and its final value equals the base scalar. The claimed type (tangled rope) and the metrics are not reconciled to each other: the engine computes what it computes.
 *
 * PERSPECTIVAL GAP:
 *   From the princely seat the arrangement is government: ordering worship, schools, poor relief, and law within a territory. From the curial and imperial seats it is expropriation: jurisdiction and revenue taken by arms and ratified by treaty. From the subject seat it is compelled confession. From the radical seat it is persecution by both parties to the settlement. The seats hold different power, exit, and roles, and the engine computes each seat's classification from that structural data; this story does not assign the types.
 *
 * DIRECTIONALITY LOGIC:
 *   Territorial princes and magisterial reformers are declared beneficiaries: princes receive church property, tithes, and jurisdiction; reformers receive protection, salaries, and standing. Princely exit is comparatively open (switch confession, align with the emperor), which keeps their d toward the beneficiary end, while reformers' constrained exit places them nearer the middle. The Roman curia and the Habsburg imperial court are declared victims: they lose revenue and jurisdictional claims and their exit is constrained by their own institutional claims. Territorial subjects and radical dissidents are victims with low power and constrained or trapped exit, which places them nearest the full-target end; emigration exists for subjects but is costly, so 'constrained' rather than 'mobile'.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading guards against two mislabelings. Calling the settlement pure extraction (snare) would ignore the genuine coordination it achieved: a working legal settlement of confessional conflict that bounded religious war and supplied territorial administration. Calling it pure coordination (rope) would ignore the transfer of property and the coercion of subjects and radicals. The tangled rope classification holds both: coordination and extraction run through the same structure, and persistence required active enforcement. Whether the settlement's coordination function has outlived its mandate is disputed, which is why founding_problem_status is contested rather than dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_causal_driver,
    'Is the confessional map of the Empire better explained by princely jurisdictional interest, by the theological content of the reform, or by print-mediated diffusion?',
    'Compare territories where a prince''s confession matched clear material interest with territories where a prince accepted material loss for a confession; test whether theological content constrained the options available to princes or followed their choices.',
    'If interest dominates, this reading''s epsilon is the right description of the arrangement; if doctrine dominates, the theological reading''s epsilon is right and this reading overstates extraction as the driver. The readings remain separate constraints either way (epsilon-invariance).',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location_causal_driver, conceptual, 'The structural element where the sibling readings disagree: the causal driver of confessional alignment.').

omega_variable(
    cuius_regio_cause_or_codification,
    'Is cuius regio eius religio the primary observable of the Reformation or a legal codification of arrangements already de facto in place before 1555?',
    'Date the establishment of territorial confessions (church ordinances, visitations, sequestrations) against the legal recognition dates (Augsburg 1555, Westphalia 1648).',
    'If codification, the epsilon referent narrows to the settlement period and this reading describes consolidation rather than origin; if cause, the principle is constitutive of the whole movement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cuius_regio_cause_or_codification, empirical, 'Whether the legal principle is the cause or the codification of the confessional map.').

omega_variable(
    prince_beneficiary_purity,
    'Were territorial rulers net beneficiaries of the settlement, or were they constrained by confessional commitments that cost them materially?',
    'Case comparison of princes who bore documented costs for their confession (loss of electoral dignity, imperial sanctions) against inventories of secularized property and jurisdictional gains.',
    'If princes were constrained, their directionality moves toward the target end and the beneficiary set narrows to consistories and courts; if they captured the gains, the tangled rope reading stands as authored.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(prince_beneficiary_purity, empirical, 'Whether the declared prince beneficiaries are net receivers or also cost-bearers.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(reformation_composite__political_realignment_reading, 0, 131).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(refo_tr_t0, reformation_composite__political_realignment_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(refo_tr_t20, reformation_composite__political_realignment_reading, theater_ratio, 20, 0.18).
narrative_ontology:measurement(refo_tr_t38, reformation_composite__political_realignment_reading, theater_ratio, 38, 0.24).
narrative_ontology:measurement(refo_tr_t60, reformation_composite__political_realignment_reading, theater_ratio, 60, 0.29).
narrative_ontology:measurement(refo_tr_t80, reformation_composite__political_realignment_reading, theater_ratio, 80, 0.33).
narrative_ontology:measurement(refo_tr_t100, reformation_composite__political_realignment_reading, theater_ratio, 100, 0.38).
narrative_ontology:measurement(refo_tr_t113, reformation_composite__political_realignment_reading, theater_ratio, 113, 0.41).
narrative_ontology:measurement(refo_tr_t131, reformation_composite__political_realignment_reading, theater_ratio, 131, 0.34).

% Extraction over time
narrative_ontology:measurement(refo_be_t0, reformation_composite__political_realignment_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(refo_be_t20, reformation_composite__political_realignment_reading, base_extractiveness, 20, 0.46).
narrative_ontology:measurement(refo_be_t38, reformation_composite__political_realignment_reading, base_extractiveness, 38, 0.53).
narrative_ontology:measurement(refo_be_t60, reformation_composite__political_realignment_reading, base_extractiveness, 60, 0.57).
narrative_ontology:measurement(refo_be_t80, reformation_composite__political_realignment_reading, base_extractiveness, 80, 0.6).
narrative_ontology:measurement(refo_be_t100, reformation_composite__political_realignment_reading, base_extractiveness, 100, 0.66).
narrative_ontology:measurement(refo_be_t113, reformation_composite__political_realignment_reading, base_extractiveness, 113, 0.7).
narrative_ontology:measurement(refo_be_t131, reformation_composite__political_realignment_reading, base_extractiveness, 131, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(refo_su_t0, reformation_composite__political_realignment_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(refo_su_t20, reformation_composite__political_realignment_reading, suppression_requirement, 20, 0.4).
narrative_ontology:measurement(refo_su_t38, reformation_composite__political_realignment_reading, suppression_requirement, 38, 0.5).
narrative_ontology:measurement(refo_su_t60, reformation_composite__political_realignment_reading, suppression_requirement, 60, 0.58).
narrative_ontology:measurement(refo_su_t80, reformation_composite__political_realignment_reading, suppression_requirement, 80, 0.64).
narrative_ontology:measurement(refo_su_t100, reformation_composite__political_realignment_reading, suppression_requirement, 100, 0.72).
narrative_ontology:measurement(refo_su_t113, reformation_composite__political_realignment_reading, suppression_requirement, 113, 0.8).
narrative_ontology:measurement(refo_su_t131, reformation_composite__political_realignment_reading, suppression_requirement, 131, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(reformation_composite__political_realignment_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(reformation_composite__political_realignment_reading, reformation_composite__theological_fragmentation_reading).
narrative_ontology:affects_constraint(reformation_composite__political_realignment_reading, reformation_composite__technological_mediation_reading).

% DUAL FORMULATION NOTE:
% reformation_composite decomposes into three readings of one kernel. Each reading is a separate constraint with its own epsilon, beneficiary structure, and primary observable: political_realignment (jurisdiction and sovereignty; cuius regio as observable), theological_fragmentation (doctrine and soteriology), technological_mediation (print diffusion). They are linked as a family; none is the whole kernel.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
