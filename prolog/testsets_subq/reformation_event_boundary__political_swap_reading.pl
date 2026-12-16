% ============================================================================
% CONSTRAINT STORY: reformation_event_boundary__political_swap_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_reformation_event_boundary__political_swap_reading, []).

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
 *   constraint_id: reformation_event_boundary__political_swap_reading
 *   human_readable: Reformation Settlement as Princely Authority Transfer, 1517-1648
 *   domain: historical/religious/political
 *
 * SUMMARY:
 *   This constraint is the political-swap reading of the Reformation: the
 *   event is an authority-and-asset transfer from the church to secular
 *   rulers, in which theological dispute supplies the occasion and the
 *   legitimation for a jurisdictional and fiscal realignment. The story
 *   models the settlement regime the transfer produced, periodized from 1517
 *   to the Westphalian settlement of 1648, when the confessional map and the
 *   property titles stabilize. Within the reading, secular princes are the
 *   beneficiaries and administrators of the transfer, the institutional
 *   church is the victim of the asset seizure, the peasant commons and
 *   radical reformers bear the coercive costs of consolidating it, and the
 *   theologians who staff the new churches are beneficiaries with constrained
 *   exits. Metrics are authored from the reading's own seat: extraction is
 *   high because the transfer moved real property and jurisdiction and
 *   imposed confessional conformity, while the coordination function is real
 *   because the settlement ended a jurisdictional impasse and a cycle of
 *   religious war.
 *
 * KEY AGENTS:
 *   - secular_princes: primary beneficiaries and administrators (powerful/mobile) - legislate confession, seize church property, sign the settlements
 *   - urban_magistrates: secondary beneficiaries and local administrators (organized/mobile) - take over church foundations and issue reform ordinances in the cities
 *   - magisterial_theologians: beneficiaries with constrained exit (moderate/constrained) - supply doctrine and staff the new church institutions on princely sufferance
 *   - catholic_church: primary target of the transfer (institutional/constrained) - loses jurisdiction, tithes, and lands
 *   - peasant_commons: target of confessional and seigneurial demands (powerless/trapped) - crushed in 1524-25, then subjected to cuius regio
 *   - radical_reformers: excluded and persecuted (powerless/trapped) - rejected by every confessional party
 *   - habsburg_imperial_office: co-enforcer and constrained negotiator (institutional/constrained) - cannot restore the old order and co-signs the settlement
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(reformation_event_boundary__political_swap_reading, 0.66).
domain_priors:suppression_score(reformation_event_boundary__political_swap_reading, 0.72).
domain_priors:theater_ratio(reformation_event_boundary__political_swap_reading, 0.58).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(reformation_event_boundary__political_swap_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(reformation_event_boundary__political_swap_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(reformation_event_boundary__political_swap_reading, theater_ratio, 0.58).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(reformation_event_boundary__political_swap_reading, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(reformation_event_boundary__political_swap_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(reformation_event_boundary__political_swap_reading, tangled_rope).
narrative_ontology:human_readable(reformation_event_boundary__political_swap_reading, "Reformation Settlement as Princely Authority Transfer, 1517-1648").
narrative_ontology:topic_domain(reformation_event_boundary__political_swap_reading, "historical/religious/political").

domain_priors:requires_active_enforcement(reformation_event_boundary__political_swap_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(reformation_event_boundary__political_swap_reading, '4dde9359-0d85-4811-92a0-9f99e68a740f').
narrative_ontology:cs_kernel_codification('4dde9359-0d85-4811-92a0-9f99e68a740f', distributed).
narrative_ontology:cs_authority_grounding('4dde9359-0d85-4811-92a0-9f99e68a740f', distributed).
narrative_ontology:cs_reading_relation('4dde9359-0d85-4811-92a0-9f99e68a740f', reformation_event_boundary__theological_climb_reading, coexists_with).
narrative_ontology:cs_reading_relation('4dde9359-0d85-4811-92a0-9f99e68a740f', reformation_event_boundary__composite_overdetermination_reading, influences).
narrative_ontology:cs_axiom('4dde9359-0d85-4811-92a0-9f99e68a740f', foundational, princely_jurisdictional_interest_primary).
narrative_ontology:cs_axiom_status(princely_jurisdictional_interest_primary, holdable).
narrative_ontology:cs_axiom_grounding('4dde9359-0d85-4811-92a0-9f99e68a740f', princely_jurisdictional_interest_primary, empirically_contingent).
narrative_ontology:cs_axiom('4dde9359-0d85-4811-92a0-9f99e68a740f', foundational, theology_serves_post_hoc_legitimation).
narrative_ontology:cs_axiom_status(theology_serves_post_hoc_legitimation, holdable).
narrative_ontology:cs_axiom_grounding('4dde9359-0d85-4811-92a0-9f99e68a740f', theology_serves_post_hoc_legitimation, instrumental).
narrative_ontology:cs_axiom('4dde9359-0d85-4811-92a0-9f99e68a740f', secondary, event_boundary_extends_to_westphalian_settlement).
narrative_ontology:cs_axiom_status(event_boundary_extends_to_westphalian_settlement, holdable).
narrative_ontology:cs_axiom_grounding('4dde9359-0d85-4811-92a0-9f99e68a740f', event_boundary_extends_to_westphalian_settlement, conventional).
narrative_ontology:cs_reference_frame('4dde9359-0d85-4811-92a0-9f99e68a740f', princely_authority_transfer_framework).
narrative_ontology:cs_drift_state('4dde9359-0d85-4811-92a0-9f99e68a740f', contemporary_composite_historiography, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('4dde9359-0d85-4811-92a0-9f99e68a740f', '').
narrative_ontology:cs_kernel_id(reformation_event_boundary__political_swap_reading, reformation_event_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(reformation_event_boundary__political_swap_reading, secular_princes).
narrative_ontology:constraint_beneficiary(reformation_event_boundary__political_swap_reading, urban_magistrates).
narrative_ontology:constraint_beneficiary(reformation_event_boundary__political_swap_reading, magisterial_theologians).
narrative_ontology:constraint_victim(reformation_event_boundary__political_swap_reading, catholic_church).
narrative_ontology:constraint_victim(reformation_event_boundary__political_swap_reading, peasant_commons).
narrative_ontology:constraint_victim(reformation_event_boundary__political_swap_reading, radical_reformers).
narrative_ontology:constraint_vindicates(reformation_event_boundary__political_swap_reading, territorial_jurisdiction_over_confession).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Territorial rulers who legislate the confession of their lands, appoint and depose clergy, close monasteries, and take over church lands, tithes, and schools. The settlements of 1555 and 1648 convert their de facto seizures into recognized property titles. They can change confession, bargain with the emperor, or hold mixed arrangements, and the cost of their choices falls mainly on their subjects; dynastic possession gives them a generational horizon.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__political_swap_reading, secular_princes, agenda_setter,
    powerful, generational, mobile, regional).
narrative_ontology:stakeholder_secondary_role(reformation_event_boundary__political_swap_reading, secular_princes, beneficiary).

% City councils that issue reform ordinances, take over church foundations, hospitals, schools, and poor relief, and appoint preachers. The same transfer happens at city scale: the council's confession becomes policy, and property and jurisdiction that belonged to the church pass into civic administration. Their options are wide because cities can bargain with princes and bishops, and their horizon is biographical.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__political_swap_reading, urban_magistrates, beneficiary,
    organized, biographical, mobile, local).
narrative_ontology:stakeholder_secondary_role(reformation_event_boundary__political_swap_reading, urban_magistrates, agenda_setter).

% Preachers and professors who articulate the doctrine, staff the new consistories and schools, and depend on a prince's protection for the survival of their teaching and their persons. They receive offices, salaries, and institutional authority, and they supply the arguments that legitimate the transfer. A theologian who loses favor can be dismissed or exiled, so their exit is narrow.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__political_swap_reading, magisterial_theologians, beneficiary,
    moderate, biographical, constrained, regional).

% The institutional church, including religious orders, monasteries, chapters, and the Roman curia, whose jurisdiction, tithe income, and lands are the substance being transferred. It resists, litigates, and recovers property in some territories after 1555. Its horizon is civilizational and its reach continental, but it cannot opt out of the settlement, and its reform capacity is limited by the curial system under attack.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__political_swap_reading, catholic_church, payer,
    institutional, civilizational, constrained, continental).

% The rural population that pays tithes and dues and now also answers to whichever confession its lord imposes. The 1524-25 revolts, which claimed the gospel against seigneurial demands, were crushed, and afterwards the same gospel was used to preach obedience. Emigration is possible but costly; most people stay and absorb whatever change the treaty lines and the lord's decision bring.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__political_swap_reading, peasant_commons, payer,
    powerless, biographical, trapped, local).

% Anabaptists, spiritualists, and others who concluded that the magisterial settlement was itself the problem. They are persecuted by Catholics and Protestants alike and have no seat at the diets that define the settlement. They would argue that the settlement turns the gospel into the magistrate's property; instead they are excluded and punished.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__political_swap_reading, radical_reformers, payer,
    powerless, immediate, trapped, regional).
narrative_ontology:stakeholder_secondary_role(reformation_event_boundary__political_swap_reading, radical_reformers, excluded).

% The imperial office and its Catholic coalition, which defends the old jurisdiction, prosecutes the war, and ultimately co-signs the settlement because the old order cannot be restored. It administers the legal framework that recognizes the transfer while protecting the church in its own lands. Its options are bounded by the military balance, and its horizon is generational.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__political_swap_reading, habsburg_imperial_office, agenda_setter,
    institutional, generational, constrained, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(reformation_event_boundary__political_swap_reading, secular_princes).
narrative_ontology:fixing_cost_class(reformation_event_boundary__political_swap_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates legal jurisdiction over confession and property in a fragmenting polity: it fixes who may appoint clergy, collect tithes, and define worship within a territory, and it builds treaty mechanisms (the 1555 formula, the 1648 settlement) under which rival confessions can coexist without permanent war. It also consolidates the early modern territorial state by transferring the church's administrative functions (poor relief, schooling, marriage regulation) to secular governments.
% TRANSFER_FUNCTION: Moves jurisdiction, tithes, land, and appointment power from the church to secular rulers and urban councils; moves the costs of confessional conformity (emigration, fines, punishment, billeting, war) onto subjects, peasants, and religious minorities.
% ABSENT_VOICES: The peasant commons, whose 1525 articles were answered with military suppression rather than negotiation; radical reformers, excluded from the diets and persecuted by every confessional party; Catholic subjects in Protestant territories and Protestant subjects in Catholic ones, who had no vote on their ruler's confession; and women, who carried household, charitable, and midwifery functions through the transfer without representation. They would object to the settlement's premise that the magistrate owns the conscience of his territory.
% DISAPPEARANCE_RATIONALE: If the settlement vanished overnight, the property titles to centuries of church lands would be void and the legal composition of the European state system would unwind: the 1648 imperial constitution, the toleration settlements, and the territorial boundaries that still structure German, Dutch, Swiss, and Scandinavian institutions would lose their foundation. The arrangements built on them (state churches, poor-relief systems, school foundations, dynastic legitimacy) would reorganize, and the Catholic Church's institutional property would in principle be restored.
% FOUNDING_PROBLEM: The late-medieval collision between universal papal jurisdiction and territorial sovereignty, aggravated by the fiscal extraction of the Roman curia (indulgences, annates, tithes) and by lay anxiety about salvation. The reformers' challenge to papal authority gave rulers the occasion to resolve the jurisdictional conflict in their own favor.
% FOUNDING_PROBLEM_CORROBORATION: Not from the princes. The gravamina of the German nation and curial fiscal records attest the material grievance before Luther; the Twelve Articles of 1525 attest that peasants read the gospel as a claim about dues and tithes; Anabaptist prison writings attest that radicals saw the settlement as a betrayal of the gospel; and modern social and ecclesiastical historiography (Blickle, Brady, Schilling, Reinhard, Scribner) disputes whether the theological problem was ever the founding one. The princes' own conduct (secularization of monastic lands, the 1555 formula, the 1648 property guarantees) corroborates that jurisdictional and fiscal interests were at stake, though not that they were the only ones.
narrative_ontology:disappearance_verdict(reformation_event_boundary__political_swap_reading, world_rearranges).
narrative_ontology:founding_problem_status(reformation_event_boundary__political_swap_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(reformation_event_boundary__political_swap_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(reformation_event_boundary__political_swap_reading, 'none', 1).
narrative_ontology:epsilon_provenance(reformation_event_boundary__political_swap_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(reformation_event_boundary__political_swap_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(reformation_event_boundary__political_swap_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(reformation_event_boundary__political_swap_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The reading's metrics are authored from its own seat and describe the settlement's operation rather than its theology. Extractiveness is high (0.66): the transfer moved a large share of the church's landed wealth, tithe income, and jurisdiction, and confessional conformity was enforced by penal law. Suppression is higher (0.72): consolidation required the defeat of alternatives, from the crushing of the 1525 revolt to the persecution of Anabaptists and the coercive machinery of cuius regio. Theater is substantial (0.58) because doctrinal formulation did real intellectual work while also legitimating transfers whose beneficiaries were not always the doctrine's most consistent adherents; it rises across the interval as the settlement becomes a property regime defended in theological terms. Accessibility collapse is moderate (0.65): alternatives closed for subjects as the settlement hardened, while princes retained options. Resistance is real (0.60): the church, the peasants, the radicals, and the Habsburgs resisted at different moments, and the settlement absorbed each. The time series is authored on one shared grid (1517, 1530, 1546, 1555, 1618, 1648) so that every metric is asserted at every point the story measures.
 *
 * PERSPECTIVAL GAP:
 *   From the princely seat the settlement reads as coordination: it ends jurisdictional chaos, secures property, and joins governance of conscience to governance of order, so the seat sits near the beneficiary end. From the church seat the same arrangement is sustained expropriation with constrained exit. From the peasant seat it is a double demand: seigneurial dues persist and confessional obligations are added, with trapped exit. From the radical seat it is exclusion compounded by persecution. The engine computes these seat types from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the rulers, magistrates, and theologians who receive jurisdiction, lands, tithes, or offices; their exits range from mobile (princes, magistrates) to constrained-by-dependence (theologians), so their d values sit toward the beneficiary end but not at zero for the theologians. Victims are the institutional church (institutional power, constrained exit), the peasants (powerless, trapped), and the radicals (powerless, trapped), so their d values sit toward the target end. The Habsburg office is a co-enforcer with constrained exit: it signs a settlement it cannot reverse, which puts its d near the middle.
 *
 * MANDATROPHY ANALYSIS:
 *   The settlement's original mandate was to resolve the jurisdictional conflict and end religious war. That mandate is largely dead as a live enforcement project: the property and jurisdictional arrangements persist in state churches, concordats, and the territorial boundaries of 1648, while the confessional coercion that justified them has been progressively dismantled. The reading separates this atrophy from pure extraction: the settlement did coordinate, and its legal machinery continues without its theological warrant. Whether what remains is inertia (a piton-like residue) or a live coordination function (a tangled rope whose extractive component has attenuated) is the question the classification is meant to keep open rather than settle by assertion.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the kernel reformation_event_boundary (reading: political_swap_reading). Where does the disagreement with sibling readings structurally live?',
    'Compare this constraint''s emitted structure against the sibling constraints on the same kernel: the causal driver (princely interest vs. doctrinal breakthrough vs. irreducible composite), the victim set (the church as asset-seizure victim vs. a doctrinal community), and the periodization endpoint (1648 vs. 1530 or 1555).',
    'A different endpoint changes the interval and the measured extraction; a different victim set changes directionality for the church seat.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-reading location for reformation_event_boundary.').

omega_variable(
    driver_primacy_under_determination,
    'Does the evidence establish that princely political interest was the primary driver, or only a necessary condition?',
    'Counterfactual comparison of movements that survived without territorial sponsorship (Anabaptist congregations, spiritualist circles) and of cities where reform succeeded without princely initiative; sequencing of property seizure against doctrinal legislation in princely archives.',
    'If reform could survive without princes, the primacy claim weakens and the doctrinal reading gains relative weight.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(driver_primacy_under_determination, empirical, 'Whether princely sponsorship was necessary or primary.').

omega_variable(
    sincerity_vs_fiscal_interest,
    'Did rulers adopt reform from conviction, from fiscal interest, or from both, and can the sources distinguish them?',
    'Case reconstruction of conversion decisions against fiscal records: whether seizures preceded or followed confessional commitment, and whether rulers who stayed Catholic had comparable fiscal opportunities (the Habsburg lands retained church property).',
    'If conviction consistently precedes seizure, the post-hoc-rationalization premise fails for those cases; if seizure precedes, it is corroborated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sincerity_vs_fiscal_interest, empirical, 'Conviction versus fiscal interest in princely confession.').

omega_variable(
    periodization_boundary,
    'Should the event boundary extend to Westphalia (1648) or close at Augsburg (1555) or the early reformations (1530)?',
    'Test which endpoint is causally load-bearing for the settlement: the confessional map is largely fixed in 1555, but property guarantees, legal recognition, and the end of enforcement war are stabilized in 1648.',
    'The choice changes the interval, includes or excludes the Thirty Years'' War, and shifts measured extractiveness and suppression.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(periodization_boundary, conceptual, 'Where the event''s settlement boundary lies.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(reformation_event_boundary__political_swap_reading, 1517, 1648).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(refo_tr_t1517, reformation_event_boundary__political_swap_reading, theater_ratio, 1517, 0.32).
narrative_ontology:measurement(refo_tr_t1530, reformation_event_boundary__political_swap_reading, theater_ratio, 1530, 0.4).
narrative_ontology:measurement(refo_tr_t1546, reformation_event_boundary__political_swap_reading, theater_ratio, 1546, 0.48).
narrative_ontology:measurement(refo_tr_t1555, reformation_event_boundary__political_swap_reading, theater_ratio, 1555, 0.53).
narrative_ontology:measurement(refo_tr_t1618, reformation_event_boundary__political_swap_reading, theater_ratio, 1618, 0.57).
narrative_ontology:measurement(refo_tr_t1648, reformation_event_boundary__political_swap_reading, theater_ratio, 1648, 0.58).

% Extraction over time
narrative_ontology:measurement(refo_be_t1517, reformation_event_boundary__political_swap_reading, base_extractiveness, 1517, 0.38).
narrative_ontology:measurement(refo_be_t1530, reformation_event_boundary__political_swap_reading, base_extractiveness, 1530, 0.52).
narrative_ontology:measurement(refo_be_t1546, reformation_event_boundary__political_swap_reading, base_extractiveness, 1546, 0.61).
narrative_ontology:measurement(refo_be_t1555, reformation_event_boundary__political_swap_reading, base_extractiveness, 1555, 0.64).
narrative_ontology:measurement(refo_be_t1618, reformation_event_boundary__political_swap_reading, base_extractiveness, 1618, 0.71).
narrative_ontology:measurement(refo_be_t1648, reformation_event_boundary__political_swap_reading, base_extractiveness, 1648, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(refo_su_t1517, reformation_event_boundary__political_swap_reading, suppression_requirement, 1517, 0.3).
narrative_ontology:measurement(refo_su_t1530, reformation_event_boundary__political_swap_reading, suppression_requirement, 1530, 0.52).
narrative_ontology:measurement(refo_su_t1546, reformation_event_boundary__political_swap_reading, suppression_requirement, 1546, 0.66).
narrative_ontology:measurement(refo_su_t1555, reformation_event_boundary__political_swap_reading, suppression_requirement, 1555, 0.6).
narrative_ontology:measurement(refo_su_t1618, reformation_event_boundary__political_swap_reading, suppression_requirement, 1618, 0.78).
narrative_ontology:measurement(refo_su_t1648, reformation_event_boundary__political_swap_reading, suppression_requirement, 1648, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(reformation_event_boundary__political_swap_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(reformation_event_boundary__political_swap_reading, reformation_event_boundary__theological_climb_reading).
narrative_ontology:affects_constraint(reformation_event_boundary__political_swap_reading, reformation_event_boundary__composite_overdetermination_reading).

% DUAL FORMULATION NOTE:
% Kernel family reformation_event_boundary: this reading (political swap) locates the causal center in princely jurisdictional and fiscal interest and periodizes the event to 1648; the theological climb reading locates it in doctrinal breakthrough; the composite reading holds the drivers irreducible. The family shares one kernel and one referent, but each reading instantiates a different constraint with its own epsilon, victim set, and periodization.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
