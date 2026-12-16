% ============================================================================
% CONSTRAINT STORY: reformation_event_boundary__theological_climb_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_reformation_event_boundary__theological_climb_reading, []).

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
 *   constraint_id: reformation_event_boundary__theological_climb_reading
 *   human_readable: Papal Doctrinal Authority and the Reformation Separation, 1517-1555 (Theological-Climb Reading)
 *   domain: religious/institutional/historical
 *
 * SUMMARY:
 *   This story models papal doctrinal authority over the terms of salvation
 *   in Latin Christendom as the theological-climb reading assesses it. The
 *   arrangement coordinated a genuine religious order - scripture, creed,
 *   liturgy, law, charity - and at the same time sustained a doctrinal
 *   position the reading holds to be an error, backed by coercive enforcement
 *   and fiscal capture. The reading places the event boundary at the
 *   doctrinal rupture of 1517 and its imperial settlement in 1555, and treats
 *   institutional separation as required by the correction. The claim and the
 *   metrics are authored independently: the claim is tangled rope, while the
 *   measured profile describes substantial extraction and suppression with a
 *   moderate performative share.
 *
 * KEY AGENTS:
 *   - papal_curia: agenda setter and beneficiary (institutional/constrained) - defines doctrine, collects revenues, enforces orthodoxy
 *   - indulgence_financiers: beneficiary (powerful/mobile) - capture the indulgence traffic
 *   - benefice_holding_clergy: beneficiary (moderate/constrained) - live off church offices
 *   - german_princes: beneficiary and secondary agenda setter (powerful/arbitrage) - gain jurisdiction by choosing sides
 *   - habsburg_imperial_authorities: agenda setter (institutional/constrained) - enforce the ban and convene the diets
 *   - evangelical_believers: beneficiary (powerless/constrained) - gain the corrected teaching, bear the wars of religion
 *   - lay_communities: payer (powerless/constrained) - pay tithes and indulgences, receive pastoral goods
 *   - reforming_clergy: payer (moderate/identity_locked) - excommunicated and banned, cannot recant without self-dissolution
 *   - radical_dissenters: payer (powerless/trapped) - persecuted by both confessions
 *   - displaced_catholic_clergy: payer (moderate/constrained) - lose houses and benefices in evangelical territories
 *   - church_historians: analytical observer (analytical/analytical) - periodize and adjudicate the causal claims
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(reformation_event_boundary__theological_climb_reading, 0.64).
domain_priors:suppression_score(reformation_event_boundary__theological_climb_reading, 0.7).
domain_priors:theater_ratio(reformation_event_boundary__theological_climb_reading, 0.52).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(reformation_event_boundary__theological_climb_reading, extractiveness, 0.64).
narrative_ontology:constraint_metric(reformation_event_boundary__theological_climb_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(reformation_event_boundary__theological_climb_reading, theater_ratio, 0.52).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(reformation_event_boundary__theological_climb_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(reformation_event_boundary__theological_climb_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(reformation_event_boundary__theological_climb_reading, tangled_rope).
narrative_ontology:human_readable(reformation_event_boundary__theological_climb_reading, "Papal Doctrinal Authority and the Reformation Separation, 1517-1555 (Theological-Climb Reading)").
narrative_ontology:topic_domain(reformation_event_boundary__theological_climb_reading, "religious/institutional/historical").

domain_priors:requires_active_enforcement(reformation_event_boundary__theological_climb_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(reformation_event_boundary__theological_climb_reading, 'bca0b9b0-2219-4100-a1e0-bca31f5a4b8b').
narrative_ontology:cs_kernel_codification('bca0b9b0-2219-4100-a1e0-bca31f5a4b8b', fixed_text).
narrative_ontology:cs_authority_grounding('bca0b9b0-2219-4100-a1e0-bca31f5a4b8b', extraction).
narrative_ontology:cs_interpretation_layer_present('bca0b9b0-2219-4100-a1e0-bca31f5a4b8b').
narrative_ontology:cs_reading_relation('bca0b9b0-2219-4100-a1e0-bca31f5a4b8b', reformation_event_boundary__political_swap_reading, coexists_with).
narrative_ontology:cs_reading_relation('bca0b9b0-2219-4100-a1e0-bca31f5a4b8b', reformation_event_boundary__composite_overdetermination_reading, influences).
narrative_ontology:cs_axiom('bca0b9b0-2219-4100-a1e0-bca31f5a4b8b', foundational, sola_fide_genuine_doctrinal_discovery).
narrative_ontology:cs_axiom_status(sola_fide_genuine_doctrinal_discovery, holdable).
narrative_ontology:cs_axiom_grounding('bca0b9b0-2219-4100-a1e0-bca31f5a4b8b', sola_fide_genuine_doctrinal_discovery, theological).
narrative_ontology:cs_axiom('bca0b9b0-2219-4100-a1e0-bca31f5a4b8b', foundational, institutional_separation_required_by_correction).
narrative_ontology:cs_axiom_status(institutional_separation_required_by_correction, holdable).
narrative_ontology:cs_axiom_grounding('bca0b9b0-2219-4100-a1e0-bca31f5a4b8b', institutional_separation_required_by_correction, instrumental).
narrative_ontology:cs_reference_frame('bca0b9b0-2219-4100-a1e0-bca31f5a4b8b', theological_primacy_frame).
narrative_ontology:cs_drift_state('bca0b9b0-2219-4100-a1e0-bca31f5a4b8b', contemporary_historiography, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('bca0b9b0-2219-4100-a1e0-bca31f5a4b8b', '').
narrative_ontology:cs_kernel_id(reformation_event_boundary__theological_climb_reading, reformation_event_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(reformation_event_boundary__theological_climb_reading, papal_curia).
narrative_ontology:constraint_beneficiary(reformation_event_boundary__theological_climb_reading, indulgence_financiers).
narrative_ontology:constraint_beneficiary(reformation_event_boundary__theological_climb_reading, benefice_holding_clergy).
narrative_ontology:constraint_beneficiary(reformation_event_boundary__theological_climb_reading, german_princes).
narrative_ontology:constraint_beneficiary(reformation_event_boundary__theological_climb_reading, evangelical_believers).
narrative_ontology:constraint_victim(reformation_event_boundary__theological_climb_reading, lay_communities).
narrative_ontology:constraint_victim(reformation_event_boundary__theological_climb_reading, reforming_clergy).
narrative_ontology:constraint_victim(reformation_event_boundary__theological_climb_reading, radical_dissenters).
narrative_ontology:constraint_victim(reformation_event_boundary__theological_climb_reading, displaced_catholic_clergy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Defines what must be believed for salvation, administers the penitential system, and collects annates, tithes, and the curia's share of indulgence receipts. It enforces orthodoxy through canon-law courts, inquisitors, and the secular arm, and after 1517 it must answer the German challenge. Its institutional identity is bound to the doctrine under correction: it cannot concede the point without dissolving its own authority.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__theological_climb_reading, papal_curia, agenda_setter,
    institutional, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(reformation_event_boundary__theological_climb_reading, papal_curia, beneficiary).

% Banking houses and papal commissioners who advance payments to the curia and recover them from the sale of indulgences across Germany. Their returns depend on the treasury-of-merit doctrine staying authoritative; they can move capital to other ventures, and they do when the traffic is suppressed.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__theological_climb_reading, indulgence_financiers, beneficiary,
    powerful, biographical, mobile, continental).

% Bishops, canons, parish priests, and religious houses who hold income-producing offices. Many are absent from their parishes; their livelihood rests on church property and on the doctrinal authority that makes their offices efficacious. They can denounce abuses but cannot easily leave the system that feeds them.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__theological_climb_reading, benefice_holding_clergy, beneficiary,
    moderate, biographical, constrained, regional).

% Territorial rulers who protect or suppress the reform in their lands, weigh confessional allegiance against interest, and gain jurisdiction over church courts, revenues, and schools. They can choose either side, and the Peace of Augsburg entrenches their power to set the religion of their subjects.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__theological_climb_reading, german_princes, beneficiary,
    powerful, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(reformation_event_boundary__theological_climb_reading, german_princes, agenda_setter).

% The Emperor and the imperial diet, who enforce the ban against Luther, summon him to Worms and Augsburg, and prosecute the Schmalkaldic War. Their reach depends on the princes' cooperation and is bounded by war with France and the Ottomans and by the need for a settlement that keeps the Empire from civil war.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__theological_climb_reading, habsburg_imperial_authorities, agenda_setter,
    institutional, generational, constrained, continental).

% Townspeople and nobles who accept the corrected teaching: they gain vernacular scripture, simplified worship, and the end of compulsory confession and of payments for indulgences, while taking on new catechisms, visitations, and the duty to conform to their prince's confession. They bear the wars of religion that follow 1546.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__theological_climb_reading, evangelical_believers, beneficiary,
    powerless, biographical, constrained, regional).

% Townspeople and peasants who pay tithes, buy indulgences, are bound to annual confession and communion, and can be excluded from the sacramental life on which social standing depends. They receive real pastoral care and charity alongside the demands, hold no effective voice in doctrine, and after the settlement have their confession decided by their prince.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__theological_climb_reading, lay_communities, payer,
    powerless, biographical, constrained, local).

% Luther, Melanchthon, and the evangelical preachers, who are excommunicated, placed under imperial ban, and threatened with execution. They could recant, but recanting would dissolve the person who found the doctrine; they build catechisms, schools, and church ordinances, and depend on princely protection.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__theological_climb_reading, reforming_clergy, payer,
    moderate, biographical, identity_locked, regional).

% Anabaptists, spiritualists, and the peasants of 1525 who take the reformers' teaching further than the reformers allow and are persecuted by Roman and evangelical authorities alike. Drowning, burning, and expulsion reach them from every side, and no territory offers them a safe exit.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__theological_climb_reading, radical_dissenters, payer,
    powerless, biographical, trapped, local).

% Monks, nuns, and parish priests in territories that turn evangelical, who lose their houses, benefices, and legal standing and must conform, emigrate, or live in hiding. Religious houses are dissolved and their property taken by princes; some clergy convert, some join the Catholic reform, some are left destitute.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__theological_climb_reading, displaced_catholic_clergy, payer,
    moderate, biographical, constrained, regional).

% Academic and confessional historians who periodize the event, weigh the causal claims, and read visitation records, indulgence accounts, and Luther's manuscripts. They hold no stake in the revenues or the doctrine, though their careers and confessions shape which accounts they defend.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__theological_climb_reading, church_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(reformation_event_boundary__theological_climb_reading, papal_curia).
narrative_ontology:fixing_cost_class(reformation_event_boundary__theological_climb_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: The Latin church's sacramental and penitential system coordinated a common religious world across Latin Christendom: a shared canon of scripture and creed, a liturgy administered by a trained priesthood, canon-law courts that adjudicated marriage, property, and charity, monastic institutions that preserved learning and ran poor relief, and a doctrinal authority at the center that settled disputes about what must be believed for salvation.
% TRANSFER_FUNCTION: It moved money and authority upward: tithes, annates, and indulgence receipts from parishes and towns to the curia, the benefice-holding clergy, and the indulgence commissioners and their banking houses; and it concentrated in the papal magisterium the power to define what the laity must believe and do for salvation.
% ABSENT_VOICES: The laity in general, and women in particular, had no seat in councils, disputations, or diets; the radical reformers were excluded from the settlements and suppressed by both Roman and evangelical authorities; the Catholic laity of territories ceded at Augsburg had no voice in their own confession. They would object that both settlements imposed doctrine by territorial authority rather than persuasion.
% DISAPPEARANCE_RATIONALE: The interval shows what happens when the papal monopoly over the terms of salvation is broken in part of Europe: parishes are reorganized, religious houses dissolved, liturgy and catechesis rewritten, church property transferred, and political sovereignty refounded on confessional territory. Partition rather than disappearance still rearranges the world of Latin Christendom; it does not leave it unchanged.
% FOUNDING_PROBLEM: How to secure and transmit the means of salvation across a fragmented post-Roman world: which books are scriptural, which creed is apostolic, which sacraments are valid, and who is authorized to say so.
% FOUNDING_PROBLEM_CORROBORATION: The curia attests that the problem was definitively solved by the magisterium; the reformers attest that it remains live and was mis-solved. The nearest corroboration from outside the benefiting parties is the documentary record of visitation reports, synodal statutes, and indulgence accounts, read by academic historians who benefit from neither church: that record shows both functioning pastoral institutions and the fiscal machinery the reformers denounced.
narrative_ontology:disappearance_verdict(reformation_event_boundary__theological_climb_reading, world_rearranges).
narrative_ontology:founding_problem_status(reformation_event_boundary__theological_climb_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(reformation_event_boundary__theological_climb_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(reformation_event_boundary__theological_climb_reading, 'none', 1).
narrative_ontology:epsilon_provenance(reformation_event_boundary__theological_climb_reading, 0.64, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(reformation_event_boundary__theological_climb_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(reformation_event_boundary__theological_climb_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(reformation_event_boundary__theological_climb_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.64: tithe, annate, and indulgence flows are substantially decoupled from pastoral service, and the benefice market transfers income to officeholders rather than to cure of souls. Suppression 0.70: persistence depends on excommunication, the imperial ban, inquisition, and the secular arm, and after 1525 both confessions deploy coercion. Theater 0.52: real liturgy, charity, and legal function coexist with ceremonial and fiscal performance - relic display, indulgence marketing - and confessional polemic after 1530 adds new performance. Accessibility collapse 0.55: the reform itself proves alternatives existed and were taken, but for most laypeople the sacramental economy made exit costly before the 1520s. Resistance 0.60: the evangelical challenge, the peasants' revolt, and the Catholic recovery all register as active resistance to the arrangement as it stood. The temporal series run on one shared grid (1517, 1521, 1525, 1530, 1534, 1547, 1555) so every metric is authored at every point; enforcement capacity peaks in the Schmalkaldic War and falls back with the Peace of Augsburg, while extraction creeps upward as the remaining Catholic sphere is administered more intensively.
 *
 * PERSPECTIVAL GAP:
 *   From the curia's seat the same structure is the guardian of the deposit of faith and the guarantor of order; from the reforming clergy's seat it is a coercive demand to assent to a false doctrine; from lay communities it delivers consolation and demand in one package; from the princes' seat it is a jurisdiction to be acquired. Power and exit differ across these seats, so the engine computes different classifications for each even though all sit inside one arrangement; the aggregate metrics do not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   The curia, the financiers, the benefice holders, and the princes collect the revenues and jurisdictions the arrangement produces and sit toward the beneficiary end (low d); the curia's own exit is constrained because it cannot abandon the doctrine without dissolving. At the powerless seat the two sides diverge: lay communities pay tithes and indulgences and sit toward the target end, while evangelical believers who embraced the correction gained vernacular scripture and relief from the payments, and the radical dissenters were trapped between both confessions and pay the heaviest costs. reforming_clergy is identity_locked because recantation would dissolve the self that found the doctrine; displaced Catholic clergy pay for a correction they did not choose. Church historians are analytical and take no directionality from the arrangement.
 *
 * MANDATROPHY ANALYSIS:
 *   The claim is tangled rope, not snare: the arrangement genuinely coordinated scripture, liturgy, charity, and law, and its beneficiaries include ordinary believers who received pastoral goods, not only the curia. The claim is also not rope: the fiscal machinery and doctrinal coercion are asymmetric and actively enforced, and the indulgence traffic is a clear transfer from the poor to officeholders and bankers. The founding-problem interview keeps the genealogy honest: its status is contested, and no party outside the dispute attests either genealogy, so the documentary record is the nearest external witness. If the Roman answer were demonstrably correct, the arrangement would read as rope; if demonstrably obsolete, as snare; the contest is why the measured type is entangled.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the structural disagreement among readings of the reformation_event_boundary kernel located?',
    'Compare the readings'' authored extractiveness, beneficiary sets, and periodizations over the same referent; if the same arrangement yields different beneficiary seats (curia, princes, believers) or different intervals, the disagreement is located at that structural element rather than in the causal story.',
    'If the disagreement is in the beneficiary structure, the theological claim of doctrinal primacy may hold while a political account of who gained also holds; if it is in causal primacy, the readings are rival empirical accounts of one event.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-axis omega: this constraint is one reading (theological_climb_reading) of kernel reformation_event_boundary; sibling readings political_swap_reading and composite_overdetermination_reading differ on causal primacy, beneficiary seat, and periodization.').

omega_variable(
    luther_discovery_genuineness,
    'Was Luther''s justification-by-faith insight a genuine doctrinal discovery that drove the separation, or a post-hoc rationalization of a political break?',
    'Close reading of Luther''s lectures and correspondence from 1513 to 1521 against the chronology of his conflicts with Rome: if the doctrine precedes and constrains his political options (his refusal of armed revolt in 1525, his refusal of Zwingli at Marburg), the discovery is generative; if his positions track protected political interests, it is post-hoc.',
    'If post-hoc, this reading collapses into the political_swap_reading; if genuine, a political account must explain the doctrine''s independent trajectory.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(luther_discovery_genuineness, empirical, 'Causal priority of the theological discovery over the political break.').

omega_variable(
    periodization_boundary,
    'Is the tight 1517-1555 boundary the structurally correct periodization of the event?',
    'Test alternative boundaries (1525, 1530, 1555, 1648) against structural markers: at which date does the arrangement''s beneficiary structure or enforcement regime change discontinuously?',
    'A wider boundary folds the Catholic reform and the political settlement into the event and shifts the measured extractiveness and suppression trajectories; a tighter one isolates the doctrinal rupture and leaves the settlement outside.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(periodization_boundary, conceptual, 'Where the event boundary falls.').

omega_variable(
    roman_church_victim_status,
    'Is the Roman Church the victim of theological correction or the extractive author of the arrangement?',
    'Separate the institutional seat (curia and hierarchy) from the doctrinal function and measure who captured the revenues and who bore the costs: if the losses fall on ordinary Catholic clergy and laity while the gains sat with the curia, the victim claim is true of some Catholic agents and false of others.',
    'If the Church is an author-beneficiary rather than a victim, the victim set shifts toward lay communities and reforming clergy and the directionality of the institutional seat moves toward the beneficiary end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(roman_church_victim_status, conceptual, 'Victim status of the Roman Church in the correction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(reformation_event_boundary__theological_climb_reading, 1517, 1555).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(refo_tr_t1517, reformation_event_boundary__theological_climb_reading, theater_ratio, 1517, 0.45).
narrative_ontology:measurement(refo_tr_t1521, reformation_event_boundary__theological_climb_reading, theater_ratio, 1521, 0.48).
narrative_ontology:measurement(refo_tr_t1525, reformation_event_boundary__theological_climb_reading, theater_ratio, 1525, 0.46).
narrative_ontology:measurement(refo_tr_t1530, reformation_event_boundary__theological_climb_reading, theater_ratio, 1530, 0.5).
narrative_ontology:measurement(refo_tr_t1534, reformation_event_boundary__theological_climb_reading, theater_ratio, 1534, 0.53).
narrative_ontology:measurement(refo_tr_t1547, reformation_event_boundary__theological_climb_reading, theater_ratio, 1547, 0.55).
narrative_ontology:measurement(refo_tr_t1555, reformation_event_boundary__theological_climb_reading, theater_ratio, 1555, 0.52).

% Extraction over time
narrative_ontology:measurement(refo_be_t1517, reformation_event_boundary__theological_climb_reading, base_extractiveness, 1517, 0.55).
narrative_ontology:measurement(refo_be_t1521, reformation_event_boundary__theological_climb_reading, base_extractiveness, 1521, 0.57).
narrative_ontology:measurement(refo_be_t1525, reformation_event_boundary__theological_climb_reading, base_extractiveness, 1525, 0.59).
narrative_ontology:measurement(refo_be_t1530, reformation_event_boundary__theological_climb_reading, base_extractiveness, 1530, 0.6).
narrative_ontology:measurement(refo_be_t1534, reformation_event_boundary__theological_climb_reading, base_extractiveness, 1534, 0.61).
narrative_ontology:measurement(refo_be_t1547, reformation_event_boundary__theological_climb_reading, base_extractiveness, 1547, 0.63).
narrative_ontology:measurement(refo_be_t1555, reformation_event_boundary__theological_climb_reading, base_extractiveness, 1555, 0.64).

% Suppression requirement over time
narrative_ontology:measurement(refo_su_t1517, reformation_event_boundary__theological_climb_reading, suppression_requirement, 1517, 0.35).
narrative_ontology:measurement(refo_su_t1521, reformation_event_boundary__theological_climb_reading, suppression_requirement, 1521, 0.55).
narrative_ontology:measurement(refo_su_t1525, reformation_event_boundary__theological_climb_reading, suppression_requirement, 1525, 0.58).
narrative_ontology:measurement(refo_su_t1530, reformation_event_boundary__theological_climb_reading, suppression_requirement, 1530, 0.62).
narrative_ontology:measurement(refo_su_t1534, reformation_event_boundary__theological_climb_reading, suppression_requirement, 1534, 0.66).
narrative_ontology:measurement(refo_su_t1547, reformation_event_boundary__theological_climb_reading, suppression_requirement, 1547, 0.78).
narrative_ontology:measurement(refo_su_t1555, reformation_event_boundary__theological_climb_reading, suppression_requirement, 1555, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(reformation_event_boundary__theological_climb_reading, identity_coordination).
narrative_ontology:affects_constraint(reformation_event_boundary__theological_climb_reading, reformation_event_boundary__political_swap_reading).
narrative_ontology:affects_constraint(reformation_event_boundary__theological_climb_reading, reformation_event_boundary__composite_overdetermination_reading).

% DUAL FORMULATION NOTE:
% The reformation_event_boundary kernel is decomposed into three readings over one referent (the Reformation event) with different causal structures, beneficiary sets, and periodizations. Each reading is extractiveness-invariant on its own terms; the family links them so that contamination in one reading's evidence propagates as a warning to the others rather than silently rewriting them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
