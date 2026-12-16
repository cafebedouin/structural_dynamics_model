% ============================================================================
% CONSTRAINT STORY: reformation_composite__theological_fragmentation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-01-01
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_reformation_composite__theological_fragmentation_reading, []).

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
 *   constraint_id: reformation_composite__theological_fragmentation_reading
 *   human_readable: Confessional Subscription and Enforcement in the Reformation Settlement
 *   domain: historical/religious/political-economic
 *
 * SUMMARY:
 *   Between 1517 and 1648 the Latin church that had adjudicated doctrine
 *   through a single papal court became a set of sworn confessions, each with
 *   its own ministry, catechism, and civil enforcement. This story takes the
 *   confessional standard as the constraint: a binding statement of what must
 *   be believed for salvation, subscribed by clergy, imposed on subjects, and
 *   defended as the settled answer to a question the parties agree is not
 *   open. Its artifacts are the Augsburg Confession, the Formula of Concord,
 *   the Heidelberg Catechism, the decrees of Trent, and the Thirty-nine
 *   Articles; its machinery is the consistory, the visitation, the catechism
 *   examination, and the magistrate's ban. It solves a real problem -- who
 *   may preach, what is taught, how the sacraments are administered, how a
 *   church recognizes another -- and it pays for that solution with tithes,
 *   with offices, and with the fines, expulsions, and executions of people
 *   who read the same Scripture otherwise. Denominational leadership is the
 *   seat that collects from the arrangement while administering it.
 *
 * KEY AGENTS:
 *   - denominational_leadership: agenda setter and secondary beneficiary (institutional/constrained) -- drafts, subscribes, and enforces the confessions; collects tithes and benefices.
 *   - confessional_theological_faculties: beneficiary (organized/constrained) -- produce the standards and the polemic; chairs and standing scale with the sharpness of the boundary.
 *   - territorial_magistrates: agenda setter (institutional/arbitrage) -- imposes a confession on subjects and holds the church property; the one seat with a real option to change sides.
 *   - tithe_paying_parishioners: payer (powerless/constrained) -- funds the parish, receives catechesis and care, is reassigned when the ruler changes.
 *   - radical_reformers: payer (powerless/trapped) -- reads the same text to rejected conclusions; executed by both camps.
 *   - territorial_confessional_minorities: payer (powerless/constrained) -- holds the minority confession; pays extra, is excluded, is expelled.
 *   - peasant_reformers: excluded (powerless/trapped) -- invoked the same Scripture for a reading never admitted to the table.
 *   - humanist_irenicists: observer (moderate/analytical) -- can see every proof text, holds no confessional benefice, is denounced by all sides.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(reformation_composite__theological_fragmentation_reading, 0.62).
domain_priors:suppression_score(reformation_composite__theological_fragmentation_reading, 0.72).
domain_priors:theater_ratio(reformation_composite__theological_fragmentation_reading, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(reformation_composite__theological_fragmentation_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(reformation_composite__theological_fragmentation_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(reformation_composite__theological_fragmentation_reading, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(reformation_composite__theological_fragmentation_reading, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(reformation_composite__theological_fragmentation_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(reformation_composite__theological_fragmentation_reading, tangled_rope).
narrative_ontology:human_readable(reformation_composite__theological_fragmentation_reading, "Confessional Subscription and Enforcement in the Reformation Settlement").
narrative_ontology:topic_domain(reformation_composite__theological_fragmentation_reading, "historical/religious/political-economic").

domain_priors:requires_active_enforcement(reformation_composite__theological_fragmentation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(reformation_composite__theological_fragmentation_reading, 'ff82d952-0a0f-4728-842a-0f0595e7f744').
narrative_ontology:cs_kernel_codification('ff82d952-0a0f-4728-842a-0f0595e7f744', fixed_text).
narrative_ontology:cs_authority_grounding('ff82d952-0a0f-4728-842a-0f0595e7f744', distributed).
narrative_ontology:cs_reading_relation('ff82d952-0a0f-4728-842a-0f0595e7f744', reformation_composite__political_realignment_reading, influences).
narrative_ontology:cs_reading_relation('ff82d952-0a0f-4728-842a-0f0595e7f744', reformation_composite__technological_mediation_reading, coexists_with).
narrative_ontology:cs_axiom('ff82d952-0a0f-4728-842a-0f0595e7f744', foundational, soteriological_commitment_has_independent_causal_force).
narrative_ontology:cs_axiom_status(soteriological_commitment_has_independent_causal_force, holdable).
narrative_ontology:cs_axiom_grounding('ff82d952-0a0f-4728-842a-0f0595e7f744', soteriological_commitment_has_independent_causal_force, empirically_contingent).
narrative_ontology:cs_axiom('ff82d952-0a0f-4728-842a-0f0595e7f744', secondary, confessional_standards_are_constraint_artifacts_not_superstructure).
narrative_ontology:cs_axiom_status(confessional_standards_are_constraint_artifacts_not_superstructure, holdable).
narrative_ontology:cs_axiom_grounding('ff82d952-0a0f-4728-842a-0f0595e7f744', confessional_standards_are_constraint_artifacts_not_superstructure, conventional).
narrative_ontology:cs_reference_frame('ff82d952-0a0f-4728-842a-0f0595e7f744', confessional_conviction_as_causal_center).
narrative_ontology:cs_drift_state('ff82d952-0a0f-4728-842a-0f0595e7f744', post_confessionalization_historiography, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('ff82d952-0a0f-4728-842a-0f0595e7f744', '').
narrative_ontology:cs_kernel_id(reformation_composite__theological_fragmentation_reading, reformation_composite).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(reformation_composite__theological_fragmentation_reading, denominational_leadership).
narrative_ontology:constraint_beneficiary(reformation_composite__theological_fragmentation_reading, confessional_theological_faculties).
narrative_ontology:constraint_victim(reformation_composite__theological_fragmentation_reading, tithe_paying_parishioners).
narrative_ontology:constraint_victim(reformation_composite__theological_fragmentation_reading, radical_reformers).
narrative_ontology:constraint_victim(reformation_composite__theological_fragmentation_reading, territorial_confessional_minorities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Superintendents, consistories, and confessional theologians who draft, subscribe, and enforce the standards. They receive the tithes and benefices attached to the churches they certify, and their standing depends on the standard remaining the settled answer to a question they assert is closed. Leaving the confession would cost them their office, so their own exit is constrained even while they administer the exit rules for others.
narrative_ontology:constraint_stakeholder(reformation_composite__theological_fragmentation_reading, denominational_leadership, agenda_setter,
    institutional, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(reformation_composite__theological_fragmentation_reading, denominational_leadership, beneficiary).

% The university and seminary faculties at Wittenberg, Geneva, Leiden, Louvain, and Salamanca that produce the catechisms, confessions, and polemical literature. They gain chairs, students, and standing in proportion to the sharpness of the boundary they defend; a merger of the confessions would dissolve their subject matter.
narrative_ontology:constraint_stakeholder(reformation_composite__theological_fragmentation_reading, confessional_theological_faculties, beneficiary,
    organized, generational, constrained, continental).

% Princes and city councils who convene disputations, license preachers, take over church property, and impose a confession on their subjects. They can change the confession of a territory, and some do, which gives them options no other seat has; but they need a settled confession to make the church property and the obedience of their subjects administrable.
narrative_ontology:constraint_stakeholder(reformation_composite__theological_fragmentation_reading, territorial_magistrates, agenda_setter,
    institutional, generational, arbitrage, regional).

% Rural and urban laity who fund the parish through tithes and fees and who receive preaching, catechesis, and pastoral care in return. They did not draw the confessions and can be reassigned to another one when their ruler changes, yet they also bind their hope of salvation to the standard they are taught. Emigration is the only real exit and it costs land, kin, and livelihood.
narrative_ontology:constraint_stakeholder(reformation_composite__theological_fragmentation_reading, tithe_paying_parishioners, payer,
    powerless, biographical, constrained, local).

% Anabaptists, Spiritualists, and anti-Trinitarians who read the same Scripture to conclusions the magisterial confessions rejected: adult baptism, gathered churches, the refusal of the sword. They are fined, imprisoned, drowned, or burned by Catholic and Protestant authorities alike, and the authorities who war against each other cooperate in hunting them.
narrative_ontology:constraint_stakeholder(reformation_composite__theological_fragmentation_reading, radical_reformers, payer,
    powerless, generational, trapped, regional).

% Catholics in Protestant lands and Protestants in Catholic lands, together with the crypto-Calvinists and Nicodemites who conform outwardly while holding another view. They pay special taxes in some places, are shut out of offices and guilds, must attend the established worship, and are periodically expelled. Their one consolation is that the boundary moves when their ruler changes.
narrative_ontology:constraint_stakeholder(reformation_composite__theological_fragmentation_reading, territorial_confessional_minorities, payer,
    powerless, biographical, constrained, regional).

% The agrarian movement of 1524 to 1526 that read the recovered gospel as a claim on common land, tithe relief, and the right to call its own pastors. Its reading was answered by Luther and the princes with the same military force, and the Twelve Articles were never admitted to the confessional table even though they argued from the same Scripture.
narrative_ontology:constraint_stakeholder(reformation_composite__theological_fragmentation_reading, peasant_reformers, excluded,
    powerless, immediate, trapped, regional).

% Philologists and conciliarists, from Erasmus through Cassander to Calixtus, who can read every confession's proof texts and see that the parties argue past one another. They hold no benefice tied to a single confession, are consulted by princes and then ignored, and are denounced by every side as indifferentists. They carry the reputational cost of the settlement without collecting its revenues.
narrative_ontology:constraint_stakeholder(reformation_composite__theological_fragmentation_reading, humanist_irenicists, observer,
    moderate, biographical, analytical, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(reformation_composite__theological_fragmentation_reading, denominational_leadership).
narrative_ontology:fixing_cost_class(reformation_composite__theological_fragmentation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Sustains shared doctrine, catechesis, and pastoral discipline for communities that could not agree on the sacraments or on how a person is made right with God, and that had lost the papal court as a common arbiter. The standard gives each community a trained ministry, a criterion for who may preach, a liturgy, and a basis for recognizing sister churches.
% TRANSFER_FUNCTION: Moves tithes, benefices, and lay obedience from parishioners to the clergy and the institutions that certify them; moves church property and jurisdiction to territorial administrations; and turns doctrinal disagreement into legal boundaries along which people are assigned a confession, so that the cost of a theological difference is paid in money, office, and life by those who hold the minority view.
% ABSENT_VOICES: The laity who were never consulted when their territory's confession was set; the radicals who were executed rather than answered; the peasants whose scriptural reading was met with armies; the women who prophesied and were silenced. None of them sat at the disputations and diets where the standards were fixed, and their absence is what let the settlements look like agreements between churches.
% DISAPPEARANCE_RATIONALE: Confessional subscription carried marriage law, inheritance, schooling, poor relief, clerical appointment, and title to large tracts of land. If it vanished overnight, the legal and property order of every European territory would have to be rebuilt, the ministry would lose its criterion of authority, and the population would have to be assigned to something else. The doctrinal commitments are load-bearing for the institutional order, so removing them rearranges the world rather than leaving it as it was.
% FOUNDING_PROBLEM: After the rejection of papal adjudication, how to settle what must be believed for salvation and how to constitute a legitimate ministry and church discipline without a single court of appeal.
% FOUNDING_PROBLEM_CORROBORATION: The confessional leadership attests that the problem is still live, pointing to continuing disagreement over justification and the real presence. From outside the beneficiary set: the ecumenical dialogues attest both real convergence and unclosed disagreement; social and institutional historians attest that the denominations consolidated around property and jurisdiction in ways the founding problem does not explain; the descendants of the radicals attest that the magisterial settlements never answered the question they raised. No seat outside the beneficiary set attests that the problem is settled.
narrative_ontology:disappearance_verdict(reformation_composite__theological_fragmentation_reading, world_rearranges).
narrative_ontology:founding_problem_status(reformation_composite__theological_fragmentation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(reformation_composite__theological_fragmentation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(reformation_composite__theological_fragmentation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(reformation_composite__theological_fragmentation_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(reformation_composite__theological_fragmentation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(reformation_composite__theological_fragmentation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(reformation_composite__theological_fragmentation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is substantial but not total (0.62). The standard really does coordinate: it trains ministers, fixes a liturgy, and lets churches recognize one another, and no participant could have produced that coordination by goodwill once the papal adjudication was rejected. But the standard is enforced by an apparatus the coordinated do not control, and the price is paid by the laity, the radicals, and the minorities. Suppression is high (0.72) because persistence depends on the ban, the visitation, press censorship, and the magistrate's power rather than on the free adhesion of the governed; the radicals are suppressed jointly by authorities at war with each other. Theater is moderate (0.44): the doctrinal disputes are genuinely felt and sometimes genuinely unresolvable, but a growing share of the polemical output defends offices and appointments rather than distinctions anyone outside the faculties could state. Accessibility collapse (0.58) is only partial because territorial exit remained: a subject could emigrate, and after 1555 a ruler's conversion could reassign an entire population, so alternatives were costly rather than closed. Resistance (0.55) records the peasant war, the radical refusals, and periodic lay resistance to an imposed confession. The temporal series runs on one shared grid -- 1517, 1530, 1555, 1580, 1618, 1648 -- and shows extraction and suppression climbing through the confessionalization of the late sixteenth century and peaking in the war before the settlement froze the lines.
 *
 * PERSPECTIVAL GAP:
 *   From the leadership seat the standard is a ministry of truth and a service of order: someone must decide, and the alternative is the endless schism the radicals are said to demonstrate. From the parish seat the same standard is a tax and an assignment: a confession drawn by others, funded by the parish, backed by a magistrate who can reassign a whole population. From the radical seat it is simply the sword of both camps at once. From the humanist seat it is a dispute no party can win and every party can bill. The engine computes these per-seat classifications from power and exit; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The denominational leadership and the theological faculties are the beneficiaries: they collect tithes, offices, and students, and the sharpness of the boundary is the source of their standing, so their d sits near the beneficiary end. The tithe-paying parishioners, the radicals, and the territorial minorities are the targets: they pay in money, exclusion, and life, and their exit is constrained or closed, so their d sits near the target end, highest for the radicals whose exit is genuinely closed. The magistrates are neither: they administer the standard and hold the church property, but they can change confession, so their d sits near symmetric. Their gains come from the secularization the doctrinal conflict made possible, which is why they are authored as agenda setters with arbitrage exit rather than as beneficiaries of this constraint. The humanist observers hold no confessional benefice and are the target of every side's polemic without collecting any settlement's revenues.
 *
 * MANDATROPHY ANALYSIS:
 *   The risk here is mislabeling in both directions. If the doctrinal commitments were only cover for property, the arrangement would be pure extraction and the confessional documents could be read as rhetoric. If the coordination were taken at its own word, the coercion would disappear into a story about ministry. The tangled classification holds both: it records the genuine coordination -- trained ministry, shared liturgy, mutual recognition -- without letting that story absorb the ban, the tithe, and the executions. The genealogy status is contested rather than dead: the original question, how a person is made right with God and who may say so, is not settled for the parties, even though the institutions that administer it have long since acquired interests of their own. A contested status paired with a world-rearranges verdict produces no capture verdict, which is the honest result: the arrangement is both load-bearing and costly.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'Which observable carries the Reformation composite: doctrinal commitment, sovereign interest, or print diffusion?',
    'Counterfactual comparison across the three readings of the kernel: hold one causal factor fixed at a time and ask which classification''s epsilon survives the change of observable.',
    'Adopting the political_realignment reading would move the primary beneficiaries to territorial states and recast the confessional documents as instruments; adopting the technological_mediation reading would move the primary observable to print distribution and recast the doctrinal content as a transmission effect. This story''s epsilon is authored for the standing confessional order under the theological reading''s own lights.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'This constraint is one reading of the reformation_composite kernel (theological_fragmentation_reading); siblings are the political_realignment and technological_mediation readings.').

omega_variable(
    doctrine_institution_causal_direction,
    'Do incompatible soteriological commitments generate the denominations, or do emerging denominational institutions generate the incompatible commitments by elaborating and hardening them after the fact?',
    'Compare the timing of doctrinal articulation against the timing of institutional interest: cases where a confession sharpened after the property settlement (the Formula of Concord after the Peace of Augsburg) against cases where a doctrinal split preceded any material advantage.',
    'If institutions drive doctrine, the coordination function is thinner than claimed and the constraint sits nearer the extraction pole; if doctrine drives institutions, the extraction rides on a genuine coordination problem no participant could have solved by goodwill.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(doctrine_institution_causal_direction, empirical, 'Causal direction between doctrinal incompatibility and denominational consolidation.').

omega_variable(
    confessional_standard_coordination_necessity,
    'Is a binding confessional standard necessary to the coordination it provides -- trained ministry, catechesis, mutual recognition -- or is the standard separable from the coercion that enforces it?',
    'Cases of tolerated plural confession within one polity (Poland-Lithuania, the Netherlands after 1579, private exercise under Westphalia) observed against the coercion apparatus: does the coordination survive where enforcement relaxes?',
    'If coordination survives without coercion, the suppression component is pure extraction and the constraint trends toward an extraction-heavy classification; if coordination collapses into endless schism without a standard, part of the measured extraction is the price of the coordination itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(confessional_standard_coordination_necessity, conceptual, 'Whether the confessional standard''s coordination function is separable from its coercive enforcement.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is the suppression borne by the laity structural (magisterial coercion, tithe law, expulsion) or internalized (the parishioner''s own conviction that the confession is the way of salvation)?',
    'Post-1648 trajectories in territories that changed confession: if lay adhesion follows the ruler, the suppression is structural; if it persists against the ruler, as in the Palatinate after 1613, the confession was internalized and travels with the person.',
    'If internalized, the laity are not simply extracted from: the same standard that costs them also supplies the hope they hold, and the directionality of the payer seat rises toward symmetric rather than target. The scalar suppression measure does not distinguish the two.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Structural versus internalized suppression of lay parishioners under confessional enforcement.').

omega_variable(
    clerical_capture_of_confessional_elaboration,
    'How much of the elaboration of confessional doctrine answers to the theological question, and how much to the offices, benefices, and faculties that elaboration supports?',
    'Compare the density of polemical output against the density of material stakes in individual controversies -- the adiaphoristic, ubiquitarian, and crypto-Calvinist disputes -- where the doctrinal issue tracked contested property and appointments.',
    'High capture would move the beneficiary seats toward the full-beneficiary end and raise effective extraction for the laity; low capture would leave the coordination function dominant.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(clerical_capture_of_confessional_elaboration, empirical, 'Degree to which doctrinal elaboration tracks the material interests of its administrators.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(reformation_composite__theological_fragmentation_reading, 0, 130).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(reformation_theological_tr_t0, reformation_composite__theological_fragmentation_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(reformation_theological_tr_t13, reformation_composite__theological_fragmentation_reading, theater_ratio, 13, 0.26).
narrative_ontology:measurement(reformation_theological_tr_t38, reformation_composite__theological_fragmentation_reading, theater_ratio, 38, 0.34).
narrative_ontology:measurement(reformation_theological_tr_t63, reformation_composite__theological_fragmentation_reading, theater_ratio, 63, 0.4).
narrative_ontology:measurement(reformation_theological_tr_t101, reformation_composite__theological_fragmentation_reading, theater_ratio, 101, 0.38).
narrative_ontology:measurement(reformation_theological_tr_t130, reformation_composite__theological_fragmentation_reading, theater_ratio, 130, 0.44).

% Extraction over time
narrative_ontology:measurement(reformation_theological_be_t0, reformation_composite__theological_fragmentation_reading, base_extractiveness, 0, 0.36).
narrative_ontology:measurement(reformation_theological_be_t13, reformation_composite__theological_fragmentation_reading, base_extractiveness, 13, 0.44).
narrative_ontology:measurement(reformation_theological_be_t38, reformation_composite__theological_fragmentation_reading, base_extractiveness, 38, 0.52).
narrative_ontology:measurement(reformation_theological_be_t63, reformation_composite__theological_fragmentation_reading, base_extractiveness, 63, 0.6).
narrative_ontology:measurement(reformation_theological_be_t101, reformation_composite__theological_fragmentation_reading, base_extractiveness, 101, 0.68).
narrative_ontology:measurement(reformation_theological_be_t130, reformation_composite__theological_fragmentation_reading, base_extractiveness, 130, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(reformation_theological_su_t0, reformation_composite__theological_fragmentation_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(reformation_theological_su_t13, reformation_composite__theological_fragmentation_reading, suppression_requirement, 13, 0.42).
narrative_ontology:measurement(reformation_theological_su_t38, reformation_composite__theological_fragmentation_reading, suppression_requirement, 38, 0.56).
narrative_ontology:measurement(reformation_theological_su_t63, reformation_composite__theological_fragmentation_reading, suppression_requirement, 63, 0.68).
narrative_ontology:measurement(reformation_theological_su_t101, reformation_composite__theological_fragmentation_reading, suppression_requirement, 101, 0.82).
narrative_ontology:measurement(reformation_theological_su_t130, reformation_composite__theological_fragmentation_reading, suppression_requirement, 130, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(reformation_composite__theological_fragmentation_reading, identity_coordination).
narrative_ontology:affects_constraint(reformation_composite__theological_fragmentation_reading, reformation_composite__political_realignment_reading).
narrative_ontology:affects_constraint(reformation_composite__theological_fragmentation_reading, reformation_composite__technological_mediation_reading).

% DUAL FORMULATION NOTE:
% The reformation_composite kernel is decomposed into three readings that share a referent -- the standing confessional order of 1517 to 1648 -- and differ in the observable each treats as primary: doctrinal commitment here, sovereign interest in the political reading, print diffusion in the technological reading. Per the epsilon-invariance principle these are separate constraints rather than one constraint with a measurement parameter, so each carries its own epsilon, its own beneficiary structure, and its own stakeholders. This reading's epsilon is assessed on the confessional order as the theological reading sees it, not on a theological explanation of it.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
