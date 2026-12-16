% ============================================================================
% CONSTRAINT STORY: technology_reformation_causality__beneficiary_agency_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_technology_reformation_causality__beneficiary_agency_reading, []).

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
 *   constraint_id: technology_reformation_causality__beneficiary_agency_reading
 *   human_readable: Reformer-Printer Press Deployment as Authority Bypass (1517-1555)
 *   domain: history/technology/religion/media
 *
 * SUMMARY:
 *   The vernacular press of the early Reformation was a coalition enterprise
 *   rather than a free-standing technology: reformist theologians selected,
 *   edited, and licensed texts; printing houses financed and manufactured
 *   editions; booksellers moved them through the fairs; and princes and city
 *   councils shielded the whole operation from the imperial ban. This
 *   constraint is the beneficiary_agency_reading of the kernel
 *   technology_reformation_causality. It holds that the press was a tool the
 *   coalition deployed, and that the uneven outcomes of print across Europe
 *   (Erasmian editions, Lutheran mass circulation, suppressed Anabaptist
 *   tracts, Hussite manuscript survival) are explained by who deployed it and
 *   to what interest, not by an inherent tendency of the artifact. The
 *   interval runs from the 1517 theses controversy to the 1555 settlement
 *   that let princes fix their territories' confession.
 *
 * KEY AGENTS:
 *   - - magisterial_reformers: agenda setter (organized/constrained) - directs what is printed and defines orthodox text
 *   - - printing_house_owners: primary beneficiary (moderate/mobile) - captures the sale price and reprint rents
 *   - - territorial_princes_and_councils: beneficiary and secondary agenda setter (powerful/arbitrage) - converts the crisis into jurisdiction and property
 *   - - lay_book_buyers: payer with beneficiary secondary (moderate/constrained) - funds the enterprise and receives the texts
 *   - - roman_curia_and_episcopate: payer (institutional/constrained) - loses interpretive monopoly and revenue
 *   - - radical_preachers_and_printers: payer (powerless/trapped) - suppressed by both confessions after 1525
 *   - - peasant_commoners: payer (powerless/trapped) - bears the revolt and its indemnities
 *   - - journeymen_printers: payer (powerless/trapped) - supplies the labor
 *   - - erasmian_humanists: excluded (moderate/constrained) - supplies the method and is pushed out of the settlement
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(technology_reformation_causality__beneficiary_agency_reading, 0.6).
domain_priors:suppression_score(technology_reformation_causality__beneficiary_agency_reading, 0.6).
domain_priors:theater_ratio(technology_reformation_causality__beneficiary_agency_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(technology_reformation_causality__beneficiary_agency_reading, extractiveness, 0.6).
narrative_ontology:constraint_metric(technology_reformation_causality__beneficiary_agency_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(technology_reformation_causality__beneficiary_agency_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(technology_reformation_causality__beneficiary_agency_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(technology_reformation_causality__beneficiary_agency_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(technology_reformation_causality__beneficiary_agency_reading, tangled_rope).
narrative_ontology:human_readable(technology_reformation_causality__beneficiary_agency_reading, "Reformer-Printer Press Deployment as Authority Bypass (1517-1555)").
narrative_ontology:topic_domain(technology_reformation_causality__beneficiary_agency_reading, "history/technology/religion/media").

domain_priors:requires_active_enforcement(technology_reformation_causality__beneficiary_agency_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(technology_reformation_causality__beneficiary_agency_reading, 'cdc59620-9822-4035-b2af-eeff4d7d86cc').
narrative_ontology:cs_kernel_codification('cdc59620-9822-4035-b2af-eeff4d7d86cc', fixed_text).
narrative_ontology:cs_authority_grounding('cdc59620-9822-4035-b2af-eeff4d7d86cc', distributed).
narrative_ontology:cs_reading_relation('cdc59620-9822-4035-b2af-eeff4d7d86cc', technology_reformation_causality__technological_determinism_reading, forecloses).
narrative_ontology:cs_reading_relation('cdc59620-9822-4035-b2af-eeff4d7d86cc', technology_reformation_causality__co_constitution_reading, coexists_with).
narrative_ontology:cs_axiom('cdc59620-9822-4035-b2af-eeff4d7d86cc', foundational, strategic_agency_priority).
narrative_ontology:cs_axiom_status(strategic_agency_priority, holdable).
narrative_ontology:cs_axiom_grounding('cdc59620-9822-4035-b2af-eeff4d7d86cc', strategic_agency_priority, empirically_contingent).
narrative_ontology:cs_axiom('cdc59620-9822-4035-b2af-eeff4d7d86cc', secondary, coalition_interest_convergence).
narrative_ontology:cs_axiom_status(coalition_interest_convergence, holdable).
narrative_ontology:cs_axiom_grounding('cdc59620-9822-4035-b2af-eeff4d7d86cc', coalition_interest_convergence, instrumental).
narrative_ontology:cs_axiom('cdc59620-9822-4035-b2af-eeff4d7d86cc', secondary, artifact_neutrality).
narrative_ontology:cs_axiom_status(artifact_neutrality, overridden).
narrative_ontology:cs_axiom_grounding('cdc59620-9822-4035-b2af-eeff4d7d86cc', artifact_neutrality, empirically_contingent).
narrative_ontology:cs_reference_frame('cdc59620-9822-4035-b2af-eeff4d7d86cc', instrumental_deployment_frame).
narrative_ontology:cs_drift_state('cdc59620-9822-4035-b2af-eeff4d7d86cc', contemporary_historiography, gap(axiom_overriding, minor, true)).
narrative_ontology:cs_created_at('cdc59620-9822-4035-b2af-eeff4d7d86cc', '').
narrative_ontology:cs_kernel_id(technology_reformation_causality__beneficiary_agency_reading, technology_reformation_causality).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(technology_reformation_causality__beneficiary_agency_reading, printing_house_owners).
narrative_ontology:constraint_beneficiary(technology_reformation_causality__beneficiary_agency_reading, territorial_princes_and_councils).
narrative_ontology:constraint_victim(technology_reformation_causality__beneficiary_agency_reading, lay_book_buyers).
narrative_ontology:constraint_victim(technology_reformation_causality__beneficiary_agency_reading, radical_preachers_and_printers).
narrative_ontology:constraint_victim(technology_reformation_causality__beneficiary_agency_reading, peasant_commoners).
narrative_ontology:constraint_victim(technology_reformation_causality__beneficiary_agency_reading, roman_curia_and_episcopate).
narrative_ontology:constraint_victim(technology_reformation_causality__beneficiary_agency_reading, journeymen_printers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(technology_reformation_causality__beneficiary_agency_reading, lay_book_buyers).
narrative_ontology:constraint_vindicates(technology_reformation_causality__beneficiary_agency_reading, sola_scriptura_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Directs what gets printed. Luther, Melanchthon, and the Wittenberg circle write, revise, and license the vernacular pamphlets, Testaments, and catechisms; they negotiate with printers over editions and prices, court princely protection, and after 1525 press magistrates to police rival radical print. They gain followers, salaries, and the practical power to define orthodox text, while excommunication and the imperial ban leave them dependent on a prince's shelter.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__beneficiary_agency_reading, magisterial_reformers, agenda_setter,
    organized, biographical, constrained, continental).

% Own the presses and the distribution contacts. Houses in Wittenberg, Basel, Strasbourg, Nuremberg, and Augsburg decide what to invest in, and the same house may print Luther, Erasmus, and Catholic polemic within a few years. They capture the sale price and the reprint rents, bear capital risk, piracy, and prosecution if a banned edition is traced to them, and can move to another city or another patron; the successful become wealthy burghers and the unsuccessful fail.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__beneficiary_agency_reading, printing_house_owners, beneficiary,
    moderate, biographical, mobile, continental).

% Elector Frederick of Saxony and the councils of Nuremberg, Strasbourg, and Basel shelter printers and preachers inside their jurisdictions, authorize or forbid presses by ordinance, and bargain with the emperor. They convert the printed crisis into control over church appointments, schools, and monastic property, and after 1555 each prince determines the confession of his territory. Their position is genuinely flexible: they can shelter a reformer, expel him, or change sides as advantage shifts.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__beneficiary_agency_reading, territorial_princes_and_councils, beneficiary,
    powerful, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(technology_reformation_causality__beneficiary_agency_reading, territorial_princes_and_councils, agenda_setter).

% Literate burghers, clergy, artisans, and students buy the Bibles, pamphlets, and hymnals, paying what a book cost against a craftsman's wages. They receive direct vernacular access to scripture and the devotional and educational goods the presses supply, and they also fund the whole enterprise with their purchases while absorbing the confessional discipline that the new authorities impose on them.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__beneficiary_agency_reading, lay_book_buyers, payer,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(technology_reformation_causality__beneficiary_agency_reading, lay_book_buyers, beneficiary).

% Print and preach spiritualist, Anabaptist, and peasant-reform material. Karlstadt, MÃ¼ntzer, Hans Hergot, and the Anabaptist presses use the same workshops the magisterial reformers use, and after 1525 they face the combined hostility of Catholic and Protestant authorities: Hergot is executed in Leipzig, MÃ¼ntzer is executed after MÃ¼hlhausen, Karlstadt is expelled, Anabaptist printers are hunted from city to city. Their exit options close as the magisterial Reformation consolidates.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__beneficiary_agency_reading, radical_preachers_and_printers, payer,
    powerless, biographical, trapped, regional).

% Read the printed pamphlets and hear the preachers in 1524-25, and interpret the gospel message as a claim on tithes, serfdom, and common rights. The revolt is printed as well as armed, and it is crushed by the princes' armies with Luther's written encouragement later in 1525; the survivors pay indemnities, lose common rights, and remain bound to the land. They have the least mobility of any seat and bear the consequences for the longest time.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__beneficiary_agency_reading, peasant_commoners, payer,
    powerless, generational, trapped, local).

% Hold the licensing authority that the presses evade: the curia issues condemnations, theological faculties censure, nuncios and bishops attempt to enforce the imperial ban, and religious orders preach against the reformers. The bypass costs them interpretive monopoly, revenue from benefices and the indulgence traffic, and eventually half of Europe's institutions. Their exit is reform rather than restoration: the Index of Prohibited Books and the Council of Trent trade the monopoly for a disciplined and better-defended Church.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__beneficiary_agency_reading, roman_curia_and_episcopate, payer,
    institutional, generational, constrained, continental).

% Set the type, work the presses, and print whatever the master takes on, for wages and under guild rules. The physical production of the Bible and the polemic is their labor; they have no say in what is printed, are exposed to the same prosecutions as the house, and move between cities looking for work. Their horizon is immediate: a job, a wage, and the journeyman's distant hope of becoming a master.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__beneficiary_agency_reading, journeymen_printers, payer,
    powerless, immediate, trapped, local).

% Supply the Greek and Hebrew scholarship, the editorial method, and the reading public that make scholarly and vernacular print viable, and they object to the dogmatic use made of their tools. Erasmus is courted by both sides and repudiates the violence; by the 1540s the Erasmian middle has no institutional home in either confession. Their voice survives in print but no longer shapes the settlement.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__beneficiary_agency_reading, erasmian_humanists, excluded,
    moderate, biographical, constrained, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(technology_reformation_causality__beneficiary_agency_reading, territorial_princes_and_councils).
narrative_ontology:fixing_cost_class(technology_reformation_causality__beneficiary_agency_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Standardizes and reproduces texts at speed: an author's corrected copy becomes thousands of identical copies distributed across Europe through booksellers' fairs and networks, coordinating authors, printers, and readers without requiring each copy to be approved by the licensing authority that formerly controlled access.
% TRANSFER_FUNCTION: Moves purchase money from book buyers to printing houses and booksellers; moves interpretive authority from the Roman hierarchy to reformist preachers and their princely patrons; and moves the productive labor of the press from journeymen to house owners.
% ABSENT_VOICES: Illiterate rural people, women excluded from the new ecclesiastical offices, and the Erasmian middle are absent from the settlement negotiated by presses and princes; radical spiritualists are present only until 1525, when they are suppressed. They would argue that a print-mediated settlement delivered a new dogmatic authority in place of the old rather than free scriptural access.
% DISAPPEARANCE_RATIONALE: If the coalition's deployment of the press vanished overnight, the confessional map, the vernacular standards, the book trade, and the Catholic reform response would all look different: the Reformation would more closely resemble earlier movements (Hussite Bohemia, the Waldensians) that spread by preaching and manuscript with far smaller reach. The reading insists the dependence is on the strategic deployment rather than on the press as such: the same presses printed Erasmus, Catholic polemic, and Anabaptist tracts, with very different outcomes depending on who controlled them.
% FOUNDING_PROBLEM: How to circulate corrected scripture and reformist polemic across Europe when the ecclesiastical licensing apparatus controlled the legal route to distribution, the printers needed profitable copy, and territorial princes wanted jurisdictional claims against Rome.
% FOUNDING_PROBLEM_CORROBORATION: The reformers attest the bypass goal themselves in prefaces and letters (Luther's 1522 Testament prefaces, his complaints against pirated editions). From outside the benefiting set, Catholic controversialists (Cochlaeus, Eck) and the imperial mandates (Worms 1521, Speyer 1529) attest the same goal as the charge against the reformers, and surviving Wittenberg printing accounts and inventory valuations, studied by modern book historians such as Pettegree, corroborate the printers' commercial motive independently of either party. Historians dispute whether the problem was solved by 1555 or merely transferred to the new territorial churches.
narrative_ontology:disappearance_verdict(technology_reformation_causality__beneficiary_agency_reading, world_rearranges).
narrative_ontology:founding_problem_status(technology_reformation_causality__beneficiary_agency_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(technology_reformation_causality__beneficiary_agency_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(technology_reformation_causality__beneficiary_agency_reading, 'none', 1).
narrative_ontology:epsilon_provenance(technology_reformation_causality__beneficiary_agency_reading, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(technology_reformation_causality__beneficiary_agency_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(technology_reformation_causality__beneficiary_agency_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(technology_reformation_causality__beneficiary_agency_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claim (tangled_rope) and the metrics are authored independently. Extractiveness is 0.60 at the end of the interval, derived from authority-bypass value: what the coalition captured is the value of routing around the licensing monopoly, measured against what the bypass cost the seats that funded it - buyers' money, journeymen's labor, radicals' lives, and the curia's revenue and jurisdiction. Suppression is 0.60: the arrangement did not need coercion to sell books, but it needed active enforcement to hold - territorial ordinances, princely protection against the ban, and after 1525 the policing of radical print. Theater is 0.40 and rising, as confessional formularies, catechisms, and polemical performance replace open textual experiment. Accessibility collapse is 0.55: manuscript and oral transmission did not vanish, but print increasingly set the terms of what could be argued. Resistance is 0.60: the imperial ban, the theological faculties, the Index, and the radical opposition all pushed back. All three temporal series share one time grid (1517, 1521, 1525, 1530, 1534, 1546, 1555), so every metric is authored at every examined point. The suppression dip of the early 1530s tracks the imperial standstill of 1532; the 1546 peak tracks the Schmalkaldic War and the opening of the Council of Trent.
 *
 * PERSPECTIVAL GAP:
 *   From the printing house the arrangement looks like a market with risk and return: the house is paid for producing what the preachers need and can sell. From the reformers' seat it looks like a distribution channel they direct but do not own, and their complaints about pirated and defective editions show the dependency. From the curia's seat it is a coordinated evasion of a legitimate licence. From the peasants' seat it is a discourse that promised rights in 1524-25 and then justified their suppression through the same printed medium. The engine computes each seat's classification from role, power, and exit; the authored claim does not adjudicate between these readings.
 *
 * DIRECTIONALITY LOGIC:
 *   printing_house_owners and territorial_princes_and_councils sit nearest the beneficiary end: they collect revenue and jurisdiction without bearing the doctrinal risk (d low). lay_book_buyers, journeymen_printers, radical_preachers_and_printers, peasant_commoners, and roman_curia_and_episcopate sit toward the target end: they pay money, labor, rights, or authority (d high). Lay buyers are less extreme than the others because they also receive the texts they pay for, while the radical printers and peasants have essentially no exit. magisterial_reformers sit near the middle: they administer the arrangement and collect authority, but carry outlawry risk and depend on princes for protection. erasmian_humanists neither collect nor pay; they supplied the method and lost the settlement.
 *
 * MANDATROPHY ANALYSIS:
 *   The tangled_rope claim guards against two misreadings. Read as pure coordination, the extraction disappears: buyers paid real money, journeymen sold their labor, radicals were executed, and the Roman hierarchy lost revenue and jurisdiction. Read as pure extraction, the coordination disappears: the press solved a reproduction and distribution problem that manuscript copying could not solve at scale, and many participants genuinely benefited. The tangled_rope keeps both in view and forces the engine to weigh them per seat rather than for the story as a whole. The piton question belongs to the later period: after 1555 confessional presses were increasingly maintained for orthodoxy, and the rising theater_ratio marks that drift. That is a hypothesis for a sibling interval, not a claim about 1517-1555.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_causal_weight_location,
    'Does the causal weight of the Reformation''s spread belong to the printing press''s affordances or to the strategic deployment of the press by the reformer-printer coalition?',
    'Comparative study of print in settings without a reformist coalition (Catholic printing programmes, Hussite manuscript transmission, Erasmian bestsellers) and direct comparison of the sibling readings on the same evidence.',
    'If affordances explain the outcome, the determinism reading is preferred and this constraint would be re-authored with the press in the agenda_setter seat; if deployment explains it, the coalition remains the agenda_setter and the press stays a subordinate instrument.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_causal_weight_location, conceptual, 'Kernel technology_reformation_causality, reading beneficiary_agency_reading: where causal weight sits relative to technological_determinism_reading and co_constitution_reading.').

omega_variable(
    press_as_separate_scaffold_constraint,
    'Should the printing technology be authored as its own constraint (a transitional support for the coalition''s enterprise) rather than as an instrument inside this one?',
    'Epsilon-invariance test: measure the press''s extractiveness as a standalone constraint with its own beneficiaries, victims, and exits, then compare with the coalition constraint.',
    'If decomposed, the family gains a scaffold member with its own sunset question (vernacular print as transitional support to confessional establishment) and this story''s extractiveness narrows to the coalition''s own capture.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(press_as_separate_scaffold_constraint, conceptual, 'Decomposition of the printing technology into a separate constraint.').

omega_variable(
    capture_of_bypass_value,
    'Did the durable value of the authority bypass accrue to the printing houses, to the reformist clergy, or to the territorial princes?',
    'Quantitative comparison of printing-house profits and failures with princely receipts from secularization and with the endowment of the new church offices.',
    'Determines gain_flow: if printers captured it, the constraint reads as commercial extraction; if princes did, it reads as a jurisdictional transfer with the printers as transient beneficiaries.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(capture_of_bypass_value, empirical, 'Which seat captured the bypass value.').

omega_variable(
    magisterial_censorship_after_1525,
    'Does post-1525 Protestant licensing and suppression of radicals turn the coalition''s arrangement into pure extraction for the radical printers?',
    'Per-seat comparison of radical and magisterial printers on the same structural data: exits, enforcement, and beneficiary status.',
    'If the radical seat faces extraction with no coordination return, the story carries a snare-like sub-structure even while the coalition seat remains a tangled rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(magisterial_censorship_after_1525, empirical, 'Whether the consolidated magisterial press is purely extractive for radicals.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(technology_reformation_causality__beneficiary_agency_reading, 1517, 1555).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tech_tr_t1517, technology_reformation_causality__beneficiary_agency_reading, theater_ratio, 1517, 0.18).
narrative_ontology:measurement(tech_tr_t1521, technology_reformation_causality__beneficiary_agency_reading, theater_ratio, 1521, 0.22).
narrative_ontology:measurement(tech_tr_t1525, technology_reformation_causality__beneficiary_agency_reading, theater_ratio, 1525, 0.26).
narrative_ontology:measurement(tech_tr_t1530, technology_reformation_causality__beneficiary_agency_reading, theater_ratio, 1530, 0.3).
narrative_ontology:measurement(tech_tr_t1534, technology_reformation_causality__beneficiary_agency_reading, theater_ratio, 1534, 0.33).
narrative_ontology:measurement(tech_tr_t1546, technology_reformation_causality__beneficiary_agency_reading, theater_ratio, 1546, 0.37).
narrative_ontology:measurement(tech_tr_t1555, technology_reformation_causality__beneficiary_agency_reading, theater_ratio, 1555, 0.4).

% Extraction over time
narrative_ontology:measurement(tech_be_t1517, technology_reformation_causality__beneficiary_agency_reading, base_extractiveness, 1517, 0.34).
narrative_ontology:measurement(tech_be_t1521, technology_reformation_causality__beneficiary_agency_reading, base_extractiveness, 1521, 0.44).
narrative_ontology:measurement(tech_be_t1525, technology_reformation_causality__beneficiary_agency_reading, base_extractiveness, 1525, 0.52).
narrative_ontology:measurement(tech_be_t1530, technology_reformation_causality__beneficiary_agency_reading, base_extractiveness, 1530, 0.55).
narrative_ontology:measurement(tech_be_t1534, technology_reformation_causality__beneficiary_agency_reading, base_extractiveness, 1534, 0.57).
narrative_ontology:measurement(tech_be_t1546, technology_reformation_causality__beneficiary_agency_reading, base_extractiveness, 1546, 0.59).
narrative_ontology:measurement(tech_be_t1555, technology_reformation_causality__beneficiary_agency_reading, base_extractiveness, 1555, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(tech_su_t1517, technology_reformation_causality__beneficiary_agency_reading, suppression_requirement, 1517, 0.28).
narrative_ontology:measurement(tech_su_t1521, technology_reformation_causality__beneficiary_agency_reading, suppression_requirement, 1521, 0.55).
narrative_ontology:measurement(tech_su_t1525, technology_reformation_causality__beneficiary_agency_reading, suppression_requirement, 1525, 0.62).
narrative_ontology:measurement(tech_su_t1530, technology_reformation_causality__beneficiary_agency_reading, suppression_requirement, 1530, 0.5).
narrative_ontology:measurement(tech_su_t1534, technology_reformation_causality__beneficiary_agency_reading, suppression_requirement, 1534, 0.48).
narrative_ontology:measurement(tech_su_t1546, technology_reformation_causality__beneficiary_agency_reading, suppression_requirement, 1546, 0.68).
narrative_ontology:measurement(tech_su_t1555, technology_reformation_causality__beneficiary_agency_reading, suppression_requirement, 1555, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(technology_reformation_causality__beneficiary_agency_reading, information_standard).
narrative_ontology:affects_constraint(technology_reformation_causality__beneficiary_agency_reading, technology_reformation_causality__technological_determinism_reading).
narrative_ontology:affects_constraint(technology_reformation_causality__beneficiary_agency_reading, technology_reformation_causality__co_constitution_reading).

% DUAL FORMULATION NOTE:
% The kernel decomposes into three readings rather than one story with a measurement parameter. This reading authors the coalition as the constraint (tangled_rope) and treats the press as a subordinate instrument; a separate scaffold constraint for vernacular print as transitional support could be authored from the same interval; the determinism and co-constitution readings author the artifact's causal role differently. The readings are linked as a family because their epsilon referents differ: here extractiveness measures the coalition's authority-bypass capture, while in the determinism reading it would measure the press's affordances against the Church's monopoly.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
