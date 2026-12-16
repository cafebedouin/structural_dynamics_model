% ============================================================================
% CONSTRAINT STORY: technology_reformation_causality__technological_determinism_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_technology_reformation_causality__technological_determinism_reading, []).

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
    domain_priors:emerges_naturally/1,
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
 *   constraint_id: technology_reformation_causality__technological_determinism_reading
 *   human_readable: Vernacular Print Diffusion of Scripture and the Confessional Settlement
 *   domain: history/religion/media
 *
 * SUMMARY:
 *   Movable type did not merely improve copying; it collapsed the marginal
 *   cost of a text. This story is the technological-determinism reading of
 *   the kernel technology_reformation_causality: it holds that once
 *   vernacular scripture could be reproduced by the thousand, the Reformation
 *   followed with the force of a physical consequence, and that Luther,
 *   Calvin, and the printers were adapters of an affordance they did not
 *   create. It is one of three linked readings that share a referent but not
 *   a causal weighting (siblings:
 *   technology_reformation_causality__beneficiary_agency_reading and
 *   technology_reformation_causality__co_constitution_reading). The interval
 *   1450-1600 runs from the first commercial presses to the consolidation of
 *   the confessional settlement after Augsburg. The claimed type states the
 *   reading's structural thesis (inevitability = zero degrees of freedom, a
 *   mountain), while the metrics describe what the arrangement actually did:
 *   it was commercially profitable, it was enforced by princes and
 *   consistories, and it distributed costs unevenly. Claim and metrics are
 *   authored independently and are not reconciled here; the divergence is the
 *   measurement.
 *
 * KEY AGENTS:
 *   - print_shop_operators: Beneficiary (moderate/mobile) â large fixed cost, tiny marginal cost; collects the commercial surplus of cheap reproduction on both sides of the confessional line.
 *   - territorial_princes: Agenda setter and beneficiary (powerful/arbitrage) â converts the crisis into jurisdiction, confessional control, and ecclesiastical property.
 *   - magisterial_reformers: Beneficiary and secondary agenda setter (organized/constrained) â downstream adapters of the press's affordance who set doctrine and church order and depend on princes.
 *   - vernacular_lay_readers: Beneficiary (powerless/constrained) â gains direct access to scripture while remaining tithe-payer and subject.
 *   - humanist_scholars: Beneficiary (moderate/mobile) â philological tooling that both confessions consume.
 *   - roman_church_hierarchy: Agenda setter and secondary payer (institutional/constrained) â administers licensing and the Index while losing benefices and provinces.
 *   - radical_reformers_and_anabaptists: Payer (powerless/trapped) â persecuted by every confession the press armed.
 *   - peasant_commoners: Payer (powerless/trapped) â tithes continue under new masters; the war of 1524-25 kills tens of thousands.
 *   - dispossessed_catholic_clergy: Payer (powerless/constrained) â expelled, dissolved, and pensioned as the property transfers.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(technology_reformation_causality__technological_determinism_reading, 0.52).
domain_priors:suppression_score(technology_reformation_causality__technological_determinism_reading, 0.68).
domain_priors:theater_ratio(technology_reformation_causality__technological_determinism_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(technology_reformation_causality__technological_determinism_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(technology_reformation_causality__technological_determinism_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(technology_reformation_causality__technological_determinism_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(technology_reformation_causality__technological_determinism_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(technology_reformation_causality__technological_determinism_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(technology_reformation_causality__technological_determinism_reading, mountain).
narrative_ontology:human_readable(technology_reformation_causality__technological_determinism_reading, "Vernacular Print Diffusion of Scripture and the Confessional Settlement").
narrative_ontology:topic_domain(technology_reformation_causality__technological_determinism_reading, "history/religion/media").

domain_priors:requires_active_enforcement(technology_reformation_causality__technological_determinism_reading).
domain_priors:emerges_naturally(technology_reformation_causality__technological_determinism_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(technology_reformation_causality__technological_determinism_reading, '99dc1328-f295-45ec-8521-eb5217f573a9').
narrative_ontology:cs_kernel_codification('99dc1328-f295-45ec-8521-eb5217f573a9', distributed).
narrative_ontology:cs_authority_grounding('99dc1328-f295-45ec-8521-eb5217f573a9', expertise).
narrative_ontology:cs_interpretation_layer_present('99dc1328-f295-45ec-8521-eb5217f573a9').
narrative_ontology:cs_reading_relation('99dc1328-f295-45ec-8521-eb5217f573a9', technology_reformation_causality__beneficiary_agency_reading, coexists_with).
narrative_ontology:cs_reading_relation('99dc1328-f295-45ec-8521-eb5217f573a9', technology_reformation_causality__co_constitution_reading, influences).
narrative_ontology:cs_axiom('99dc1328-f295-45ec-8521-eb5217f573a9', foundational, press_cost_structure_determines_outcome).
narrative_ontology:cs_axiom_status(press_cost_structure_determines_outcome, holdable).
narrative_ontology:cs_axiom_grounding('99dc1328-f295-45ec-8521-eb5217f573a9', press_cost_structure_determines_outcome, empirically_contingent).
narrative_ontology:cs_axiom('99dc1328-f295-45ec-8521-eb5217f573a9', secondary, reformers_adapt_to_technological_affordance).
narrative_ontology:cs_axiom_status(reformers_adapt_to_technological_affordance, holdable).
narrative_ontology:cs_axiom_grounding('99dc1328-f295-45ec-8521-eb5217f573a9', reformers_adapt_to_technological_affordance, empirically_contingent).
narrative_ontology:cs_reference_frame('99dc1328-f295-45ec-8521-eb5217f573a9', press_as_autonomous_causal_agent).
narrative_ontology:cs_drift_state('99dc1328-f295-45ec-8521-eb5217f573a9', post_historiographical_revision, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('99dc1328-f295-45ec-8521-eb5217f573a9', '').
narrative_ontology:cs_kernel_id(technology_reformation_causality__technological_determinism_reading, technology_reformation_causality).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(technology_reformation_causality__technological_determinism_reading, print_shop_operators).
narrative_ontology:constraint_beneficiary(technology_reformation_causality__technological_determinism_reading, territorial_princes).
narrative_ontology:constraint_beneficiary(technology_reformation_causality__technological_determinism_reading, magisterial_reformers).
narrative_ontology:constraint_beneficiary(technology_reformation_causality__technological_determinism_reading, vernacular_lay_readers).
narrative_ontology:constraint_beneficiary(technology_reformation_causality__technological_determinism_reading, humanist_scholars).
narrative_ontology:constraint_victim(technology_reformation_causality__technological_determinism_reading, radical_reformers_and_anabaptists).
narrative_ontology:constraint_victim(technology_reformation_causality__technological_determinism_reading, peasant_commoners).
narrative_ontology:constraint_victim(technology_reformation_causality__technological_determinism_reading, dispossessed_catholic_clergy).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(technology_reformation_causality__technological_determinism_reading, roman_church_hierarchy).
narrative_ontology:constraint_vindicates(technology_reformation_causality__technological_determinism_reading, sola_scriptura).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% A press and a font are a large fixed investment; the marginal copy is cheap. Shops in Wittenberg, Basel, Strasbourg, Nuremberg, Antwerp, and Lyon printed Luther's German pamphlets, vernacular Bibles, and Catholic service books, sometimes under the same roof, because demand on both sides of the confessional line was steady. They carry the risk of confiscation, privilege disputes, and prosecution for banned titles, and a printer can move city when a magistrate turns hostile. Their surplus is real but competitive and perishable.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__technological_determinism_reading, print_shop_operators, beneficiary,
    moderate, biographical, mobile, continental).

% Decide which confession their territory will follow and enforce it: licensing printers, granting privileges, banning rivals' books, closing monasteries, and appointing superintendents. Ecclesiastical property, tithes, and jurisdiction over church courts pass to them or to funds they control. After the Peace of Augsburg (1555) the ruler's confession is the territory's, which makes the prince the settlement's administrator. The same prince who shields Luther issues mandates against Anabaptists.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__technological_determinism_reading, territorial_princes, agenda_setter,
    powerful, generational, arbitrage, regional).

% Luther, Melanchthon, Bucer, Zwingli, and their colleagues write, translate, preach, and organize churches. Print gives them reach across cities and a way to keep doctrine synchronized by pamphlet and letter. After excommunication and the imperial ban they cannot go back: they depend on a prince's protection and on the press. They set church orders and catechisms, and they also back the suppression of radicals.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__technological_determinism_reading, magisterial_reformers, beneficiary,
    organized, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(technology_reformation_causality__technological_determinism_reading, magisterial_reformers, agenda_setter).

% Literate burghers, artisans, schoolmasters, and some women read scripture in their own language. They gain direct access to a text that had been mediated by clergy, but they remain parishioners and subjects: tithes continue, now often to a prince or a Protestant church fund, and possessing a book can be evidence in a heresy proceeding depending on where they live. Most Europeans cannot read at all.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__technological_determinism_reading, vernacular_lay_readers, beneficiary,
    powerless, biographical, constrained, local).

% Latin-reading philologists collate manuscripts and print critical editions, including the 1516 Greek New Testament. Both confessions consume their tools: Luther's translation uses the edition produced by Erasmus, who stayed with Rome. They gain reputation and mobility across courts and universities, and several find that the scholarship they made to reform the Church has become ammunition in a war they cannot control.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__technological_determinism_reading, humanist_scholars, beneficiary,
    moderate, biographical, mobile, continental).

% Administers teaching authority, printing privileges, and the licensing of texts, and responds to the crisis with the Index of Prohibited Books (1559), imprimaturs, seminaries, and local inquisitions. It also uses print: indulgence certificates printed in huge numbers are the transaction that provokes Luther. It loses benefices, revenues, and whole provinces in territories that turn Protestant, and its claim to be the sole interpreter of scripture is no longer enforceable in half of Europe.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__technological_determinism_reading, roman_church_hierarchy, agenda_setter,
    institutional, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(technology_reformation_causality__technological_determinism_reading, roman_church_hierarchy, payer).

% Read the same vernacular Bible and conclude that baptism requires adult faith, that tithes and oaths are not binding on Christians, and that the church is a gathered body. Catholic and Protestant authorities alike drown, burn, behead, and expel them, sometimes citing doctrines printed in the same shops. They have no prince to protect them and no territory where their confession is lawful, so exit is not available.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__technological_determinism_reading, radical_reformers_and_anabaptists, payer,
    powerless, biographical, trapped, local).

% Tenants and dependent cultivators pay tithes and rents to whoever holds the benefice, work the land, and fill the armies. The grievances of 1524-25 drew on Reformation language, and Luther's response endorsed the princes' suppression; tens of thousands are killed and the tithe is transferred rather than abolished. Literacy is rare, so the printed Bible is mostly heard, not read, from a preacher.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__technological_determinism_reading, peasant_commoners, payer,
    powerless, biographical, trapped, local).

% Monks, nuns, and benefice holders in Protestant territories face expulsion, forced conformity, or dissolution of their houses, and their revenues go to princes or to new church funds; the English dissolution transfers enormous property. Nuns in particular have almost no legal exit: a closed convent can leave a woman without a recognized household, and some communities resist for decades.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__technological_determinism_reading, dispossessed_catholic_clergy, payer,
    powerless, biographical, constrained, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(technology_reformation_causality__technological_determinism_reading, territorial_princes).
narrative_ontology:fixing_cost_class(technology_reformation_causality__technological_determinism_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Reproduce a standardized text faithfully and cheaply across dispersed communities: once a text is set in type, identical copies cost a fraction of scribal copies, so a shared reference (the vernacular Bible, the catechism, the hymnal, the polemical pamphlet) can be held simultaneously by thousands of readers who never meet.
% TRANSFER_FUNCTION: Moves scriptural authority and the revenues attached to it. Interpretation shifts from the Latin-reading clergy toward vernacular readers, printers, and preachers; ecclesiastical property, tithes, and jurisdiction shift from the Church to territorial princes (and to new Protestant church funds); commercial surplus shifts from scriptoria and stationers to print shops.
% ABSENT_VOICES: The illiterate majority, especially peasants and most women, had no seat in the printed conversation and bore its costs. Radical readers who drew conclusions the magisterial reformers rejected (Anabaptists, spiritualists, anti-tithe communities) were excluded from the settlement and persecuted by every confession. Catholic laypeople in territories that turned Protestant had no vote in the 1555 settlement. The question they would raise: who authorized the new interpreters to become the new authority?
% DISAPPEARANCE_RATIONALE: Confessional churches are built out of printed text: standardized Bibles, catechisms, hymnals, church orders, and the schools that teach them. Remove cheap reproduction in 1517 and the dispute likely stays a monastic and academic controversy of the kind Latin Christendom had contained before (Waldensians, Lollards, Hussites); without it there is no pan-European market for Luther's pamphlets, no synchronized doctrinal positions across cities, and no standardized vernacular liturgy. The same counterfactual also undercuts strict inevitability, which is recorded in the inevitability_counterfactual omega.
% FOUNDING_PROBLEM: How to secure an authoritative, widely available scriptural text in a Christendom where manuscripts were scarce, expensive, and controlled by a clerical monopoly whose fiscal claims (tithes, indulgences, benefices) were widely contested and whose legitimacy had been damaged by the papal schism and conciliar disputes.
% FOUNDING_PROBLEM_CORROBORATION: Contested. The magisterial reformers attest that the problem was scriptural access and the corruption of Church teaching, from the benefiting seat. The Roman hierarchy and Catholic controversialists attest that the problem was clerical discipline and unauthorized interpretation rather than lack of access, from the dispossessed seat. Independent historians of the book (Eisenstein's The Printing Press as an Agent of Change, Gilmont, Chrisman, Grafton) attest from outside the beneficiary set that cheap vernacular print is what made the dispute pan-European. No party attests that the founding problem was insufficient printing absent the theological and fiscal conflict.
narrative_ontology:disappearance_verdict(technology_reformation_causality__technological_determinism_reading, world_rearranges).
narrative_ontology:founding_problem_status(technology_reformation_causality__technological_determinism_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(technology_reformation_causality__technological_determinism_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(technology_reformation_causality__technological_determinism_reading, 'none', 1).
narrative_ontology:epsilon_provenance(technology_reformation_causality__technological_determinism_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(technology_reformation_causality__technological_determinism_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(technology_reformation_causality__technological_determinism_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(technology_reformation_causality__technological_determinism_reading, ExtMetricName, E),
    domain_priors:suppression_score(technology_reformation_causality__technological_determinism_reading, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(technology_reformation_causality__technological_determinism_reading),
    narrative_ontology:constraint_metric(technology_reformation_causality__technological_determinism_reading, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(technology_reformation_causality__technological_determinism_reading, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(technology_reformation_causality__technological_determinism_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.52): the press itself is a coordination gain (cheaper, more accurate text), but the arrangement built on it transferred tithes, benefices, and jurisdiction to princes and subjected populations to confessional coercion; the extraction is real, and it is not mostly captured by the technology. Suppression is high (0.68) because the settlement depended on censorship and force on every side: imperial bans after Worms, the Catholic Index (1559) and local inquisitions, the consistories of Protestant territories, and the drowning, burning, and expulsion of radicals. Theater is moderate-low (0.28): much of the apparatus was functional (schools, catechisms, standardized liturgy), but disputation and polemic grew performative as doctrine hardened. Accessibility collapse (0.62) is high but not mountain-high: once print existed the manuscript monopoly could not be restored, yet alternatives were actively foreclosed for people (radical options suppressed, Catholic worship criminalized in Protestant territories). Resistance (0.55) is substantial: Counter-Reformation, the revolt of 1524-25, and radicals persecuted by every confession. The series runs on one shared grid (0, 30, 67, 80, 105, 150) with 67 = 1517 and 105 = 1555. The receipt surface names territorial_princes: the durable capture was ecclesiastical property and jurisdiction, not the printers' margin, which was real but competitive and perishable. Fixing cost is prohibitive: post-hoc suppression could not restore a manuscript monopoly once the marginal cost of a copy had collapsed. No coercion_grid is authored; the story does not resolve coercion by level.
 *
 * PERSPECTIVAL GAP:
 *   Seats should compute differently. From the prince's seat the constraint is a governing instrument: it converts a theological dispute into jurisdiction, revenues, and confessional uniformity, and the prince administers it. From the printer's seat it is a market. From the magisterial reformer's seat it is a platform and a trap: print gives reach, but the reformer has no exit once the ban is issued and depends on the prince. From the vernacular reader's seat it is access purchased with tithes and obedience. From the radical's seat the same printed Bible that liberated the reader justifies their drowning. The determinist reading flattens these seats into one causal vector; the per-seat computation is what reopens them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: print_shop_operators (commercial surplus), territorial_princes (church property and jurisdiction), magisterial_reformers (platform and institutional position), vernacular_lay_readers (access to scripture, a genuine but partial benefit), humanist_scholars (tools and reputation). Victims: radical_reformers_and_anabaptists (persecuted by all confessions), peasant_commoners (continued tithes, war losses), dispossessed_catholic_clergy (expulsion and dissolution). The Roman hierarchy is not listed as a victim: it administered the response and lost provinces, but its loss is the dissolution of an extractive monopoly rather than a cost imposed on a party with no part in the arrangement; its situation records the loss. Beneficiaries sit toward d=0 and victims toward d=1; the trapped exit of radicals and peasants pushes them nearer the full-target end, while the printers' mobility pulls them toward the beneficiary end. No overrides are declared because the structural declarations already distinguish the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The determinist reading is a mandatrophy risk in the precise sense: a thesis that was once a live explanatory mandate (print as the agent of change) and that persists in textbooks and public history after historians of the book have qualified it (print existed in Italy, Spain, and Portugal without a Reformation; print existed in East Asia for centuries without a comparable rupture). The classification does not settle the history. It prevents two mislabelings: (1) calling the arrangement a mountain because the artifact is irreversible, when irreversibility of the artifact does not make the social settlement natural or beneficiary-free; and (2) calling it a pure extraction, when cheap text reproduction is a genuine coordination gain that its readers did receive. The FSM machinery is the right instrument: a mountain claim with declared beneficiaries and a non-mountain metric profile should not be certified as a summit.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    mountain_vs_constructed_causality,
    'Is the print-scripture constraint a natural law of media technology (a mountain whose effects follow from physical and economic facts regardless of who defends it), or a constructed arrangement that benefits identifiable parties?',
    'Comparative cases: regions with vigorous print industries but no Reformation (Italy, Spain, Portugal), and print cultures centuries older than Europe''s (China, Korea) with no comparable rupture; plus the false-summit coupling diagnostics on this story.',
    'If constructed, the mountain claim fails and the seat computation (which sees beneficiaries, victims, and active enforcement) governs; the determinist reading would then describe an ideology of naturalization rather than a structure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(mountain_vs_constructed_causality, empirical, 'Natural-law versus constructed ambiguity in the press-Reformation causal claim.').

omega_variable(
    inevitability_counterfactual,
    'Was the Reformation inevitable given the press, or only made possible and rapid?',
    'Comparative history of print without Reformation (Italy, Spain), of reformation-like movements without print (Hussite Bohemia, Lollardy), and of state-driven reform (England); plus diffusion studies relating pamphlet output to the survival of reform movements.',
    'If not inevitable, the mountain claim fails: the press is a necessary but not sufficient condition, and the causal weight shifts toward the institutional and theological factors the sibling readings emphasize.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(inevitability_counterfactual, empirical, 'Whether cheap vernacular print determines the outcome or only raises its probability.').

omega_variable(
    committer_reading_relation,
    'How does this reading of the kernel relate to its siblings, and where exactly is the disagreement located?',
    'Read the three readings side by side: this file is technology_reformation_causality__technological_determinism_reading; siblings are technology_reformation_causality__beneficiary_agency_reading and technology_reformation_causality__co_constitution_reading. The disagreement is located in the causal-weight assignment between production-cost reduction and strategic human deployment, not in the facts about presses, prices, or pamphlets.',
    'Changes which seats compute as beneficiaries versus agenda setters (reformers as downstream adapters here, as strategic deployers in the agency reading), and whether the press is modeled as a mountain or as a tool inside a tangled rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(committer_reading_relation, conceptual, 'Committer structure: one reading of the technology_reformation_causality kernel among three.').

omega_variable(
    extraction_incidence,
    'Who captured the surplus released by the dissolution of the Church''s scriptural monopoly: printers, princes, or the new Protestant clergy?',
    'Printing-house account books, records of secularization and benefice transfer, and tithe registers across territories.',
    'Determines whether the receipt surface names a seat or is diffuse, and whether the tithe-paying commoner faces a snare or a coordination gain.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(extraction_incidence, empirical, 'Incidence of the surplus from dissolving the clerical monopoly on scripture.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(technology_reformation_causality__technological_determinism_reading, 0, 150).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tech_tr_t0, technology_reformation_causality__technological_determinism_reading, theater_ratio, 0, 0.05).
narrative_ontology:measurement(tech_tr_t30, technology_reformation_causality__technological_determinism_reading, theater_ratio, 30, 0.1).
narrative_ontology:measurement(tech_tr_t67, technology_reformation_causality__technological_determinism_reading, theater_ratio, 67, 0.18).
narrative_ontology:measurement(tech_tr_t80, technology_reformation_causality__technological_determinism_reading, theater_ratio, 80, 0.22).
narrative_ontology:measurement(tech_tr_t105, technology_reformation_causality__technological_determinism_reading, theater_ratio, 105, 0.26).
narrative_ontology:measurement(tech_tr_t150, technology_reformation_causality__technological_determinism_reading, theater_ratio, 150, 0.28).

% Extraction over time
narrative_ontology:measurement(tech_be_t0, technology_reformation_causality__technological_determinism_reading, base_extractiveness, 0, 0.18).
narrative_ontology:measurement(tech_be_t30, technology_reformation_causality__technological_determinism_reading, base_extractiveness, 30, 0.28).
narrative_ontology:measurement(tech_be_t67, technology_reformation_causality__technological_determinism_reading, base_extractiveness, 67, 0.4).
narrative_ontology:measurement(tech_be_t80, technology_reformation_causality__technological_determinism_reading, base_extractiveness, 80, 0.46).
narrative_ontology:measurement(tech_be_t105, technology_reformation_causality__technological_determinism_reading, base_extractiveness, 105, 0.5).
narrative_ontology:measurement(tech_be_t150, technology_reformation_causality__technological_determinism_reading, base_extractiveness, 150, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(tech_su_t0, technology_reformation_causality__technological_determinism_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(tech_su_t30, technology_reformation_causality__technological_determinism_reading, suppression_requirement, 30, 0.3).
narrative_ontology:measurement(tech_su_t67, technology_reformation_causality__technological_determinism_reading, suppression_requirement, 67, 0.55).
narrative_ontology:measurement(tech_su_t80, technology_reformation_causality__technological_determinism_reading, suppression_requirement, 80, 0.62).
narrative_ontology:measurement(tech_su_t105, technology_reformation_causality__technological_determinism_reading, suppression_requirement, 105, 0.66).
narrative_ontology:measurement(tech_su_t150, technology_reformation_causality__technological_determinism_reading, suppression_requirement, 150, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(technology_reformation_causality__technological_determinism_reading, information_standard).
narrative_ontology:affects_constraint(technology_reformation_causality__technological_determinism_reading, technology_reformation_causality__beneficiary_agency_reading).
narrative_ontology:affects_constraint(technology_reformation_causality__technological_determinism_reading, technology_reformation_causality__co_constitution_reading).

% DUAL FORMULATION NOTE:
% The three stories are readings of one kernel and share a referent but not an Îµ. The determinist reading attributes the causal weight to the press's production-cost structure and models technology as a mountain; the beneficiary-agency reading attributes it to reformers' and printers' strategic deployment; the co-constitution reading attributes it to mutual shaping of press and actors. Each is a separate Îµ-invariant constraint; the shared label 'the printing press caused the Reformation' is the colloquial conflation the decomposition disambiguates.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
