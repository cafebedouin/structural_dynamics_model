% ============================================================================
% CONSTRAINT STORY: press_reformation_causality__technological_determinism
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_press_reformation_causality__technological_determinism, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: press_reformation_causality__technological_determinism
 *   human_readable: Print-Enabled Vernacular Scripture and Reformation Inevitability (Technological-Determinism Reading)
 *   domain: history_of_technology/religious_history/media_studies
 *
 * SUMMARY:
 *   The printing press is the standard explanation for the Reformation's
 *   speed: cheap vernacular scripture, mass polemic, and a reading public
 *   outran the church's ability to control texts. This story is one reading
 *   of the contested kernel press_reformation_causality: the
 *   technological-determinist reading, which treats the press as an
 *   autonomous enabling technology and the Reformation's success as its
 *   inevitable consequence. The reading presents the technology as a physical
 *   constraint with human responders downstream, and in doing so obscures who
 *   collected the gains (print capital, the magisterial clergy, the princes)
 *   and who bore the costs (rural households, radicals). The story records
 *   that beneficiary/victim structure as authored structural data instead of
 *   adopting the reading's naturalizing frame: claimed_type is the reading's
 *   own claim, while the metrics describe what the record shows, and the
 *   engine computes the divergence.
 *
 * KEY AGENTS:
 *   - print_entrepreneurs: organized/mobile - runs the presses, collects the commercial margin, exposed to prohibition risk
 *   - magisterial_reformers: organized/constrained - sets doctrine, staffs the established churches, collects institutional authority
 *   - territorial_princes: powerful/arbitrage - enforces the confession, captures church lands and jurisdiction
 *   - roman_curia: institutional/constrained - administers prohibition, loses monopoly, adapts its own print economy
 *   - vernacular_lay_readers: moderate/constrained - gains text access, pays tithes, risks prohibited books
 *   - peasant_commoners: powerless/trapped - bears war, dues, and subjection
 *   - radical_reformers: powerless/identity_locked - reads the same texts to different conclusions, persecuted by both sides
 *   - illiterate_majority: powerless/trapped - cannot read the texts, has no voice in the settlement
 *   - media_historians: analytical/analytical - disputes the causal attribution as an observer
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(press_reformation_causality__technological_determinism, 0.58).
domain_priors:suppression_score(press_reformation_causality__technological_determinism, 0.68).
domain_priors:theater_ratio(press_reformation_causality__technological_determinism, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(press_reformation_causality__technological_determinism, extractiveness, 0.58).
narrative_ontology:constraint_metric(press_reformation_causality__technological_determinism, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(press_reformation_causality__technological_determinism, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(press_reformation_causality__technological_determinism, accessibility_collapse, 0.72).
narrative_ontology:constraint_metric(press_reformation_causality__technological_determinism, resistance, 0.48).

% --- Constraint claim ---
narrative_ontology:constraint_claim(press_reformation_causality__technological_determinism, mountain).
narrative_ontology:human_readable(press_reformation_causality__technological_determinism, "Print-Enabled Vernacular Scripture and Reformation Inevitability (Technological-Determinism Reading)").
narrative_ontology:topic_domain(press_reformation_causality__technological_determinism, "history_of_technology/religious_history/media_studies").

domain_priors:requires_active_enforcement(press_reformation_causality__technological_determinism).
domain_priors:emerges_naturally(press_reformation_causality__technological_determinism).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(press_reformation_causality__technological_determinism, 'ef31854e-685e-4e2f-b483-bdde8ead38b6').
narrative_ontology:cs_kernel_codification('ef31854e-685e-4e2f-b483-bdde8ead38b6', distributed).
narrative_ontology:cs_authority_grounding('ef31854e-685e-4e2f-b483-bdde8ead38b6', distributed).
narrative_ontology:cs_reading_relation('ef31854e-685e-4e2f-b483-bdde8ead38b6', press_reformation_causality__strategic_deployment, influences).
narrative_ontology:cs_reading_relation('ef31854e-685e-4e2f-b483-bdde8ead38b6', press_reformation_causality__co_constitution, forecloses).
narrative_ontology:cs_axiom('ef31854e-685e-4e2f-b483-bdde8ead38b6', foundational, technological_autonomy).
narrative_ontology:cs_axiom_status(technological_autonomy, holdable).
narrative_ontology:cs_axiom_grounding('ef31854e-685e-4e2f-b483-bdde8ead38b6', technological_autonomy, empirically_contingent).
narrative_ontology:cs_axiom('ef31854e-685e-4e2f-b483-bdde8ead38b6', foundational, outcome_inevitability).
narrative_ontology:cs_axiom_status(outcome_inevitability, holdable).
narrative_ontology:cs_axiom_grounding('ef31854e-685e-4e2f-b483-bdde8ead38b6', outcome_inevitability, empirically_contingent).
narrative_ontology:cs_axiom('ef31854e-685e-4e2f-b483-bdde8ead38b6', secondary, gain_distribution_not_explanatory).
narrative_ontology:cs_axiom_status(gain_distribution_not_explanatory, holdable).
narrative_ontology:cs_axiom_grounding('ef31854e-685e-4e2f-b483-bdde8ead38b6', gain_distribution_not_explanatory, empirically_contingent).
narrative_ontology:cs_reference_frame('ef31854e-685e-4e2f-b483-bdde8ead38b6', press_as_autonomous_enabler).
narrative_ontology:cs_drift_state('ef31854e-685e-4e2f-b483-bdde8ead38b6', contemporary_historiography, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('ef31854e-685e-4e2f-b483-bdde8ead38b6', '').
narrative_ontology:cs_kernel_id(press_reformation_causality__technological_determinism, press_reformation_causality).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(press_reformation_causality__technological_determinism, print_entrepreneurs).
narrative_ontology:constraint_beneficiary(press_reformation_causality__technological_determinism, magisterial_reformers).
narrative_ontology:constraint_beneficiary(press_reformation_causality__technological_determinism, territorial_princes).
narrative_ontology:constraint_victim(press_reformation_causality__technological_determinism, peasant_commoners).
narrative_ontology:constraint_victim(press_reformation_causality__technological_determinism, radical_reformers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(press_reformation_causality__technological_determinism, vernacular_lay_readers).
narrative_ontology:constraint_victim(press_reformation_causality__technological_determinism, vernacular_lay_readers).
narrative_ontology:constraint_vindicates(press_reformation_causality__technological_determinism, sola_scriptura).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Runs the presses and the book trade: raises capital for presses, paper, and distribution, chooses what to set, and sells Bibles, liturgies, catechisms, and polemics wherever buyers and protection exist. Profits from the vernacular Bible boom and from both confessions' service books, and can be executed when a title crosses a prohibition line (Dolet was hanged and burned in Paris in 1546). Houses and journeymen moved between Basel, Wittenberg, Antwerp, Lyon, and Paris as markets and bans shifted.
narrative_ontology:constraint_stakeholder(press_reformation_causality__technological_determinism, print_entrepreneurs, agenda_setter,
    organized, biographical, mobile, continental).
narrative_ontology:stakeholder_secondary_role(press_reformation_causality__technological_determinism, print_entrepreneurs, beneficiary).

% Preaches and writes the doctrine, supervises its printing, and staffs the new territorial churches. Gains authority, income, and institutional office as the settlement makes the movement an established church, and loses the option of return to Rome after excommunication. Depends on printers for reach and on princes for protection, and sets what counts as orthodox.
narrative_ontology:constraint_stakeholder(press_reformation_causality__technological_determinism, magisterial_reformers, agenda_setter,
    organized, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(press_reformation_causality__technological_determinism, magisterial_reformers, beneficiary).

% Chooses the confession for the territory, protects or bans printers accordingly, seizes church lands and revenues, and enforces attendance. Collects the settlement's material gains (lands, tithes, jurisdiction) and can negotiate with either side; the religious outcome in a territory follows dynastic interest, war, and treaty as much as any printed text.
narrative_ontology:constraint_stakeholder(press_reformation_causality__technological_determinism, territorial_princes, agenda_setter,
    powerful, generational, arbitrage, regional).

% Administers the universal church's claims and, increasingly, its prohibition apparatus: licensing, the Index, bans on vernacular Bibles, nuncios, and correspondence with Catholic princes. Loses monopoly revenue and unquestioned authority to the vernacular flood, and adapts: Catholic presses and Catholic vernacular devotion expand too. Its own claims constrain what it can concede.
narrative_ontology:constraint_stakeholder(press_reformation_causality__technological_determinism, roman_curia, agenda_setter,
    institutional, civilizational, constrained, continental).

% Urban literate people who buy printed Bibles, catechisms, and pamphlets. They gain direct access to the text and to the arguments built on it, and they also live under whichever settlement their ruler imposes, pay tithes to the new church as they paid to the old, and risk owning prohibited books.
narrative_ontology:constraint_stakeholder(press_reformation_causality__technological_determinism, vernacular_lay_readers, payer,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(press_reformation_causality__technological_determinism, vernacular_lay_readers, beneficiary).

% Rural households who live under the settlement and pay tithes, dues, and rents. Some read the new scripture as warrant for social change; the 1525 uprising was crushed and tens of thousands were killed, and afterwards the authorities that printed the vernacular Bible enforced their subjection. They cannot move, and the war, dues, and obligations fall on them.
narrative_ontology:constraint_stakeholder(press_reformation_causality__technological_determinism, peasant_commoners, payer,
    powerless, immediate, trapped, local).

% Anabaptists, spiritualists, and others who read the same printed texts to different conclusions: adult baptism, gathered churches, resistance to magisterial control. Persecuted by Rome and by the magisterial reformers alike, with books confiscated and drowning and burning as penalties. Conviction is not a position they can abandon strategically; recantation would dissolve who they are, and few routes out are open.
narrative_ontology:constraint_stakeholder(press_reformation_causality__technological_determinism, radical_reformers, payer,
    powerless, biographical, identity_locked, regional).

% Most Europeans cannot read the printed texts at all. The dispute about vernacular scripture assumes literacy, and the settlement is decided without their voice; they meet the scriptures through preaching, catechism, and images, controlled by whoever governs the territory.
narrative_ontology:constraint_stakeholder(press_reformation_causality__technological_determinism, illiterate_majority, excluded,
    powerless, biographical, trapped, local).

% Scholars who weigh print's causal weight against political, economic, and theological contingency, from Eisenstein's print-driven account to critics such as Grafton and Johns. They see the whole structure, dispute the attribution, and can assign the outcome to technology, contingency, or both; standing in the field depends on the attribution.
narrative_ontology:constraint_stakeholder(press_reformation_causality__technological_determinism, media_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(press_reformation_causality__technological_determinism, territorial_princes).
narrative_ontology:fixing_cost_class(press_reformation_causality__technological_determinism, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Cheap, standardized replication of texts lets a dispersed movement hold one shared body of scripture and polemic: a text can be fixed, compared across regions, and reproduced faster than it can be confiscated, which solves the replication and standardization problem the manuscript economy could not solve at scale.
% TRANSFER_FUNCTION: Moves money and authority: lay buyers' and tithe-payers' resources flow to printers' capital and to the established churches and princes who receive church lands, tithes, and jurisdiction; doctrinal authority moves from the papal hierarchy to magisterial reformers and the princes who protect them.
% ABSENT_VOICES: The illiterate majority, who cannot read the vernacular texts and are governed by settlements they had no part in; and the radical reformers, who read the same printed scripture to different conclusions and were suppressed by both Rome and the magisterial churches. Rural tenants who would bear the settlement's costs were also absent from its negotiations.
% DISAPPEARANCE_RATIONALE: Without the press, vernacular scripture would have circulated in manuscripts as it did among Lollards and Hussites: slower, more localized, easier to suppress, but not absent, and the political and fiscal grievances that drove the Reformation would remain. Whether the movement would have succeeded in some other form is exactly what historians dispute: determinists say no, contingency accounts say the outcome depended on princes, war, and accident. The parties do not agree on what would rearrange.
% FOUNDING_PROBLEM: The manuscript and clerical text economy could not supply enough copies of authoritative texts for a lay audience, and the church's teaching and fiscal claims (indulgences, tithes) were difficult to contest on evidentiary grounds when only clergy could consult the source text. Printer-entrepreneurs and reformers adopted the press to solve the replication bottleneck.
% FOUNDING_PROBLEM_CORROBORATION: The technical replication problem is attested as solved outside the benefiting parties: historians of the book, including critics of Eisenstein such as Grafton and Johns, agree that print permanently solved the copy bottleneck, and no party inside the arrangement can credibly claim it is unsolved. The continuing 'need for reform' that the beneficiaries invoke is a different problem statement; the curia, the radicals, and the peasants each attest that the settlement's ongoing functions are not the original one.
narrative_ontology:disappearance_verdict(press_reformation_causality__technological_determinism, contested).
narrative_ontology:founding_problem_status(press_reformation_causality__technological_determinism, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(press_reformation_causality__technological_determinism, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(press_reformation_causality__technological_determinism, 'none', 1).
narrative_ontology:epsilon_provenance(press_reformation_causality__technological_determinism, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(press_reformation_causality__technological_determinism_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(press_reformation_causality__technological_determinism, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(press_reformation_causality__technological_determinism, ExtMetricName, E),
    domain_priors:suppression_score(press_reformation_causality__technological_determinism, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(press_reformation_causality__technological_determinism),
    narrative_ontology:constraint_metric(press_reformation_causality__technological_determinism, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(press_reformation_causality__technological_determinism, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(press_reformation_causality__technological_determinism_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.58) is moderate-high: the press solved a real coordination problem permanently, and the settlement attached to it transferred church lands, tithes, and jurisdiction to princes and established churches while war and persecution costs fell on households without exit. Suppression (0.68) is high because persistence after 1525 depended on active enforcement: bans on vernacular Bibles, the Index, executions of printer-heretics, and the cuius regio settlement. Theater (0.45) rises with the prohibition apparatus: after 1555-1564 the Index listed titles that licensed and clandestine trade kept moving, and the inevitability narrative itself does performative work by making an interest-driven outcome look natural. Accessibility collapse (0.72) is high but not total: unprinting is impossible, yet Catholic vernacular devotion, clandestine presses, and emigration remained real alternatives. Resistance (0.48) is substantial and comes from several directions: the curia against the vernacular flood, radicals against the magisterial settlement, peasants against dues. The three tracked metrics share one eight-point grid (1450-1648) so no metric is asserted at a time it cannot honestly be. emerges_naturally is true only for the physical affordance the mountain claim rests on (combinatorial replication is a structural fact about the world); the inevitability of the outcome is the constructed layer the omega names. Boltzmann coordination_type is information_standard because the function the press performs is the standardization and replication of texts, not the allocation of the resources that move through it. Provenance commit hashes were not available in this environment and are recorded as not_available rather than fabricated.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently. From the prince's seat the press is an instrument of governance and revenue he administers; from the printer's seat it is a commercial opportunity with martyrdom attached; from the peasant's seat the vernacular text promised relief and the settlement raised dues; from the radical's seat the same text justified his drowning. The determinist reading flattens all of these into 'technology did it', which is exactly what the per-seat computation measures against: the printer's directionality toward the constraint differs from the peasant's by the whole span from beneficiary to trapped target.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries: print entrepreneurs (collect the commercial margin), magisterial reformers (collect institutional authority), territorial princes (collect lands, tithes, and jurisdiction); these derive toward the beneficiary end. Declared victims: peasant commoners and radical reformers, who bear war, dues, and persecution; they derive toward the target end, and the radicals' identity-locked conviction puts them nearest the full-target end. Vernacular lay readers sit near symmetric: they gain access to the text and pay tithes and risk. The curia is mixed (lost monopoly and revenue, adapted its own print and devotional economy) and is left to the fallback rather than overridden. One override is declared: organized at 0.30 instead of the pure beneficiary end, because print entrepreneurs carried real coercive risk (printer-heretics were executed in Paris and elsewhere) even though their net position was profitable.
 *
 * MANDATROPHY ANALYSIS:
 *   A pure-extraction reading would erase the genuine coordination the press delivered (standardized texts, expanding literacy, a permanent solution to replication). A pure-coordination reading would erase the capture: the settlement's gains went to princes and established clergy while costs concentrated on those without exit. The entangled structure holds both, and the declared mountain claim is the false-summit hypothesis: if print-enablement were a natural constraint, the beneficiary evidence would be incidental; if the beneficiary structure is load-bearing, the mountain claim naturalizes a captured settlement. The engine's computed type, not this commentary, adjudicates. The founding problem (the replication bottleneck) is recorded as dead while the arrangement persists; the disappearance verdict is contested rather than world_rearranges, so the mismatch flag is not asserted, but the dead status is itself the mandatrophy signal.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_selection,
    'Which reading of the press-Reformation kernel is correct: this technological-determinism reading, strategic_deployment, or co_constitution?',
    'Comparative historiographical evidence: print-shop records, confessional output statistics, and counterfactual cases (Hussite reform without print, print without Reformation in East Asia); the same evidence bears on every sibling reading.',
    'Adopting a sibling would change the technology seat from an autonomous enabler to a weaponized instrument (strategic_deployment) or a co-constituted factor (co_constitution), and would redistribute the beneficiary structure accordingly.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_selection, conceptual, 'Committer-frame uncertainty: this story is one reading of a contested kernel.').

omega_variable(
    natural_law_vs_constructed_inevitability,
    'Is the press an autonomous material constraint whose religious consequences were inevitable, or a socially shaped technology whose uses were contingent?',
    'Counterfactual and comparative evidence: Hussite and Lollard reform without print; print without a Reformation in China and Korea; the Catholic print economy; print-shop economics showing demand-driven production.',
    'If contingent, the mountain claim fails and the beneficiary capture (princes, printers, clergy) becomes the primary structure; if inevitable, the capture is incidental to a genuine physical constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_law_vs_constructed_inevitability, conceptual, 'Natural-law versus constructed-inevitability ambiguity.').

omega_variable(
    beneficiary_capture_attribution,
    'Where did the gains of the print-Reformation settlement actually accrue: printers'' capital, princely confiscation, or the clerical establishment?',
    'Archival accounts of confiscated church property, printing-house finances, and clerical incomes across territories.',
    'Determines whether gain_flow should name the princes, the printers, or be diffuse, and shifts the directionality of the organized and powerful seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_capture_attribution, empirical, 'Attribution of captured gains.').

omega_variable(
    catholic_print_economy,
    'If print determined Protestant success, why did Catholic printing, vernacular devotion, and Catholic bestsellers expand on the same presses?',
    'Quantitative book-production data (short-title catalogues) broken out by confession and genre.',
    'If the same technology served both confessions, technology alone does not select the doctrinal outcome; the determinist reading''s extraction estimate would need to drop and the political-economy account would gain weight.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(catholic_print_economy, empirical, 'Confessional neutrality of the print economy.').

omega_variable(
    cross_civilizational_counterfactual,
    'Movable type existed in East Asia for centuries without producing a Reformation; what does that do to the inevitability claim?',
    'Comparative analysis controlling for the differing variables (state capacity, script and market structure, religious authority).',
    'Weakens the sufficiency of the technology claim and supports treating print as necessary but not sufficient.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cross_civilizational_counterfactual, empirical, 'Comparative evidence on print''s sufficiency.').

omega_variable(
    coordination_extraction_separability,
    'Is the press''s coordination function (cheap standardized replication) separable from the confessional settlement''s extraction, or are they one entangled structure?',
    'Cases where print spread without a confessional settlement (Catholic print economies, print in the Ottoman lands, print in East Asia) versus settlements without print (Hussite compactata enforced by arms).',
    'If separable, this story should decompose into a coordination-side constraint and a settlement-side constraint linked by network edges; if entangled, the single classification stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Whether the press affordance and the settlement are one constraint or two.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(press_reformation_causality__technological_determinism, 1450, 1648).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(pres_tr_t1450, press_reformation_causality__technological_determinism, theater_ratio, 1450, 0.1).
narrative_ontology:measurement(pres_tr_t1517, press_reformation_causality__technological_determinism, theater_ratio, 1517, 0.16).
narrative_ontology:measurement(pres_tr_t1525, press_reformation_causality__technological_determinism, theater_ratio, 1525, 0.22).
narrative_ontology:measurement(pres_tr_t1535, press_reformation_causality__technological_determinism, theater_ratio, 1535, 0.28).
narrative_ontology:measurement(pres_tr_t1546, press_reformation_causality__technological_determinism, theater_ratio, 1546, 0.34).
narrative_ontology:measurement(pres_tr_t1555, press_reformation_causality__technological_determinism, theater_ratio, 1555, 0.38).
narrative_ontology:measurement(pres_tr_t1564, press_reformation_causality__technological_determinism, theater_ratio, 1564, 0.44).
narrative_ontology:measurement(pres_tr_t1648, press_reformation_causality__technological_determinism, theater_ratio, 1648, 0.45).

% Extraction over time
narrative_ontology:measurement(pres_be_t1450, press_reformation_causality__technological_determinism, base_extractiveness, 1450, 0.28).
narrative_ontology:measurement(pres_be_t1517, press_reformation_causality__technological_determinism, base_extractiveness, 1517, 0.42).
narrative_ontology:measurement(pres_be_t1525, press_reformation_causality__technological_determinism, base_extractiveness, 1525, 0.48).
narrative_ontology:measurement(pres_be_t1535, press_reformation_causality__technological_determinism, base_extractiveness, 1535, 0.52).
narrative_ontology:measurement(pres_be_t1546, press_reformation_causality__technological_determinism, base_extractiveness, 1546, 0.55).
narrative_ontology:measurement(pres_be_t1555, press_reformation_causality__technological_determinism, base_extractiveness, 1555, 0.56).
narrative_ontology:measurement(pres_be_t1564, press_reformation_causality__technological_determinism, base_extractiveness, 1564, 0.57).
narrative_ontology:measurement(pres_be_t1648, press_reformation_causality__technological_determinism, base_extractiveness, 1648, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(pres_su_t1450, press_reformation_causality__technological_determinism, suppression_requirement, 1450, 0.2).
narrative_ontology:measurement(pres_su_t1517, press_reformation_causality__technological_determinism, suppression_requirement, 1517, 0.3).
narrative_ontology:measurement(pres_su_t1525, press_reformation_causality__technological_determinism, suppression_requirement, 1525, 0.45).
narrative_ontology:measurement(pres_su_t1535, press_reformation_causality__technological_determinism, suppression_requirement, 1535, 0.54).
narrative_ontology:measurement(pres_su_t1546, press_reformation_causality__technological_determinism, suppression_requirement, 1546, 0.6).
narrative_ontology:measurement(pres_su_t1555, press_reformation_causality__technological_determinism, suppression_requirement, 1555, 0.64).
narrative_ontology:measurement(pres_su_t1564, press_reformation_causality__technological_determinism, suppression_requirement, 1564, 0.7).
narrative_ontology:measurement(pres_su_t1648, press_reformation_causality__technological_determinism, suppression_requirement, 1648, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(press_reformation_causality__technological_determinism, information_standard).
narrative_ontology:affects_constraint(press_reformation_causality__technological_determinism, press_reformation_causality__strategic_deployment).
narrative_ontology:affects_constraint(press_reformation_causality__technological_determinism, press_reformation_causality__co_constitution).

% DUAL FORMULATION NOTE:
% The press-Reformation kernel is decomposed into three readings (technological_determinism, strategic_deployment, co_constitution) because one label covers structurally distinct causal claims with different extractiveness: determinism assigns the weight to the material affordance, strategy to intentional agency, co-constitution to feedback. Each reading is a separate constraint; none is a measurement parameter of the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(press_reformation_causality__technological_determinism, organized, 0.3).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
