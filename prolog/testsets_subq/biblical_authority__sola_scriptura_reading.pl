% ============================================================================
% CONSTRAINT STORY: biblical_authority__sola_scriptura_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_biblical_authority__sola_scriptura_reading, []).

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
 *   constraint_id: biblical_authority__sola_scriptura_reading
 *   human_readable: Sola Scriptura: Scripture as Sufficient and Self-Interpreting Authority
 *   domain: theology/religious studies/history of christianity
 *
 * SUMMARY:
 *   The Reformation principle that Scripture alone is sufficient and
 *   self-interpreting authority for doctrine and practice, considered as it
 *   operated in the Latin West between the Ninety-Five Theses (1517) and the
 *   Peace of Westphalia (1648). The coordination function is real: the
 *   principle gives a linguistically and politically fragmented world a
 *   single translatable authority surface, so disputes can be conducted by
 *   citation rather than by appeal to an office, and it makes vernacular
 *   literacy a religiously central practice. The extraction is equally real:
 *   the principle was administered by territorial princes and pastor-scholars
 *   who controlled printing licenses, university chairs, appointments,
 *   tithes, and the civil penalties behind confessional subscription. The
 *   reading's own account stresses congregational autonomy and low clerical
 *   extraction; the authored metrics stress the enforcement record. The claim
 *   and the metrics are authored independently and are not reconciled here.
 *
 * KEY AGENTS:
 *   - protestant_territorial_princes: Primary beneficiary and de facto agenda-setter (institutional/arbitrage) â administers the churches, collects the tithes and confiscated lands, enforces subscription
 *   - lay_vernacular_readers: Intended primary beneficiary (powerless/constrained) â gains direct textual access, bears the confusion of competing interpretations
 *   - magisterial_reformers_pastorate: Agenda-setter and secondary beneficiary (organized/constrained) â authors confessions, licenses interpretation, depends on princely protection
 *   - vernacular_printers_and_booksellers: Beneficiary (moderate/mobile) â profits from the expansion of vernacular Bibles and tracts
 *   - anabaptist_congregations: Primary target (powerless/identity_locked) â adult baptizers persecuted by Catholic and Protestant authorities alike
 *   - anti_trinitarian_dissenters: Primary target (powerless/trapped) â Servetus executed in Geneva, 1553
 *   - dissolved_monastic_communities: Displaced target (moderate/constrained) â houses dissolved, lands confiscated by princes
 *   - peasant_radical_readers: Target (powerless/trapped) â read the text against landlords, suppressed in 1525
 *   - roman_magisterium_curia: Excluded counterpart and loser of jurisdiction (institutional/constrained) â the reading denies its adjudicative office
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(biblical_authority__sola_scriptura_reading, 0.36).
domain_priors:suppression_score(biblical_authority__sola_scriptura_reading, 0.44).
domain_priors:theater_ratio(biblical_authority__sola_scriptura_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(biblical_authority__sola_scriptura_reading, extractiveness, 0.36).
narrative_ontology:constraint_metric(biblical_authority__sola_scriptura_reading, suppression_requirement, 0.44).
narrative_ontology:constraint_metric(biblical_authority__sola_scriptura_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(biblical_authority__sola_scriptura_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(biblical_authority__sola_scriptura_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(biblical_authority__sola_scriptura_reading, tangled_rope).
narrative_ontology:human_readable(biblical_authority__sola_scriptura_reading, "Sola Scriptura: Scripture as Sufficient and Self-Interpreting Authority").
narrative_ontology:topic_domain(biblical_authority__sola_scriptura_reading, "theology/religious studies/history of christianity").

domain_priors:requires_active_enforcement(biblical_authority__sola_scriptura_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(biblical_authority__sola_scriptura_reading, '853e6ca6-4e42-4e04-b276-42b5663f1b59').
narrative_ontology:cs_kernel_codification('853e6ca6-4e42-4e04-b276-42b5663f1b59', fixed_text).
narrative_ontology:cs_authority_grounding('853e6ca6-4e42-4e04-b276-42b5663f1b59', distributed).
narrative_ontology:cs_reading_relation('853e6ca6-4e42-4e04-b276-42b5663f1b59', biblical_authority__tradition_scripture_reading, forecloses).
narrative_ontology:cs_reading_relation('853e6ca6-4e42-4e04-b276-42b5663f1b59', biblical_authority__conciliar_reading, influences).
narrative_ontology:cs_axiom('853e6ca6-4e42-4e04-b276-42b5663f1b59', foundational, scripture_is_self_interpreting_and_sufficient).
narrative_ontology:cs_axiom_status(scripture_is_self_interpreting_and_sufficient, holdable).
narrative_ontology:cs_axiom_grounding('853e6ca6-4e42-4e04-b276-42b5663f1b59', scripture_is_self_interpreting_and_sufficient, theological).
narrative_ontology:cs_axiom('853e6ca6-4e42-4e04-b276-42b5663f1b59', foundational, conscience_bound_to_text_not_to_office).
narrative_ontology:cs_axiom_status(conscience_bound_to_text_not_to_office, holdable).
narrative_ontology:cs_axiom_grounding('853e6ca6-4e42-4e04-b276-42b5663f1b59', conscience_bound_to_text_not_to_office, deontological).
narrative_ontology:cs_reference_frame('853e6ca6-4e42-4e04-b276-42b5663f1b59', canon_as_self_sufficient_authority).
narrative_ontology:cs_drift_state('853e6ca6-4e42-4e04-b276-42b5663f1b59', post_confessional_pluralization, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('853e6ca6-4e42-4e04-b276-42b5663f1b59', '').
narrative_ontology:cs_kernel_id(biblical_authority__sola_scriptura_reading, biblical_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(biblical_authority__sola_scriptura_reading, protestant_territorial_princes).
narrative_ontology:constraint_beneficiary(biblical_authority__sola_scriptura_reading, lay_vernacular_readers).
narrative_ontology:constraint_beneficiary(biblical_authority__sola_scriptura_reading, vernacular_printers_and_booksellers).
narrative_ontology:constraint_victim(biblical_authority__sola_scriptura_reading, anabaptist_congregations).
narrative_ontology:constraint_victim(biblical_authority__sola_scriptura_reading, anti_trinitarian_dissenters).
narrative_ontology:constraint_victim(biblical_authority__sola_scriptura_reading, dissolved_monastic_communities).
narrative_ontology:constraint_victim(biblical_authority__sola_scriptura_reading, peasant_radical_readers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(biblical_authority__sola_scriptura_reading, magisterial_reformers_pastorate).
narrative_ontology:constraint_victim(biblical_authority__sola_scriptura_reading, roman_magisterium_curia).
narrative_ontology:constraint_vindicates(biblical_authority__sola_scriptura_reading, priesthood_of_all_believers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Convene church assemblies, appoint and depose pastors, license or ban printers, redirect tithes and confiscated monastic lands into their own administrations and schools, and back confessional subscription with civil penalties up to execution. They present the arrangement as a purified church under a Christian magistrate's care. Their exit is real: princes changed confessional allegiance when political advantage dictated, as Brandenburg's elector did in converting to Calvinism in 1613 while his subjects remained Lutheran.
narrative_ontology:constraint_stakeholder(biblical_authority__sola_scriptura_reading, protestant_territorial_princes, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(biblical_authority__sola_scriptura_reading, protestant_territorial_princes, beneficiary).

% Read, sing, and catechize in the vernacular. They gain direct access to the text that had been the clergy's professional possession and are expected to judge doctrine by it, but they control neither the presses, the pulpits, nor the schools, and the interpretation they reach is subject to correction by the authorities in their parish. Leaving means leaving the community's worship; in a territorial church it can mean fines, imprisonment, or exile.
narrative_ontology:constraint_stakeholder(biblical_authority__sola_scriptura_reading, lay_vernacular_readers, beneficiary,
    powerless, biographical, constrained, local).

% Draft confessions and catechisms, train and examine ministers, supervise printing, and supply the interpretive spine of the new churches. They depend on the prince's protection for their appointments and their safety in Catholic-leaning regions. Their authority is textual and pedagogical rather than sacramental, but it is real: they license who may preach and what may be printed, and they sit in the consistories that discipline parishioners.
narrative_ontology:constraint_stakeholder(biblical_authority__sola_scriptura_reading, magisterial_reformers_pastorate, agenda_setter,
    organized, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(biblical_authority__sola_scriptura_reading, magisterial_reformers_pastorate, beneficiary).

% Produce and sell Bibles, New Testaments, catechisms, hymnals, and controversial tracts in large and expanding runs. Their market is created by the reading public the principle convenes, and their risk is that a magistrate's ban, an imperial edict, or a change of confessional allegiance destroys a press. They are mobile: Basel, Wittenberg, Antwerp, Geneva, and Frankfurt all hosted presses that moved with the market and with persecution.
narrative_ontology:constraint_stakeholder(biblical_authority__sola_scriptura_reading, vernacular_printers_and_booksellers, beneficiary,
    moderate, biographical, mobile, regional).

% Practice adult baptism on the basis of their own reading, hold goods in common in some communities, and refuse oaths and magistrate violence. They are pursued by Protestant and Catholic authorities alike with drowning, burning, beheading, imprisonment, and expulsion. Their reading of the same text produced pacifism and separation, which the magistrates treated as sedition. Physical exit exists as recantation, which they understand as apostasy, so the available door is closed by identity rather than by walls.
narrative_ontology:constraint_stakeholder(biblical_authority__sola_scriptura_reading, anabaptist_congregations, payer,
    powerless, generational, identity_locked, local).

% Reach conclusions from the same philological tools and the same canon that the magisterial confessions reject. Michael Servetus was executed in Geneva in 1553 with Calvin's concurrence, and Catholic authorities burned others. Their writings circulate in manuscript and underground print. Their options are recantation, flight, or death, and once condemned by a city the third is usually the only one left.
narrative_ontology:constraint_stakeholder(biblical_authority__sola_scriptura_reading, anti_trinitarian_dissenters, payer,
    powerless, biographical, trapped, regional).

% Occupy houses whose endowments, libraries, and lands are confiscated or reassigned by territorial authorities across the 1520s to 1540s, with England's dissolution of 1536-1541 the largest. Members who leave receive small pensions or preaching posts; those who remain face dissolution, and nuns in particular were sometimes removed against their wills. Their institutional life, the horizon on which their claims were staked, is severed by a decision they did not make.
narrative_ontology:constraint_stakeholder(biblical_authority__sola_scriptura_reading, dissolved_monastic_communities, payer,
    moderate, generational, constrained, regional).

% Read the text as a charter of Christian liberty against landlords, tithe collectors, and clerical privilege, and articulate it in the Twelve Articles of 1525. They are defeated by an alliance of Catholic and Protestant princes, with tens of thousands killed around Frankenhausen and elsewhere. Afterwards the Lutheran settlement assigns rural parishioners to the pastor's catechetical supervision. They are bound to the land and to the parish, so exit is not a live option.
narrative_ontology:constraint_stakeholder(biblical_authority__sola_scriptura_reading, peasant_radical_readers, payer,
    powerless, biographical, trapped, local).

% Holds the adjudicative office the reading denies. The papal curia claims to guard the deposit of faith and answers with excommunication and with the Council of Trent (1545-1563), which fixes the canon, the Vulgate, and the authoritative interpretation of tradition. It is excluded from the Protestant conversation and, in Protestant territories, from jurisdiction and revenues, while remaining institutionally powerful elsewhere. Its own exit options are constrained by its claims about itself.
narrative_ontology:constraint_stakeholder(biblical_authority__sola_scriptura_reading, roman_magisterium_curia, excluded,
    institutional, civilizational, constrained, global).
narrative_ontology:stakeholder_secondary_role(biblical_authority__sola_scriptura_reading, roman_magisterium_curia, payer).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(biblical_authority__sola_scriptura_reading, protestant_territorial_princes).
narrative_ontology:fixing_cost_class(biblical_authority__sola_scriptura_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single translatable authority surface across jurisdictions and languages: a shared canon plus vernacular literacy lets communities settle doctrinal and practical questions by citation, catechesis, and common worship without requiring a central adjudicating office, and lets local congregations form, discipline themselves, and reproduce practice without clerical mediation.
% TRANSFER_FUNCTION: Moves interpretive authority and the revenues attached to it from the papal curia and monastic houses to territorial princes, city councils, and pastor-scholars; from Latin clerical experts to vernacular readers; and, as a counter-flow, from dissenting communities to the magistrates who discipline them. The material transfer of tithes and monastic lands is concentrated; the epistemic transfer of textual access is broad but shallow at first, gated by literacy and by the pastor's supervision.
% ABSENT_VOICES: The voices absent from the confessional settlement are the dissenters it eliminated. Anabaptists, anti-Trinitarians, spiritualists, and peasant radicals would object that Scripture alone was administered by the sword of the same magistrates who proclaimed it, and that the self-interpreting text in practice required subscription to a written confession. They are absent because they were executed, imprisoned, or expelled by Protestant and Catholic authorities alike. The Roman curia is absent from the Protestant conversation by exclusion rather than by force, and it would object that the principle generates the fragmentation it was meant to cure.
% DISAPPEARANCE_RATIONALE: If the principle vanished overnight, the confessional pluralization of Europe would have no authority surface to organize around. The vernacular Bible and the printing economy it sustained would lose their principal driver, lay literacy would lose its chief justification, and territorial churches would need to re-ground legitimacy in something other than the text. Later developments that depend on it, including congregationalism, the free churches, and the independence of conscience from religious establishment, would lose their structural premise.
% FOUNDING_PROBLEM: The late-medieval crisis of authority: papal schism and conciliar conflict, clerical scandal and financial exploitation through indulgences, an unreadable Latin text, and no adjudicating authority that could command obedience from all of Christendom at once. The Reformers' claim was that doctrine and practice could not be settled by an authority that stood to profit from the settlement.
% FOUNDING_PROBLEM_CORROBORATION: Protestant princes, the magisterial Reformers, and humanist philologists outside the beneficiary set (Erasmus included) attest that a crisis of clerical authority was real and that the text was unreadable to the laity. Roman Catholic theologians and historians counter-attest that the canon-and-tradition solution was already functioning and that sola scriptura manufactured a new problem, irresolvable interpretive conflict, in the act of solving the old one. Independent social historians corroborate both the rapid post-1517 expansion of vernacular printing and literacy and the ensuing century of confessional war, which supports neither party's account being complete.
narrative_ontology:disappearance_verdict(biblical_authority__sola_scriptura_reading, world_rearranges).
narrative_ontology:founding_problem_status(biblical_authority__sola_scriptura_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(biblical_authority__sola_scriptura_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(biblical_authority__sola_scriptura_reading, 'none', 1).
narrative_ontology:epsilon_provenance(biblical_authority__sola_scriptura_reading, 0.36, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(biblical_authority__sola_scriptura_reading_tests).
:- end_tests(biblical_authority__sola_scriptura_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness ends at 0.36: the principle redistributes rather than abolishes the revenues and authority attached to interpretation, and the material gains from dissolved monasteries and redirected tithes went largely to princely administrations. Suppression ends at 0.44: Protestant authorities executed anti-Trinitarians, drowned Anabaptists, and backed subscription with imprisonment and exile, while Catholic authorities did the same to Protestants in their jurisdictions; suppression is lower than in a unitary regime only because jurisdictional fragmentation made escape possible. Theater rises from 0.10 to 0.32 as the original exegetical urgency gave way to the maintenance of confessional formulae whose doctrinal work was settled and whose boundary-marking work was not. All metrics share one time grid (1517, 1534, 1555, 1572, 1600, 1648) so each is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the princely seat the arrangement is a genuine coordination success that the prince built and maintains. From the lay reader's seat it is access plus confusion plus liability to discipline. From the Anabaptist seat it is the strict case: the text that promised to free the reader from clerical judgment authorized the magistrate's execution order. The engine computes these divergences from power, exit, role, and scope rather than from the authored claim. The curial seat diverges in the opposite direction: it experiences the same constraint as expropriation and exclusion, not as liberation.
 *
 * DIRECTIONALITY LOGIC:
 *   Protestant territorial princes are declared beneficiaries with arbitrage-grade exit, since they could and did change confessional allegiance where advantage dictated, so their directionality sits toward the beneficiary end. Lay vernacular readers are beneficiaries but constrained, since the parish is a civic unit and leaving means leaving the community, so their directionality sits nearer the symmetric point despite the formal beneficiary role. Anabaptists and anti-Trinitarians are targets with trapped or identity-locked exit, so they sit near the full-target end. Printers are beneficiaries with mobile exit. Dissolved monastic communities are targets with constrained exit, being embedded in territories whose rulers made the decision. The curial seat is declared neither beneficiary nor victim: it is excluded from adjudication and loses jurisdiction, but this constraint's extraction does not flow from it in the interval's Protestant territories.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification work is to prevent two opposite errors. The first is reading sola scriptura as a pure rope, a coordination standard with minimal coercive overhead. That reading is available if one looks only at the theological argument and not at the courts, tithes, and executions, and it would misclassify magisterial enforcement as incidental. The second is reading it as a pure extraction racket dressed in a text. That reading is available if one looks only at the persecution record, and it would erase the genuine epistemic service the principle performed for readers who were not princes, including the Anabaptists, who were themselves sola scriptura readers killed for reading. Tangled rope keeps both: coordination on a shared authority surface, and asymmetric extraction enforced by the parties who administer it. Whether the coordination function has outlived the extraction is recorded as contested in the R5 interview.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This constraint is one reading of the biblical_authority kernel; which reading is instantiated, and how do the sibling readings differ structurally?',
    'Compare the compiled structural data of this reading against the sibling readings on the same kernel: who holds adjudicative authority, who bears the extraction, and where the interpretive locus sits.',
    'If the readings converge structurally, the kernel decomposition is not doing work and the family should be re-examined; if they diverge, as expected between a magisterial office and distributed interpretation, the family is a valid decomposition of one contested commitment.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Kernel-reading identity: sola scriptura as one reading of biblical_authority.').

omega_variable(
    perspicuity_empirical_status,
    'Is scripture in fact self-interpreting for doctrine and practice, or does it require an external interpretive authority to produce agreement?',
    'Measure inter-reader agreement among independent interpreters given the same text with no shared adjudicating institution. The confessional pluralization record, where Lutheran, Reformed, Anglican, Anabaptist, and Spiritualist readings diverged from the same canon within a generation, is the natural experiment.',
    'If perspicuity fails empirically, the reading''s central premise is aspirational rather than descriptive, and the measured extraction is the price of a coordination failure rather than a coordination success. If it holds, the fragmentation is attributable to magisterial imposition rather than to the principle.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(perspicuity_empirical_status, empirical, 'Whether scripture is self-interpreting in practice.').

omega_variable(
    magisterial_capture_of_interpretive_authority,
    'Did sola scriptura actually transfer interpretive authority to lay believers, or relocate it to territorial princes and the pastorate?',
    'Examine who convened assemblies, appointed pastors, licensed printers, examined candidates, and imposed confessional subscription in Protestant territories between 1520 and 1650, and compare that distribution with the theoretical distribution the reading asserts.',
    'If captured, the beneficiary weighting should move toward princes and the pastorate and lay readers'' directionality should move toward the target end. If not captured, the reading''s own account of congregational autonomy is closer to accurate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(magisterial_capture_of_interpretive_authority, empirical, 'Whether the lay-autonomy benefit is real or authority merely relocated.').

omega_variable(
    fragmentation_cost_bearer,
    'Who bears the cost of the doctrinal fragmentation produced by the absence of an adjudicative monopoly?',
    'Trace which seats experience the cost: dissenting communities eliminated by magistrates, ordinary believers pressed to subscribe, later generations facing competing confessions. Compare with the seats that capture the gains.',
    'If the cost falls on powerless dissenters while gains accrue to princes, the constraint is closer to pure extraction for those seats than the reading''s self-description allows. If the cost is diffuse and shared, it supports the tangled-rope claim.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(fragmentation_cost_bearer, conceptual, 'Distribution of fragmentation costs across seats.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression here structural (civil penalties, imprisonment, execution) or internalized (conscience formed to treat dissent as heresy deserving punishment)?',
    'Post-enforcement trajectory: whether pressure on dissenters persisted after civil penalties were withdrawn, through social exclusion and confessional discipline alone.',
    'If internalized, effective suppression is higher than the structural measure suggests and persists beyond the interval. If structural, suppression tracks magisterial capacity and falls when it falls.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression in confessional enforcement.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(biblical_authority__sola_scriptura_reading, 1517, 1648).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bibl_tr_t1517, biblical_authority__sola_scriptura_reading, theater_ratio, 1517, 0.1).
narrative_ontology:measurement(bibl_tr_t1534, biblical_authority__sola_scriptura_reading, theater_ratio, 1534, 0.16).
narrative_ontology:measurement(bibl_tr_t1555, biblical_authority__sola_scriptura_reading, theater_ratio, 1555, 0.22).
narrative_ontology:measurement(bibl_tr_t1572, biblical_authority__sola_scriptura_reading, theater_ratio, 1572, 0.3).
narrative_ontology:measurement(bibl_tr_t1600, biblical_authority__sola_scriptura_reading, theater_ratio, 1600, 0.34).
narrative_ontology:measurement(bibl_tr_t1648, biblical_authority__sola_scriptura_reading, theater_ratio, 1648, 0.32).

% Extraction over time
narrative_ontology:measurement(bibl_be_t1517, biblical_authority__sola_scriptura_reading, base_extractiveness, 1517, 0.18).
narrative_ontology:measurement(bibl_be_t1534, biblical_authority__sola_scriptura_reading, base_extractiveness, 1534, 0.26).
narrative_ontology:measurement(bibl_be_t1555, biblical_authority__sola_scriptura_reading, base_extractiveness, 1555, 0.31).
narrative_ontology:measurement(bibl_be_t1572, biblical_authority__sola_scriptura_reading, base_extractiveness, 1572, 0.38).
narrative_ontology:measurement(bibl_be_t1600, biblical_authority__sola_scriptura_reading, base_extractiveness, 1600, 0.4).
narrative_ontology:measurement(bibl_be_t1648, biblical_authority__sola_scriptura_reading, base_extractiveness, 1648, 0.36).

% Suppression requirement over time
narrative_ontology:measurement(bibl_su_t1517, biblical_authority__sola_scriptura_reading, suppression_requirement, 1517, 0.12).
narrative_ontology:measurement(bibl_su_t1534, biblical_authority__sola_scriptura_reading, suppression_requirement, 1534, 0.3).
narrative_ontology:measurement(bibl_su_t1555, biblical_authority__sola_scriptura_reading, suppression_requirement, 1555, 0.42).
narrative_ontology:measurement(bibl_su_t1572, biblical_authority__sola_scriptura_reading, suppression_requirement, 1572, 0.55).
narrative_ontology:measurement(bibl_su_t1600, biblical_authority__sola_scriptura_reading, suppression_requirement, 1600, 0.52).
narrative_ontology:measurement(bibl_su_t1648, biblical_authority__sola_scriptura_reading, suppression_requirement, 1648, 0.44).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(biblical_authority__sola_scriptura_reading, information_standard).
narrative_ontology:affects_constraint(biblical_authority__sola_scriptura_reading, biblical_authority__tradition_scripture_reading).
narrative_ontology:affects_constraint(biblical_authority__sola_scriptura_reading, biblical_authority__conciliar_reading).

% DUAL FORMULATION NOTE:
% One kernel, three readings. The same stabilized commitment (this canon is authoritative) is read with different adjudicative loci: a living magisterial office (tradition_scripture_reading), a conciliar consensus (conciliar_reading), or the text standing before any reader (this reading). They are separate constraints because their Îµ values, beneficiary sets, and victim sets differ by a wide margin: this reading redistributes interpretive authority downward and produces fragmentation, while the magisterial reading concentrates it and produces a single disciplinary apparatus. A change in one reading's legitimacy conditions propagates to the others, so the family is linked rather than merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
