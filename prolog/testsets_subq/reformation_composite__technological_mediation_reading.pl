% ============================================================================
% CONSTRAINT STORY: reformation_composite__technological_mediation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_reformation_composite__technological_mediation_reading, []).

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
 *   constraint_id: reformation_composite__technological_mediation_reading
 *   human_readable: Print-Mediated Confessional Mobilization (Reformation composite, technological-mediation reading)
 *   domain: historical/religious/political-economic
 *
 * SUMMARY:
 *   This constraint is the Reformation composite read through its media: the
 *   printing press is treated as the physical constraint that converts local
 *   theological dissent into a continental mass movement. On this reading the
 *   operative observables are publication rates, edition counts, and
 *   literacy, and the causal story runs from reproducible text to
 *   reproducible controversy to the fiscal and administrative settlement that
 *   followed. The press is not itself the settlement: its hardware is a
 *   mountain-like floor of movable type, paper, ink, and press, while the
 *   publication regime built around it is a tangled arrangement that
 *   coordinates text reproduction and extracts through the same structure.
 *   Printers convert controversy into editions, princes convert editions into
 *   annexed endowment and administered orthodoxy, humanists supply the
 *   corrected texts that make the editions authoritative, and peasant and
 *   radical readers absorb the claims while bearing the tithes, the war, and
 *   the persecution. The papal curia and the imperial authority set the rules
 *   of publication and lose jurisdiction by turns. Claimed type is
 *   tangled_rope; the metrics are authored independently of that claim.
 *
 * KEY AGENTS:
 *   - printers_and_publishers: commercial beneficiary (organized/mobile) â converts controversy into editions and editions into capital
 *   - territorial_princes: institutional beneficiary and enforcer (institutional/arbitrage) â annexes endowment and administers the settlement
 *   - humanist_scholars: beneficiary and text supplier (moderate/constrained) â produces the corrected texts the press standardizes
 *   - papal_curia: agenda setter and loser (institutional/constrained) â licenses, bans, and loses jurisdiction
 *   - imperial_authority: nominal enforcer (institutional/constrained) â promulgates bans it cannot execute alone
 *   - peasant_commoners: primary target (powerless/trapped) â mobilized by print, crushed in 1525, tithed afterward
 *   - radical_reformers: target (powerless/trapped) â print without protection, persecuted by every side
 *   - monastic_communities: corporate target (moderate/constrained) â dissolved, pensioned, dispersed
 *   - religious_historians: analytical observer (analytical/analytical) â adjudicates the kernel contest with edition counts and literacy estimates
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(reformation_composite__technological_mediation_reading, 0.58).
domain_priors:suppression_score(reformation_composite__technological_mediation_reading, 0.62).
domain_priors:theater_ratio(reformation_composite__technological_mediation_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(reformation_composite__technological_mediation_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(reformation_composite__technological_mediation_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(reformation_composite__technological_mediation_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(reformation_composite__technological_mediation_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(reformation_composite__technological_mediation_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(reformation_composite__technological_mediation_reading, tangled_rope).
narrative_ontology:human_readable(reformation_composite__technological_mediation_reading, "Print-Mediated Confessional Mobilization (Reformation composite, technological-mediation reading)").
narrative_ontology:topic_domain(reformation_composite__technological_mediation_reading, "historical/religious/political-economic").

domain_priors:requires_active_enforcement(reformation_composite__technological_mediation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(reformation_composite__technological_mediation_reading, '6559d0d3-1f95-44ff-a8bd-f1ef3bcfab54').
narrative_ontology:cs_kernel_codification('6559d0d3-1f95-44ff-a8bd-f1ef3bcfab54', fixed_text).
narrative_ontology:cs_authority_grounding('6559d0d3-1f95-44ff-a8bd-f1ef3bcfab54', distributed).
narrative_ontology:cs_reading_relation('6559d0d3-1f95-44ff-a8bd-f1ef3bcfab54', reformation_composite__theological_fragmentation_reading, influences).
narrative_ontology:cs_reading_relation('6559d0d3-1f95-44ff-a8bd-f1ef3bcfab54', reformation_composite__political_realignment_reading, influences).
narrative_ontology:cs_axiom('6559d0d3-1f95-44ff-a8bd-f1ef3bcfab54', foundational, print_reproduction_capacity_is_the_primary_causal_variable).
narrative_ontology:cs_axiom_status(print_reproduction_capacity_is_the_primary_causal_variable, holdable).
narrative_ontology:cs_axiom_grounding('6559d0d3-1f95-44ff-a8bd-f1ef3bcfab54', print_reproduction_capacity_is_the_primary_causal_variable, empirically_contingent).
narrative_ontology:cs_axiom('6559d0d3-1f95-44ff-a8bd-f1ef3bcfab54', secondary, doctrinal_content_is_selected_by_its_reproducibility).
narrative_ontology:cs_axiom_status(doctrinal_content_is_selected_by_its_reproducibility, holdable).
narrative_ontology:cs_axiom_grounding('6559d0d3-1f95-44ff-a8bd-f1ef3bcfab54', doctrinal_content_is_selected_by_its_reproducibility, empirically_contingent).
narrative_ontology:cs_reference_frame('6559d0d3-1f95-44ff-a8bd-f1ef3bcfab54', print_mediated_public_sphere).
narrative_ontology:cs_drift_state('6559d0d3-1f95-44ff-a8bd-f1ef3bcfab54', contemporary_social_history_era, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('6559d0d3-1f95-44ff-a8bd-f1ef3bcfab54', '').
narrative_ontology:cs_kernel_id(reformation_composite__technological_mediation_reading, reformation_composite).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(reformation_composite__technological_mediation_reading, printers_and_publishers).
narrative_ontology:constraint_beneficiary(reformation_composite__technological_mediation_reading, territorial_princes).
narrative_ontology:constraint_beneficiary(reformation_composite__technological_mediation_reading, humanist_scholars).
narrative_ontology:constraint_victim(reformation_composite__technological_mediation_reading, peasant_commoners).
narrative_ontology:constraint_victim(reformation_composite__technological_mediation_reading, radical_reformers).
narrative_ontology:constraint_victim(reformation_composite__technological_mediation_reading, monastic_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(reformation_composite__technological_mediation_reading, papal_curia).
narrative_ontology:constraint_vindicates(reformation_composite__technological_mediation_reading, sola_scriptura_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Invest capital in presses, type, paper, and labour, then choose titles by expected sale: indulgences, Latin grammars, Luther's sermons, and rival rebuttals come off the same presses. They move between Basel, Wittenberg, Strasbourg, and Venice according to privilege, ban, and market, and they sell the same technology to every side of the dispute. Their returns depend on volume rather than on which doctrine wins.
narrative_ontology:constraint_stakeholder(reformation_composite__technological_mediation_reading, printers_and_publishers, beneficiary,
    organized, biographical, mobile, continental).

% Decide whether to protect or expel printers and preachers inside their territories, and thereby whether the local church's lands, tithes, and appointments pass to them or remain with Rome. They enforce the resulting settlement through visitations, school ordinances, and the expulsion of dissenters. Their position is renegotiable at each imperial diet, which gives them room to switch sides that ordinary subjects do not have.
narrative_ontology:constraint_stakeholder(reformation_composite__technological_mediation_reading, territorial_princes, beneficiary,
    institutional, generational, arbitrage, regional).

% Supply the corrected Greek and Hebrew texts, the philological arguments about the Vulgate and the Donation of Constantine, and the prefaces that make printed editions authoritative. They gain students, patrons, and professorships from the controversy, but their employment depends on universities and princes, so they cannot easily leave the confessional settlement they helped build.
narrative_ontology:constraint_stakeholder(reformation_composite__technological_mediation_reading, humanist_scholars, beneficiary,
    moderate, biographical, constrained, continental).

% Licenses printing, issues bans, and negotiates with princes over enforcement; it also loses annates, benefices, and jurisdiction wherever the settlement is adopted. It can define the rules of publication but cannot print its way out of the resulting pamphlet exchange, and it depends on the same imperial and princely authorities it is trying to restrain.
narrative_ontology:constraint_stakeholder(reformation_composite__technological_mediation_reading, papal_curia, agenda_setter,
    institutional, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(reformation_composite__technological_mediation_reading, papal_curia, payer).

% Pronounces the ban on Luther's books and on protected printing of reformist texts, then must rely on princes to execute it. Its authority is real on paper and uneven in practice, because the same princes who carry out the edict are often the ones sheltering the printers who violate it.
narrative_ontology:constraint_stakeholder(reformation_composite__technological_mediation_reading, imperial_authority, agenda_setter,
    institutional, generational, constrained, continental).

% Hear sermons and see woodcuts they usually cannot read, absorb the claim that scripture alone is authoritative, and in 1525 press it into claims about tithes, serfdom, and common rights, for which tens of thousands are killed. Afterwards they keep paying tithes and dues, now to a locally administered church that demands attendance and catechism. Exit exists only as vagabondage or flight.
narrative_ontology:constraint_stakeholder(reformation_composite__technological_mediation_reading, peasant_commoners, payer,
    powerless, biographical, trapped, local).

% Print their own tracts, often on the same presses that print their opponents, and then face drowning, burning, and beheading once Catholic and Protestant authorities agree they are intolerable. Their exit is recantation, flight to Moravia or the Netherlands, or martyrdom, and their writings are the ones most likely to be confiscated and destroyed.
narrative_ontology:constraint_stakeholder(reformation_composite__technological_mediation_reading, radical_reformers, payer,
    powerless, biographical, trapped, regional).

% See their houses closed, their lands annexed to princely or municipal administration, and their members pensioned, dispersed, or reassigned to teaching and preaching. A few communities survive in Catholic territories and many individuals prosper in the new order, but the corporate body that owned the endowment does not survive it.
narrative_ontology:constraint_stakeholder(reformation_composite__technological_mediation_reading, monastic_communities, payer,
    moderate, generational, constrained, regional).

% Compare edition counts, literacy estimates, and princely fiscal records, and dispute whether the medium, the doctrines, or dynastic interest set the scale of the movement. They collect no gains and pay no costs from the arrangement, but their evidence decides which reading's epsilon estimate is credible.
narrative_ontology:constraint_stakeholder(reformation_composite__technological_mediation_reading, religious_historians, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(reformation_composite__technological_mediation_reading, territorial_princes).
narrative_ontology:fixing_cost_class(reformation_composite__technological_mediation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Reproduces texts at falling marginal cost and fixes them in many identical copies, so that a claim printed in one city can be read, quoted, rebutted, and reprinted across the continent within months; it also standardizes the reference texts (the Greek New Testament, the vernacular Bible, the catechism) that every party must cite in order to argue at all.
% TRANSFER_FUNCTION: Moves value along three channels at once: from book buyers to printers through pamphlet and Bible sales; from the church's landed endowment to princes and cities through annexed monastic and benefice income; and from lay householders to the clergy and officials of the resulting confessional churches through tithes, fees, and visitation dues. Legitimacy and attention move the other way, from printers and preachers toward the seats that patronize them.
% ABSENT_VOICES: The illiterate majority, who could not read the pamphlets that mobilized them and survive in the record mostly through hostile or pastoral sources; the radicals who were executed and whose books were destroyed; women, whose teaching was printed rarely and mostly under male authorization. They are absent from the settlements that drew the confessional map, but present in the extraction that financed it.
% DISAPPEARANCE_RATIONALE: Without the press and the privileges around it, reformist dissent would have followed the Hussite pattern: a regional movement transmitted by manuscript and university networks, contained by negotiated compromise or exhausted by war within a generation or two. The territorial-scale confessional map, the vernacular Bible cultures, catechism-based parish religion, and the fiscal transfer from church to state all depend on cheap standardized reproduction and would not have rearranged in this shape.
% FOUNDING_PROBLEM: Latin Christendom's manuscript information system could not sustain the reformist critique it kept inviting: correcting the church's texts and exposing its claims reached only a clerical elite, and each prior movement (Waldensians, Wycliffites, Hussites) could be localized and suppressed once its leader was dead or its books were burned.
% FOUNDING_PROBLEM_CORROBORATION: Printers' ledgers and surviving editions attest the commercial engine; princely confiscation accounts attest the fiscal one; the papal curia attests the problem as still live in its censorship decrees even though it collects from the arrangement. Outside the benefiting set, radical reformers attest that the problem was solved in a way that betrayed its purpose, and quantitative literacy studies attest that dissemination was never solved for most people. No single seat outside the beneficiaries attests that the arrangement still serves its founding justification.
narrative_ontology:disappearance_verdict(reformation_composite__technological_mediation_reading, world_rearranges).
narrative_ontology:founding_problem_status(reformation_composite__technological_mediation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(reformation_composite__technological_mediation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(reformation_composite__technological_mediation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(reformation_composite__technological_mediation_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(reformation_composite__technological_mediation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(reformation_composite__technological_mediation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(reformation_composite__technological_mediation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed type is tangled_rope because the press performs a genuine coordination function (fixing texts, driving marginal reproduction cost toward zero, standardizing the reference editions every disputant must cite) while the same structure transfers the church's endowment to princes and concentrates costs on those who cannot read the products. Extractiveness 0.58: the arrangement captures a large share of peasant surplus and reroutes the corporate endowment, but a substantial part of what it delivers (vernacular scripture, schools, catechism) is genuinely coordinated. Suppression 0.62: persistence depends on active enforcement, from the Edict of Worms and the Index to the executions of Anabaptists and the expulsion of dissenters from Protestant as well as Catholic territories. Theater 0.28: print activity is mostly functional rather than ceremonial, but the confessional phase adds liturgical and catechetical maintenance whose share rises after 1540. Accessibility collapse 0.40: the Catholic option, the radical option, and emigration remained available in most territories, so alternatives were bounded but not eliminated. Resistance 0.55: Catholic resistance, radical refusal, and the peasant war all pressed against the arrangement. The temporal series runs on one shared grid of eight points spanning 1450 to 1550, so every metric is authored at every examined time; suppression_requirement is tracked because enforcement capacity genuinely changes across the interval, rising sharply after the peasants' war and the Index.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the printer's seat the press is a commercial service with real coordination benefits and mobile exit; from the prince's seat it is an instrument plus an obligation to enforce; from the peasant's seat the same printed claim legitimates a church that collects tithes locally and demands attendance, and exit is virtually absent; from the curia's seat the arrangement is straightforwardly theft of jurisdiction. The engine computes per-seat classifications from power, exit, and directionality; the authored claim does not adjudicate them, and this reading predicts that the peasant and radical seats compute near the target end while the printer seat computes near the beneficiary end.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries declared (printers, princes, humanists) derive low d and damped effective extraction; victims declared (peasants, radicals, monastics) derive high d and amplified effective extraction. Exit modulates within those bands: printers are mobile across cities and sit nearest the beneficiary end; peasants are trapped and sit nearest the full-target end; monastic communities are constrained rather than trapped, so they sit mid-target; humanist scholars are beneficiaries with constrained exit, which pulls them back toward the middle rather than the extreme beneficiary end. The papal curia and the imperial authority are agenda setters who are also payers: the curia loses annates and jurisdiction, and the empire spends political capital on an enforcement it cannot complete. No overrides are authored, because the beneficiary/victim declarations plus exit already distinguish the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The risk in this reading is mislabeling coordination as extraction or extraction as coordination. The press genuinely solved a coordination problem, so classifying the composite as a snare would erase the function: text fixity and cheap reproduction are real goods delivered to everyone who reads. But classifying it as rope would erase the transfer: the same editions that carried the critique carried the claims that legitimized annexation of endowment and the reimposition of tithe. The mandate is the thing to watch: the founding problem (reproducible critique of the church's information monopoly) is substantially solved, yet the arrangement that solved it persisted as confessional administration with licensed presses and catechism enforcement. If the founding problem is dead and the arrangement persists because the administrators cannot cheaply change it, the later phase trends toward piton. That is why founding_problem_status is contested rather than live: the parties dispute whether the settlement still serves the problem or only administers its residue.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_primacy,
    'Is the scale-setter of the Reformation the print medium, the doctrinal content it carried, or the political interests that protected it?',
    'Comparative evidence from print-saturated dissent that failed to scale and from pre-print dissent that did not (Waldensians, Wycliffites, Hussites), plus regional variation in press density and literacy across German territories.',
    'If content or politics dominates, this reading over-attributes epsilon to the medium and a sibling reading takes the primary seat: the theological reading would move the beneficiary set from printers to confessional theologians, the political reading would move it to princes and treat print as an instrument. The composite''s classification would shift accordingly.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_primacy, conceptual, 'Kernel primacy contest: technology vs theology vs politics.').

omega_variable(
    press_substrate_naturality,
    'Is the printing press a mountain of physics and materials (movable type, paper, ink, screw press) or a constructed access regime (imperial privileges, guild restriction, capital)?',
    'Separate the hardware cost curve from the institutional access layer by comparing jurisdictions: cities with weak privileges (Basel, Wittenberg) against cities with strong ones (Venice, Paris), and paper and type price series against license rents.',
    'If the hardware is the binding constraint, the composite sits on a mountain floor and all measured extraction lives in the access layer; if the access layer binds, the story is entirely tangled_rope or piton territory and the mountain framing is a naturalization of a monopoly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(press_substrate_naturality, conceptual, 'Mountain substrate versus constructed access layer beneath the press.').

omega_variable(
    literacy_binding_constraint,
    'With German lay literacy plausibly under ten percent in 1520, does print causation run through direct reading or through oral and visual mediation (preaching, woodcuts, reading aloud)?',
    'Regional literacy estimates, edition counts against sermon attendance and parish records, and evidence on public reading and image use in churches.',
    'If oral mediation dominates, publication rates overstate the medium''s causal share and this reading''s primary observable is wrong; the epsilon attributed to print should shift toward the preaching networks that the same texts supplied.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(literacy_binding_constraint, empirical, 'Direct reading versus oral mediation as the transmission channel.').

omega_variable(
    gain_capture_printers_vs_princes,
    'Do the gains of the print-mediated Reformation accrue to the printers who sold the editions or to the princes who annexed the endowment and administered the tithe?',
    'Printers'' ledgers and estate inventories against princely confiscation accounts, tax registers, and visitation records.',
    'If printers capture, the constraint reads as commercial extraction riding a coordination function and the receipt seat is a market actor; if princes capture, the medium is instrumental to a fiscal realignment and this reading''s beneficiaries are a front for the political reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gain_capture_printers_vs_princes, empirical, 'Where the extraction actually lands: commercial printers or territorial princes.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(reformation_composite__technological_mediation_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(refo_tr_t0, reformation_composite__technological_mediation_reading, theater_ratio, 0, 0.4).
narrative_ontology:measurement(refo_tr_t15, reformation_composite__technological_mediation_reading, theater_ratio, 15, 0.36).
narrative_ontology:measurement(refo_tr_t30, reformation_composite__technological_mediation_reading, theater_ratio, 30, 0.31).
narrative_ontology:measurement(refo_tr_t45, reformation_composite__technological_mediation_reading, theater_ratio, 45, 0.27).
narrative_ontology:measurement(refo_tr_t60, reformation_composite__technological_mediation_reading, theater_ratio, 60, 0.23).
narrative_ontology:measurement(refo_tr_t75, reformation_composite__technological_mediation_reading, theater_ratio, 75, 0.19).
narrative_ontology:measurement(refo_tr_t90, reformation_composite__technological_mediation_reading, theater_ratio, 90, 0.25).
narrative_ontology:measurement(refo_tr_t100, reformation_composite__technological_mediation_reading, theater_ratio, 100, 0.28).

% Extraction over time
narrative_ontology:measurement(refo_be_t0, reformation_composite__technological_mediation_reading, base_extractiveness, 0, 0.2).
narrative_ontology:measurement(refo_be_t15, reformation_composite__technological_mediation_reading, base_extractiveness, 15, 0.23).
narrative_ontology:measurement(refo_be_t30, reformation_composite__technological_mediation_reading, base_extractiveness, 30, 0.27).
narrative_ontology:measurement(refo_be_t45, reformation_composite__technological_mediation_reading, base_extractiveness, 45, 0.31).
narrative_ontology:measurement(refo_be_t60, reformation_composite__technological_mediation_reading, base_extractiveness, 60, 0.36).
narrative_ontology:measurement(refo_be_t75, reformation_composite__technological_mediation_reading, base_extractiveness, 75, 0.48).
narrative_ontology:measurement(refo_be_t90, reformation_composite__technological_mediation_reading, base_extractiveness, 90, 0.54).
narrative_ontology:measurement(refo_be_t100, reformation_composite__technological_mediation_reading, base_extractiveness, 100, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(refo_su_t0, reformation_composite__technological_mediation_reading, suppression_requirement, 0, 0.12).
narrative_ontology:measurement(refo_su_t15, reformation_composite__technological_mediation_reading, suppression_requirement, 15, 0.18).
narrative_ontology:measurement(refo_su_t30, reformation_composite__technological_mediation_reading, suppression_requirement, 30, 0.25).
narrative_ontology:measurement(refo_su_t45, reformation_composite__technological_mediation_reading, suppression_requirement, 45, 0.3).
narrative_ontology:measurement(refo_su_t60, reformation_composite__technological_mediation_reading, suppression_requirement, 60, 0.34).
narrative_ontology:measurement(refo_su_t75, reformation_composite__technological_mediation_reading, suppression_requirement, 75, 0.44).
narrative_ontology:measurement(refo_su_t90, reformation_composite__technological_mediation_reading, suppression_requirement, 90, 0.55).
narrative_ontology:measurement(refo_su_t100, reformation_composite__technological_mediation_reading, suppression_requirement, 100, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(reformation_composite__technological_mediation_reading, information_standard).
narrative_ontology:affects_constraint(reformation_composite__technological_mediation_reading, reformation_composite__theological_fragmentation_reading).
narrative_ontology:affects_constraint(reformation_composite__technological_mediation_reading, reformation_composite__political_realignment_reading).

% DUAL FORMULATION NOTE:
% Constraint family: reformation_composite. This member reads the composite through print reproduction; the theological reading locates the driver in soteriological and ecclesiological commitment, the political reading in territorial sovereignty. The readings share one referent (the standing settlement) and author different epsilon by their own lights; this one treats publication rates and literacy as primary observables and the press as the enabling physical constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
