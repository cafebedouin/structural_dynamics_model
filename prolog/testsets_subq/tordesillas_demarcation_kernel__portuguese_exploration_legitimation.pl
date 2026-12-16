% ============================================================================
% CONSTRAINT STORY: tordesillas_demarcation_kernel__portuguese_exploration_legitimation
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_tordesillas_demarcation_kernel__portuguese_exploration_legitimation, []).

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
 *   constraint_id: tordesillas_demarcation_kernel__portuguese_exploration_legitimation
 *   human_readable: Tordesillas Demarcation as Confirmation of Portuguese Eastern Exploration Rights
 *   domain: international_law/colonial_history/sovereignty_theory
 *
 * SUMMARY:
 *   The Treaty of Tordesillas (1494), ratified by Julius II in 1506, drew a
 *   meridian between the Atlantic claims of Portugal and Castile. This story
 *   is the Portuguese reading of that kernel: for Lisbon the papal bull
 *   family (Romanus Pontifex 1455, Inter Caetera and Dudum Siquidem 1493) did
 *   not create the crown's rights in the east but confirmed titles already
 *   acquired by discovery and possession, and it barred other European
 *   princes from the seas that the voyages around Africa had opened. The
 *   reading is instantiated over 1455-1640, from the first bull through the
 *   Iberian union to the Dutch breach. Its extraction runs through the cartaz
 *   tolls and the spice monopoly administered from Goa, Cochin, Malacca, and
 *   Hormuz rather than through the conquest of the Indian Ocean's peoples,
 *   though the same bull family contains the conquest-and-servitude clauses
 *   that the sibling reading, spanish_conquest_legitimation, foregrounds. The
 *   constraint is claimed as a tangled rope: a genuine allocation between two
 *   crowns that would otherwise have fought, carried by an enforced monopoly.
 *
 * KEY AGENTS:
 *   - - portuguese_crown: Agenda setter and beneficiary (institutional/arbitrage) â negotiates the line, holds the papal confirmation, collects the monopoly.
 *   - - estado_da_india_administration: Beneficiary (organized/constrained) â administers cartaz and fortresses in Asia; its fortunes depend on the exclusion.
 *   - - papal_curia: Agenda setter (institutional/arbitrage) â issues and ratifies the bulls both crowns cite.
 *   - - castilian_crown: Payer and secondary beneficiary (institutional/constrained) â barred from the east, buys out its Moluccan claim, later bears the defense of the Portuguese empire during the union.
 *   - - dutch_east_india_company: Payer and challenger (organized/arbitrage) â repudiates the line in law and war.
 *   - - english_east_india_company: Payer (organized/mobile) â trades around the line's enforcement.
 *   - - indian_ocean_merchant_networks: Payer (moderate/constrained) â tolled, priced, and seized by the cartaz system.
 *   - - malabar_rulers: Excluded (organized/constrained) â local sovereigns never party to the instrument that allocates their coast.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, 0.54).
domain_priors:suppression_score(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, 0.6).
domain_priors:theater_ratio(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, extractiveness, 0.54).
narrative_ontology:constraint_metric(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, tangled_rope).
narrative_ontology:human_readable(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, "Tordesillas Demarcation as Confirmation of Portuguese Eastern Exploration Rights").
narrative_ontology:topic_domain(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, "international_law/colonial_history/sovereignty_theory").

domain_priors:requires_active_enforcement(tordesillas_demarcation_kernel__portuguese_exploration_legitimation).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, '8b290c7f-18e7-4dd3-95fb-5358e5d6059c').
narrative_ontology:cs_kernel_codification('8b290c7f-18e7-4dd3-95fb-5358e5d6059c', fixed_text).
narrative_ontology:cs_authority_grounding('8b290c7f-18e7-4dd3-95fb-5358e5d6059c', lineage).
narrative_ontology:cs_interpretation_layer_present('8b290c7f-18e7-4dd3-95fb-5358e5d6059c').
narrative_ontology:cs_reading_relation('8b290c7f-18e7-4dd3-95fb-5358e5d6059c', tordesillas_demarcation_kernel__spanish_conquest_legitimation, coexists_with).
narrative_ontology:cs_axiom('8b290c7f-18e7-4dd3-95fb-5358e5d6059c', foundational, papal_confirmation_presupposes_acquired_right).
narrative_ontology:cs_axiom_status(papal_confirmation_presupposes_acquired_right, holdable).
narrative_ontology:cs_axiom_grounding('8b290c7f-18e7-4dd3-95fb-5358e5d6059c', papal_confirmation_presupposes_acquired_right, theological).
narrative_ontology:cs_axiom('8b290c7f-18e7-4dd3-95fb-5358e5d6059c', secondary, maritime_jurisdiction_is_distinct_from_territorial_dominion).
narrative_ontology:cs_axiom_status(maritime_jurisdiction_is_distinct_from_territorial_dominion, holdable).
narrative_ontology:cs_axiom_grounding('8b290c7f-18e7-4dd3-95fb-5358e5d6059c', maritime_jurisdiction_is_distinct_from_territorial_dominion, conventional).
narrative_ontology:cs_reference_frame('8b290c7f-18e7-4dd3-95fb-5358e5d6059c', prior_discovery_and_papal_confirmation).
narrative_ontology:cs_drift_state('8b290c7f-18e7-4dd3-95fb-5358e5d6059c', post_mare_liberum, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('8b290c7f-18e7-4dd3-95fb-5358e5d6059c', '').
narrative_ontology:cs_kernel_id(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, tordesillas_demarcation_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, portuguese_crown).
narrative_ontology:constraint_beneficiary(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, estado_da_india_administration).
narrative_ontology:constraint_victim(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, castilian_crown).
narrative_ontology:constraint_victim(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, dutch_east_india_company).
narrative_ontology:constraint_victim(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, english_east_india_company).
narrative_ontology:constraint_victim(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, indian_ocean_merchant_networks).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, castilian_crown).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issues and ratifies the bulls the Portuguese crown cites (Romanus Pontifex 1455, Inter Caetera and Dudum Siquidem 1493, Julius II's ratification of Tordesillas in 1506). It claims universal authority over the seas and over non-Christian peoples, receives petitions from both Iberian crowns, and can confirm, hedge, or withhold. It has no fleet and no revenue in the east: its acts are worth what the crowns make of them, and both crowns cite the same documents for opposite purposes.
narrative_ontology:constraint_stakeholder(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, papal_curia, agenda_setter,
    institutional, generational, arbitrage, universal).

% Negotiates the meridian with Castile in 1494, seeks papal ratification, licenses every voyage, and collects the quinto and the spice monopoly through the Casa da Ãndia. It reads the bulls as confirmation of titles already acquired by its voyages around Africa and as a bar to other European princes east of the line. It reinterprets the line when convenient: it buys out Castile's Moluccan claim for 350,000 ducats at Zaragoza in 1529, and it keeps its sphere administratively distinct even during the 1580-1640 union of crowns.
narrative_ontology:constraint_stakeholder(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, portuguese_crown, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, portuguese_crown, beneficiary).

% Viceroys, fortress captains, and fidalgos who run the cartaz passes and the fortresses at Goa, Cochin, Malacca, and Hormuz and share in the pepper and spice contracts. Their offices and fortunes rest on the exclusion the line asserts: if other Europeans traded freely in the eastern seas, the tolls and contracts they live on would shrink. Their careers are bounded by crown appointment, by disease and shipwreck on the voyage out, and by the length of a tour in Asia.
narrative_ontology:constraint_stakeholder(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, estado_da_india_administration, beneficiary,
    organized, biographical, constrained, regional).

% Holds the western side of the meridian but is barred from the eastern route by the Portuguese reading. It sent Magellan's fleet to the Moluccas anyway (1519-1522) and then sold its claim there for 350,000 ducats at Zaragoza (1529). From 1580 to 1640 the same Habsburg crown rules both sides and pays to defend the Portuguese empire against the Dutch, while Portuguese jurists keep insisting that the two spheres remain administratively distinct.
narrative_ontology:constraint_stakeholder(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, castilian_crown, payer,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, castilian_crown, beneficiary).

% Chartered in 1602 with war-and-treaty powers, it treats the line as void: Grotius's Mare Liberum (1609), written around the seizure of the Santa Catarina, argues that the seas cannot be privately possessed and that the papal donation binds no one outside the papal obedience. It bears the cost of naval war with Portugal, exploits every gap in Portuguese enforcement, besieges Malacca as the interval closes, and builds its own monopoly on the wreckage of the Portuguese one.
narrative_ontology:constraint_stakeholder(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, dutch_east_india_company, payer,
    organized, generational, arbitrage, global).

% Chartered in 1600, it trades where the Portuguese cannot enforce and negotiates with local rulers at Surat and Masulipatnam rather than fighting the line directly. Its captains are liable to seizure by Portuguese armadas, but its capital is mobile across the Atlantic, the Levant, and the Indian Ocean, so the line raises its costs without trapping it.
narrative_ontology:constraint_stakeholder(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, english_east_india_company, payer,
    organized, generational, mobile, global).

% Gujarati, Malabari, Arab, Persian, and Swahili traders who must buy cartaz passes to sail the patrolled sea, sell spices to the crown's factors at fixed prices, and lose ships and cargoes when they refuse. Their routes predate the line by centuries; enforcement is what turns their commerce into a tolled privilege, and the same ships that carry their pepper carry the pilgrims and textiles their livelihoods depend on.
narrative_ontology:constraint_stakeholder(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, indian_ocean_merchant_networks, payer,
    moderate, biographical, constrained, regional).

% The Zamorin of Calicut, the Raja of Cochin, and neighboring lords who control the pepper ports. They are neither party to Tordesillas nor named in the bulls, yet they grant or refuse factories, ally with or fight the Portuguese, and see their ports bombarded. Their sovereignty is acknowledged in practice by treaty and war, but not in the instrument that allocates their coast to a European crown.
narrative_ontology:constraint_stakeholder(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, malabar_rulers, excluded,
    organized, generational, constrained, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, portuguese_crown).
narrative_ontology:fixing_cost_class(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Divides the newly connected Atlantic-Indian Ocean world between two Iberian crowns that would otherwise litigate the same discoveries by war, and supplies a public warrant that other European princes can be asked to respect. Within the Portuguese sphere it also coordinates the convoy, cartaz, and fortress system that makes long-distance trade predictable for those who submit to it.
% TRANSFER_FUNCTION: Moves the tolls, pepper contracts, and spice rents of the eastern seas from Indian Ocean merchant networks, producers, and rival European crowns to the Portuguese crown and, below it, to the Estado da Ãndia's officials; the treaty also moves a legal title from the papacy's universal claim into the two crowns' bilateral demarcation.
% ABSENT_VOICES: The peoples of the Indian Ocean (Malabar rulers, Gujarati, Arab, and Swahili merchants) are absent from the treaty and the bulls, though they bear its enforcement; the northern European powers excluded by the line are absent until they answer with Mare Liberum and naval war; and the African and Asian peoples named in the bulls' conquest-and-servitude clauses have no seat at all in the instrument that disposes of their seas.
% DISAPPEARANCE_RATIONALE: If the line and its legal backing vanished in 1500, the Portuguese crown would still sail, but it would lack the public warrant to seize non-cartaz ships and to bar Castile from the eastern route; the Moluccas purchase (1529), the union of crowns (1580-1640), and the Dutch legal attack would all take different form. The spice trade itself would continue under other flags, but the legal architecture of the Estado da Ãndia and of the padroado would reorganize.
% FOUNDING_PROBLEM: How to allocate the sea routes, trade, and missionary jurisdictions opened by the Portuguese voyages around Africa and Castile's western voyages between two Iberian crowns with overlapping papal grants, without war between them, and how to give the eastern route a title that third parties could be told to respect.
% FOUNDING_PROBLEM_CORROBORATION: The Portuguese crown and the papal chancery attest the title is live; Dutch jurists (Grotius) and the VOC directors attest it is void; Castilian officials attest it was a modus vivendi worth 350,000 ducats at Zaragoza. No Indian Ocean party is recorded in the treaty record; Malabar and Gujarati testimony survives only in petitions and in Portuguese chronicles written by the enforcing party.
narrative_ontology:disappearance_verdict(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, world_rearranges).
narrative_ontology:founding_problem_status(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, 'none', 1).
narrative_ontology:epsilon_provenance(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, 0.54, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(tordesillas_demarcation_kernel__portuguese_exploration_legitimation_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(tordesillas_demarcation_kernel__portuguese_exploration_legitimation_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.54): the line's extraction runs through tolls, monopoly prices, and exclusion rather than through land and labor, and much of the revenue was consumed by fortresses and war. Suppression (0.60) is higher because the exclusion is enforced at sea, by seizure and by the cartaz system, and because the Portuguese crown would not concede its title. Theater (0.35) is real but not dominant: the bulls' language of evangelization and universal peace coexists with the practical business of excluding rivals and collecting pepper, and by 1640 the nominal monopoly outran its enforcement. The claim (tangled_rope) and the metrics are authored independently: the line does coordinate a real problem while extracting from rivals and merchants. The measurement series share one six-point grid (1455, 1494, 1529, 1580, 1609, 1640) so no metric's end-state value is backfilled into an earlier time point; the trajectory shows enforcement capacity and extraction rising to the Iberian union and then eroding under Dutch competition while the legal claim persists. Fixing cost is prohibitive within the interval: the exclusion could only be undone by sustained naval war, the Portuguese crown would not renounce it, and the papacy never revoked it.
 *
 * PERSPECTIVAL GAP:
 *   From Lisbon the arrangement is a confirmed title and a lawful exclusion; from Goa it is the revenue base of the Estado; from Amsterdam and London it is a void papal pretension; from a Gujarati ship it is a toll gate backed by cannon. The engine computes these seat differences from power and exit rather than from the prose: the crown's arbitrage-grade exit, the companies' mobility, and the merchants' constraint are the structural facts that separate them. The papal seat is the most divergent of all: it authors the document and controls none of its enforcement.
 *
 * DIRECTIONALITY LOGIC:
 *   The Portuguese crown is the structural beneficiary: it negotiated the line, holds the papal confirmation, and collects the monopoly, so it sits near the beneficiary end. The Estado da Ãndia's officials also benefit, though their gains are mediated by office, mortality, and the crown's appointment system. Castile, the Dutch and English companies, and the Indian Ocean merchant networks are targets: Castile is barred and buys out its eastern claim, the companies are seized when they sail without leave, and the merchants must buy cartaz or lose their ships. The Malabar rulers are neither party nor target in the instrument; they are excluded, and their relation is settled by treaty and bombardment rather than by the line.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification guards against two errors. Reading the bulls as pure extraction would miss the genuine Iberian coordination the line delivered: Portugal and Castile did not go to war over the Atlantic in 1494, and the line gave both crowns a workable division. Reading it as pure coordination would miss that the coordination was paid for by excluded rivals and tolled merchants, and that the papal language of evangelization covered a commercial monopoly. By 1640 the enforcement capacity has decayed while the legal claim persists in the padroado and in the crown's title, which is the piton-ward drift the theater ratio tracks; but the extraction is still real and concentrated in a beneficiary, so tangled_rope rather than piton is the honest claim at the interval's end.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement between the Portuguese and Spanish readings of the Tordesillas kernel actually lie?',
    'Compare what each reading takes the papal act to do (confirm an acquired title versus grant a new one) and who each takes to be the object of the bulls'' subjection clause (rival Christian princes versus non-Christian peoples).',
    'If the readings differ only in the hemisphere they apply to, they are complementary applications of one rule; if they differ on the nature of papal authority and on the victim set, they are distinct constraints with distinct epsilons and must be modeled separately.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: this is the Portuguese reading of the Tordesillas demarcation kernel.').

omega_variable(
    sibling_reading_structural_delta,
    'What would change structurally if the same bulls were read through spanish_conquest_legitimation?',
    'Author the sibling reading and diff its beneficiary, victim, and extraction-mode declarations against this one.',
    'The victim set would shift from rival European crowns and Indian Ocean merchant networks to indigenous American populations; the beneficiary from the Portuguese crown and Estado da Ãndia to the Castilian crown and conquistadores; and the extraction mode from trade monopoly to land, labor, and tribute.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'Structural delta between this reading and its sibling.').

omega_variable(
    bull_family_clause_selection,
    'Does the bull family''s authority for this reading rest on the exploration-and-exclusion clauses or on the conquest-and-servitude clauses?',
    'Read Romanus Pontifex, Inter Caetera, and Dudum Siquidem clause by clause and see which clause the Portuguese crown''s own jurists cite when arguing exclusion of European rivals.',
    'Centering the exclusion clause supports the trade-jurisdiction reading; centering the servitude clause would move the victim set toward the peoples of Africa and Asia and raise epsilon.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(bull_family_clause_selection, conceptual, 'Which clause of the bull family anchors the reading.').

omega_variable(
    jurisdiction_of_indian_ocean_polities,
    'Were the rulers and merchants of the Indian Ocean bound by a demarcation made between two European crowns?',
    'Examine whether Malabar, Gujarati, and Swahili polities ever accepted the Portuguese title, and on what terms (treaties, cartaz purchase, war), independent of Portuguese chronicles.',
    'If they never accepted it, their costs are pure extraction enforced by arms, and the coordination half of the tangled rope applies only among European crowns.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(jurisdiction_of_indian_ocean_polities, empirical, 'Consent and jurisdiction of Indian Ocean polities.').

omega_variable(
    monopoly_effectiveness,
    'How much of the eastern spice trade actually passed through the Portuguese crown''s monopoly rather than private and contraband channels?',
    'Compare Casa da Ãndia receipts with estimates of total spice flows and with the volume of interlopers and private Portuguese trade.',
    'A largely nominal monopoly would lower extractiveness and raise the theater ratio, moving the reading toward rope or piton; an effective one supports the tangled-rope classification.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(monopoly_effectiveness, empirical, 'Effectiveness of the cartaz and spice monopoly.').

omega_variable(
    brazilian_practice_contradiction,
    'Does the trade-jurisdiction reading survive contact with Portuguese practice in Brazil, where the same crown used donatary captaincies, sugar, and indigenous slavery?',
    'Compare the legal instruments used in the Estado da Ãndia (treaties, cartaz) with those used in Brazil (hereditary captaincies, just war, slavery) in the same period.',
    'If the Portuguese crown applied the conquest model west of the line and the trade model east, the reading''s separation from the Spanish reading is a matter of hemisphere rather than of doctrine, and this constraint''s victim set understates the crown''s extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(brazilian_practice_contradiction, conceptual, 'Whether the trade-jurisdiction model is consistent across Portuguese hemispheres.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, 1455, 1640).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tord_tr_t1455, tordesillas_demarcation_kernel__portuguese_exploration_legitimation, theater_ratio, 1455, 0.12).
narrative_ontology:measurement(tord_tr_t1494, tordesillas_demarcation_kernel__portuguese_exploration_legitimation, theater_ratio, 1494, 0.18).
narrative_ontology:measurement(tord_tr_t1529, tordesillas_demarcation_kernel__portuguese_exploration_legitimation, theater_ratio, 1529, 0.26).
narrative_ontology:measurement(tord_tr_t1580, tordesillas_demarcation_kernel__portuguese_exploration_legitimation, theater_ratio, 1580, 0.3).
narrative_ontology:measurement(tord_tr_t1609, tordesillas_demarcation_kernel__portuguese_exploration_legitimation, theater_ratio, 1609, 0.32).
narrative_ontology:measurement(tord_tr_t1640, tordesillas_demarcation_kernel__portuguese_exploration_legitimation, theater_ratio, 1640, 0.35).

% Extraction over time
narrative_ontology:measurement(tord_be_t1455, tordesillas_demarcation_kernel__portuguese_exploration_legitimation, base_extractiveness, 1455, 0.36).
narrative_ontology:measurement(tord_be_t1494, tordesillas_demarcation_kernel__portuguese_exploration_legitimation, base_extractiveness, 1494, 0.44).
narrative_ontology:measurement(tord_be_t1529, tordesillas_demarcation_kernel__portuguese_exploration_legitimation, base_extractiveness, 1529, 0.56).
narrative_ontology:measurement(tord_be_t1580, tordesillas_demarcation_kernel__portuguese_exploration_legitimation, base_extractiveness, 1580, 0.6).
narrative_ontology:measurement(tord_be_t1609, tordesillas_demarcation_kernel__portuguese_exploration_legitimation, base_extractiveness, 1609, 0.57).
narrative_ontology:measurement(tord_be_t1640, tordesillas_demarcation_kernel__portuguese_exploration_legitimation, base_extractiveness, 1640, 0.54).

% Suppression requirement over time
narrative_ontology:measurement(tord_su_t1455, tordesillas_demarcation_kernel__portuguese_exploration_legitimation, suppression_requirement, 1455, 0.18).
narrative_ontology:measurement(tord_su_t1494, tordesillas_demarcation_kernel__portuguese_exploration_legitimation, suppression_requirement, 1494, 0.32).
narrative_ontology:measurement(tord_su_t1529, tordesillas_demarcation_kernel__portuguese_exploration_legitimation, suppression_requirement, 1529, 0.55).
narrative_ontology:measurement(tord_su_t1580, tordesillas_demarcation_kernel__portuguese_exploration_legitimation, suppression_requirement, 1580, 0.58).
narrative_ontology:measurement(tord_su_t1609, tordesillas_demarcation_kernel__portuguese_exploration_legitimation, suppression_requirement, 1609, 0.6).
narrative_ontology:measurement(tord_su_t1640, tordesillas_demarcation_kernel__portuguese_exploration_legitimation, suppression_requirement, 1640, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, enforcement_mechanism).
narrative_ontology:affects_constraint(tordesillas_demarcation_kernel__portuguese_exploration_legitimation, tordesillas_demarcation_kernel__spanish_conquest_legitimation).

% DUAL FORMULATION NOTE:
% This story is one member of the Tordesillas demarcation family: the Portuguese reading (eastern trade jurisdiction and exclusion of European rivals) and the Spanish reading (western conquest and indigenous subjugation) instantiate different constraints from the same bull family and treaty kernel. They share a kernel but not an epsilon, a victim set, or a beneficiary set, which is why they are authored as separate stories linked here rather than as one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
