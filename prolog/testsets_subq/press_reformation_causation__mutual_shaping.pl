% ============================================================================
% CONSTRAINT STORY: press_reformation_causation__mutual_shaping
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-20
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_press_reformation_causation__mutual_shaping, []).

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
 *   constraint_id: press_reformation_causation__mutual_shaping
 *   human_readable: Print-Reformation Co-Shaping Arrangement
 *   domain: history/religion/media
 *
 * SUMMARY:
 *   Between the 1450s and the 1650s the press and the Reformation developed
 *   together, and neither is intelligible without the other. The press
 *   supplied cheap, portable, standardized texts that reformers, printers,
 *   and magistrates used; the uses they made of it remade the press:
 *   vernacular composition, octavo polemic, illustrated title pages, new
 *   markets in schoolbooks and catechisms, and the collapse or reorientation
 *   of the Latin theological trade in city after city. This story is one
 *   reading of the kernel press_reformation_causation, the mutual_shaping
 *   reading. It denies that the press simply caused the Reformation and it
 *   denies that reformers merely used a neutral tool. It holds that the
 *   technology's affordances were endogenous to the struggle, and that the
 *   resulting arrangement was a tangled structure that coordinated real goods
 *   (shared texts, standard vernaculars, scholarly networks, credit) while
 *   extracting from identifiable parties (condemned printers, peddlers,
 *   radicals, tithepayers) and delivering the material gains upward to
 *   territorial authorities and privileged houses. The manifest's word for
 *   this reading is scaffold in the ordinary sense of an enabling structure
 *   that its users reinforced; the arrangement carried no sunset, so the
 *   framework's Scaffold type (which requires a declared sunset) is not
 *   claimed. The claim is tangled_rope and the metrics describe a
 *   substantially extractive, actively enforced structure.
 *
 * KEY AGENTS:
 *   - territorial_princes: agenda_setter and beneficiary (powerful/arbitrage) - license presses, enforce mandates, capture church property
 *   - magisterial_reformers: beneficiary and agenda_setter (organized/constrained) - set doctrine, direct print, censor rivals
 *   - privileged_printers: beneficiary (moderate/mobile) - hold privileges and market access
 *   - humanist_scholars: beneficiary (moderate/mobile) - supply texts, editorial authority, and correspondence
 *   - condemned_printers: payer (powerless/trapped) - executed or ruined for what they printed
 *   - unsanctioned_colporteurs: payer (powerless/constrained) - carry prohibited books and absorb enforcement
 *   - radical_dissenting_communities: payer (powerless/constrained) - suppressed by magisterial reformers as well as the curia
 *   - women_of_the_book_trade: excluded (powerless/constrained) - central to distribution, barred from privilege and guild standing
 *   - roman_curia_and_imperial_censors: agenda_setter (institutional/constrained) - administer prohibition
 *   - media_historians: analytical observer (analytical/analytical) - dispute the causal reading
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(press_reformation_causation__mutual_shaping, 0.58).
domain_priors:suppression_score(press_reformation_causation__mutual_shaping, 0.7).
domain_priors:theater_ratio(press_reformation_causation__mutual_shaping, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(press_reformation_causation__mutual_shaping, extractiveness, 0.58).
narrative_ontology:constraint_metric(press_reformation_causation__mutual_shaping, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(press_reformation_causation__mutual_shaping, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(press_reformation_causation__mutual_shaping, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(press_reformation_causation__mutual_shaping, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(press_reformation_causation__mutual_shaping, tangled_rope).
narrative_ontology:human_readable(press_reformation_causation__mutual_shaping, "Print-Reformation Co-Shaping Arrangement").
narrative_ontology:topic_domain(press_reformation_causation__mutual_shaping, "history/religion/media").

domain_priors:requires_active_enforcement(press_reformation_causation__mutual_shaping).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(press_reformation_causation__mutual_shaping, '2c442fec-8266-4dd3-b37e-68c9da48ecfc').
narrative_ontology:cs_kernel_codification('2c442fec-8266-4dd3-b37e-68c9da48ecfc', distributed).
narrative_ontology:cs_authority_grounding('2c442fec-8266-4dd3-b37e-68c9da48ecfc', distributed).
narrative_ontology:cs_reading_relation('2c442fec-8266-4dd3-b37e-68c9da48ecfc', press_reformation_causation__technological_determinism, influences).
narrative_ontology:cs_reading_relation('2c442fec-8266-4dd3-b37e-68c9da48ecfc', press_reformation_causation__strategic_deployment, coexists_with).
narrative_ontology:cs_axiom('2c442fec-8266-4dd3-b37e-68c9da48ecfc', foundational, print_affordances_endogenous_to_reform_use).
narrative_ontology:cs_axiom_status(print_affordances_endogenous_to_reform_use, holdable).
narrative_ontology:cs_axiom_grounding('2c442fec-8266-4dd3-b37e-68c9da48ecfc', print_affordances_endogenous_to_reform_use, empirically_contingent).
narrative_ontology:cs_axiom('2c442fec-8266-4dd3-b37e-68c9da48ecfc', secondary, reformation_outcome_contingent_on_protection_networks).
narrative_ontology:cs_axiom_status(reformation_outcome_contingent_on_protection_networks, holdable).
narrative_ontology:cs_axiom_grounding('2c442fec-8266-4dd3-b37e-68c9da48ecfc', reformation_outcome_contingent_on_protection_networks, empirically_contingent).
narrative_ontology:cs_reference_frame('2c442fec-8266-4dd3-b37e-68c9da48ecfc', reciprocal_press_reform_constitution).
narrative_ontology:cs_drift_state('2c442fec-8266-4dd3-b37e-68c9da48ecfc', contemporary_digital_media_historiography, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('2c442fec-8266-4dd3-b37e-68c9da48ecfc', '').
narrative_ontology:cs_kernel_id(press_reformation_causation__mutual_shaping, press_reformation_causation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(press_reformation_causation__mutual_shaping, territorial_princes).
narrative_ontology:constraint_beneficiary(press_reformation_causation__mutual_shaping, magisterial_reformers).
narrative_ontology:constraint_beneficiary(press_reformation_causation__mutual_shaping, privileged_printers).
narrative_ontology:constraint_beneficiary(press_reformation_causation__mutual_shaping, humanist_scholars).
narrative_ontology:constraint_victim(press_reformation_causation__mutual_shaping, condemned_printers).
narrative_ontology:constraint_victim(press_reformation_causation__mutual_shaping, unsanctioned_colporteurs).
narrative_ontology:constraint_victim(press_reformation_causation__mutual_shaping, radical_dissenting_communities).
narrative_ontology:constraint_vindicates(press_reformation_causation__mutual_shaping, vernacular_scripture_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the jurisdictional choice between Rome and the Reformation and the power to license or ban presses inside their territory. Grants printing privileges, mandates confessional uniformity, and in reforming territories takes over church lands and revenues. Gains property and administrative control from the arrangement, and can switch confessional alignment when the material or political balance shifts; the press inside their borders depends on their protection.
narrative_ontology:constraint_stakeholder(press_reformation_causation__mutual_shaping, territorial_princes, agenda_setter,
    powerful, generational, arbitrage, regional).
narrative_ontology:stakeholder_secondary_role(press_reformation_causation__mutual_shaping, territorial_princes, beneficiary).

% Writes, commissions, and licenses texts, and helps decide what may be printed in reforming territories. Gains authority, positions, and income from the confessional order while depending on princely protection and on printers' capital. Cannot recant without losing the community and the work that constitute their standing, and they police rival presses as energetically as the curia does.
narrative_ontology:constraint_stakeholder(press_reformation_causation__mutual_shaping, magisterial_reformers, beneficiary,
    organized, biographical, constrained, continental).
narrative_ontology:stakeholder_secondary_role(press_reformation_causation__mutual_shaping, magisterial_reformers, agenda_setter).

% Invests capital in type, paper, and press time and secures municipal or imperial privileges that shield a title from competitors. Profits from the confessional market, especially vernacular polemic and school and liturgical texts, and can move between Basel, Geneva, Antwerp, Venice, or Wittenberg when a market closes. Bears risk the privilege does not cover: a change of regime or doctrine can turn inventory into evidence.
narrative_ontology:constraint_stakeholder(press_reformation_causation__mutual_shaping, privileged_printers, beneficiary,
    moderate, biographical, mobile, continental).

% Supplies editions, translations, and editorial authority, and uses the press and the correspondence network to build a reputation that circulates faster than manuscript letters could. Gains cheap corrected texts and a market for scholarly work; can move between courts and universities, but depends on patrons and on printers who decide what is worth setting.
narrative_ontology:constraint_stakeholder(press_reformation_causation__mutual_shaping, humanist_scholars, beneficiary,
    moderate, biographical, mobile, continental).

% Sets or sells the prohibited text and is caught. Has no privilege, no patron, and no money to relocate; is tried by a municipal, episcopal, or inquisitorial court and burned or hanged, with the books. Their sentence is what the enforcement apparatus publicly does, and their case records are the main surviving trace of the trade's lower end.
narrative_ontology:constraint_stakeholder(press_reformation_causation__mutual_shaping, condemned_printers, payer,
    powerless, immediate, trapped, local).

% Carries bound sheets, pamphlets, and Bibles between fairs, villages, and markets. Works on thin margins and bears the first line of enforcement: searches, confiscation, fines, and arrest. Can change routes, but the work is tied to a market that is contraband in one jurisdiction and lawful in the next.
narrative_ontology:constraint_stakeholder(press_reformation_causation__mutual_shaping, unsanctioned_colporteurs, payer,
    powerless, immediate, constrained, regional).

% Anabaptists, spiritualists, and other radicals print and share texts that neither Rome nor the magisterial reformers accept. They are pursued by the curia in Catholic territories and by Lutheran and Reformed authorities in reforming ones; their presses are seized, their leaders executed, their books destroyed. Their alternatives are conformity, migration, or secrecy, and their own writings survive mostly where enemies preserved them as evidence.
narrative_ontology:constraint_stakeholder(press_reformation_causation__mutual_shaping, radical_dissenting_communities, payer,
    powerless, generational, constrained, regional).

% Sells and carries books at markets and fairs, often as wives, widows, or daughters in a family trade. Barred from guild membership, privileges, and most formal credit, yet central to distribution; when a consignment is seized, they are the ones charged and they have no patron to appeal to.
narrative_ontology:constraint_stakeholder(press_reformation_causation__mutual_shaping, women_of_the_book_trade, excluded,
    powerless, immediate, constrained, regional).

% Administers prohibition: licenses, examiners, the Index, inquisitorial courts, and cooperation with secular censors. Its authority is universal in claim but dependent on princes and magistrates to execute; it loses control in territories that adopt the Reformation and tightens control where they do not. It bears the cost of a growing apparatus and collects fees and jurisdictional authority from it.
narrative_ontology:constraint_stakeholder(press_reformation_causation__mutual_shaping, roman_curia_and_imperial_censors, agenda_setter,
    institutional, generational, constrained, continental).

% Reads press inventories, privilege records, print runs, trial records, and surviving texts to argue about what the press did and did not cause. Has no stake in the arrangement itself, only in the evidentiary standing of competing causal claims; professional standing depends on adjudicating between the readings rather than on any one of them being true.
narrative_ontology:constraint_stakeholder(press_reformation_causation__mutual_shaping, media_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(press_reformation_causation__mutual_shaping, territorial_princes).
narrative_ontology:fixing_cost_class(press_reformation_causation__mutual_shaping, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Reproduce and distribute identical texts across distance at falling cost, so that a claim, a translation, or a polemic can be shared as the same object by people who never meet; the fairs, type standards, and correspondence networks that made this possible also coordinated prices, credit, and scholarly reference.
% TRANSFER_FUNCTION: Moves capital and labor from printers and investors into type, paper, and press time; moves cash from buyers to booksellers; moves legitimacy and revenue from the church to the territorial authorities that licensed presses and secularized church property; moves tithe, rent, and war levies from commoners to church and state; and moves risk downward onto the printers, peddlers, and radicals who had no protection.
% ABSENT_VOICES: Illiterate commoners, the women who did most of the peddling, and the radicals whom both Catholic and Protestant authorities burned would have objected to the confessional settlement the press served. They are absent because their own texts were destroyed, their presses were seized by magisterial reformers as readily as by the curia, and what survives of them is mostly the record of their interrogation.
% DISAPPEARANCE_RATIONALE: If the print-Reformation entanglement vanished overnight, the confessional map of Europe, the commercial book trade, the vernacular standard languages, and the territorial state's administrative capacity would all reorganize. What would not simply revert is the outcome the determinist reading predicts: this reading holds that the settlement depended on protection, markets, and contingency as much as on the press.
% FOUNDING_PROBLEM: Late-medieval textual authority was expensive to reproduce and easy for a centralized institution to police, dissent could not travel beyond local networks, and printers' capital needed markets at a scale manuscript culture could not supply.
% FOUNDING_PROBLEM_CORROBORATION: Book historians outside the benefiting parties attest that the problem was real but dispute whether print solved it or political protection did; trial records of condemned printers attest the policing problem from the underside; Catholic polemicists attest that it was solved at the price of schism. No printer or prince has an interest in attesting that the founding problem is dead, so their accounts of a still-live problem are the least corroborative testimony available.
narrative_ontology:disappearance_verdict(press_reformation_causation__mutual_shaping, world_rearranges).
narrative_ontology:founding_problem_status(press_reformation_causation__mutual_shaping, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(press_reformation_causation__mutual_shaping, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(press_reformation_causation__mutual_shaping, 'none', 1).
narrative_ontology:epsilon_provenance(press_reformation_causation__mutual_shaping, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(press_reformation_causation__mutual_shaping_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(press_reformation_causation__mutual_shaping, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(press_reformation_causation__mutual_shaping_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.58: the arrangement moved real property, labor, and lives (church lands, tithe, press capital, and the bodies of printers and peddlers), but it also delivered goods participants wanted (identical texts, standard vernaculars, reference networks, credit), so it is neither a near-zero coordination cost nor a pure transfer. Suppression is 0.70 because persistence required active policing, not merely preference: privileges, licensing, heresy law, the Index, and consistory courts, enforced by magisterial reformers against radicals as readily as by the curia against reformers. Theater is 0.34: public burnings, Index listings, and proclamations were a large ceremonial layer over uneven enforcement, and the press's core function stayed real, so performance is substantial but not dominant. Accessibility collapse is 0.45: manuscript copying, oral transmission, and illicit imports remained live alternatives, and printers could move jurisdictions. Resistance is 0.55: printers, peddlers, and radicals evaded, smuggled, and were sometimes shielded by magistrates. The measurement series use one shared grid (1450, 1517, 1530, 1559, 1600, 1650) so every metric is authored at every examined point; the 1559 peak marks the Index and the consolidation of confessional censorship, and the later decline marks market integration and the unevenness of enforcement.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently from the same structural data. From the princely seat this is state-building and providential reform, a licensed press serving an ordered territory. From the privileged printer's seat it is a risky but workable market in which privilege is the main asset. From the condemned printer's seat the same machinery is a court that kills, and the text licensed in one city is evidence in another. From the radical community's seat the curia and the magisterial reformers look like one constraint administered by two sets of officials. From the curia's seat it is a defensive apparatus losing jurisdiction in the north while tightening in the south. The engine computes these divergences from power, exit, and the beneficiary and victim declarations; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The declared beneficiaries (territorial princes, magisterial reformers, privileged printers, humanist scholars) collect from the arrangement and sit toward the beneficiary end of the directionality scale, with princes nearest 0 because their exit is arbitrage-grade: they can switch confessional alignment and take church property. The declared victims (condemned printers, unsanctioned colporteurs, radical dissenting communities) bear the costs and sit toward the target end, with condemned printers and peddlers nearest 1 because they are trapped or constrained with no patronage. The curia is an agenda-setter that neither collects the press's gains nor is a declared victim: it administers prohibition and loses jurisdiction, so its directionality should land near the middle rather than at either pole. Media historians sit in the analytical seat with no stake in the arrangement, and the women of the book trade are excluded from the conversation while absorbing its enforcement costs.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is a rope with incidental costs, a snare with a coordination story as cover, or a piton that persists by inertia. Rope fails because the transfer is not incidental: lives, lands, and tithes move, and enforcement is active. Snare fails because the coordination function is genuine and separable: without the press's capacity to make identical texts, the scholarly and commercial networks that carried the Reformation would not exist, and participants demonstrably wanted the goods. Piton fails on cost asymmetry: someone profits enough to maintain the arrangement (princes in property and control, privileged houses in market share), so it is not a structure that everyone would rather fix but nobody can. What remains is a tangled rope: coordination and extraction run through the same structure. The theatrical layer of censorship (Index, public burnings) is a symptom, not the test.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story is one reading of kernel press_reformation_causation (mutual_shaping). Where is the disagreement with the sibling readings located, and what structural element changes under them?',
    'Generate the sibling readings (technological_determinism, strategic_deployment) over the same kernel and compare their epsilon, beneficiary and victim sets, and computed per-seat classifications against this reading.',
    'If a sibling attributes causation unidirectionally, the contested element is the endogeneity of the press''s affordances; this reading''s tangled-rope classification depends on print being both a coordination infrastructure and an extractive one, while a determinist sibling would treat the press itself as an unchangeable natural capacity.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-axis: this is the mutual_shaping reading of kernel press_reformation_causation.').

omega_variable(
    press_necessity_counterfactual,
    'Would the Reformation have succeeded without the press, or with the press but without the territorial protection the press depended on?',
    'Compare regions with comparable press density and different protection regimes (for example the Low Countries and the Empire), and compare the manuscript-era spread of earlier mass movements (Hussites, Waldensians) with the print-era spread of the Reformation.',
    'If protection rather than print did most of the causal work, the arrangement''s coordination function is smaller than claimed and the extraction side dominates; if print was decisive even under hostile protection, the determinist sibling gains.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(press_necessity_counterfactual, empirical, 'Whether the press or political protection was the decisive enabling condition.').

omega_variable(
    coordination_extraction_separability,
    'Are the arrangement''s coordination goods (identical texts, standard vernaculars, shared reference, credit networks) separable from its extraction (privileges, censorship rents, confiscations, confessional coercion)?',
    'Examine jurisdictions where the press expanded without confessional coercion (Venice, Basel, Amsterdam) and jurisdictions where coercive uniformity held without a competitive print market (parts of Italy and Spain), and compare how the coordination goods fared.',
    'If separable, the extraction is overhead riding on a real coordination function; if inseparable, part of the measured extractiveness is the price of coordination itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Whether the coordination and extraction components of the arrangement are structurally separable.').

omega_variable(
    gain_incidence_printers_versus_princes,
    'Did the material gains of the arrangement accrue primarily to the princes who secularized church property or to the printing houses that captured the expanding market?',
    'Compare surviving inventories, press catalogues, privilege grants, and the fiscal records of church-property confiscation against printers'' estate records and bankruptcy rates.',
    'The gain_flow seat named here (territorial_princes) is where the extraction demonstrably lands; if the printers'' share turns out larger, the receipt surface should name a privileged house instead and the piton calculation changes.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(gain_incidence_printers_versus_princes, empirical, 'Which seat actually captures the arrangement''s gains.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(press_reformation_causation__mutual_shaping, 1450, 1650).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(pres_tr_t1450, press_reformation_causation__mutual_shaping, theater_ratio, 1450, 0.12).
narrative_ontology:measurement(pres_tr_t1517, press_reformation_causation__mutual_shaping, theater_ratio, 1517, 0.18).
narrative_ontology:measurement(pres_tr_t1530, press_reformation_causation__mutual_shaping, theater_ratio, 1530, 0.22).
narrative_ontology:measurement(pres_tr_t1559, press_reformation_causation__mutual_shaping, theater_ratio, 1559, 0.28).
narrative_ontology:measurement(pres_tr_t1600, press_reformation_causation__mutual_shaping, theater_ratio, 1600, 0.32).
narrative_ontology:measurement(pres_tr_t1650, press_reformation_causation__mutual_shaping, theater_ratio, 1650, 0.34).

% Extraction over time
narrative_ontology:measurement(pres_be_t1450, press_reformation_causation__mutual_shaping, base_extractiveness, 1450, 0.36).
narrative_ontology:measurement(pres_be_t1517, press_reformation_causation__mutual_shaping, base_extractiveness, 1517, 0.44).
narrative_ontology:measurement(pres_be_t1530, press_reformation_causation__mutual_shaping, base_extractiveness, 1530, 0.54).
narrative_ontology:measurement(pres_be_t1559, press_reformation_causation__mutual_shaping, base_extractiveness, 1559, 0.63).
narrative_ontology:measurement(pres_be_t1600, press_reformation_causation__mutual_shaping, base_extractiveness, 1600, 0.6).
narrative_ontology:measurement(pres_be_t1650, press_reformation_causation__mutual_shaping, base_extractiveness, 1650, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(pres_su_t1450, press_reformation_causation__mutual_shaping, suppression_requirement, 1450, 0.15).
narrative_ontology:measurement(pres_su_t1517, press_reformation_causation__mutual_shaping, suppression_requirement, 1517, 0.3).
narrative_ontology:measurement(pres_su_t1530, press_reformation_causation__mutual_shaping, suppression_requirement, 1530, 0.52).
narrative_ontology:measurement(pres_su_t1559, press_reformation_causation__mutual_shaping, suppression_requirement, 1559, 0.82).
narrative_ontology:measurement(pres_su_t1600, press_reformation_causation__mutual_shaping, suppression_requirement, 1600, 0.75).
narrative_ontology:measurement(pres_su_t1650, press_reformation_causation__mutual_shaping, suppression_requirement, 1650, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(press_reformation_causation__mutual_shaping, information_standard).
narrative_ontology:affects_constraint(press_reformation_causation__mutual_shaping, technological_determinism).
narrative_ontology:affects_constraint(press_reformation_causation__mutual_shaping, strategic_deployment).

% DUAL FORMULATION NOTE:
% The kernel press_reformation_causation decomposes into three readings that share one referent (the sixteenth-century print-Reformation entanglement) and differ in where they locate causation. This is the mutual_shaping reading; its epsilon is assessed over the standing arrangement (the press-confessional regime), not over the historiographical thesis of mutual shaping itself.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
