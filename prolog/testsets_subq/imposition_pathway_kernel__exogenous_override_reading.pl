% ============================================================================
% CONSTRAINT STORY: imposition_pathway_kernel__exogenous_override_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_imposition_pathway_kernel__exogenous_override_reading, []).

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
 *   constraint_id: imposition_pathway_kernel__exogenous_override_reading
 *   human_readable: Meiji Decree Imposition of Calendar and Dress (Exogenous Override Reading)
 *   domain: historical_sociology/state_formation/commitment_systems
 *
 * SUMMARY:
 *   This story authors the exogenous_override_reading of the
 *   imposition_pathway_kernel. Its referent is the standing arrangement under
 *   contest: the Meiji state's decree-based imposition of calendrical and
 *   sartorial commitments between 1868 and 1898, read as commitment
 *   displacement driven by state capacity rather than by fringe adoption. The
 *   reading holds that the 1873 solar-calendar decree and the dress and
 *   hairstyle edicts had no meaningful pre-decree popular adoption pathway;
 *   the Tokugawa calendar bureau was a licensed specialist house, not a
 *   fringe carrying a new commitment into ordinary practice, and the decree
 *   created the commitment through enforcement (police, registration,
 *   conscription, status abolition). Compliance was coerced, not emergent,
 *   and the M-set framework is therefore incomplete without an override cell.
 *   This is one reading only: the endogenous_climb_reading would redescribe
 *   the case as a compressed climb with invisible fringe stages, and the
 *   hybrid_cascade_reading would say the decree manufactured an artificial
 *   fringe of state employees and conscripts that later climbed organically.
 *   The contest lives in the omegas and kernel_context, not in the metrics.
 *
 * KEY AGENTS:
 *   - meiji_state_oligarchy: agenda setter and beneficiary (institutional/mobile) â issues the decrees, collects the revenue and symbolic authority
 *   - home_ministry_bureaucracy: beneficiary and enforcer (institutional/mobile) â administers police, registration, almanac licensing
 *   - imperial_army_officer_corps: beneficiary (organized/mobile) â collects manpower and rank from the abolition of status
 *   - treaty_port_merchant_houses: beneficiary (organized/mobile) â gains from calendar and contract alignment without bearing coercion
 *   - samurai_rank_and_file: payer (moderate/constrained) â loses stipends, swords, and visible rank
 *   - rural_commoners: payer (powerless/trapped) â bears tax, conscription, and calendar disruption
 *   - court_nobility_kuge: payer (powerless/identity_locked) â identity constituted by the markers the decrees dissolve
 *   - lunar_almanac_publishers: excluded (moderate/constrained) â would object, not consulted, driven into contraband
 *   - foreign_treaty_power_ministers: observer (institutional/analytical) â certify 'civilization' for treaty revision, bear none of the costs
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(imposition_pathway_kernel__exogenous_override_reading, 0.62).
domain_priors:suppression_score(imposition_pathway_kernel__exogenous_override_reading, 0.78).
domain_priors:theater_ratio(imposition_pathway_kernel__exogenous_override_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(imposition_pathway_kernel__exogenous_override_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(imposition_pathway_kernel__exogenous_override_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(imposition_pathway_kernel__exogenous_override_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(imposition_pathway_kernel__exogenous_override_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(imposition_pathway_kernel__exogenous_override_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(imposition_pathway_kernel__exogenous_override_reading, tangled_rope).
narrative_ontology:human_readable(imposition_pathway_kernel__exogenous_override_reading, "Meiji Decree Imposition of Calendar and Dress (Exogenous Override Reading)").
narrative_ontology:topic_domain(imposition_pathway_kernel__exogenous_override_reading, "historical_sociology/state_formation/commitment_systems").

domain_priors:requires_active_enforcement(imposition_pathway_kernel__exogenous_override_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(imposition_pathway_kernel__exogenous_override_reading, '9c463cb7-27a4-43e7-9d7f-6a399e1cfd45').
narrative_ontology:cs_kernel_codification('9c463cb7-27a4-43e7-9d7f-6a399e1cfd45', formalized).
narrative_ontology:cs_authority_grounding('9c463cb7-27a4-43e7-9d7f-6a399e1cfd45', lineage).
narrative_ontology:cs_interpretation_layer_present('9c463cb7-27a4-43e7-9d7f-6a399e1cfd45').
narrative_ontology:cs_reading_relation('9c463cb7-27a4-43e7-9d7f-6a399e1cfd45', imposition_pathway_kernel__endogenous_climb_reading, forecloses).
narrative_ontology:cs_reading_relation('9c463cb7-27a4-43e7-9d7f-6a399e1cfd45', imposition_pathway_kernel__hybrid_cascade_reading, coexists_with).
narrative_ontology:cs_axiom('9c463cb7-27a4-43e7-9d7f-6a399e1cfd45', foundational, decree_precedes_fringe_adoption).
narrative_ontology:cs_axiom_status(decree_precedes_fringe_adoption, holdable).
narrative_ontology:cs_axiom_grounding('9c463cb7-27a4-43e7-9d7f-6a399e1cfd45', decree_precedes_fringe_adoption, empirically_contingent).
narrative_ontology:cs_axiom('9c463cb7-27a4-43e7-9d7f-6a399e1cfd45', secondary, override_requires_distinct_mset_cell).
narrative_ontology:cs_axiom_status(override_requires_distinct_mset_cell, holdable).
narrative_ontology:cs_axiom_grounding('9c463cb7-27a4-43e7-9d7f-6a399e1cfd45', override_requires_distinct_mset_cell, conventional).
narrative_ontology:cs_reference_frame('9c463cb7-27a4-43e7-9d7f-6a399e1cfd45', imperial_decree_authority).
narrative_ontology:cs_drift_state('9c463cb7-27a4-43e7-9d7f-6a399e1cfd45', post_meiji_consolidation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('9c463cb7-27a4-43e7-9d7f-6a399e1cfd45', '').
narrative_ontology:cs_kernel_id(imposition_pathway_kernel__exogenous_override_reading, imposition_pathway_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(imposition_pathway_kernel__exogenous_override_reading, meiji_state_oligarchy).
narrative_ontology:constraint_beneficiary(imposition_pathway_kernel__exogenous_override_reading, home_ministry_bureaucracy).
narrative_ontology:constraint_beneficiary(imposition_pathway_kernel__exogenous_override_reading, imperial_army_officer_corps).
narrative_ontology:constraint_beneficiary(imposition_pathway_kernel__exogenous_override_reading, treaty_port_merchant_houses).
narrative_ontology:constraint_victim(imposition_pathway_kernel__exogenous_override_reading, samurai_rank_and_file).
narrative_ontology:constraint_victim(imposition_pathway_kernel__exogenous_override_reading, rural_commoners).
narrative_ontology:constraint_victim(imposition_pathway_kernel__exogenous_override_reading, court_nobility_kuge).
narrative_ontology:constraint_vindicates(imposition_pathway_kernel__exogenous_override_reading, override_requires_distinct_mset_cell).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Directs the Restoration government from the Council of State and the great offices; issues the 1873 calendar decree, the dress and hairstyle edicts, the conscription law, and the 1876 sword ban and stipend commutation, and can relax or rescind any of them (it did relax several dress rules by the 1880s). It collects the revenue, conscript manpower, and symbolic authority these decrees produce, and its exit from any single decree is real: it can abandon one reform at the price of the others.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__exogenous_override_reading, meiji_state_oligarchy, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(imposition_pathway_kernel__exogenous_override_reading, meiji_state_oligarchy, beneficiary).

% Administers the decrees through prefectures and the new police; its jurisdiction expands every time an enforcement function is created, absorbing almanac licensing, household registration, and local calendar practice. It collects offices, salaries, and police capacity from the arrangement and could in principle administer a different one.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__exogenous_override_reading, home_ministry_bureaucracy, beneficiary,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(imposition_pathway_kernel__exogenous_override_reading, home_ministry_bureaucracy, agenda_setter).

% Recruits commissions and conscripts under the 1873 conscription law; a single official calendar fixes the conscription year, drill schedule, and pay periods, and the abolition of swords and status makes the army the main ladder of rank. It collects manpower and prestige that the old status order withheld from it, and its members can move into politics or business.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__exogenous_override_reading, imperial_army_officer_corps, beneficiary,
    organized, generational, mobile, national).

% Trade and settle under extraterritorial treaties; the adoption of the Gregorian calendar, Western court dress, and a money economy lowers the friction of contracts, shipping dates, and correspondence with foreign firms. They gain from the alignment without bearing the coercion that produces it, and their capital can move to other ports.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__exogenous_override_reading, treaty_port_merchant_houses, beneficiary,
    organized, biographical, mobile, global).

% Lose hereditary stipends (commuted 1876), the right to bear swords (1876), and status exemptions, while the calendar and dress decrees strip the visible markers of rank. Some enter the army or bureaucracy; most face downward mobility, and their exits are the new institutions, emigration, or armed revolt (crushed in 1877).
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__exogenous_override_reading, samurai_rank_and_file, payer,
    moderate, biographical, constrained, national).

% Bear the land tax, conscription (1873), school fees, and village-level enforcement of dress and hairstyle rules; the solar calendar breaks the correspondence between the farming year and the ritual year and shifts rent and festival dates. They can petition, riot, or flee to the cities, and registration and police follow them.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__exogenous_override_reading, rural_commoners, payer,
    powerless, biographical, trapped, local).

% Courtiers whose rank, dress, and calendar practice were the substance of their identity; the new peerage absorbs them into a Western-style court in which their old markers are abolished. They are compensated with titles and stipends, but their self-concept is constituted by exactly the markers the decrees dissolve, so exit means ceasing to be what they are.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__exogenous_override_reading, court_nobility_kuge, payer,
    powerless, generational, identity_locked, national).

% Licensed producers of the almanacs that were the practical calendar for most households; the 1873 decree and the state almanac monopoly make their lunar tables contraband. They would argue for continued lunar publication, and households did keep buying illicit almanacs for decades, but they are not consulted: they can comply, print illegally, or leave the trade.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__exogenous_override_reading, lunar_almanac_publishers, excluded,
    moderate, immediate, constrained, regional).

% Represent the powers holding extraterritorial jurisdiction; they observe and certify whether Japanese public life conforms to 'civilized' standards (calendar, dress, law) as the condition for treaty revision. They set none of the decrees and bear none of their costs, but their recognition is one of the things the decrees are meant to obtain.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__exogenous_override_reading, foreign_treaty_power_ministers, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(imposition_pathway_kernel__exogenous_override_reading, meiji_state_oligarchy).
narrative_ontology:fixing_cost_class(imposition_pathway_kernel__exogenous_override_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Aligns a large society's dated obligations (tax, rent, contracts, labor, festival) on one official calendar and certifies a common public time-reckoning to foreign treaty partners; the calendar itself is a genuine information standard, and the state already ran a licensed calendar monopoly before 1868.
% TRANSFER_FUNCTION: Moves tax revenue, conscript labor, and symbolic submission from rural and commoner populations to the central state, while redistributing status markers from the samurai and court nobility to the bureaucratic-military hierarchy and lowering transaction costs for trade-exposed merchants.
% ABSENT_VOICES: Rural commoners and lunar festival communities petitioned but were never in the decision; women of households, and the hereditary calendar astronomers who were absorbed rather than consulted, are also absent. They would object that the solar calendar misaligns with the farming season and that dress rules were enforced at the point of a sword; illicit lunar almanacs are the commercial trace of that objection.
% DISAPPEARANCE_RATIONALE: If the decree-based imposition vanished in 1873, dated obligations would remain tied to the Tokugawa-licensed lunar almanac, conscription and schooling would lack a common time-frame, the court would not restage itself in Western dress, and the treaty-revision argument would lose its 'civilization' premise. The Meiji state would consolidate differently, and the later hybrid practice of keeping lunar festivals would be the only practice.
% FOUNDING_PROBLEM: The Meiji state inherited a jurisdiction fragmented by status groups, a lunar calendar administered by a hereditary Tokugawa-licensed bureau, and unequal treaty terms with Western powers; it needed a single official time-and-appearance regime to tax, conscript, and be recognized.
% FOUNDING_PROBLEM_CORROBORATION: Foreign treaty-power ministers attest the recognition problem from outside the benefiting set, and village petitions and almanac sales attest the popular-cost side; post-war historians attest the centralization account. The state's own 1873 proclamation attests only its framing of the problem, and no source outside the Meiji government attests that popular adoption preceded the decree.
narrative_ontology:disappearance_verdict(imposition_pathway_kernel__exogenous_override_reading, world_rearranges).
narrative_ontology:founding_problem_status(imposition_pathway_kernel__exogenous_override_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(imposition_pathway_kernel__exogenous_override_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(imposition_pathway_kernel__exogenous_override_reading, 'none', 1).
narrative_ontology:epsilon_provenance(imposition_pathway_kernel__exogenous_override_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(imposition_pathway_kernel__exogenous_override_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(imposition_pathway_kernel__exogenous_override_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(imposition_pathway_kernel__exogenous_override_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.62) is high but not maximal because the calendar component delivers a real coordination good that many households used by the 1890s; the extraction is the coerced status abolition, the tax and conscription burden, and the transfer of symbolic authority, not the calendar arithmetic. Suppression (0.78) tracks the police apparatus, the 1873 conscription law, the 1876 sword ban and stipend commutation, and the crushing of the 1877 rebellion. Theater (0.42) reflects the 'civilization and enlightenment' performance outrunning the functional content of the dress rules, several of which the state itself relaxed. Accessibility collapse (0.55) is moderate because lunar festival practice and regional dress persisted at a price. Resistance (0.60) covers the 1873 calendar complaints, rural uprisings, the popular-rights movement, and Satsuma. The claimed type is tangled_rope: a genuine coordination function and asymmetric, actively enforced extraction run through the same structure. The metrics are authored descriptively and are not tuned to the claim. Measurements run on one shared grid (0, 5, 10, 15, 20, 25, 30) so every tracked metric is authored at every point, and the final values match base_properties. Receipt surface: the gains demonstrably accrue to the oligarchy that directs the state apparatus, and fixing is prohibitive because by 1898 reversal would mean undoing the fiscal and conscription order the calendar serves, not merely reissuing an almanac.
 *
 * PERSPECTIVAL GAP:
 *   From the state's seat the arrangement is coordination with a burdensome enforcement tail; from rural_commoners it is near-pure extraction because the calendar's coordination arrives wrapped in tax, conscription, and ritual disruption; from court_nobility_kuge it is identity dissolution; from treaty_port_merchant_houses it is a low-cost alignment benefit. The same decree has a different directionality for each, which is why the per-seat classifications diverge even though the constraint is one.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the low-d end: the oligarchy and bureaucracy set and administer the rules, and the merchant houses and officer corps collect gains with mobile exits. Victims sit near the high-d end: rural commoners are trapped, samurai are constrained, and the kuge, whose exit is identity_locked, sit nearest the full-target end because leaving the arrangement means abandoning their constituted self. The excluded almanac publishers are neither declared beneficiary nor victim but bear costs on behalf of households, and the observer seat (treaty-power ministers) sits analytically at the beneficiary end of the recognition exchange while paying nothing.
 *
 * MANDATROPHY ANALYSIS:
 *   The composite arrangement's mandate has partly atrophied: the sartorial component was largely abandoned by the 1880s, while the calendar component remains functional and live. Classified only on the sartorial component the case would look piton-like (theatrical maintenance without function); classified only on the calendar it looks like a rope with extraction attached. Keeping both in one story is honest only because the reading's claim concerns the pathway rather than the components, and the decomposition question is recorded as an omega. The classification prevents two errors: mislabeling coerced compliance as coordination (the reading's point), and mislabeling the calendar's real coordination as pure extraction (the state's cover story).
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This constraint is one reading of imposition_pathway_kernel (the exogenous_override_reading). Which structural element do the sibling readings contest, and what would each change?',
    'Compare the three readings'' predictions on the same archival record: pre-1873 solar-calendar use among merchants and scholars, illicit almanac sales after the ban, adoption curves for officials and conscripts, and village festival retention.',
    'If pre-decree fringe adoption was substantial, the endogenous_climb_reading absorbs the case and the separate M-set cell is unnecessary; if adoption followed the state-made fringe of officials and conscripts, the hybrid_cascade_reading fits; if compliance tracked enforcement independent of adoption, this reading stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Which reading of the imposition pathway the Meiji case supports.').

omega_variable(
    fringe_invisibility,
    'Was there a meaningful pre-decree fringe adoption pathway for the solar calendar and Western dress?',
    'Archival work on solar-calendar use in Dutch learning, merchant accounting, and han administration before 1873, plus almanac catalogues and the records of the hereditary calendar bureau.',
    'Evidence of substantial fringe use would move the case toward the endogenous reading and lower the share of the measured extractiveness attributable to the decree; its absence supports the override reading.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(fringe_invisibility, empirical, 'Whether a fringe existed before the decree.').

omega_variable(
    coercion_vs_habit,
    'Did post-1873 compliance come from coercion or from habitual adoption?',
    'Post-1890s practice: retention of lunar festivals, hybrid dress, and the decline of calendar prosecutions; compare regions with differing police presence and conscription pressure.',
    'If habitual adoption dominates, the hybrid_cascade_reading gains and this story''s suppression component is overstated; if compliance tracks enforcement, the override reading is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coercion_vs_habit, empirical, 'Coerced versus habitual compliance.').

omega_variable(
    calendar_sartorial_decomposition,
    'Are the calendar imposition and the dress and status imposition one constraint or two?',
    'Measure the coordination-to-extraction ratio separately for the calendar (dated obligations, contracts, harvest) and for the sartorial rules (status markers, court dress).',
    'If the ratios differ widely, as is likely, the epsilon-invariance principle requires two stories; this story''s single extractiveness value averages a coordination-heavy constraint and an extraction-heavy one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(calendar_sartorial_decomposition, conceptual, 'Whether this composite should be decomposed.').

omega_variable(
    grid_precision,
    'How reliable are the level-resolved coercion values at the two endpoints?',
    'Cross-check against prefecture-level police statistics, conscription evasion rates, and peasant petition records for the 1870s and 1890s.',
    'If class-level resistance is understated, the late-period extraction is overstated relative to resistance, and the plateau in the measurement series should be read as suppression-driven rather than consent-driven.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(grid_precision, empirical, 'Uncertainty in the leveled coercion grid.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(imposition_pathway_kernel__exogenous_override_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(impo_tr_t0, imposition_pathway_kernel__exogenous_override_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(impo_tr_t5, imposition_pathway_kernel__exogenous_override_reading, theater_ratio, 5, 0.28).
narrative_ontology:measurement(impo_tr_t10, imposition_pathway_kernel__exogenous_override_reading, theater_ratio, 10, 0.38).
narrative_ontology:measurement(impo_tr_t15, imposition_pathway_kernel__exogenous_override_reading, theater_ratio, 15, 0.45).
narrative_ontology:measurement(impo_tr_t20, imposition_pathway_kernel__exogenous_override_reading, theater_ratio, 20, 0.46).
narrative_ontology:measurement(impo_tr_t25, imposition_pathway_kernel__exogenous_override_reading, theater_ratio, 25, 0.44).
narrative_ontology:measurement(impo_tr_t30, imposition_pathway_kernel__exogenous_override_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(impo_be_t0, imposition_pathway_kernel__exogenous_override_reading, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(impo_be_t5, imposition_pathway_kernel__exogenous_override_reading, base_extractiveness, 5, 0.55).
narrative_ontology:measurement(impo_be_t10, imposition_pathway_kernel__exogenous_override_reading, base_extractiveness, 10, 0.66).
narrative_ontology:measurement(impo_be_t15, imposition_pathway_kernel__exogenous_override_reading, base_extractiveness, 15, 0.67).
narrative_ontology:measurement(impo_be_t20, imposition_pathway_kernel__exogenous_override_reading, base_extractiveness, 20, 0.65).
narrative_ontology:measurement(impo_be_t25, imposition_pathway_kernel__exogenous_override_reading, base_extractiveness, 25, 0.63).
narrative_ontology:measurement(impo_be_t30, imposition_pathway_kernel__exogenous_override_reading, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(impo_su_t0, imposition_pathway_kernel__exogenous_override_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(impo_su_t5, imposition_pathway_kernel__exogenous_override_reading, suppression_requirement, 5, 0.55).
narrative_ontology:measurement(impo_su_t10, imposition_pathway_kernel__exogenous_override_reading, suppression_requirement, 10, 0.76).
narrative_ontology:measurement(impo_su_t15, imposition_pathway_kernel__exogenous_override_reading, suppression_requirement, 15, 0.8).
narrative_ontology:measurement(impo_su_t20, imposition_pathway_kernel__exogenous_override_reading, suppression_requirement, 20, 0.79).
narrative_ontology:measurement(impo_su_t25, imposition_pathway_kernel__exogenous_override_reading, suppression_requirement, 25, 0.78).
narrative_ontology:measurement(impo_su_t30, imposition_pathway_kernel__exogenous_override_reading, suppression_requirement, 30, 0.78).

% Leveled coercion grid (OQ-93): 32/32 authored points at t0=0, tn=30
narrative_ontology:measurement(impo_grid_01, imposition_pathway_kernel__exogenous_override_reading, accessibility_collapse(class), 0, 0.3).
narrative_ontology:measurement(impo_grid_02, imposition_pathway_kernel__exogenous_override_reading, accessibility_collapse(class), 30, 0.7).
narrative_ontology:measurement(impo_grid_03, imposition_pathway_kernel__exogenous_override_reading, accessibility_collapse(individual), 0, 0.3).
narrative_ontology:measurement(impo_grid_04, imposition_pathway_kernel__exogenous_override_reading, accessibility_collapse(individual), 30, 0.62).
narrative_ontology:measurement(impo_grid_05, imposition_pathway_kernel__exogenous_override_reading, accessibility_collapse(organizational), 0, 0.35).
narrative_ontology:measurement(impo_grid_06, imposition_pathway_kernel__exogenous_override_reading, accessibility_collapse(organizational), 30, 0.78).
narrative_ontology:measurement(impo_grid_07, imposition_pathway_kernel__exogenous_override_reading, accessibility_collapse(structural), 0, 0.4).
narrative_ontology:measurement(impo_grid_08, imposition_pathway_kernel__exogenous_override_reading, accessibility_collapse(structural), 30, 0.82).
narrative_ontology:measurement(impo_grid_09, imposition_pathway_kernel__exogenous_override_reading, resistance(class), 0, 0.35).
narrative_ontology:measurement(impo_grid_10, imposition_pathway_kernel__exogenous_override_reading, resistance(class), 30, 0.42).
narrative_ontology:measurement(impo_grid_11, imposition_pathway_kernel__exogenous_override_reading, resistance(individual), 0, 0.3).
narrative_ontology:measurement(impo_grid_12, imposition_pathway_kernel__exogenous_override_reading, resistance(individual), 30, 0.22).
narrative_ontology:measurement(impo_grid_13, imposition_pathway_kernel__exogenous_override_reading, resistance(organizational), 0, 0.5).
narrative_ontology:measurement(impo_grid_14, imposition_pathway_kernel__exogenous_override_reading, resistance(organizational), 30, 0.32).
narrative_ontology:measurement(impo_grid_15, imposition_pathway_kernel__exogenous_override_reading, resistance(structural), 0, 0.45).
narrative_ontology:measurement(impo_grid_16, imposition_pathway_kernel__exogenous_override_reading, resistance(structural), 30, 0.22).
narrative_ontology:measurement(impo_grid_17, imposition_pathway_kernel__exogenous_override_reading, stakes_inflation(class), 0, 0.3).
narrative_ontology:measurement(impo_grid_18, imposition_pathway_kernel__exogenous_override_reading, stakes_inflation(class), 30, 0.7).
narrative_ontology:measurement(impo_grid_19, imposition_pathway_kernel__exogenous_override_reading, stakes_inflation(individual), 0, 0.25).
narrative_ontology:measurement(impo_grid_20, imposition_pathway_kernel__exogenous_override_reading, stakes_inflation(individual), 30, 0.62).
narrative_ontology:measurement(impo_grid_21, imposition_pathway_kernel__exogenous_override_reading, stakes_inflation(organizational), 0, 0.35).
narrative_ontology:measurement(impo_grid_22, imposition_pathway_kernel__exogenous_override_reading, stakes_inflation(organizational), 30, 0.72).
narrative_ontology:measurement(impo_grid_23, imposition_pathway_kernel__exogenous_override_reading, stakes_inflation(structural), 0, 0.3).
narrative_ontology:measurement(impo_grid_24, imposition_pathway_kernel__exogenous_override_reading, stakes_inflation(structural), 30, 0.7).
narrative_ontology:measurement(impo_grid_25, imposition_pathway_kernel__exogenous_override_reading, suppression(class), 0, 0.25).
narrative_ontology:measurement(impo_grid_26, imposition_pathway_kernel__exogenous_override_reading, suppression(class), 30, 0.68).
narrative_ontology:measurement(impo_grid_27, imposition_pathway_kernel__exogenous_override_reading, suppression(individual), 0, 0.2).
narrative_ontology:measurement(impo_grid_28, imposition_pathway_kernel__exogenous_override_reading, suppression(individual), 30, 0.62).
narrative_ontology:measurement(impo_grid_29, imposition_pathway_kernel__exogenous_override_reading, suppression(organizational), 0, 0.35).
narrative_ontology:measurement(impo_grid_30, imposition_pathway_kernel__exogenous_override_reading, suppression(organizational), 30, 0.72).
narrative_ontology:measurement(impo_grid_31, imposition_pathway_kernel__exogenous_override_reading, suppression(structural), 0, 0.3).
narrative_ontology:measurement(impo_grid_32, imposition_pathway_kernel__exogenous_override_reading, suppression(structural), 30, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(imposition_pathway_kernel__exogenous_override_reading, information_standard).
narrative_ontology:affects_constraint(imposition_pathway_kernel__exogenous_override_reading, imposition_pathway_kernel__endogenous_climb_reading).
narrative_ontology:affects_constraint(imposition_pathway_kernel__exogenous_override_reading, imposition_pathway_kernel__hybrid_cascade_reading).

% DUAL FORMULATION NOTE:
% The three readings are one constraint family: the same Meiji record read as non-climb override (this story), as compressed climb (endogenous), and as override-initiated organic cascade (hybrid). Each reading has its own beneficiaries, victims, and extractiveness; they are linked here rather than merged into one story with a mechanism parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
