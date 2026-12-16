% ============================================================================
% CONSTRAINT STORY: imposition_pathway_kernel__endogenous_climb_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_imposition_pathway_kernel__endogenous_climb_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: imposition_pathway_kernel__endogenous_climb_reading
 *   human_readable: Meiji Calendar and Dress Displacement Read as Ratified Climb
 *   domain: historical sociology / state formation / commitment systems
 *
 * SUMMARY:
 *   The constraint is the Meiji displacement of inherited commitments about
 *   time and dress, read as a pathway case. In 1872 the state replaced the
 *   lunar calendar with the Gregorian reckoning, and the remaining days of
 *   the lunar year were elided; the fiscal year was put on solar dates, and
 *   police ordinances governed hair, swords and dress. Standard accounts
 *   treat this as a top-down imposition by a modernizing state. This reading
 *   treats the decree as ratification: treaty-port commerce was already dated
 *   on the Western reckoning, military and medical modernizers had adopted
 *   Western practice, and ordinary market activity had shifted parts of daily
 *   reckoning before the state acted. The state's records center the decree
 *   and not the earlier adoption, which makes a climb look like an
 *   initiation. The constraint is claimed as a combined structure of genuine
 *   coordination and asymmetric extraction: calendar alignment solved a real
 *   dating problem, and the costs of the transition fell on farm households
 *   and temple establishments while the state collected the attribution of
 *   initiation.
 *
 * KEY AGENTS:
 *   - meiji_state_modernizers: agenda setter and beneficiary (institutional/mobile) - issues the decrees, administers the calendar, collects the attribution of initiation
 *   - treaty_port_merchants: beneficiary and payer (organized/constrained) - adopted Western dating and dress for commercial function before the decrees
 *   - treaty_power_diplomats: beneficiary (institutional/arbitrage) - collects Japanese conformity while retaining extraterritorial privileges
 *   - rural_taxpayer_households: payer (powerless/trapped) - loses the elided days and the festival year, cannot contest the reckoning
 *   - buddhist_temple_establishments: payer (organized/constrained) - loses ritual-calendar functions and patronage, petitions overruled
 *   - unrecorded_fringe_adopters: excluded (powerless/trapped) - the pre-decree adopters with no archive of their own
 *   - comparative_historians: analytical observer (analytical/analytical) - adjudicates the pathway account from surviving records
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(imposition_pathway_kernel__endogenous_climb_reading, 0.58).
domain_priors:suppression_score(imposition_pathway_kernel__endogenous_climb_reading, 0.6).
domain_priors:theater_ratio(imposition_pathway_kernel__endogenous_climb_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(imposition_pathway_kernel__endogenous_climb_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(imposition_pathway_kernel__endogenous_climb_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(imposition_pathway_kernel__endogenous_climb_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(imposition_pathway_kernel__endogenous_climb_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(imposition_pathway_kernel__endogenous_climb_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(imposition_pathway_kernel__endogenous_climb_reading, tangled_rope).
narrative_ontology:human_readable(imposition_pathway_kernel__endogenous_climb_reading, "Meiji Calendar and Dress Displacement Read as Ratified Climb").
narrative_ontology:topic_domain(imposition_pathway_kernel__endogenous_climb_reading, "historical sociology / state formation / commitment systems").

domain_priors:requires_active_enforcement(imposition_pathway_kernel__endogenous_climb_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(imposition_pathway_kernel__endogenous_climb_reading, '93efe51e-a2a8-4266-bc29-d8213dfa9692').
narrative_ontology:cs_kernel_codification('93efe51e-a2a8-4266-bc29-d8213dfa9692', distributed).
narrative_ontology:cs_authority_grounding('93efe51e-a2a8-4266-bc29-d8213dfa9692', practice).
narrative_ontology:cs_interpretation_layer_present('93efe51e-a2a8-4266-bc29-d8213dfa9692').
narrative_ontology:cs_reading_relation('93efe51e-a2a8-4266-bc29-d8213dfa9692', imposition_pathway_kernel__exogenous_override_reading, forecloses).
narrative_ontology:cs_reading_relation('93efe51e-a2a8-4266-bc29-d8213dfa9692', imposition_pathway_kernel__hybrid_cascade_reading, influences).
narrative_ontology:cs_axiom('93efe51e-a2a8-4266-bc29-d8213dfa9692', foundational, fringe_adoption_precedes_formal_decree).
narrative_ontology:cs_axiom_status(fringe_adoption_precedes_formal_decree, holdable).
narrative_ontology:cs_axiom_grounding('93efe51e-a2a8-4266-bc29-d8213dfa9692', fringe_adoption_precedes_formal_decree, empirically_contingent).
narrative_ontology:cs_axiom('93efe51e-a2a8-4266-bc29-d8213dfa9692', foundational, decree_ratifies_rather_than_initiates).
narrative_ontology:cs_axiom_status(decree_ratifies_rather_than_initiates, holdable).
narrative_ontology:cs_axiom_grounding('93efe51e-a2a8-4266-bc29-d8213dfa9692', decree_ratifies_rather_than_initiates, empirically_contingent).
narrative_ontology:cs_axiom('93efe51e-a2a8-4266-bc29-d8213dfa9692', secondary, record_silence_is_not_absence_of_fringe).
narrative_ontology:cs_axiom_status(record_silence_is_not_absence_of_fringe, holdable).
narrative_ontology:cs_axiom_grounding('93efe51e-a2a8-4266-bc29-d8213dfa9692', record_silence_is_not_absence_of_fringe, conventional).
narrative_ontology:cs_reference_frame('93efe51e-a2a8-4266-bc29-d8213dfa9692', fringe_led_climb_baseline).
narrative_ontology:cs_drift_state('93efe51e-a2a8-4266-bc29-d8213dfa9692', post_restoration_state_building, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('93efe51e-a2a8-4266-bc29-d8213dfa9692', '').
narrative_ontology:cs_kernel_id(imposition_pathway_kernel__endogenous_climb_reading, imposition_pathway_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(imposition_pathway_kernel__endogenous_climb_reading, meiji_state_modernizers).
narrative_ontology:constraint_beneficiary(imposition_pathway_kernel__endogenous_climb_reading, treaty_port_merchants).
narrative_ontology:constraint_beneficiary(imposition_pathway_kernel__endogenous_climb_reading, treaty_power_diplomats).
narrative_ontology:constraint_victim(imposition_pathway_kernel__endogenous_climb_reading, rural_taxpayer_households).
narrative_ontology:constraint_victim(imposition_pathway_kernel__endogenous_climb_reading, buddhist_temple_establishments).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(imposition_pathway_kernel__endogenous_climb_reading, treaty_port_merchants).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issued the 1872 decree replacing the lunar calendar with the Gregorian reckoning, put the fiscal year on solar dates, and set out dress, hair and sword ordinances enforced by police. They present the change as the state's own initiative in the name of civilization and enlightenment. Their decrees codified and extended reckonings already in use in treaty-port commerce and among military and medical modernizers, and the state collected both the administrative control of dated obligations and the attribution of having initiated the reform.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__endogenous_climb_reading, meiji_state_modernizers, agenda_setter,
    institutional, generational, mobile, national).

% Traded in the treaty ports, where contracts, bills of exchange and shipping dates were already kept on the Western reckoning, and adopted Western dress and solar dating for commercial function before any decree required it. They gained fluency with the incoming order and lost standing within the inherited one. Their adoption was visible to the state because it was written down; the adoption of villagers was not.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__endogenous_climb_reading, treaty_port_merchants, beneficiary,
    organized, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(imposition_pathway_kernel__endogenous_climb_reading, treaty_port_merchants, payer).

% Represented the powers holding treaty privileges and extraterritorial jurisdiction. They pressed for Japanese conformity to Western legal and dating practice as a condition of treaty revision, collected the benefit of that conformity, and could withdraw to their own legal order at will while the privileges remained in force.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__endogenous_climb_reading, treaty_power_diplomats, beneficiary,
    institutional, generational, arbitrage, global).

% Farm households whose rents, taxes, wages and festival obligations were dated on the lunar calendar. When the calendar switched in 1872-73 the remaining days of the lunar year simply did not occur: day-wage earners lost them, annual obligations were not proportionally reduced, and the festival year no longer matched the dates on which obligations fell. They had no standing to contest the reckoning and no way to keep the administrative calendar from governing what they owed.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__endogenous_climb_reading, rural_taxpayer_households, payer,
    powerless, biographical, trapped, local).

% Kept the ritual calendar of festivals, memorial services and parish registration for their households. The solar calendar and the new state holiday system detached those functions from the temple year, the anti-Buddhist campaigns of the early Meiji years stripped patronage and land, and the establishment's petitions were overruled. Their parishioners' festival life continued on lunar dates long after the administrative calendar had moved.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__endogenous_climb_reading, buddhist_temple_establishments, payer,
    organized, generational, constrained, regional).

% Market-going villagers, day-wage earners, artisans and women of households who had already shifted parts of their reckoning and dress before any decree, and who left no written record of doing so. They would attest that a climb was already underway; they are not in the conversation because the archive was kept by literate elites and state offices, so their adoption is either invisible or inferred.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__endogenous_climb_reading, unrecorded_fringe_adopters, excluded,
    powerless, biographical, trapped, local).

% Reconstruct the pathway from state archives, merchant ledgers, temple registers and foreign accounts, and hold the competing accounts of whether the decree initiated or ratified the change. They bear none of the calendar's costs and collect none of its rents, but the evidence available to them is shaped by who kept records.
narrative_ontology:constraint_stakeholder(imposition_pathway_kernel__endogenous_climb_reading, comparative_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(imposition_pathway_kernel__endogenous_climb_reading, meiji_state_modernizers).
narrative_ontology:fixing_cost_class(imposition_pathway_kernel__endogenous_climb_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Aligns the reckoning of days, months and years across fiscal administration, markets, contracts, festivals and households, so that dated obligations can be discharged on agreed dates and Japanese dating can be compared with the dating used by its trading partners.
% TRANSFER_FUNCTION: Moves days of labor and the timing advantage of dated obligations from farm households to the fiscal administration and to rent recipients; moves festival and memorial income and record-keeping functions from temple establishments to the state and its holiday calendar; moves the attribution of initiation from unrecorded early adopters to the state modernizers.
% ABSENT_VOICES: The unrecorded adopters and the temple parishioners would object that the climb was already underway and that its costs fell on them; they are absent because the record was kept by literate elites and offices. The old-calendar practitioners, who kept festivals on lunar dates into the twentieth century, would object that the alternatives never fully collapsed.
% DISAPPEARANCE_RATIONALE: Every dated obligation in administration, taxation, contract and commerce is keyed to the solar reckoning. If the displacement vanished overnight, rents, wages, railway schedules, fiscal accounts and foreign contracts would all have to be renegotiated on a lunar basis, the temple festival year would recover its governing role, and the state would lose the object of its claim to have initiated the reform.
% FOUNDING_PROBLEM: The inherited lunar and domain-specific reckoning mismatched market, fiscal and diplomatic dating: domains and merchants kept different calendars, the fiscal year tracked the rice harvest and the temple year, and treaty relations were conducted on a foreign reckoning that Japanese institutions did not share.
% FOUNDING_PROBLEM_CORROBORATION: The Meiji state attests the problem from inside the benefiting set, citing administrative convenience and international standing. Outside that set: foreign diplomats' communications treat calendar conformity as a condition of treaty revision; temple records and the persistence of lunar-dated festivals attest that the ritual-time problem was displaced rather than solved; and contemporary complaints from farm households attest that re-dating did not reduce the obligations it re-dated.
narrative_ontology:disappearance_verdict(imposition_pathway_kernel__endogenous_climb_reading, world_rearranges).
narrative_ontology:founding_problem_status(imposition_pathway_kernel__endogenous_climb_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(imposition_pathway_kernel__endogenous_climb_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(imposition_pathway_kernel__endogenous_climb_reading, 'none', 1).
narrative_ontology:epsilon_provenance(imposition_pathway_kernel__endogenous_climb_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(imposition_pathway_kernel__endogenous_climb_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(imposition_pathway_kernel__endogenous_climb_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(imposition_pathway_kernel__endogenous_climb_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is 0.58: the displacement transferred real value (days of labor in the elided lunar month, festival and memorial income, record-keeping functions) while delivering a dating standard that no seat now wishes to lose. Suppression is 0.60: the sumptuary and calendar ordinances were police-enforced, the anti-Buddhist campaigns were coercive, and conscription and schooling carried time discipline into households. Theater is 0.30: promulgation ceremonies and 'civilization' rhetoric were performative, but the calendar works, so most activity is functional. Accessibility collapse is 0.55: administratively the alternative collapsed completely, yet lunar-dated festival practice persisted for decades, so the alternative was defeated rather than eliminated. Resistance is 0.45: temple petitions, peasant protests and continued lunar observance were real and all were overruled. The measurement series runs on a single shared grid (1862, 1868, 1872, 1876, 1889, 1912) so every metric is authored at every examined point; extraction and suppression peak in the mid-1870s when the holiday system, conscription and the police ordinances were all in force, and both fall back as the solar calendar became simply 'the calendar'. The coordination type is declared as information_standard because the dominant function is a shared encoding of time: dress and festivals coordinate identity, but a failure of the calendar standard is what would most directly break dated obligations.
 *
 * PERSPECTIVAL GAP:
 *   From the state's seat the arrangement is a reform it designed and executed: decrees, fiscal year, holidays and schools are all documented as state acts. From the household's seat the same arrangement appears as a re-dating of obligations that did not shrink and as a festival year detached from its dates. From the temple's seat it appears as a transfer of ritual function to the state. From the merchant's seat it appears as relief from a mismatched reckoning. The engine computes these differences from the structural data; this reading does not settle them, and the same archive supports the state's account because the state kept the archive.
 *
 * DIRECTIONALITY LOGIC:
 *   Farm households and temple establishments are the targets: they paid the days, the income and the function, and they had the least exit (trapped for households, constrained for temples with parishioners and property). Treaty-port merchants sit near the beneficiary end - their adoption was functional and rewarded, though they bore cultural cost, hence the dual role. The state sits at the beneficiary end for the attribution of initiation and for fiscal control, even while it bears the cost of administering the standard. The treaty-power diplomats sit at the beneficiary end with the highest exit (arbitrage): they collected conformity while their privileges let them withdraw to their own legal order. The unrecorded adopters would sit at the target end but are absent from the record, so their directionality cannot be derived from evidence at all. Historians sit at analytical: they neither pay nor collect.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (mismatched dating across domains, markets and treaty relations) is substantially solved: the solar calendar is the calendar. Yet the arrangement persists in the holiday system, the household registration, and the state's claim that the reform was initiated from above. Reading the mandate as atrophied would mislabel a working standard as a vestige; reading the climb as pure coordination would mislabel the coercion that accompanied it. The classification keeps both: the standard coordinates, and the state collected rents of attribution and re-dating. Whether the residual state apparatus is theater or maintenance is left to the theater ratio and to the omegas, not to the claim.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    pathway_reading_dependence,
    'Does the classification of this constraint change under the sibling readings of the imposition pathway kernel?',
    'Re-code the same archive evidence under exogenous_override_reading and hybrid_cascade_reading: if the documented pre-decree adopters turn out to be state-created (conscript soldiers, salaried officials, licensed physicians) rather than independent, the climb is a compressed override.',
    'Under the exogenous reading the constraint would be a snare (imposition with named victims, and no coordination the state did not itself create); under the hybrid it would remain a tangled rope with a different initiation point and a smaller state share of the extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(pathway_reading_dependence, conceptual, 'Whether the reading, rather than the case, determines the pathway classification.').

omega_variable(
    invisible_fringe_unfalsifiability,
    'Is ''compressed climb with invisible fringe stages'' an empirical claim that can fail, or does it absorb every counterexample by construction?',
    'Pre-register what record evidence would count as absence of fringe adoption (a documented case with an effective decree, searched archives, and no independent adopters) before examining further cases.',
    'If it cannot fail, the reading''s coordination value is real but its extraction is shielded from correction, and its effective theater ratio is higher than the case-level measure suggests.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(invisible_fringe_unfalsifiability, conceptual, 'Whether the reading''s central clause is falsifiable.').

omega_variable(
    record_silence_cause,
    'Is the fringe invisible because it did not exist, or because archives were kept by elites and offices?',
    'Compare record survival across classes: merchant ledgers, temple registers and local documents survive for some regions and not others; the distribution of surviving records can be compared with the distribution of documented adoption.',
    'If invisibility is an archive artifact, the reading''s evidence is biased toward the classes that kept records, and the climb account may be true for merchants and false for farm households.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(record_silence_cause, empirical, 'Whether the invisible fringe is absent or merely unrecorded.').

omega_variable(
    coercion_voluntariness_split,
    'How much of the Meiji displacement was voluntary adoption and how much was police-enforced compliance?',
    'Measure the calendar series separately from the sumptuary series (haircut, sword ban, dress ordinances, conscription), each against its own enforcement record.',
    'If the sumptuary displacement was predominantly coercive while the calendar was largely functional, the ratification account holds for one constraint and fails for the other, and the story should be decomposed into two per the epsilon-invariance principle.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coercion_voluntariness_split, empirical, 'Whether one pathway account covers both calendar and dress.').

omega_variable(
    omitted_days_incidence,
    'Did annual obligations shrink when the remaining days of the lunar year disappeared in 1872-73?',
    'Examine local rent and tax ledgers and landlord accounts for the transition year, comparing obligations dated in the elided days with obligations in the corresponding solar period.',
    'If obligations did not shrink, the extraction is direct and measurable in days of labor; if they did, the extraction was mainly ritual and interpretive, and the base extractiveness should fall.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(omitted_days_incidence, empirical, 'Who bore the omitted days.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(imposition_pathway_kernel__endogenous_climb_reading, 1862, 1912).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(impo_tr_t1862, imposition_pathway_kernel__endogenous_climb_reading, theater_ratio, 1862, 0.15).
narrative_ontology:measurement_basis(impo_tr_t1862, projected).
narrative_ontology:measurement(impo_tr_t1868, imposition_pathway_kernel__endogenous_climb_reading, theater_ratio, 1868, 0.4).
narrative_ontology:measurement_basis(impo_tr_t1868, observed).
narrative_ontology:measurement(impo_tr_t1872, imposition_pathway_kernel__endogenous_climb_reading, theater_ratio, 1872, 0.45).
narrative_ontology:measurement_basis(impo_tr_t1872, observed).
narrative_ontology:measurement(impo_tr_t1876, imposition_pathway_kernel__endogenous_climb_reading, theater_ratio, 1876, 0.4).
narrative_ontology:measurement_basis(impo_tr_t1876, observed).
narrative_ontology:measurement(impo_tr_t1889, imposition_pathway_kernel__endogenous_climb_reading, theater_ratio, 1889, 0.35).
narrative_ontology:measurement_basis(impo_tr_t1889, observed).
narrative_ontology:measurement(impo_tr_t1912, imposition_pathway_kernel__endogenous_climb_reading, theater_ratio, 1912, 0.3).
narrative_ontology:measurement_basis(impo_tr_t1912, observed).

% Extraction over time
narrative_ontology:measurement(impo_be_t1862, imposition_pathway_kernel__endogenous_climb_reading, base_extractiveness, 1862, 0.2).
narrative_ontology:measurement_basis(impo_be_t1862, projected).
narrative_ontology:measurement(impo_be_t1868, imposition_pathway_kernel__endogenous_climb_reading, base_extractiveness, 1868, 0.42).
narrative_ontology:measurement_basis(impo_be_t1868, projected).
narrative_ontology:measurement(impo_be_t1872, imposition_pathway_kernel__endogenous_climb_reading, base_extractiveness, 1872, 0.55).
narrative_ontology:measurement_basis(impo_be_t1872, observed).
narrative_ontology:measurement(impo_be_t1876, imposition_pathway_kernel__endogenous_climb_reading, base_extractiveness, 1876, 0.65).
narrative_ontology:measurement_basis(impo_be_t1876, observed).
narrative_ontology:measurement(impo_be_t1889, imposition_pathway_kernel__endogenous_climb_reading, base_extractiveness, 1889, 0.62).
narrative_ontology:measurement_basis(impo_be_t1889, observed).
narrative_ontology:measurement(impo_be_t1912, imposition_pathway_kernel__endogenous_climb_reading, base_extractiveness, 1912, 0.58).
narrative_ontology:measurement_basis(impo_be_t1912, observed).

% Suppression requirement over time
narrative_ontology:measurement(impo_su_t1862, imposition_pathway_kernel__endogenous_climb_reading, suppression_requirement, 1862, 0.15).
narrative_ontology:measurement_basis(impo_su_t1862, projected).
narrative_ontology:measurement(impo_su_t1868, imposition_pathway_kernel__endogenous_climb_reading, suppression_requirement, 1868, 0.45).
narrative_ontology:measurement_basis(impo_su_t1868, observed).
narrative_ontology:measurement(impo_su_t1872, imposition_pathway_kernel__endogenous_climb_reading, suppression_requirement, 1872, 0.65).
narrative_ontology:measurement_basis(impo_su_t1872, observed).
narrative_ontology:measurement(impo_su_t1876, imposition_pathway_kernel__endogenous_climb_reading, suppression_requirement, 1876, 0.78).
narrative_ontology:measurement_basis(impo_su_t1876, observed).
narrative_ontology:measurement(impo_su_t1889, imposition_pathway_kernel__endogenous_climb_reading, suppression_requirement, 1889, 0.68).
narrative_ontology:measurement_basis(impo_su_t1889, observed).
narrative_ontology:measurement(impo_su_t1912, imposition_pathway_kernel__endogenous_climb_reading, suppression_requirement, 1912, 0.6).
narrative_ontology:measurement_basis(impo_su_t1912, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(imposition_pathway_kernel__endogenous_climb_reading, information_standard).
narrative_ontology:affects_constraint(imposition_pathway_kernel__endogenous_climb_reading, imposition_pathway_kernel__exogenous_override_reading).
narrative_ontology:affects_constraint(imposition_pathway_kernel__endogenous_climb_reading, imposition_pathway_kernel__hybrid_cascade_reading).

% DUAL FORMULATION NOTE:
% Constraint family for imposition_pathway_kernel: the three readings share the same case material and differ on where initiation is located. This reading (endogenous climb) asserts that fringe adoption precedes and the decree ratifies; exogenous_override asserts that top-down imposition is a distinct mechanism needing its own cell; hybrid_cascade asserts that override creates the fringe which then climbs. They are linked rather than merged because the epsilon referent (the standing arrangement under contest) is shared while the authored epsilon differs across readings.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
