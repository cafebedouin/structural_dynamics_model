% ============================================================================
% CONSTRAINT STORY: jihad_quranic_corpus__revolutionary_vanguard_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jihad_quranic_corpus__revolutionary_vanguard_reading, []).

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
 *   constraint_id: jihad_quranic_corpus__revolutionary_vanguard_reading
 *   human_readable: Revolutionary Vanguard Reading of Jihad as Individual Obligation
 *   domain: religious/political/legal
 *
 * SUMMARY:
 *   This constraint models a specific reading of the jihad corpus, not Islam
 *   as a whole. In the revolutionary vanguard reading, jihad becomes an
 *   immediate individual obligation (fard 'ayn) whenever rulers are declared
 *   apostate or occupiers are present; the reading bypasses state authority,
 *   uses takfir to redefine who is inside the community, and invokes
 *   emergency jurisprudence to suspend classical safeguards. It is a
 *   decentralized authority structure that coordinates defense and solidarity
 *   while imposing severe costs on apostate communities, ordinary conscripts,
 *   civilians, occupier civilians, foreign forces, and dissenting scholars.
 *   The reading is one of three linked readings in the jihad_quranic_corpus
 *   family.
 *
 * KEY AGENTS:
 *   - vanguard_armed_organizations: primary agenda-setter and beneficiary (organized/arbitrage) â mobilizes fighters and enforces takfir
 *   - vanguard_clerical_authorities: agenda-setter and beneficiary (organized/mobile) â issues rulings and gains standing
 *   - apostate_muslim_communities: target of takfir (powerless/trapped) â bears killing, expropriation, forced conversion
 *   - ordinary_muslim_conscripts: conscripted believers (powerless/trapped) â bears death and displacement
 *   - civilians_in_contested_territories: civilian population (powerless/constrained) â bears collective-guilt targeting
 *   - occupier_civilians: associated civilians (powerless/constrained) â reclassified as combatants
 *   - foreign_occupying_armed_forces: armed presence (powerful/mobile) â target and emergency trigger
 *   - dissenting_muslim_scholars: jurisprudential dissenters (moderate/constrained) â bears suppression and delegitimation
 *   - incumbent_state_authorities: declared apostate rulers (institutional/constrained) â excluded from the reading's legitimacy frame
 *   - humanitarian_legal_observers: external observers (moderate/analytical) â documents and contests the reading's claims
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jihad_quranic_corpus__revolutionary_vanguard_reading, 0.82).
domain_priors:suppression_score(jihad_quranic_corpus__revolutionary_vanguard_reading, 0.78).
domain_priors:theater_ratio(jihad_quranic_corpus__revolutionary_vanguard_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jihad_quranic_corpus__revolutionary_vanguard_reading, extractiveness, 0.82).
narrative_ontology:constraint_metric(jihad_quranic_corpus__revolutionary_vanguard_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(jihad_quranic_corpus__revolutionary_vanguard_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jihad_quranic_corpus__revolutionary_vanguard_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(jihad_quranic_corpus__revolutionary_vanguard_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jihad_quranic_corpus__revolutionary_vanguard_reading, tangled_rope).
narrative_ontology:human_readable(jihad_quranic_corpus__revolutionary_vanguard_reading, "Revolutionary Vanguard Reading of Jihad as Individual Obligation").
narrative_ontology:topic_domain(jihad_quranic_corpus__revolutionary_vanguard_reading, "religious/political/legal").

domain_priors:requires_active_enforcement(jihad_quranic_corpus__revolutionary_vanguard_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jihad_quranic_corpus__revolutionary_vanguard_reading, '2e7888c1-d006-47d5-b9ef-08f6ed24a1d6').
narrative_ontology:cs_kernel_codification('2e7888c1-d006-47d5-b9ef-08f6ed24a1d6', fixed_text).
narrative_ontology:cs_authority_grounding('2e7888c1-d006-47d5-b9ef-08f6ed24a1d6', lineage).
narrative_ontology:cs_interpretation_layer_present('2e7888c1-d006-47d5-b9ef-08f6ed24a1d6').
narrative_ontology:cs_reading_relation('2e7888c1-d006-47d5-b9ef-08f6ed24a1d6', jihad_quranic_corpus__defensive_spiritual_reading, forecloses).
narrative_ontology:cs_reading_relation('2e7888c1-d006-47d5-b9ef-08f6ed24a1d6', jihad_quranic_corpus__expansionist_legalist_reading, influences).
narrative_ontology:cs_axiom('2e7888c1-d006-47d5-b9ef-08f6ed24a1d6', foundational, fard_ayn_against_apostate_rulers).
narrative_ontology:cs_axiom_status(fard_ayn_against_apostate_rulers, holdable).
narrative_ontology:cs_axiom_grounding('2e7888c1-d006-47d5-b9ef-08f6ed24a1d6', fard_ayn_against_apostate_rulers, deontological).
narrative_ontology:cs_axiom('2e7888c1-d006-47d5-b9ef-08f6ed24a1d6', secondary, takfir_emergency_suspends_juristic_safeguards).
narrative_ontology:cs_axiom_status(takfir_emergency_suspends_juristic_safeguards, holdable).
narrative_ontology:cs_axiom_grounding('2e7888c1-d006-47d5-b9ef-08f6ed24a1d6', takfir_emergency_suspends_juristic_safeguards, instrumental).
narrative_ontology:cs_reference_frame('2e7888c1-d006-47d5-b9ef-08f6ed24a1d6', emergency_individual_obligation_under_takfir).
narrative_ontology:cs_drift_state('2e7888c1-d006-47d5-b9ef-08f6ed24a1d6', post_colonial_apostate_ruler_era, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('2e7888c1-d006-47d5-b9ef-08f6ed24a1d6', '').
narrative_ontology:cs_kernel_id(jihad_quranic_corpus__revolutionary_vanguard_reading, jihad_quranic_corpus).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jihad_quranic_corpus__revolutionary_vanguard_reading, vanguard_armed_organizations).
narrative_ontology:constraint_beneficiary(jihad_quranic_corpus__revolutionary_vanguard_reading, vanguard_clerical_authorities).
narrative_ontology:constraint_victim(jihad_quranic_corpus__revolutionary_vanguard_reading, apostate_muslim_communities).
narrative_ontology:constraint_victim(jihad_quranic_corpus__revolutionary_vanguard_reading, ordinary_muslim_conscripts).
narrative_ontology:constraint_victim(jihad_quranic_corpus__revolutionary_vanguard_reading, civilians_in_contested_territories).
narrative_ontology:constraint_victim(jihad_quranic_corpus__revolutionary_vanguard_reading, occupier_civilians).
narrative_ontology:constraint_victim(jihad_quranic_corpus__revolutionary_vanguard_reading, foreign_occupying_armed_forces).
narrative_ontology:constraint_victim(jihad_quranic_corpus__revolutionary_vanguard_reading, dissenting_muslim_scholars).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Mobilizes fighters, administers emergency rulings, and enforces takfir through decentralized cells. Collects manpower, weapons, funding, and social authority from the communities it claims to defend; can relocate across weak-state spaces while ordinary recruits cannot.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__revolutionary_vanguard_reading, vanguard_armed_organizations, agenda_setter,
    organized, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(jihad_quranic_corpus__revolutionary_vanguard_reading, vanguard_armed_organizations, beneficiary).

% Issue rulings that declare rulers and communities apostate, lift classical restraints, and authorize individual action. Gain followers, donations, and institutional standing; bear less physical risk than the fighters they mobilize.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__revolutionary_vanguard_reading, vanguard_clerical_authorities, agenda_setter,
    organized, biographical, mobile, global).
narrative_ontology:stakeholder_secondary_role(jihad_quranic_corpus__revolutionary_vanguard_reading, vanguard_clerical_authorities, beneficiary).

% Are declared outside the faith by self-appointed authorities and become legitimate targets for killing, expropriation, or forced conversion. Have no recognized appeal because the declaration itself removes their standing to contest it.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__revolutionary_vanguard_reading, apostate_muslim_communities, payer,
    powerless, immediate, trapped, local).

% Are pressed into fighting through obligation sermons, family pressure, and fear of being branded apostate. Bear the risk of death, injury, and displacement while having little say over targets or timing.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__revolutionary_vanguard_reading, ordinary_muslim_conscripts, payer,
    powerless, biographical, trapped, regional).

% Live where the reading treats collective guilt as sufficient for targeting. Face violence from vanguard groups, state forces, and foreign armies; their civilian status is discounted by doctrinal classification rather than protected by it.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__revolutionary_vanguard_reading, civilians_in_contested_territories, payer,
    powerless, immediate, constrained, regional).

% Are civilians associated with an occupying power whose presence is treated as collective responsibility. Under the reading's emergency logic, they can be reclassified as combatants, making their homes and workplaces legitimate targets.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__revolutionary_vanguard_reading, occupier_civilians, payer,
    powerless, immediate, constrained, regional).

% Maintain the armed presence that the reading cites as the emergency trigger. Bear attack risk while deployed but can redeploy or withdraw; their local employees and associated civilians cannot.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__revolutionary_vanguard_reading, foreign_occupying_armed_forces, payer,
    powerful, immediate, mobile, global).

% Argue from classical jurisprudence that takfir requires recognized authority, that non-combatant immunity is not suspended by emergency, and that individual action destabilizes the community. Face accusations of cowardice or apostasy and lose platforms, funding, or safety.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__revolutionary_vanguard_reading, dissenting_muslim_scholars, payer,
    moderate, biographical, constrained, global).

% Are declared apostate and stripped of legitimacy by the reading. Retain police, courts, and armies, but their authority is precisely what the reading denies; they can repress, co-opt, or bargain, yet none of these resolves the doctrinal challenge.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__revolutionary_vanguard_reading, incumbent_state_authorities, excluded,
    institutional, generational, constrained, national).

% Document casualties, analyze fatwas, and contest collective-guilt claims in international legal forums. Do not set the reading's agenda, but their records supply the external evidence by which the victim set is corroborated.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__revolutionary_vanguard_reading, humanitarian_legal_observers, observer,
    moderate, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jihad_quranic_corpus__revolutionary_vanguard_reading, vanguard_armed_organizations).
narrative_ontology:fixing_cost_class(jihad_quranic_corpus__revolutionary_vanguard_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Organizes collective defense, mutual aid, and emergency adjudication among believers when state authority is deemed illegitimate, providing a shared framework for mobilization, dispute resolution, and welfare.
% TRANSFER_FUNCTION: Moves manpower, obedience, legitimacy, and resources from ordinary believers, apostate communities, and civilians to vanguard organizations and clerical authorities; also transfers the risk of violence onto those least able to exit.
% ABSENT_VOICES: Apostate Muslims, ordinary conscripts, dissenting scholars, and civilians in contested territories would object if given standing, but the reading's takfir and emergency procedures remove or discount their voices; many are dead, exiled, imprisoned, or excluded from interpretive councils.
% DISAPPEARANCE_RATIONALE: If this reading vanished, vanguard mobilization networks, takfir authority, and the emergency jurisprudence licensing decentralized violence would lose a major legitimacy source; sibling readings, state authorities, and local communities would reorganize the field, and the risks borne by conscripts, apostate communities, and civilians would change. The world would not be unchanged.
% FOUNDING_PROBLEM: How to defend Muslim communities and establish legitimate authority when rulers are judged apostate and foreign occupiers are present, and when state institutions are seen as unable or unwilling to protect the faith.
% FOUNDING_PROBLEM_CORROBORATION: Vanguard organizations and clerical authorities attest the founding problem and its urgency. Independent historians of Islamic jurisprudence, dissenting scholars, civilian testimony, and human-rights documentation contest both the diagnosis of apostasy and the claim that emergency conditions require decentralized individual violence; no neutral body corroborates the takfir declarations.
narrative_ontology:disappearance_verdict(jihad_quranic_corpus__revolutionary_vanguard_reading, world_rearranges).
narrative_ontology:founding_problem_status(jihad_quranic_corpus__revolutionary_vanguard_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jihad_quranic_corpus__revolutionary_vanguard_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jihad_quranic_corpus__revolutionary_vanguard_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jihad_quranic_corpus__revolutionary_vanguard_reading, 0.82, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jihad_quranic_corpus__revolutionary_vanguard_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(jihad_quranic_corpus__revolutionary_vanguard_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(jihad_quranic_corpus__revolutionary_vanguard_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   I claim tangled_rope because the reading does coordinate a real project of defense, mutual aid, and emergency governance for its adherents, while also producing asymmetric extraction and active suppression. The metrics are authored independently: extractiveness is high (0.82) because the reading transfers manpower, resources, and risk from ordinary believers and civilians to vanguard and clerical seats; suppression is high (0.78) because takfir and emergency doctrine close off dissent and exit; theater is moderate (0.38) because doctrinal performance and real violence coexist. If the engine computes snare from this profile, that divergence is the measurement: the coordination story may be thinner than the claimed type asserts.
 *
 * PERSPECTIVAL GAP:
 *   From the vanguard's seat, the constraint is a coordination mechanism for defense and obligation; from apostate communities and conscripts, it is coercive extraction; from dissenting scholars, it is a jurisprudential deviation that destroys communal authority; from state authorities, it is insurgency. The engine should compute different per-seat types from the same structural data because the seats differ in power, exit options, and directionality.
 *
 * DIRECTIONALITY LOGIC:
 *   Vanguard organizations and clerical authorities are declared beneficiaries, so their directionality sits near the beneficiary end (low d): the constraint subsidizes their authority and resource flows. Apostate communities, ordinary conscripts, civilians, occupier civilians, foreign forces, and dissenting scholars are declared victims, so their directionality sits near the target end (high d): they bear costs and have limited exit. State authorities are an excluded seat rather than a beneficiary or victim; humanitarian observers are analytical. No overrides are needed because the beneficiary/victim declarations already capture the structural relationships.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is contested. If the emergency is permanent and the vanguard captures material and status gains, the original coordination function may have atrophied into extraction; if the emergency is genuine and the gains are modest, the reading is better modeled as a tangled rope. The omegas on emergency permanence and beneficiary capture are the resolution paths. The classification prevents two errors: calling the reading pure rope would ignore the victim set and suppression, while calling it pure snare would ignore the genuine coordination of defense and mutual aid that its adherents experience.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'Which reading of the jihad corpus is authoritative: revolutionary vanguard, defensive spiritual, or expansionist legalist?',
    'Comparative analysis of Quranic exegesis, hadith reception, and jurisprudential practice across the three readings, treating each as a separate constraint.',
    'The victim set, authority locus, and suppression level differ by reading; classifying the kernel as a whole would average incompatible constraints.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Records that this story instantiates revolutionary_vanguard_reading of kernel jihad_quranic_corpus, with sibling readings defensive_spiritual_reading and expansionist_legalist_reading; the disagreement is located in the locus of authority and the scope of individual obligation.').

omega_variable(
    takfir_authority_and_legitimacy,
    'Who has authority to declare a ruler or community apostate and activate immediate individual jihad?',
    'Historical and contemporary fatwa analysis comparing self-appointed vanguard rulings with those issued by recognized clerical institutions.',
    'If authority is self-appointed, the reading''s suppression is high and its coordination claim weak; if recognized, the same acts would carry different legitimacy.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(takfir_authority_and_legitimacy, conceptual, 'Ambiguity over the institutional locus of takfir authority.').

omega_variable(
    civilian_collective_guilt_effect,
    'Does the collective-guilt doctrine actually expand targeting to civilians in practice, or remain a theoretical category?',
    'Casualty records, attack-claim analysis, and fatwa-to-operation tracing in conflicts where the reading has been influential.',
    'If it expands targeting, civilians and occupier civilians are central victims and extraction is higher; if not, the reading''s own safeguards constrain it more than the metrics suggest.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(civilian_collective_guilt_effect, empirical, 'Whether collective guilt is operationalized against non-combatants.').

omega_variable(
    emergency_permanence,
    'Is the emergency that activates fard ''ayn treated as temporary, or does it ratchet into permanent mobilization?',
    'Longitudinal organizational analysis of vanguard groups: does demobilization occur when occupation or apostasy claims lapse, or does the emergency redefine itself?',
    'Permanent emergency raises suppression and theater, and supports a snare classification; temporary emergency supports a tangled-rope or scaffold reading.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(emergency_permanence, conceptual, 'Whether emergency jurisprudence has a sunset or becomes self-perpetuating.').

omega_variable(
    beneficiary_capture,
    'Do vanguard organizations and clerical authorities capture material and status gains disproportionate to ordinary believers?',
    'Financial disclosure, leadership-network analysis, and comparison of risk borne by leaders versus conscripts.',
    'Strong capture would move the constraint toward snare; weak capture would support the coordination side of tangled rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_capture, empirical, 'Whether the reading''s gains concentrate in its administrators.').

omega_variable(
    suppression_mechanism,
    'Is the suppression exercised by this reading primarily structural (armed enforcement, social pressure) or internalized (believers accepting takfir and emergency obligation as their own duty)?',
    'Post-demobilization interviews and exit studies: does the obligation persist after the armed structure is removed?',
    'If internalized, effective suppression is higher than the structural measure and exit is harder; if structural, removing the enforcement apparatus would reduce it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism, empirical, 'Whether suppression is carried by the organization or by the believer''s internalized obligation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jihad_quranic_corpus__revolutionary_vanguard_reading, 0, 47).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(jiha_tr_t0, jihad_quranic_corpus__revolutionary_vanguard_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(jiha_tr_t8, jihad_quranic_corpus__revolutionary_vanguard_reading, theater_ratio, 8, 0.24).
narrative_ontology:measurement(jiha_tr_t16, jihad_quranic_corpus__revolutionary_vanguard_reading, theater_ratio, 16, 0.27).
narrative_ontology:measurement(jiha_tr_t24, jihad_quranic_corpus__revolutionary_vanguard_reading, theater_ratio, 24, 0.3).
narrative_ontology:measurement(jiha_tr_t32, jihad_quranic_corpus__revolutionary_vanguard_reading, theater_ratio, 32, 0.33).
narrative_ontology:measurement(jiha_tr_t40, jihad_quranic_corpus__revolutionary_vanguard_reading, theater_ratio, 40, 0.36).
narrative_ontology:measurement(jiha_tr_t47, jihad_quranic_corpus__revolutionary_vanguard_reading, theater_ratio, 47, 0.38).

% Extraction over time
narrative_ontology:measurement(jiha_be_t0, jihad_quranic_corpus__revolutionary_vanguard_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(jiha_be_t8, jihad_quranic_corpus__revolutionary_vanguard_reading, base_extractiveness, 8, 0.61).
narrative_ontology:measurement(jiha_be_t16, jihad_quranic_corpus__revolutionary_vanguard_reading, base_extractiveness, 16, 0.67).
narrative_ontology:measurement(jiha_be_t24, jihad_quranic_corpus__revolutionary_vanguard_reading, base_extractiveness, 24, 0.72).
narrative_ontology:measurement(jiha_be_t32, jihad_quranic_corpus__revolutionary_vanguard_reading, base_extractiveness, 32, 0.76).
narrative_ontology:measurement(jiha_be_t40, jihad_quranic_corpus__revolutionary_vanguard_reading, base_extractiveness, 40, 0.8).
narrative_ontology:measurement(jiha_be_t47, jihad_quranic_corpus__revolutionary_vanguard_reading, base_extractiveness, 47, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(jiha_su_t0, jihad_quranic_corpus__revolutionary_vanguard_reading, suppression_requirement, 0, 0.48).
narrative_ontology:measurement(jiha_su_t8, jihad_quranic_corpus__revolutionary_vanguard_reading, suppression_requirement, 8, 0.54).
narrative_ontology:measurement(jiha_su_t16, jihad_quranic_corpus__revolutionary_vanguard_reading, suppression_requirement, 16, 0.6).
narrative_ontology:measurement(jiha_su_t24, jihad_quranic_corpus__revolutionary_vanguard_reading, suppression_requirement, 24, 0.66).
narrative_ontology:measurement(jiha_su_t32, jihad_quranic_corpus__revolutionary_vanguard_reading, suppression_requirement, 32, 0.71).
narrative_ontology:measurement(jiha_su_t40, jihad_quranic_corpus__revolutionary_vanguard_reading, suppression_requirement, 40, 0.75).
narrative_ontology:measurement(jiha_su_t47, jihad_quranic_corpus__revolutionary_vanguard_reading, suppression_requirement, 47, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jihad_quranic_corpus__revolutionary_vanguard_reading, identity_coordination).
narrative_ontology:affects_constraint(jihad_quranic_corpus__revolutionary_vanguard_reading, jihad_quranic_corpus__defensive_spiritual_reading).
narrative_ontology:affects_constraint(jihad_quranic_corpus__revolutionary_vanguard_reading, jihad_quranic_corpus__expansionist_legalist_reading).

% DUAL FORMULATION NOTE:
% The jihad_quranic_corpus kernel is decomposed into three readings because the label 'jihad' conflates structurally distinct claims: internal/defensive restraint, state-authorized expansion, and decentralized revolutionary obligation. Their epsilon values, victim sets, and authority loci differ; each is authored as a separate constraint and linked here.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
