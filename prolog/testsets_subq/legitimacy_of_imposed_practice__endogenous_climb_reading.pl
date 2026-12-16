% ============================================================================
% CONSTRAINT STORY: legitimacy_of_imposed_practice__endogenous_climb_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_legitimacy_of_imposed_practice__endogenous_climb_reading, []).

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
 *   constraint_id: legitimacy_of_imposed_practice__endogenous_climb_reading
 *   human_readable: Imposed Calendar and Dress Reform under a Modernizing State
 *   domain: political/historical/state_formation
 *
 * SUMMARY:
 *   A modernizing state replaces inherited lunar and sumptuary practice with
 *   a civil calendar and a public dress standard. Formal compliance in
 *   offices, schools, and public functions is achieved quickly; household
 *   ritual, festival cycles, market days, and private dress persist for
 *   decades. This story is the endogenous_climb_reading of the
 *   legitimacy_of_imposed_practice kernel: displacement is real only where
 *   bottom-up adoption pathways (schooling, market habit, generational
 *   replacement) internalize the practice, and the decree itself produces a
 *   compliance surface over retained practice. The reading's distinctive
 *   attribution is that communities preserving autonomy are the effective
 *   beneficiaries of the incomplete penetration while the state's
 *   modernization timeline is the casualty of enforcement without
 *   internalization. The historical framing is schematic and the interval
 *   runs from the first edict (t=0) to the sixtieth year of the program
 *   (t=60); no claim here depends on a specific country's record.
 *
 * KEY AGENTS:
 *   - state_modernizing_elite: agenda setter (institutional/arbitrage) - issues the edicts, collects offices and symbolic authority
 *   - modernization_bureaucracy: enforcer and cost bearer (institutional/constrained) - levies fines, reports compliance, absorbs friction
 *   - rural_households: primary target (powerless/constrained) - pays fines, school fees, and clothing costs
 *   - traditional_calendar_keepers: target (moderate/trapped) - loses trade to the official calendar
 *   - merchant_banking_houses: beneficiary (organized/mobile) - converts standard time into contracts and markets
 *   - urban_salaried_elites: beneficiary (moderate/mobile) - gains career access, pays for the new dress
 *   - communities_preserving_autonomy: dual-positioned (powerless/constrained) - retains practice, pays where enforcement reaches
 *   - rural_women: excluded (powerless/trapped) - carries ritual labor and dress costs with no voice
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(legitimacy_of_imposed_practice__endogenous_climb_reading, 0.58).
domain_priors:suppression_score(legitimacy_of_imposed_practice__endogenous_climb_reading, 0.62).
domain_priors:theater_ratio(legitimacy_of_imposed_practice__endogenous_climb_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(legitimacy_of_imposed_practice__endogenous_climb_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(legitimacy_of_imposed_practice__endogenous_climb_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(legitimacy_of_imposed_practice__endogenous_climb_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(legitimacy_of_imposed_practice__endogenous_climb_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(legitimacy_of_imposed_practice__endogenous_climb_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(legitimacy_of_imposed_practice__endogenous_climb_reading, tangled_rope).
narrative_ontology:human_readable(legitimacy_of_imposed_practice__endogenous_climb_reading, "Imposed Calendar and Dress Reform under a Modernizing State").
narrative_ontology:topic_domain(legitimacy_of_imposed_practice__endogenous_climb_reading, "political/historical/state_formation").

domain_priors:requires_active_enforcement(legitimacy_of_imposed_practice__endogenous_climb_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(legitimacy_of_imposed_practice__endogenous_climb_reading, '54b3701b-92ab-4112-9469-38ba8cc1326c').
narrative_ontology:cs_kernel_codification('54b3701b-92ab-4112-9469-38ba8cc1326c', formalized).
narrative_ontology:cs_authority_grounding('54b3701b-92ab-4112-9469-38ba8cc1326c', lineage).
narrative_ontology:cs_interpretation_layer_present('54b3701b-92ab-4112-9469-38ba8cc1326c').
narrative_ontology:cs_reading_relation('54b3701b-92ab-4112-9469-38ba8cc1326c', legitimacy_of_imposed_practice__exogenous_override_reading, forecloses).
narrative_ontology:cs_reading_relation('54b3701b-92ab-4112-9469-38ba8cc1326c', legitimacy_of_imposed_practice__hybrid_scaffolding_reading, influences).
narrative_ontology:cs_axiom('54b3701b-92ab-4112-9469-38ba8cc1326c', foundational, displacement_requires_internalized_adoption).
narrative_ontology:cs_axiom_status(displacement_requires_internalized_adoption, holdable).
narrative_ontology:cs_axiom_grounding('54b3701b-92ab-4112-9469-38ba8cc1326c', displacement_requires_internalized_adoption, empirically_contingent).
narrative_ontology:cs_axiom('54b3701b-92ab-4112-9469-38ba8cc1326c', foundational, practice_bearers_author_legitimate_displacement).
narrative_ontology:cs_axiom_status(practice_bearers_author_legitimate_displacement, holdable).
narrative_ontology:cs_axiom_grounding('54b3701b-92ab-4112-9469-38ba8cc1326c', practice_bearers_author_legitimate_displacement, deontological).
narrative_ontology:cs_reference_frame('54b3701b-92ab-4112-9469-38ba8cc1326c', endogenous_adoption_legitimacy).
narrative_ontology:cs_drift_state('54b3701b-92ab-4112-9469-38ba8cc1326c', post_edict_consolidation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('54b3701b-92ab-4112-9469-38ba8cc1326c', '').
narrative_ontology:cs_kernel_id(legitimacy_of_imposed_practice__endogenous_climb_reading, legitimacy_of_imposed_practice).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(legitimacy_of_imposed_practice__endogenous_climb_reading, state_modernizing_elite).
narrative_ontology:constraint_beneficiary(legitimacy_of_imposed_practice__endogenous_climb_reading, merchant_banking_houses).
narrative_ontology:constraint_beneficiary(legitimacy_of_imposed_practice__endogenous_climb_reading, communities_preserving_autonomy).
narrative_ontology:constraint_victim(legitimacy_of_imposed_practice__endogenous_climb_reading, rural_households).
narrative_ontology:constraint_victim(legitimacy_of_imposed_practice__endogenous_climb_reading, traditional_calendar_keepers).
narrative_ontology:constraint_victim(legitimacy_of_imposed_practice__endogenous_climb_reading, modernization_bureaucracy).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(legitimacy_of_imposed_practice__endogenous_climb_reading, urban_salaried_elites).
narrative_ontology:constraint_victim(legitimacy_of_imposed_practice__endogenous_climb_reading, communities_preserving_autonomy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Ministers, courtiers, and senior officials who issue the calendar and dress edicts and staff the ministries that administer them. They collect the symbolic authority of speaking for the throne, the offices the program creates, and access to the new commercial economy. They bear reputational cost when modernization stalls, but not the fines or the clothing bills. They can slow, redirect, or reverse enforcement when it becomes too expensive.
narrative_ontology:constraint_stakeholder(legitimacy_of_imposed_practice__endogenous_climb_reading, state_modernizing_elite, agenda_setter,
    institutional, generational, arbitrage, national).

% Local officials, police, and school inspectors who carry out the edicts. They levy fines, inspect dress, and report compliance upward, and they are judged on compliance numbers they cannot produce in private life. Their careers depend on the program's success, and they absorb the daily friction of enforcing a standard that households evade. They can loosen enforcement locally but cannot change the program.
narrative_ontology:constraint_stakeholder(legitimacy_of_imposed_practice__endogenous_climb_reading, modernization_bureaucracy, payer,
    institutional, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(legitimacy_of_imposed_practice__endogenous_climb_reading, modernization_bureaucracy, agenda_setter).

% Farm households that must send children to schools teaching the solar calendar, pay fines for non-compliance, buy or make new clothing for official occasions, and reorder market days and planting rituals around a calendar that does not match their inherited almanacs. Their private practice stays lunar for decades. Exit means migrating to the city or accepting penalties; keeping the old practice costs money and status.
narrative_ontology:constraint_stakeholder(legitimacy_of_imposed_practice__endogenous_climb_reading, rural_households, payer,
    powerless, biographical, constrained, local).

% Almanac publishers, shrine and temple calendar authorities, and festival-date specialists whose trade depends on lunar reckoning. The state prints and distributes the official calendar and the schools teach it, so their market disappears within a generation. Some convert to the new calendar business; most have no alternative at scale.
narrative_ontology:constraint_stakeholder(legitimacy_of_imposed_practice__endogenous_climb_reading, traditional_calendar_keepers, payer,
    moderate, biographical, trapped, regional).

% Commercial and banking houses that gain from monthly salary and rent cycles, interest computed on a uniform year, standard market dates, and new markets in Western goods. They do not run the program and carry none of its enforcement costs, but the legibility the state creates converts directly into contracts and profits. They can operate under either calendar regionally, so they adapt rather than resist.
narrative_ontology:constraint_stakeholder(legitimacy_of_imposed_practice__endogenous_climb_reading, merchant_banking_houses, beneficiary,
    organized, generational, mobile, national).

% Salaried clerks, teachers, and professionals who adopt the public dress standard and the solar calendar because state employment, schooling, and the new professions require them. They pay for the new clothing and bear the status anxiety of appearing insufficiently modern, but their gains in career access exceed their costs. They can retreat to the old practice privately, as most do.
narrative_ontology:constraint_stakeholder(legitimacy_of_imposed_practice__endogenous_climb_reading, urban_salaried_elites, beneficiary,
    moderate, biographical, mobile, national).

% Village ritual associations, festival confraternities, and neighborhood almanac users who keep lunar observance alive in private and communal settings. Under this reading they are the effective beneficiaries of the constraint's incomplete penetration: their practice continues, communal bonds form around the retained calendar, and they pay only where enforcement reaches them. Their exit is not to leave but to outlast the enforcement.
narrative_ontology:constraint_stakeholder(legitimacy_of_imposed_practice__endogenous_climb_reading, communities_preserving_autonomy, beneficiary,
    powerless, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(legitimacy_of_imposed_practice__endogenous_climb_reading, communities_preserving_autonomy, payer).

% Women who carry most household ritual labor, the sewing and upkeep of clothing, and the preparation of festival dates. The edicts add work and dependence on household money, and they had no voice in the program: no franchise, less schooling, no formal standing to petition. Were they in the conversation they would press for a slower accommodation and material support.
narrative_ontology:constraint_stakeholder(legitimacy_of_imposed_practice__endogenous_climb_reading, rural_women, excluded,
    powerless, biographical, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(legitimacy_of_imposed_practice__endogenous_climb_reading, merchant_banking_houses).
narrative_ontology:fixing_cost_class(legitimacy_of_imposed_practice__endogenous_climb_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one civil calendar so that wages, rents, contracts, school terms, transport schedules, and administrative records synchronize across a regionally fragmented population that had run on lunar months with intercalation; provides a public dress standard that makes office, hygiene, and status legible in the same way at every administrative site.
% TRANSFER_FUNCTION: Moves ritual time, household labor, clothing expenditure, and fines from rural households and calendar-keeping institutions toward the state treasury, urban merchants, salaried elites, and the offices of the modernizing elite; moves authority over time itself from local ritual authorities to the state.
% ABSENT_VOICES: Rural women, who carry most household ritual labor and bear the dress costs, had no franchise, less schooling, and no formal standing to petition; communities preserving autonomy were legislated for rather than consulted. They would argue for dual-calendar accommodation and material subsidy, and they pressed that case through petition, riot, and evasion instead of through any seat at the table.
% DISAPPEARANCE_RATIONALE: By the end of the interval the standard is carried by schools, markets, and habit: removing the edicts would leave solar timekeeping and public dress largely intact, though at the interval's start the same removal would have rearranged administration and commerce. Under this reading the rearrangement risk declines as internalization rises, so the story-level verdict is world_unchanged rather than world_rearranges.
% FOUNDING_PROBLEM: Regionally fragmented practice: lunar months with intercalation made taxation, contracts, wages, and schooling hard to synchronize, and sumptuary custom made public status hard to read across domains.
% FOUNDING_PROBLEM_CORROBORATION: The modernizing elite attests the problem is live and credits the edicts with solving it. Outside the benefiting parties, contract and school records attest that synchronization was achieved while almanac sales and festival observance show private lunar practice persisting for decades, which supports this reading's claim that diffusion, not the decree, did the displacing. No party outside the modernizing coalition attests that the edicts themselves were the cause.
narrative_ontology:disappearance_verdict(legitimacy_of_imposed_practice__endogenous_climb_reading, world_unchanged).
narrative_ontology:founding_problem_status(legitimacy_of_imposed_practice__endogenous_climb_reading, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(legitimacy_of_imposed_practice__endogenous_climb_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(legitimacy_of_imposed_practice__endogenous_climb_reading, 'none', 1).
narrative_ontology:epsilon_provenance(legitimacy_of_imposed_practice__endogenous_climb_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(legitimacy_of_imposed_practice__endogenous_climb_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(legitimacy_of_imposed_practice__endogenous_climb_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(legitimacy_of_imposed_practice__endogenous_climb_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.58) is moderate-high: the costs are real (fines, school fees, clothing expenditure, ritual disruption) but limited by the state's reach into household life. Suppression (0.62) is administrative and penal rather than eliminative: police inspection, school requirements, and status penalties, with no capacity to eliminate private practice. Theater (0.55) is high because public compliance and private retention diverge for decades. Accessibility collapse (0.35) is low because the private sphere remained a working alternative that the state itself tolerated. Resistance (0.55) covers petition, riot, evasion, and quiet noncompliance. The series are authored on one shared time grid (t = 0, 10, ..., 60): extraction rises as the state's reach grows through schools; suppression requirement declines as coercion gives way to internalization; theater peaks mid-interval and declines as a schooled cohort carries the practice endogenously. The claimed type is authored independently of the metrics: the claim is a hybrid of real coordination and asymmetric extraction, and the engine may compute something else from the same data; that divergence is the measurement.
 *
 * PERSPECTIVAL GAP:
 *   The same structure reads differently by seat. From the elite seat it is modernization and coordination: a legible calendar and a readable public standard. From the rural household it is a stream of costs with no visible coordination benefit, because the benefits arrive in the market and the school rather than in the household. The bureaucracy bears the daily friction and is credited upward for compliance it cannot produce. Commercial houses receive the legibility without the enforcement cost. Communities preserving autonomy experience the constraint as tolerated retention. The engine computes these divergences from the authored role, power, exit, and scope data; this commentary only names the asymmetry.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where value demonstrably collects: the modernizing elite (offices, symbolic authority), commercial and banking houses (uniform time, new markets), and communities preserving autonomy (retained practice, per this reading). Victims are declared where costs demonstrably land: rural households (fines, expense, ritual disruption), calendar keepers (lost trade), and the modernization bureaucracy (enforcement cost without internalization). Under the derivation, beneficiaries sit toward the subsidy end and victims toward the target end; the communities seat is dual-positioned and its constrained exit pulls it back from the full-beneficiary end. No directionality_overrides are authored: the only power atom shared by agents with opposite relationships is institutional (elite beneficiary versus bureaucracy victim), and an atom-level override would misclassify one of them.
 *
 * MANDATROPHY ANALYSIS:
 *   The R5 interview is decisive for this reading. The founding problem was regionally fragmented practice; it is now solved, but the record shows the solution tracked schooling and market diffusion rather than the edicts, which persist as ceremony. Reading only the formal surface makes the constraint look like successful coordination; reading only the private surface makes it look like extraction under a coordination pretext. The reading's answer is that both are true of different seats, which is why the story is claimed as a hybrid rather than either pure form. The mismatch consumer reads founding_problem_status (dead) against disappearance_verdict (world_unchanged): no capture flag is raised, because the reading holds that the practice is carried endogenously rather than that a dead mandate is extracting from a rearranged world. The receipt surface records the remaining asymmetry: gains consolidate with commercial houses, while fixing the internalization gap was prohibitive at decree time, which is why the state chose mandate over pathway.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'Where is practice displacement actually located: in the mandate (exogenous_override_reading), in the internalization pathway (this endogenous_climb_reading), or in scaffolded messaging that manufactures quasi-endogenous pull (hybrid_scaffolding_reading)?',
    'Compare public compliance records with private-practice records (almanac use, household ritual, non-public dress) by birth cohort and schooling exposure; the readings diverge on whether convergence tracks the edict date or the diffusion of bottom-up institutions.',
    'If the exogenous reading holds, the constraint is a modernization coordination whose extraction is transitional; if this reading holds, the edict layer is largely theatrical and the effective benefit of non-displacement accrues to communities preserving autonomy; if the hybrid holds, part of the extraction is a genuine scaffolding cost.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'Kernel-reading under-determination: this constraint is one reading (endogenous_climb_reading) of legitimacy_of_imposed_practice.').

omega_variable(
    compliance_versus_internalization,
    'Is observed conformity internalized acceptance or public compliance with private retention?',
    'Private-practice evidence: lunar festival observance, household almanac use, dress in non-public settings, and post-penalty persistence after enforcement relaxed.',
    'If private retention dominates, the theater ratio is higher than the scalar suggests, and the suppression borne by households is partly internalized rather than structural.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(compliance_versus_internalization, empirical, 'Whether formal compliance measures displacement or only its surface.').

omega_variable(
    effective_beneficiary_attribution,
    'Does retaining practice make communities preserving autonomy net beneficiaries of the imposed-practice regime, or are they its principal payers?',
    'Household-level accounting across a generation: fines, school fees, dress costs, and the value of ritual continuity, compared with the market and administrative gains captured elsewhere.',
    'If communities are net payers, the beneficiary declaration is wrong for the powerless seat and the constraint computes more extractively there; if they are net beneficiaries, the reading''s claim that the modernization timeline is the casualty is confirmed.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(effective_beneficiary_attribution, conceptual, 'Who effectively benefits from incomplete displacement.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(legitimacy_of_imposed_practice__endogenous_climb_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(legi_tr_t0, legitimacy_of_imposed_practice__endogenous_climb_reading, theater_ratio, 0, 0.25).
narrative_ontology:measurement(legi_tr_t10, legitimacy_of_imposed_practice__endogenous_climb_reading, theater_ratio, 10, 0.38).
narrative_ontology:measurement(legi_tr_t20, legitimacy_of_imposed_practice__endogenous_climb_reading, theater_ratio, 20, 0.48).
narrative_ontology:measurement(legi_tr_t30, legitimacy_of_imposed_practice__endogenous_climb_reading, theater_ratio, 30, 0.56).
narrative_ontology:measurement(legi_tr_t40, legitimacy_of_imposed_practice__endogenous_climb_reading, theater_ratio, 40, 0.58).
narrative_ontology:measurement(legi_tr_t50, legitimacy_of_imposed_practice__endogenous_climb_reading, theater_ratio, 50, 0.56).
narrative_ontology:measurement(legi_tr_t60, legitimacy_of_imposed_practice__endogenous_climb_reading, theater_ratio, 60, 0.55).

% Extraction over time
narrative_ontology:measurement(legi_be_t0, legitimacy_of_imposed_practice__endogenous_climb_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(legi_be_t10, legitimacy_of_imposed_practice__endogenous_climb_reading, base_extractiveness, 10, 0.47).
narrative_ontology:measurement(legi_be_t20, legitimacy_of_imposed_practice__endogenous_climb_reading, base_extractiveness, 20, 0.52).
narrative_ontology:measurement(legi_be_t30, legitimacy_of_imposed_practice__endogenous_climb_reading, base_extractiveness, 30, 0.55).
narrative_ontology:measurement(legi_be_t40, legitimacy_of_imposed_practice__endogenous_climb_reading, base_extractiveness, 40, 0.57).
narrative_ontology:measurement(legi_be_t50, legitimacy_of_imposed_practice__endogenous_climb_reading, base_extractiveness, 50, 0.58).
narrative_ontology:measurement(legi_be_t60, legitimacy_of_imposed_practice__endogenous_climb_reading, base_extractiveness, 60, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(legi_su_t0, legitimacy_of_imposed_practice__endogenous_climb_reading, suppression_requirement, 0, 0.72).
narrative_ontology:measurement(legi_su_t10, legitimacy_of_imposed_practice__endogenous_climb_reading, suppression_requirement, 10, 0.7).
narrative_ontology:measurement(legi_su_t20, legitimacy_of_imposed_practice__endogenous_climb_reading, suppression_requirement, 20, 0.68).
narrative_ontology:measurement(legi_su_t30, legitimacy_of_imposed_practice__endogenous_climb_reading, suppression_requirement, 30, 0.66).
narrative_ontology:measurement(legi_su_t40, legitimacy_of_imposed_practice__endogenous_climb_reading, suppression_requirement, 40, 0.65).
narrative_ontology:measurement(legi_su_t50, legitimacy_of_imposed_practice__endogenous_climb_reading, suppression_requirement, 50, 0.63).
narrative_ontology:measurement(legi_su_t60, legitimacy_of_imposed_practice__endogenous_climb_reading, suppression_requirement, 60, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(legitimacy_of_imposed_practice__endogenous_climb_reading, information_standard).
narrative_ontology:affects_constraint(legitimacy_of_imposed_practice__endogenous_climb_reading, legitimacy_of_imposed_practice__exogenous_override_reading).
narrative_ontology:affects_constraint(legitimacy_of_imposed_practice__endogenous_climb_reading, legitimacy_of_imposed_practice__hybrid_scaffolding_reading).

% DUAL FORMULATION NOTE:
% The three readings share one kernel and one referent (the standing imposed-practice arrangement) but author different epsilon: the exogenous reading sees decree-driven displacement with low residual extraction, this reading sees sustained private retention under formal compliance, and the hybrid sees partial scaffolded displacement. They are separate constraints, not one constraint with a measurement parameter, and each is linked to the others as a family member.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
