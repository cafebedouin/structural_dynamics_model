% ============================================================================
% CONSTRAINT STORY: legitimacy_of_practice_standardization__exogenous_override_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_legitimacy_of_practice_standardization__exogenous_override_reading, []).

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
 *   constraint_id: legitimacy_of_practice_standardization__exogenous_override_reading
 *   human_readable: State-Decreed Calendar Standardization (Meiji solar calendar, exogenous-override reading)
 *   domain: political_history/modernization_studies/institutional_change
 *
 * SUMMARY:
 *   In late 1872 the DaijÅkan decreed the adoption of the solar calendar
 *   from 1 January 1873, abolishing the lunar year and dropping the remaining
 *   days of the lunar twelfth month. The stated grounds were administrative
 *   uniformity, fiscal convenience (the solar year as budget and salary
 *   period), and alignment with the treaty powers whose commerce and
 *   diplomacy ran on the Gregorian calendar. Enforcement ran through schools,
 *   police, the military, the post, and the railways; official registers, pay
 *   periods, and examinations moved to solar dates while village festivals,
 *   mortuary anniversaries, and planting cycles stayed lunar. The 'double
 *   life' that followed lasted decades. This story is the
 *   exogenous_override_reading of the legitimacy_of_practice_standardization
 *   kernel: the practice change is legitimate because state authority decreed
 *   it for collective benefit. Adjacent bodily standardizations (hairstyle
 *   and sword decrees) are a different constraint and are not folded in here.
 *   The metrics describe the decree's actual operation, not the reading's
 *   justification: the claimed type is tangled_rope because the
 *   standardization does real coordination work and also extracts
 *   asymmetrically from the population it governs, and the claim is not tuned
 *   to the metrics.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(legitimacy_of_practice_standardization__exogenous_override_reading, 0.54).
domain_priors:suppression_score(legitimacy_of_practice_standardization__exogenous_override_reading, 0.68).
domain_priors:theater_ratio(legitimacy_of_practice_standardization__exogenous_override_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(legitimacy_of_practice_standardization__exogenous_override_reading, extractiveness, 0.54).
narrative_ontology:constraint_metric(legitimacy_of_practice_standardization__exogenous_override_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(legitimacy_of_practice_standardization__exogenous_override_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(legitimacy_of_practice_standardization__exogenous_override_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(legitimacy_of_practice_standardization__exogenous_override_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(legitimacy_of_practice_standardization__exogenous_override_reading, tangled_rope).
narrative_ontology:human_readable(legitimacy_of_practice_standardization__exogenous_override_reading, "State-Decreed Calendar Standardization (Meiji solar calendar, exogenous-override reading)").
narrative_ontology:topic_domain(legitimacy_of_practice_standardization__exogenous_override_reading, "political_history/modernization_studies/institutional_change").

domain_priors:requires_active_enforcement(legitimacy_of_practice_standardization__exogenous_override_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(legitimacy_of_practice_standardization__exogenous_override_reading, '005f2118-0fa2-459a-ab7a-88d196faef1a').
narrative_ontology:cs_kernel_codification('005f2118-0fa2-459a-ab7a-88d196faef1a', formalized).
narrative_ontology:cs_authority_grounding('005f2118-0fa2-459a-ab7a-88d196faef1a', lineage).
narrative_ontology:cs_interpretation_layer_present('005f2118-0fa2-459a-ab7a-88d196faef1a').
narrative_ontology:cs_reading_relation('005f2118-0fa2-459a-ab7a-88d196faef1a', legitimacy_of_practice_standardization__endogenous_displacement_reading, coexists_with).
narrative_ontology:cs_reading_relation('005f2118-0fa2-459a-ab7a-88d196faef1a', legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, influences).
narrative_ontology:cs_axiom('005f2118-0fa2-459a-ab7a-88d196faef1a', foundational, sovereign_decree_sufficient_for_practice_legitimacy).
narrative_ontology:cs_axiom_status(sovereign_decree_sufficient_for_practice_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('005f2118-0fa2-459a-ab7a-88d196faef1a', sovereign_decree_sufficient_for_practice_legitimacy, conventional).
narrative_ontology:cs_axiom('005f2118-0fa2-459a-ab7a-88d196faef1a', foundational, collective_benefit_assessed_by_state_authority).
narrative_ontology:cs_axiom_status(collective_benefit_assessed_by_state_authority, holdable).
narrative_ontology:cs_axiom_grounding('005f2118-0fa2-459a-ab7a-88d196faef1a', collective_benefit_assessed_by_state_authority, instrumental).
narrative_ontology:cs_axiom('005f2118-0fa2-459a-ab7a-88d196faef1a', secondary, gradual_persuasion_not_required_for_standardization).
narrative_ontology:cs_axiom_status(gradual_persuasion_not_required_for_standardization, holdable).
narrative_ontology:cs_axiom_grounding('005f2118-0fa2-459a-ab7a-88d196faef1a', gradual_persuasion_not_required_for_standardization, conventional).
narrative_ontology:cs_reference_frame('005f2118-0fa2-459a-ab7a-88d196faef1a', state_legislative_supremacy_over_practice).
narrative_ontology:cs_drift_state('005f2118-0fa2-459a-ab7a-88d196faef1a', contemporary_historiography, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('005f2118-0fa2-459a-ab7a-88d196faef1a', '').
narrative_ontology:cs_kernel_id(legitimacy_of_practice_standardization__exogenous_override_reading, legitimacy_of_practice_standardization).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(legitimacy_of_practice_standardization__exogenous_override_reading, meiji_state_bureaucracy).
narrative_ontology:constraint_beneficiary(legitimacy_of_practice_standardization__exogenous_override_reading, urban_merchant_and_official_class).
narrative_ontology:constraint_beneficiary(legitimacy_of_practice_standardization__exogenous_override_reading, foreign_treaty_power_merchants).
narrative_ontology:constraint_victim(legitimacy_of_practice_standardization__exogenous_override_reading, rural_farming_populations).
narrative_ontology:constraint_victim(legitimacy_of_practice_standardization__exogenous_override_reading, buddhist_temple_networks).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issues the 1872 DaijÅkan decree abolishing the lunar calendar, prints and distributes the solar calendar, and sets the fiscal year, salary periods, school terms, and official registers on solar dates. It collects the administrative and fiscal gains of unified time-reckoning and can revise or relax the rule at will; its own days are already solar.
narrative_ontology:constraint_stakeholder(legitimacy_of_practice_standardization__exogenous_override_reading, meiji_state_bureaucracy, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(legitimacy_of_practice_standardization__exogenous_override_reading, meiji_state_bureaucracy, beneficiary).

% Salaried officials, bankers, railway and postal workers, and merchants tied to foreign trade live on the official calendar. Their contracts, pay, and correspondence are already solar, so synchronization lowers their transaction costs; they can keep lunar observance privately without bearing the enforcement risk that falls on villagers.
narrative_ontology:constraint_stakeholder(legitimacy_of_practice_standardization__exogenous_override_reading, urban_merchant_and_official_class, beneficiary,
    organized, biographical, mobile, national).

% Operate on the Gregorian calendar already and gain when Japanese port, customs, banking, and correspondence dates line up with their own. They are mobile across treaty ports and can shift trade elsewhere if alignment fails, which is why alignment was sought.
narrative_ontology:constraint_stakeholder(legitimacy_of_practice_standardization__exogenous_override_reading, foreign_treaty_power_merchants, beneficiary,
    organized, biographical, mobile, global).

% Police, schoolteachers, and prefectural clerks are the face of the decree in villages: they post calendars, require solar dates in registers and schools, and report noncompliance. They are subject to the rule themselves and to village pressure, and they have wide discretion over how hard to enforce it.
narrative_ontology:constraint_stakeholder(legitimacy_of_practice_standardization__exogenous_override_reading, prefectural_enforcement_officers, agenda_setter,
    moderate, biographical, constrained, local).

% Cultivators keep festival, planting, and mortuary dates on the lunar calendar. The decree moves official dates out from under them: tax offices, schools, and military calls follow the solar year while the ritual year continues privately. They cannot contest the rule or leave the state's calendar in public domains; they bear the disruption and keep lunar observance underground for decades.
narrative_ontology:constraint_stakeholder(legitimacy_of_practice_standardization__exogenous_override_reading, rural_farming_populations, payer,
    powerless, biographical, constrained, local).

% Temples schedule memorial services, festivals, and alms around lunar dates. Solar standardization shifts their liturgical calendar, and the disestablishment campaigns of the early Meiji weaken their standing; they can comply outwardly with official dates while continuing lunar rites for parishioners.
narrative_ontology:constraint_stakeholder(legitimacy_of_practice_standardization__exogenous_override_reading, buddhist_temple_networks, payer,
    moderate, generational, constrained, regional).

% Study the gap between the official record of adoption and the persistence of lunar practice in village registers, diaries, and festival dates. They have no stake in the arrangement; their evidence is what shows the double life was stable rather than transitional.
narrative_ontology:constraint_stakeholder(legitimacy_of_practice_standardization__exogenous_override_reading, meiji_social_historians, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(legitimacy_of_practice_standardization__exogenous_override_reading, meiji_state_bureaucracy).
narrative_ontology:fixing_cost_class(legitimacy_of_practice_standardization__exogenous_override_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: A single shared time-reckoning coordinates contracts, tax years, school and military schedules, railway and postal timetables, and correspondence with foreign governments; the solar calendar aligns the state's administrative year with the international commercial year and removes the transaction costs of moving lunar dates.
% TRANSFER_FUNCTION: Moves timekeeping authority and the scheduling of obligations (rent, tax, conscription, schooling, salaries) from lunar ritual and agrarian cycles to the Meiji state and to the urban commercial class; ritual observance is pushed out of the official calendar into private practice.
% ABSENT_VOICES: Rural cultivators and Buddhist liturgical specialists had no seat in the DaijÅkan; they would have argued for dual practice or for a gradual reconciliation of calendars. Their absence is why the decree could treat the lunar calendar as a single administrative obstacle rather than as a working ritual order.
% DISAPPEARANCE_RATIONALE: Railway and postal timetables, school terms, the fiscal year, salary periods, and treaty correspondence all run on the solar calendar; their coordination would have to be rebuilt. Rural ritual life would hardly notice, since it already runs on a parallel calendar â that asymmetry is itself the finding.
% FOUNDING_PROBLEM: After 1868 the Meiji state had to coordinate a newly centralized administration across former domains, budget revenue, run railways and postal service, and conduct diplomacy and trade with treaty powers whose calendar differed; lunar months with intercalary adjustments made dates move relative to the fiscal and commercial year.
% FOUNDING_PROBLEM_CORROBORATION: Meiji government memorials and the DaijÅkan decree attest the fiscal and diplomatic motives from inside the state. Independent social historians, working from village records and festival dates, attest the other side: the ritual coordination problem was not solved by the decree, and lunar practice persisted for decades outside the benefiting parties.
narrative_ontology:disappearance_verdict(legitimacy_of_practice_standardization__exogenous_override_reading, world_rearranges).
narrative_ontology:founding_problem_status(legitimacy_of_practice_standardization__exogenous_override_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(legitimacy_of_practice_standardization__exogenous_override_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(legitimacy_of_practice_standardization__exogenous_override_reading, 'none', 1).
narrative_ontology:epsilon_provenance(legitimacy_of_practice_standardization__exogenous_override_reading, 0.54, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(legitimacy_of_practice_standardization__exogenous_override_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(legitimacy_of_practice_standardization__exogenous_override_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(legitimacy_of_practice_standardization__exogenous_override_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.54 at the end of the interval: the decree governs the whole official day, moves tax and salary periods, and disrupts ritual time, but it also delivers real coordination (a single administrative and commercial time), so it is not pure extraction. Suppression is 0.68: schools, police, conscription, and the state's monopoly on official registers left no public alternative to solar dates, though the state rarely policed private household rites. Theater is 0.48: the official claim of adoption was comprehensive while rural practice remained lunar, so a growing share of official observance was performative maintenance of a claim rather than a description of practice. Accessibility collapse is 0.45: the solar calendar was unavoidable in public life but lunar practice was cheap to maintain privately. Resistance is 0.50: mostly evasive and passive rather than organized. The measurement series share one seven-point grid (1873, 1880, 1890, 1900, 1910, 1920, 1930); extractiveness declines as coexistence normalizes, theater rises as the gap between claim and practice widens, and suppression peaks in the 1880s when the enforcement apparatus was most active.
 *
 * PERSPECTIVAL GAP:
 *   From the state's seat the reform is coordination: one calendar for budget, schools, railways, and diplomacy. From the rural payer's seat it is an enforced loss of ritual time by an institution that never asked, and the double life is the accommodation that followed. From the treaty merchants' seat it is simply alignment with a calendar they already use. The same structure computes differently by seat because benefits and costs are not symmetric: the state's directionality sits near the beneficiary end, the villagers' near the target end.
 *
 * DIRECTIONALITY LOGIC:
 *   The Meiji state, the urban commercial class, and foreign treaty merchants are declared beneficiaries: they collect administrative and commercial gains from synchronization and are not subject to ritual-time costs. Rural cultivators and Buddhist temple networks are declared victims: they bear the disruption of ritual calendars and the enforcement risk while having no hand in the rule. Prefectural enforcement officers sit in between: they administer the decree and are themselves subject to it. The derivation should place the beneficiaries near d=0, the victims nearer d=1, and the enforcement seat near the middle.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding function (administrative and international time coordination) remains live for the state, so this is not a dead mandate. What is mandatrophic is the claim that the decree standardized the practice as a whole: the ritual domain never transferred, and the persistence of lunar observance shows the 'collective benefit' justification covered only part of the population's practice. Classifying this as tangled_rope rather than rope keeps the coordination function visible while recording the asymmetric extraction; classifying it as snare would erase the genuine coordination the solar calendar delivers. The double life is a stable equilibrium, not a transitional phase, and the classification should record that the constraint governs public time while merely pressuring private time.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_contest_location,
    'Where is the legitimacy of the Meiji calendar reform located: in the state''s declarative authority (this reading), in voluntary adoption driven by utility (endogenous_displacement_reading), or in a domain partition between official and ritual time (dual_practice_equilibrium_reading)?',
    'Compare the readings on the same evidence: village adoption of solar dates without enforcement, whether official and ritual domains stabilized as separate jurisdictions, and whether coercion was load-bearing for the adoption that occurred.',
    'Under the endogenous reading Îµ would be lower because adoption tracked utility; under the dual-practice reading the constraint would be two domain-scoped constraints with much lower extraction in the ritual domain. This reading attributes the change to the decree and therefore treats the coercion as load-bearing.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_contest_location, conceptual, 'Which reading of the kernel the Meiji evidence supports.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Was the suppression holding the solar calendar in place structural (police, schools, military, fiscal necessity) or internalized by the rural population?',
    'Post-relaxation trajectory: lunar practice persisted for decades after active festival policing eased. Village diaries, festival dates, and household almanacs would settle whether people believed the solar calendar was obligatory or merely complied where the state could see.',
    'If internalized, effective suppression is higher than the scalar suggests and the double life is transitional; if structural, the double life is a stable equilibrium sustained by administrative dominance, matching this reading''s expected delta.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural vs internalized suppression in rural compliance.').

omega_variable(
    calendar_convention_vs_astronomical_standard,
    'Is the coordination good the solar alignment (an astronomical fact) or the mere sharing of one calendar (a convention)?',
    'Counterfactual: a unified Japanese calendar reconciled to the Gregorian by intercalation would deliver most trade and administrative coordination. If so, the specific Gregorian form is convention rather than necessity.',
    'If convention, the ''collective benefit'' attaches to standardization in general and the state''s choice of the Gregorian form is an exercise of authority beyond coordination; if astronomical, the decree merely ratifies a natural standard and the case for mountain-like naturalness strengthens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(calendar_convention_vs_astronomical_standard, conceptual, 'Whether the reform''s benefit is standardization or the Gregorian form.').

omega_variable(
    double_life_stability,
    'Is the coexistence of official solar and private lunar time a stable equilibrium or a transitional phase ending in full adoption?',
    'Long-run observance data: the persistence of lunar festival and mortuary dates in rural Japan across the twentieth century, after enforcement ended.',
    'If stable, the constraint never governed the whole practice and its comprehensive claim is theatrical; if transitional, the long-run extraction was effectively higher and this reading''s account is vindicated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(double_life_stability, empirical, 'Stable double life vs transitional adoption.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(legitimacy_of_practice_standardization__exogenous_override_reading, 1873, 1930).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(legi_tr_t1873, legitimacy_of_practice_standardization__exogenous_override_reading, theater_ratio, 1873, 0.22).
narrative_ontology:measurement(legi_tr_t1880, legitimacy_of_practice_standardization__exogenous_override_reading, theater_ratio, 1880, 0.3).
narrative_ontology:measurement(legi_tr_t1890, legitimacy_of_practice_standardization__exogenous_override_reading, theater_ratio, 1890, 0.35).
narrative_ontology:measurement(legi_tr_t1900, legitimacy_of_practice_standardization__exogenous_override_reading, theater_ratio, 1900, 0.4).
narrative_ontology:measurement(legi_tr_t1910, legitimacy_of_practice_standardization__exogenous_override_reading, theater_ratio, 1910, 0.44).
narrative_ontology:measurement(legi_tr_t1920, legitimacy_of_practice_standardization__exogenous_override_reading, theater_ratio, 1920, 0.47).
narrative_ontology:measurement(legi_tr_t1930, legitimacy_of_practice_standardization__exogenous_override_reading, theater_ratio, 1930, 0.48).

% Extraction over time
narrative_ontology:measurement(legi_be_t1873, legitimacy_of_practice_standardization__exogenous_override_reading, base_extractiveness, 1873, 0.62).
narrative_ontology:measurement(legi_be_t1880, legitimacy_of_practice_standardization__exogenous_override_reading, base_extractiveness, 1880, 0.61).
narrative_ontology:measurement(legi_be_t1890, legitimacy_of_practice_standardization__exogenous_override_reading, base_extractiveness, 1890, 0.58).
narrative_ontology:measurement(legi_be_t1900, legitimacy_of_practice_standardization__exogenous_override_reading, base_extractiveness, 1900, 0.56).
narrative_ontology:measurement(legi_be_t1910, legitimacy_of_practice_standardization__exogenous_override_reading, base_extractiveness, 1910, 0.55).
narrative_ontology:measurement(legi_be_t1920, legitimacy_of_practice_standardization__exogenous_override_reading, base_extractiveness, 1920, 0.54).
narrative_ontology:measurement(legi_be_t1930, legitimacy_of_practice_standardization__exogenous_override_reading, base_extractiveness, 1930, 0.54).

% Suppression requirement over time
narrative_ontology:measurement(legi_su_t1873, legitimacy_of_practice_standardization__exogenous_override_reading, suppression_requirement, 1873, 0.72).
narrative_ontology:measurement(legi_su_t1880, legitimacy_of_practice_standardization__exogenous_override_reading, suppression_requirement, 1880, 0.78).
narrative_ontology:measurement(legi_su_t1890, legitimacy_of_practice_standardization__exogenous_override_reading, suppression_requirement, 1890, 0.75).
narrative_ontology:measurement(legi_su_t1900, legitimacy_of_practice_standardization__exogenous_override_reading, suppression_requirement, 1900, 0.72).
narrative_ontology:measurement(legi_su_t1910, legitimacy_of_practice_standardization__exogenous_override_reading, suppression_requirement, 1910, 0.7).
narrative_ontology:measurement(legi_su_t1920, legitimacy_of_practice_standardization__exogenous_override_reading, suppression_requirement, 1920, 0.69).
narrative_ontology:measurement(legi_su_t1930, legitimacy_of_practice_standardization__exogenous_override_reading, suppression_requirement, 1930, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(legitimacy_of_practice_standardization__exogenous_override_reading, information_standard).
narrative_ontology:affects_constraint(legitimacy_of_practice_standardization__exogenous_override_reading, dual_practice_equilibrium_reading).
narrative_ontology:affects_constraint(legitimacy_of_practice_standardization__exogenous_override_reading, endogenous_displacement_reading).

% DUAL FORMULATION NOTE:
% The three constraints are readings of one kernel (legitimacy_of_practice_standardization), decomposed per the Îµ-invariance principle: the same Meiji evidence sustains different Îµ values depending on where legitimacy is located. This reading's exogenous attribution keeps the coercion load-bearing; the dual-practice reading would split the constraint into domain-scoped halves with lower ritual-domain extraction; the endogenous reading would lower Îµ by attributing adoption to utility.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
