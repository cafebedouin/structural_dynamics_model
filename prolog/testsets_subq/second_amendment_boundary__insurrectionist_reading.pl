% ============================================================================
% CONSTRAINT STORY: second_amendment_boundary__insurrectionist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_second_amendment_boundary__insurrectionist_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: second_amendment_boundary__insurrectionist_reading
 *   human_readable: Second Amendment Boundary - Insurrectionist Reading (armed resistance capacity against tyranny)
 *   domain: legal/political/social
 *
 * SUMMARY:
 *   The Second Amendment boundary is a single constitutional provision read
 *   three ways. This story is the insurrectionist reading: the right exists
 *   to preserve armed resistance capacity against a tyrannical government,
 *   and individual possession is instrumental to the possibility of
 *   overthrow. On this reading the protected domain extends to whatever arms
 *   would matter in a contest with the state - the logical endpoint being
 *   military-grade arms - state disarmament efforts are read as tyranny
 *   precursors rather than ordinary regulation, and the deterrent claim is
 *   offered as legitimacy for the armed citizen and the industry that serves
 *   him. The costs are distributed: civilians present in any armed conflict,
 *   communities already bearing armed violence, and the state's security
 *   apparatus, which the reading names as the tyrant's instrument. The
 *   arrangement is claimed as tangled rope - a genuine constitutional
 *   coordination problem bound together with asymmetric benefit and real
 *   victim costs, requiring active enforcement by courts and police.
 *
 * KEY AGENTS:
 *   - - armed_citizens_asserting_deterrent_legitimacy: Primary beneficiary (organized/constrained) - collect the protection and the political standing
 *   - - firearms_and_ammunition_industry: Beneficiary (organized/mobile) - the protected market's material receipt
 *   - - gun_rights_advocacy_organizations: Beneficiary and agenda participant (powerful/mobile) - convert the reading into doctrine
 *   - - state_security_apparatus: Payer (institutional/constrained) - the reading's declared target and the regime's administrator
 *   - - civilians_exposed_to_armed_conflict: Payer (powerless/trapped) - non-party terrain of the theorized conflict
 *   - - residents_of_high_homicide_communities: Payer (powerless/trapped) - continuous exposure to the protected distribution
 *   - - federal_judiciary: Agenda setter (institutional/analytical) - sets the boundary's width
 *   - - constitutional_scholars: Analytical observer (analytical/analytical) - shape which readings are treated as authoritative
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(second_amendment_boundary__insurrectionist_reading, 0.62).
domain_priors:suppression_score(second_amendment_boundary__insurrectionist_reading, 0.66).
domain_priors:theater_ratio(second_amendment_boundary__insurrectionist_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(second_amendment_boundary__insurrectionist_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(second_amendment_boundary__insurrectionist_reading, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(second_amendment_boundary__insurrectionist_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(second_amendment_boundary__insurrectionist_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(second_amendment_boundary__insurrectionist_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(second_amendment_boundary__insurrectionist_reading, tangled_rope).
narrative_ontology:human_readable(second_amendment_boundary__insurrectionist_reading, "Second Amendment Boundary - Insurrectionist Reading (armed resistance capacity against tyranny)").
narrative_ontology:topic_domain(second_amendment_boundary__insurrectionist_reading, "legal/political/social").

domain_priors:requires_active_enforcement(second_amendment_boundary__insurrectionist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(second_amendment_boundary__insurrectionist_reading, '14fd2444-70f9-44b7-8ae2-9f11c83bca27').
narrative_ontology:cs_kernel_codification('14fd2444-70f9-44b7-8ae2-9f11c83bca27', fixed_text).
narrative_ontology:cs_authority_grounding('14fd2444-70f9-44b7-8ae2-9f11c83bca27', lineage).
narrative_ontology:cs_interpretation_layer_present('14fd2444-70f9-44b7-8ae2-9f11c83bca27').
narrative_ontology:cs_reading_relation('14fd2444-70f9-44b7-8ae2-9f11c83bca27', second_amendment_boundary__individual_right_reading, coexists_with).
narrative_ontology:cs_reading_relation('14fd2444-70f9-44b7-8ae2-9f11c83bca27', second_amendment_boundary__militia_conditioned_reading, influences).
narrative_ontology:cs_axiom('14fd2444-70f9-44b7-8ae2-9f11c83bca27', foundational, resistance_to_tyranny_is_the_rights_core_purpose).
narrative_ontology:cs_axiom_status(resistance_to_tyranny_is_the_rights_core_purpose, holdable).
narrative_ontology:cs_axiom_grounding('14fd2444-70f9-44b7-8ae2-9f11c83bca27', resistance_to_tyranny_is_the_rights_core_purpose, deontological).
narrative_ontology:cs_axiom('14fd2444-70f9-44b7-8ae2-9f11c83bca27', foundational, individual_possession_is_instrumental_to_collective_overthrow).
narrative_ontology:cs_axiom_status(individual_possession_is_instrumental_to_collective_overthrow, holdable).
narrative_ontology:cs_axiom_grounding('14fd2444-70f9-44b7-8ae2-9f11c83bca27', individual_possession_is_instrumental_to_collective_overthrow, instrumental).
narrative_ontology:cs_axiom('14fd2444-70f9-44b7-8ae2-9f11c83bca27', secondary, military_grade_parity_belongs_to_the_protected_domain).
narrative_ontology:cs_axiom_status(military_grade_parity_belongs_to_the_protected_domain, holdable).
narrative_ontology:cs_axiom_grounding('14fd2444-70f9-44b7-8ae2-9f11c83bca27', military_grade_parity_belongs_to_the_protected_domain, instrumental).
narrative_ontology:cs_reference_frame('14fd2444-70f9-44b7-8ae2-9f11c83bca27', armed_people_as_sovereign_check).
narrative_ontology:cs_drift_state('14fd2444-70f9-44b7-8ae2-9f11c83bca27', contemporary_standing_army_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('14fd2444-70f9-44b7-8ae2-9f11c83bca27', '').
narrative_ontology:cs_kernel_id(second_amendment_boundary__insurrectionist_reading, second_amendment_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(second_amendment_boundary__insurrectionist_reading, armed_citizens_asserting_deterrent_legitimacy).
narrative_ontology:constraint_beneficiary(second_amendment_boundary__insurrectionist_reading, firearms_and_ammunition_industry).
narrative_ontology:constraint_beneficiary(second_amendment_boundary__insurrectionist_reading, gun_rights_advocacy_organizations).
narrative_ontology:constraint_victim(second_amendment_boundary__insurrectionist_reading, state_security_apparatus).
narrative_ontology:constraint_victim(second_amendment_boundary__insurrectionist_reading, civilians_exposed_to_armed_conflict).
narrative_ontology:constraint_victim(second_amendment_boundary__insurrectionist_reading, residents_of_high_homicide_communities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Own firearms as a claimed check on government and as self-defense, and hold that the boundary protects that possession. They collect the legal protection and the political standing it confers, but they remain subject to the same state's courts, police, and military. Exit would mean disarmament, which they experience as loss of the capacity the right names.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__insurrectionist_reading, armed_citizens_asserting_deterrent_legitimacy, beneficiary,
    organized, generational, constrained, national).

% Manufactures and sells the arms whose possession the boundary protects. The protected domain is a legal shield around its market; regulation is its main constraint and boundary litigation is its main risk. It can move capital and production, and it does not carry the violence costs its products impose.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__insurrectionist_reading, firearms_and_ammunition_industry, beneficiary,
    organized, biographical, mobile, national).

% Litigates, lobbies, and converts the reading into doctrine, judicial appointments, and legislation. It collects membership, funding, and political influence from the constraint's existence. It sets much of the framing but does not itself bear the physical risk of the conflict it theorizes.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__insurrectionist_reading, gun_rights_advocacy_organizations, beneficiary,
    powerful, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(second_amendment_boundary__insurrectionist_reading, gun_rights_advocacy_organizations, agenda_setter).

% Comprises federal, state, and local agencies that police firearms, prevent political violence, and hold the state's actual force. The boundary limits its capacity to disarm or preempt armed organizing, and the reading names it as the tyrant's instrument. It also administers the regulatory regime the same boundary constrains, so it loses or gains with the boundary's width depending on which function is measured.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__insurrectionist_reading, state_security_apparatus, payer,
    institutional, generational, constrained, national).

% Would be present in any armed conflict the reading theorizes without being a party to it. They do not decide whether the insurrection scenario happens, and their homes, bodies, and neighborhoods are its terrain. The boundary protects the arms used near them; the only exit is flight from place.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__insurrectionist_reading, civilians_exposed_to_armed_conflict, payer,
    powerless, immediate, trapped, local).

% Live where the protected arms circulate most densely outside any conflict scenario, bearing ordinary homicide, injury, and policing costs. They have the least voice in constitutional litigation and the least mobility. Their costs are paid continuously and in the present, not hypothetically.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__insurrectionist_reading, residents_of_high_homicide_communities, payer,
    powerless, biographical, trapped, local).

% Interprets the boundary and thereby sets its width. It administers the constraint's meaning and collects institutional authority from doing so, but it neither carries the arms risk nor bears the disarmament cost. Its members hold lifetime tenure and can observe the whole structure from outside the exposure.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__insurrectionist_reading, federal_judiciary, agenda_setter,
    institutional, generational, analytical, national).

% Analyze the kernel and its readings without collecting the arms protection or bearing the violence costs. Their work shapes which readings are treated as authoritative, but they pay none of the price of any reading's operation.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__insurrectionist_reading, constitutional_scholars, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(second_amendment_boundary__insurrectionist_reading, firearms_and_ammunition_industry).
narrative_ontology:fixing_cost_class(second_amendment_boundary__insurrectionist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles a real background question of republican order: who holds what force, and how a government that turns tyrannical can be displaced when the monopolist on force decides when it must go. It also coordinates local defense and, in the reading's own logic, makes deterrence credible by distributing arms broadly rather than concentrating them.
% TRANSFER_FUNCTION: Legally, it moves a claim over the use of force from the state's regulatory monopoly to individual holders, and in the reading's logic transfers the ultimate veto over government from the standing apparatus to the armed people. Materially, it transfers market demand and legal protection to the firearms industry, political capital to advocacy organizations, and physical risk to unarmed civilians and to communities already exposed to arms.
% ABSENT_VOICES: The people who would be shot in the conflict the reading theorizes: the unarmed, members of politically disfavored groups, and civilians in the neighborhoods where any armed mobilization would occur. They hold no seat in the doctrinal contest that defines the boundary, and the reading treats them as the object of resistance rather than as parties to it. Foreign civilians harmed by privately sourced arms are absent from the frame entirely.
% DISAPPEARANCE_RATIONALE: The arms market, the advocacy network, and the constitutional-litigation apparatus are all organized around this boundary, and federal and state regulation would expand immediately if it vanished. The material capacity for the overthrow scenario would barely change, however: the state's military advantage does not depend on the Second Amendment. What depends on the boundary is the political and legal arrangement, not the revolutionary one.
% FOUNDING_PROBLEM: A republic that must raise an army to survive can be destroyed by that army; the founders needed security without a standing force capable of becoming the instrument of tyranny.
% FOUNDING_PROBLEM_CORROBORATION: Founding-era texts and the Federalist/Anti-Federalist debate attest the standing-army concern from outside any modern arms lobby, and Heller's majority recounts it. Whether the problem remains live is not corroborated: civil-military scholars and military professionals generally describe a professional standing force that citizen arms do not constrain, while armed-citizen advocates and some constitutional scholars attest it is still live. No independent body corroborates the claim that individual possession now checks the federal government.
narrative_ontology:disappearance_verdict(second_amendment_boundary__insurrectionist_reading, world_rearranges).
narrative_ontology:founding_problem_status(second_amendment_boundary__insurrectionist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(second_amendment_boundary__insurrectionist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(second_amendment_boundary__insurrectionist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(second_amendment_boundary__insurrectionist_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(second_amendment_boundary__insurrectionist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(second_amendment_boundary__insurrectionist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(second_amendment_boundary__insurrectionist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.62: the boundary protects a real capacity (self-defense, a check on police and federal power) but its operation distributes substantial cost onto non-parties and shields a market. It is not near 1 because the protective function is genuine and widely shared; it is not near 0 because the victims are real and powerless. Suppression 0.66: constitutional entrenchment is itself a foreclosure device - it removes disarmament from ordinary legislative choice - and the coercive apparatus around the boundary operates in both directions. Theater 0.45: the revolutionary-militia frame is largely ceremonial in a nuclear-armed state, but not entirely, since armed mobilization does constrain police practice and matters more in weaker states. Accessibility collapse 0.50 and resistance 0.58: the sibling readings remain live and well funded and gun-control litigation is continuous, so alternatives have not collapsed. The claim (tangled rope) and the metrics were authored independently; if the engine computes a different type from these metrics, that divergence is the measurement, not an error. Temporal grid: one shared grid (1791, 1868, 1934, 1968, 2008, 2024) is authored for all three tracked metrics so that no metric is sampled on a different clock. base_extractiveness rises from a low-arms, low-state-capacity early republic through civil war and the urban-violence era to a record-production present. theater_ratio rises as the militia frame decouples from the actual military order. suppression_requirement rises with the regulatory state, dips as Heller and Bruen narrowed the constitutional space for regulation, and recovers as states re-regulated under the historical-tradition method.
 *
 * PERSPECTIVAL GAP:
 *   The agenda-setter seat sees a legal boundary whose width is its own interpretive product and collects authority from administering it. The payer seats diverge sharply among themselves: the state security apparatus is an institutional actor that loses legal capacity while retaining the actual monopoly on heavy force, whereas civilians and high-homicide residents are powerless and trapped, bearing physical risk without any part in the doctrinal contest. The beneficiary seats are organized and mobile enough to convert the constraint into standing, market, and political capital. The engine computes these seats differently because their power, exit options, and declared positions differ - not because the narrative assigns them different types.
 *
 * DIRECTIONALITY LOGIC:
 *   The declared beneficiaries are the three seats that collect from the boundary: armed citizens (protection plus political standing), manufacturers and sellers (a legally shielded market), and advocacy organizations (influence). The declared victims are the three seats that bear its costs: the state security apparatus, whose regulatory and disarmament capacity the boundary curtails and which the reading names as the tyrant's instrument; civilians exposed to armed conflict, unprotected third parties; and high-homicide residents, continuously exposed to the protected distribution. The derivation would place every institutional agent near the target end because the security apparatus is declared a victim, but the same power atom covers the judiciary, which is a structural administrator rather than a target. The institutional override to 0.45 corrects that flattening: the institutional seat's relationship is genuinely split, mildly beneficiary-leaning overall because courts both administer the boundary and draw authority from it.
 *
 * MANDATROPHY ANALYSIS:
 *   The boundary's founding function was to secure the commonwealth against a standing army by relying on the citizen soldiery. That function is dead as a military matter: the National Guard is a state-controlled reserve and the federal government holds a force no armed population could contest. What persists is a right repurposed to individual self-defense plus a resistance rhetoric that no longer describes the material relation - which is why the theater ratio is authored at 0.45 rather than near zero. The R5 interview records founding_problem_status as contested rather than dead because the arrangement still does real work (arms regulation, self-defense, political identity) even where the founding justification has lapsed. The mismatch consumer reads status against disappearance_verdict; with contested and world_rearranges no capture flag is asserted, and the deterrent-efficacy omega carries the unresolved part rather than this prose resolving it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contribution,
    'How much of this constraint''s extraction and victim structure belongs to the insurrectionist reading specifically rather than to the shared Second Amendment kernel?',
    'Compare against second_amendment_boundary__individual_right_reading and second_amendment_boundary__militia_conditioned_reading on the same structural data; the delta in protected domain (military-grade arms), victim set, and directionality isolates the reading''s contribution from the kernel''s.',
    'If the delta is small, the extraction belongs to the constitutional boundary itself rather than to the insurrectionist gloss; if large, the reading''s extension of the protected domain to military-grade arms is what concentrates the costs.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contribution, conceptual, 'Attribution of measured extraction between the shared kernel and this reading.').

omega_variable(
    deterrent_efficacy,
    'Does a broadly armed citizenry actually deter or displace a tyrannical government, or is the resistance premise a functional myth under modern material conditions?',
    'Comparative evidence from insurgencies and civil-military case studies, counterfactual analysis of the state''s force advantage, and the observed record of armed political violence in high-arms societies.',
    'If the deterrent premise fails empirically, the coordination function collapses and the constraint reads nearer pure extraction at the expense of civilians; if it holds even weakly, a real coordination benefit offsets part of the extractiveness.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(deterrent_efficacy, empirical, 'Whether an armed citizenry checks or displaces government.').

omega_variable(
    military_grade_arms_boundary,
    'Does the insurrectionist premise logically include military-grade arms (artillery, aircraft, drones) within the protected domain, or stop at small arms?',
    'Doctrinal analysis of Heller''s ''dangerous and unusual'' carve-out against the reading''s own premise: if the purpose is parity with the state, a small-arms-only protection defeats the purpose it names.',
    'If military-grade arms are included, the protected domain widens, victim exposure rises, and the state security apparatus becomes a full structural target; if not, the reading is internally weaker and the deterrent claim more theatrical.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(military_grade_arms_boundary, conceptual, 'Where the reading''s logical endpoint stops.').

omega_variable(
    armed_conflict_casualty_attribution,
    'In the armed conflict the reading theorizes, who actually bears the casualties: the state security apparatus, or the unarmed and politically disfavored?',
    'Historical data from civil conflicts on combatant-to-civilian casualty ratios and on victim selection during armed insurrection.',
    'If civilians bear most casualties, weight shifts from the state apparatus to the powerless in the victim set, raising effective extraction on the victim seat and making the beneficiary claim harder to sustain.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(armed_conflict_casualty_attribution, empirical, 'Distribution of the insurrection scenario''s costs.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(second_amendment_boundary__insurrectionist_reading, 1791, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(seco_tr_t1791, second_amendment_boundary__insurrectionist_reading, theater_ratio, 1791, 0.15).
narrative_ontology:measurement(seco_tr_t1868, second_amendment_boundary__insurrectionist_reading, theater_ratio, 1868, 0.3).
narrative_ontology:measurement(seco_tr_t1934, second_amendment_boundary__insurrectionist_reading, theater_ratio, 1934, 0.35).
narrative_ontology:measurement(seco_tr_t1968, second_amendment_boundary__insurrectionist_reading, theater_ratio, 1968, 0.4).
narrative_ontology:measurement(seco_tr_t2008, second_amendment_boundary__insurrectionist_reading, theater_ratio, 2008, 0.45).
narrative_ontology:measurement(seco_tr_t2024, second_amendment_boundary__insurrectionist_reading, theater_ratio, 2024, 0.45).

% Extraction over time
narrative_ontology:measurement(seco_be_t1791, second_amendment_boundary__insurrectionist_reading, base_extractiveness, 1791, 0.2).
narrative_ontology:measurement(seco_be_t1868, second_amendment_boundary__insurrectionist_reading, base_extractiveness, 1868, 0.38).
narrative_ontology:measurement(seco_be_t1934, second_amendment_boundary__insurrectionist_reading, base_extractiveness, 1934, 0.45).
narrative_ontology:measurement(seco_be_t1968, second_amendment_boundary__insurrectionist_reading, base_extractiveness, 1968, 0.55).
narrative_ontology:measurement(seco_be_t2008, second_amendment_boundary__insurrectionist_reading, base_extractiveness, 2008, 0.58).
narrative_ontology:measurement(seco_be_t2024, second_amendment_boundary__insurrectionist_reading, base_extractiveness, 2024, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(seco_su_t1791, second_amendment_boundary__insurrectionist_reading, suppression_requirement, 1791, 0.2).
narrative_ontology:measurement(seco_su_t1868, second_amendment_boundary__insurrectionist_reading, suppression_requirement, 1868, 0.38).
narrative_ontology:measurement(seco_su_t1934, second_amendment_boundary__insurrectionist_reading, suppression_requirement, 1934, 0.52).
narrative_ontology:measurement(seco_su_t1968, second_amendment_boundary__insurrectionist_reading, suppression_requirement, 1968, 0.62).
narrative_ontology:measurement(seco_su_t2008, second_amendment_boundary__insurrectionist_reading, suppression_requirement, 2008, 0.58).
narrative_ontology:measurement(seco_su_t2024, second_amendment_boundary__insurrectionist_reading, suppression_requirement, 2024, 0.66).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(second_amendment_boundary__insurrectionist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(second_amendment_boundary__insurrectionist_reading, second_amendment_boundary__individual_right_reading).
narrative_ontology:affects_constraint(second_amendment_boundary__insurrectionist_reading, second_amendment_boundary__militia_conditioned_reading).

% DUAL FORMULATION NOTE:
% The second_amendment_boundary kernel decomposes into three readings, each a structurally distinct constraint with its own epsilon, beneficiary/victim structure, and classification: individual_right (broad individual protection, narrow state power), insurrectionist (resistance-capacity purpose, military-grade endpoint), militia_conditioned (collective-defense scope, comprehensive regulation permitted). They are linked as a family; none averages over the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(second_amendment_boundary__insurrectionist_reading, institutional, 0.45).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
