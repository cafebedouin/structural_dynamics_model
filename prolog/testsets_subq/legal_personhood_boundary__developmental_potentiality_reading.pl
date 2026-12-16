% ============================================================================
% CONSTRAINT STORY: legal_personhood_boundary__developmental_potentiality_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_legal_personhood_boundary__developmental_potentiality_reading, []).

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
 *   constraint_id: legal_personhood_boundary__developmental_potentiality_reading
 *   human_readable: Conception-Based Legal Personhood (Developmental Potentiality Reading)
 *   domain: legal/constitutional/rights_theory
 *
 * SUMMARY:
 *   This constraint is the developmental potentiality reading of the legal
 *   personhood boundary: personhood begins at conception, and any being on a
 *   human life trajectory is a rights-bearer. Its structural effect is to
 *   move the conceived entity into the class of legal persons, to subordinate
 *   the pregnant person's autonomy to the rights attributed to that entity,
 *   and to hand the state enforcement authority over pregnancy outcomes. The
 *   reading is generated as ONE reading of the kernel (siblings: restrictive
 *   anthropocentric and functional capacity); the contest is not folded into
 *   this constraint's epsilon. The reading's own tradition grounds it in
 *   natural law and in constitutional text ('persons' in the Fourteenth
 *   Amendment); its critics ground it in a history of pregnancy regulation.
 *   Metrics are authored as descriptively true of the legal arrangement,
 *   independently of the claim.
 *
 * KEY AGENTS:
 *   - human_life_from_conception: declared rights-bearer (powerless, no exit, local) â receives the protection
 *   - pregnant_person: primary target (powerless, constrained exit, national) â bears the costs
 *   - personhood_advocacy_movement: organized beneficiary (organized, mobile) â collects political standing
 *   - personhood_enforcement_state: agenda setter (institutional, arbitrage) â acquires authority over pregnancy outcomes
 *   - reproductive_healthcare_providers: target (moderate, constrained) â carries criminal and civil exposure
 *   - embryo_ivf_and_research_participants: target (moderate, constrained) â embryo practices reclassified
 *   - constitutional_courts: analytical observer (institutional, analytical) â interprets the boundary
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(legal_personhood_boundary__developmental_potentiality_reading, 0.72).
domain_priors:suppression_score(legal_personhood_boundary__developmental_potentiality_reading, 0.78).
domain_priors:theater_ratio(legal_personhood_boundary__developmental_potentiality_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(legal_personhood_boundary__developmental_potentiality_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(legal_personhood_boundary__developmental_potentiality_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(legal_personhood_boundary__developmental_potentiality_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(legal_personhood_boundary__developmental_potentiality_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(legal_personhood_boundary__developmental_potentiality_reading, resistance, 0.68).

% --- Constraint claim ---
narrative_ontology:constraint_claim(legal_personhood_boundary__developmental_potentiality_reading, tangled_rope).
narrative_ontology:human_readable(legal_personhood_boundary__developmental_potentiality_reading, "Conception-Based Legal Personhood (Developmental Potentiality Reading)").
narrative_ontology:topic_domain(legal_personhood_boundary__developmental_potentiality_reading, "legal/constitutional/rights_theory").

domain_priors:requires_active_enforcement(legal_personhood_boundary__developmental_potentiality_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(legal_personhood_boundary__developmental_potentiality_reading, '442c43d5-9081-4f43-bf51-e9bb82169d1d').
narrative_ontology:cs_kernel_codification('442c43d5-9081-4f43-bf51-e9bb82169d1d', formalized).
narrative_ontology:cs_authority_grounding('442c43d5-9081-4f43-bf51-e9bb82169d1d', lineage).
narrative_ontology:cs_interpretation_layer_present('442c43d5-9081-4f43-bf51-e9bb82169d1d').
narrative_ontology:cs_reading_relation('442c43d5-9081-4f43-bf51-e9bb82169d1d', legal_personhood_boundary__restrictive_anthropocentric_reading, forecloses).
narrative_ontology:cs_reading_relation('442c43d5-9081-4f43-bf51-e9bb82169d1d', legal_personhood_boundary__functional_capacity_reading, influences).
narrative_ontology:cs_axiom('442c43d5-9081-4f43-bf51-e9bb82169d1d', foundational, potentiality_confers_personhood_at_conception).
narrative_ontology:cs_axiom_status(potentiality_confers_personhood_at_conception, holdable).
narrative_ontology:cs_axiom_grounding('442c43d5-9081-4f43-bf51-e9bb82169d1d', potentiality_confers_personhood_at_conception, deontological).
narrative_ontology:cs_axiom('442c43d5-9081-4f43-bf51-e9bb82169d1d', secondary, prenatal_personhood_limits_gestational_autonomy).
narrative_ontology:cs_axiom_status(prenatal_personhood_limits_gestational_autonomy, holdable).
narrative_ontology:cs_axiom_grounding('442c43d5-9081-4f43-bf51-e9bb82169d1d', prenatal_personhood_limits_gestational_autonomy, deontological).
narrative_ontology:cs_axiom('442c43d5-9081-4f43-bf51-e9bb82169d1d', secondary, quickening_marks_the_ensoulment_threshold).
narrative_ontology:cs_axiom_status(quickening_marks_the_ensoulment_threshold, overridden).
narrative_ontology:cs_axiom_grounding('442c43d5-9081-4f43-bf51-e9bb82169d1d', quickening_marks_the_ensoulment_threshold, theological).
narrative_ontology:cs_reference_frame('442c43d5-9081-4f43-bf51-e9bb82169d1d', conception_grounded_moral_personhood).
narrative_ontology:cs_drift_state('442c43d5-9081-4f43-bf51-e9bb82169d1d', contemporary_post_dobbs_biomedical_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('442c43d5-9081-4f43-bf51-e9bb82169d1d', '').
narrative_ontology:cs_kernel_id(legal_personhood_boundary__developmental_potentiality_reading, legal_personhood_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(legal_personhood_boundary__developmental_potentiality_reading, human_life_from_conception).
narrative_ontology:constraint_beneficiary(legal_personhood_boundary__developmental_potentiality_reading, personhood_advocacy_movement).
narrative_ontology:constraint_victim(legal_personhood_boundary__developmental_potentiality_reading, pregnant_person).
narrative_ontology:constraint_victim(legal_personhood_boundary__developmental_potentiality_reading, reproductive_healthcare_providers).
narrative_ontology:constraint_victim(legal_personhood_boundary__developmental_potentiality_reading, embryo_ivf_and_research_participants).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The conceived entity from fertilization onward, treated by this reading as a full rights-bearer. It has no voice, no capacity to act, and no way to assert or waive the rights attributed to it; lawyers, guardians, relatives, and the state speak in its name. Its interests are defined by others, and it cannot exit the legal status imposed on it. Protection and legal standing flow to it from the arrangement.
narrative_ontology:constraint_stakeholder(legal_personhood_boundary__developmental_potentiality_reading, human_life_from_conception, beneficiary,
    powerless, immediate, trapped, local).

% Carries the pregnancy and the legal exposure. Under personhood rules her medical decisions, travel, and pregnancy outcomes become subject to state oversight: abortion is restricted, miscarriage may be investigated, and her body is treated as the environment of another rights-bearer. She can sometimes travel or seek care in another jurisdiction, but cost, custody, immigration status, age, and employment constrain that; in her home jurisdiction the practical option set narrows toward continuing the pregnancy.
narrative_ontology:constraint_stakeholder(legal_personhood_boundary__developmental_potentiality_reading, pregnant_person, payer,
    powerless, biographical, constrained, national).

% Legal foundations, activists, and religious-liberty organizations that drafted the reading, litigated for it, and fund it. It does not administer the resulting statutes but collects moral standing, donations, and political influence as they expand, and it moves between model statutes, state ballot campaigns, and federal strategy.
narrative_ontology:constraint_stakeholder(legal_personhood_boundary__developmental_potentiality_reading, personhood_advocacy_movement, beneficiary,
    organized, generational, mobile, national).

% Legislatures, attorneys general, and agencies that enact and enforce personhood provisions, fetal homicide law, and child-welfare oversight of pregnancy. It acquires jurisdiction over pregnancy outcomes, decides which cases to prosecute, and shapes what counts as evidence of harm to the conceived entity. It can shift resources between jurisdictions and chooses where to test the reading.
narrative_ontology:constraint_stakeholder(legal_personhood_boundary__developmental_potentiality_reading, personhood_enforcement_state, agenda_setter,
    institutional, generational, arbitrage, national).

% Obstetricians, maternal-fetal medicine specialists, and abortion providers who must decide whether a given intervention serves the pregnant patient or risks liability for harming the conceived entity. In ectopic pregnancy, hemorrhage, or fetal anomaly they consult lawyers before acting. Exposure ranges from civil suit to felony prosecution; they can relocate to permissive jurisdictions or leave practice, but the patient cannot be relocated with the decision.
narrative_ontology:constraint_stakeholder(legal_personhood_boundary__developmental_potentiality_reading, reproductive_healthcare_providers, payer,
    moderate, biographical, constrained, national).

% Fertility patients, embryologists, and research programs whose stored embryos become legal subjects. Cryopreservation, discard, donation, and preimplantation testing become legally hazardous, and clinics pause services when a court treats embryos as children. They can move embryos across state lines or relocate, but the legal character of the embryo travels with the embryo.
narrative_ontology:constraint_stakeholder(legal_personhood_boundary__developmental_potentiality_reading, embryo_ivf_and_research_participants, payer,
    moderate, biographical, constrained, national).

% Interpret the boundary text: whether the Fourteenth Amendment's 'persons' includes the unborn, whether personhood is a political question, and how state enactments interact with federal rights. They receive briefs from the other seats, decide whether the reading governs, and neither collect from nor pay for the arrangement.
narrative_ontology:constraint_stakeholder(legal_personhood_boundary__developmental_potentiality_reading, constitutional_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(legal_personhood_boundary__developmental_potentiality_reading, personhood_enforcement_state).
narrative_ontology:fixing_cost_class(legal_personhood_boundary__developmental_potentiality_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a single boundary rule for legal personhood so courts, legislatures, families, and property and criminal law can decide who holds rights, and asserts a protective claim over human life from its earliest stage.
% TRANSFER_FUNCTION: Moves gestational autonomy and bodily risk from the pregnant person to state supervision and to the conceived entity's asserted interests; the state gains authority over pregnancy outcomes and the advocacy coalition gains political standing.
% ABSENT_VOICES: The pregnant person, who bears the costs but is often not a party when the state or a guardian speaks for the conceived entity; the conceived entity, which has no voice at all; and fertility patients and researchers, whose embryo-related practices are reclassified without their participation.
% DISAPPEARANCE_RATIONALE: If the conception boundary vanished overnight, abortion regulation, fetal homicide law, IVF and embryo research, inheritance, child welfare, and criminal liability around pregnancy would reorganize around a different boundary. The personhood movement would lose its legal anchor, embryo services would resume, and pregnant persons' exposure to state oversight would collapse. The moral question would not vanish; the legal arrangement would.
% FOUNDING_PROBLEM: Legal systems need a boundary for who counts as a rights-bearer, and the reading's founders held that human life at conception already bears the full moral claim the law must protect; the boundary rule and the protective claim were built together.
% FOUNDING_PROBLEM_CORROBORATION: The personhood movement and natural-law jurists attest the protective problem from inside the benefiting parties. Outside them, historians of the abortion conflict trace a different genealogy (nineteenth-century medical licensing, Comstock morality law, eugenics), reproductive-rights litigators attest that the arrangement's operative function is control of pregnancy, and constitutional courts have repeatedly declined to adopt the boundary (Roe, Casey; Dobbs returned it to the political branches without endorsing it). No seat outside the beneficiaries attests that the founding problem is being solved as stated.
narrative_ontology:disappearance_verdict(legal_personhood_boundary__developmental_potentiality_reading, world_rearranges).
narrative_ontology:founding_problem_status(legal_personhood_boundary__developmental_potentiality_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(legal_personhood_boundary__developmental_potentiality_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(legal_personhood_boundary__developmental_potentiality_reading, 'none', 1).
narrative_ontology:epsilon_provenance(legal_personhood_boundary__developmental_potentiality_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(legal_personhood_boundary__developmental_potentiality_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(legal_personhood_boundary__developmental_potentiality_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(legal_personhood_boundary__developmental_potentiality_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as descriptively true of the legal arrangement, not tuned to the claimed type. Extractiveness (0.72) and suppression (0.78) are high because the arrangement reaches into medical decisions and pregnancy outcomes and is backed by criminal and civil liability; resistance (0.68) is high because the cost-bearers and their providers actively contest it; accessibility collapse (0.6) is partial because other jurisdictions and cross-border options remain open for some; theater (0.38) is moderate because a real boundary function coexists with expressive legislation that is never enforced. The interval 0-60 maps to c. 1965-2025 at one unit per year and traces one full institutional cycle: pre-Roe criminal enforcement (high suppression), legal repudiation and dormancy (low suppression, high theater while repeated personhood amendments fail), revival through fetal homicide law, and post-Dobbs enforcement hardening. All three series are authored on one shared grid (0, 10, 20, 30, 40, 50, 57, 60) so no metric is backfilled from its end-state. The claim (tangled rope) and the metrics are independent: the claim records that a genuine boundary-coordination function exists alongside asymmetric extraction; the metrics record how extractive the arrangement actually is.
 *
 * PERSPECTIVAL GAP:
 *   From the movement's seat the arrangement is a protective boundary that finally recognizes the personhood of the unborn. From the pregnant person's seat it is an apparatus that converts her body into a legally supervised environment. From the provider's seat it is a liability regime that turns ordinary obstetric judgment into legal risk. From the court's seat it is a contested boundary question. The conceived entity and the pregnant person are both powerless, yet they sit on opposite sides of the directionality spectrum: one receives the protection, the other bears it.
 *
 * DIRECTIONALITY LOGIC:
 *   The conceived entity and the advocacy movement are declared beneficiaries and sit near the beneficiary end: protection and political standing flow to them. The pregnant person, the providers, and the embryo-related participants are declared victims and sit near the target end: they bear the costs, and exit is constrained rather than open. The state is an agenda setter that gains jurisdiction, and the courts are an analytical seat. No overrides are authored because the beneficiary/victim declarations plus exit options already produce the correct directionality for each seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The boundary-setting mandate is live: legal systems still need a rule for who counts as a person. The protective mandate is contested: the regimes that protect the conceived entity in utero generally do not support it after birth, which suggests the arrangement's operative function may be the regulation of pregnancy rather than the welfare of the entity. Claiming tangled rope rather than pure coordination keeps the genuine boundary function visible; claiming tangled rope rather than pure extraction keeps the asymmetry between the powerless pregnant person and institutional enforcement visible. The coordination type is identity coordination because the arrangement maintains membership claims in the moral community; that complexity is genuine, but it does not make the asymmetric extraction from pregnant persons any less real. The engine computes per-seat types from the structural data and may locate some seats nearer the extraction end; that divergence between the claim and the computed seat types is the measurement, not an error.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the legal_personhood_boundary kernel. Where exactly do the sibling readings diverge from it structurally?',
    'Compare the three readings'' victim sets, authority allocations, and boundary criteria: if they diverge only in enforcement intensity they are variants; if the victim set or the boundary criterion differs, they are separate constraints.',
    'If the divergence is located at the victim-set boundary (the conceived entity enters the rights-bearing class here but not in the siblings), the readings are fully separate constraints with separate epsilons; if it is located only at enforcement, this reading is a variant of the restrictive reading.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: this is the developmental potentiality reading; siblings are restrictive anthropocentric and functional capacity.').

omega_variable(
    moral_status_of_the_conceived_entity,
    'Does the conceived entity have interests that can be represented, or is its personhood a status projected onto it by adult institutions?',
    'Compare how the entity''s interests are actually determined in litigation: who is appointed to speak for it, how conflicts between it and the pregnant person are adjudicated, and whether outcomes track its welfare or the institutions'' agendas.',
    'If its interests are entirely projected, the beneficiary seat is nominal and the real beneficiaries are the institutions asserting the rights; the extraction from the pregnant person would then be pure rather than hybrid.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(moral_status_of_the_conceived_entity, conceptual, 'Whether the conceived entity''s beneficiary seat is substantive or nominal.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is the suppression borne by pregnant persons primarily structural (law, prosecution, custody) or internalized (maternal norms, shame, identity)?',
    'Post-exit suppression trajectory: compare jurisdictions with and without personhood enforcement; if suppression persists in permissive jurisdictions, part of it is internalized.',
    'If internalized, the constraint''s effective suppression is higher than the state-enforcement measure suggests, and removing the legal regime would not restore the option set.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Structural versus internalized suppression of gestational autonomy.').

omega_variable(
    enforcement_authority_versus_protection,
    'Does the state''s enforcement authority over pregnancy outcomes serve the conceived entity''s welfare, or does it primarily serve institutional control of women''s bodies?',
    'Compare maternal and infant outcomes in personhood-enforcing versus permissive jurisdictions, and trace who requests enforcement (physicians, family, agencies) and what outcomes follow.',
    'If enforcement predicts worse maternal and infant outcomes, the coordination story is cover and the constraint is closer to pure extraction; if it predicts better outcomes for both, the protective claim has empirical support.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_authority_versus_protection, empirical, 'Whether enforcement protects the conceived entity or controls the pregnant person.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(legal_personhood_boundary__developmental_potentiality_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(lega_tr_t0, legal_personhood_boundary__developmental_potentiality_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(lega_tr_t10, legal_personhood_boundary__developmental_potentiality_reading, theater_ratio, 10, 0.44).
narrative_ontology:measurement(lega_tr_t20, legal_personhood_boundary__developmental_potentiality_reading, theater_ratio, 20, 0.5).
narrative_ontology:measurement(lega_tr_t30, legal_personhood_boundary__developmental_potentiality_reading, theater_ratio, 30, 0.5).
narrative_ontology:measurement(lega_tr_t40, legal_personhood_boundary__developmental_potentiality_reading, theater_ratio, 40, 0.45).
narrative_ontology:measurement(lega_tr_t50, legal_personhood_boundary__developmental_potentiality_reading, theater_ratio, 50, 0.42).
narrative_ontology:measurement(lega_tr_t57, legal_personhood_boundary__developmental_potentiality_reading, theater_ratio, 57, 0.36).
narrative_ontology:measurement(lega_tr_t60, legal_personhood_boundary__developmental_potentiality_reading, theater_ratio, 60, 0.38).

% Extraction over time
narrative_ontology:measurement(lega_be_t0, legal_personhood_boundary__developmental_potentiality_reading, base_extractiveness, 0, 0.58).
narrative_ontology:measurement(lega_be_t10, legal_personhood_boundary__developmental_potentiality_reading, base_extractiveness, 10, 0.38).
narrative_ontology:measurement(lega_be_t20, legal_personhood_boundary__developmental_potentiality_reading, base_extractiveness, 20, 0.34).
narrative_ontology:measurement(lega_be_t30, legal_personhood_boundary__developmental_potentiality_reading, base_extractiveness, 30, 0.36).
narrative_ontology:measurement(lega_be_t40, legal_personhood_boundary__developmental_potentiality_reading, base_extractiveness, 40, 0.42).
narrative_ontology:measurement(lega_be_t50, legal_personhood_boundary__developmental_potentiality_reading, base_extractiveness, 50, 0.45).
narrative_ontology:measurement(lega_be_t57, legal_personhood_boundary__developmental_potentiality_reading, base_extractiveness, 57, 0.6).
narrative_ontology:measurement(lega_be_t60, legal_personhood_boundary__developmental_potentiality_reading, base_extractiveness, 60, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(lega_su_t0, legal_personhood_boundary__developmental_potentiality_reading, suppression_requirement, 0, 0.7).
narrative_ontology:measurement(lega_su_t10, legal_personhood_boundary__developmental_potentiality_reading, suppression_requirement, 10, 0.3).
narrative_ontology:measurement(lega_su_t20, legal_personhood_boundary__developmental_potentiality_reading, suppression_requirement, 20, 0.28).
narrative_ontology:measurement(lega_su_t30, legal_personhood_boundary__developmental_potentiality_reading, suppression_requirement, 30, 0.3).
narrative_ontology:measurement(lega_su_t40, legal_personhood_boundary__developmental_potentiality_reading, suppression_requirement, 40, 0.35).
narrative_ontology:measurement(lega_su_t50, legal_personhood_boundary__developmental_potentiality_reading, suppression_requirement, 50, 0.4).
narrative_ontology:measurement(lega_su_t57, legal_personhood_boundary__developmental_potentiality_reading, suppression_requirement, 57, 0.65).
narrative_ontology:measurement(lega_su_t60, legal_personhood_boundary__developmental_potentiality_reading, suppression_requirement, 60, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(legal_personhood_boundary__developmental_potentiality_reading, identity_coordination).
narrative_ontology:affects_constraint(legal_personhood_boundary__developmental_potentiality_reading, legal_personhood_boundary__restrictive_anthropocentric_reading).
narrative_ontology:affects_constraint(legal_personhood_boundary__developmental_potentiality_reading, legal_personhood_boundary__functional_capacity_reading).

% DUAL FORMULATION NOTE:
% The legal personhood boundary decomposes into three readings of one kernel: developmental potentiality (conception), restrictive anthropocentric (born humans with capacity), and functional capacity (capacity regardless of species). Each reading has its own victim set and its own epsilon; this file is the developmental potentiality reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
