% ============================================================================
% CONSTRAINT STORY: common_article_3_scope__state_centric_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_common_article_3_scope__state_centric_reading, []).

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
 *   constraint_id: common_article_3_scope__state_centric_reading
 *   human_readable: Common Article 3 Scope - State-Centric Threshold Reading
 *   domain: international_humanitarian_law/law_of_armed_conflict
 *
 * SUMMARY:
 *   Common Article 3 of the 1949 Geneva Conventions applies a minimum
 *   humanitarian floor to armed conflict not of an international character.
 *   This story is the state-centric reading of its scope: the article applies
 *   only when a situation meets intensity and organization thresholds, so
 *   low-level violence, riots, gang conflict, and law enforcement operations
 *   fall outside it. Governments are the classification authority and retain
 *   operational discretion; irregular combatants below the threshold are
 *   treated as criminals rather than protected persons. The reading is not
 *   fringe: it tracks the drafting history and much state practice, while the
 *   expansive and customary readings contest it. The interval compresses the
 *   arc from CA3's adoption to the contemporary gray-zone era; time points
 *   are indices rather than calendar dates, and that mapping is an authoring
 *   assumption. The claimed type and the metrics are authored independently:
 *   the claim states my structural judgment, the metrics state what I believe
 *   descriptively true.
 *
 * KEY AGENTS:
 *   - state_parties_to_ca3: Agenda setter (institutional/arbitrage) - classify internal violence and retain the discretion the reading maximizes
 *   - counterinsurgency_security_forces: Beneficiary and partial payer (organized/constrained) - operate under whichever regime the classification selects
 *   - below_threshold_detainees: Primary target (powerless/trapped) - bear the cost of non-application
 *   - irregular_armed_group_members: Target (powerless/trapped) - formally outside the protected set, structurally cost-bearing
 *   - civilians_in_gray_zone_violence: Target (powerless/trapped) - exposed to war-like violence without war's protections
 *   - domestic_courts_and_prosecutors: Secondary administrator (institutional/constrained) - the last practical exit
 *   - icrc: Analytical observer (institutional/analytical) - non-binding interpretive voice
 *   - human_rights_treaty_bodies: Excluded voice (organized/analytical) - would object, cannot decide
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(common_article_3_scope__state_centric_reading, 0.6).
domain_priors:suppression_score(common_article_3_scope__state_centric_reading, 0.75).
domain_priors:theater_ratio(common_article_3_scope__state_centric_reading, 0.52).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(common_article_3_scope__state_centric_reading, extractiveness, 0.6).
narrative_ontology:constraint_metric(common_article_3_scope__state_centric_reading, suppression_requirement, 0.75).
narrative_ontology:constraint_metric(common_article_3_scope__state_centric_reading, theater_ratio, 0.52).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(common_article_3_scope__state_centric_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(common_article_3_scope__state_centric_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(common_article_3_scope__state_centric_reading, tangled_rope).
narrative_ontology:human_readable(common_article_3_scope__state_centric_reading, "Common Article 3 Scope - State-Centric Threshold Reading").
narrative_ontology:topic_domain(common_article_3_scope__state_centric_reading, "international_humanitarian_law/law_of_armed_conflict").

domain_priors:requires_active_enforcement(common_article_3_scope__state_centric_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(common_article_3_scope__state_centric_reading, 'c73c52cd-360a-4c62-a199-3e72d01cdd9b').
narrative_ontology:cs_kernel_codification('c73c52cd-360a-4c62-a199-3e72d01cdd9b', fixed_text).
narrative_ontology:cs_authority_grounding('c73c52cd-360a-4c62-a199-3e72d01cdd9b', practice).
narrative_ontology:cs_interpretation_layer_present('c73c52cd-360a-4c62-a199-3e72d01cdd9b').
narrative_ontology:cs_reading_relation('c73c52cd-360a-4c62-a199-3e72d01cdd9b', common_article_3_scope__expansive_human_rights_reading, forecloses).
narrative_ontology:cs_reading_relation('c73c52cd-360a-4c62-a199-3e72d01cdd9b', common_article_3_scope__icrc_customary_reading, influences).
narrative_ontology:cs_axiom('c73c52cd-360a-4c62-a199-3e72d01cdd9b', foundational, threshold_required_for_ca3_application).
narrative_ontology:cs_axiom_status(threshold_required_for_ca3_application, holdable).
narrative_ontology:cs_axiom_grounding('c73c52cd-360a-4c62-a199-3e72d01cdd9b', threshold_required_for_ca3_application, conventional).
narrative_ontology:cs_axiom('c73c52cd-360a-4c62-a199-3e72d01cdd9b', foundational, law_enforcement_operations_excluded_from_ca3).
narrative_ontology:cs_axiom_status(law_enforcement_operations_excluded_from_ca3, holdable).
narrative_ontology:cs_axiom_grounding('c73c52cd-360a-4c62-a199-3e72d01cdd9b', law_enforcement_operations_excluded_from_ca3, instrumental).
narrative_ontology:cs_axiom('c73c52cd-360a-4c62-a199-3e72d01cdd9b', secondary, belligerency_recognition_required_for_ihl_application).
narrative_ontology:cs_axiom_status(belligerency_recognition_required_for_ihl_application, overridden).
narrative_ontology:cs_axiom_grounding('c73c52cd-360a-4c62-a199-3e72d01cdd9b', belligerency_recognition_required_for_ihl_application, conventional).
narrative_ontology:cs_reference_frame('c73c52cd-360a-4c62-a199-3e72d01cdd9b', intensity_organization_threshold_framework).
narrative_ontology:cs_drift_state('c73c52cd-360a-4c62-a199-3e72d01cdd9b', contemporary_expansive_jurisprudence, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('c73c52cd-360a-4c62-a199-3e72d01cdd9b', '').
narrative_ontology:cs_kernel_id(common_article_3_scope__state_centric_reading, common_article_3_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(common_article_3_scope__state_centric_reading, state_parties_to_ca3).
narrative_ontology:constraint_beneficiary(common_article_3_scope__state_centric_reading, counterinsurgency_security_forces).
narrative_ontology:constraint_victim(common_article_3_scope__state_centric_reading, below_threshold_detainees).
narrative_ontology:constraint_victim(common_article_3_scope__state_centric_reading, irregular_armed_group_members).
narrative_ontology:constraint_victim(common_article_3_scope__state_centric_reading, civilians_in_gray_zone_violence).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(common_article_3_scope__state_centric_reading, counterinsurgency_security_forces).
narrative_ontology:constraint_vindicates(common_article_3_scope__state_centric_reading, intensity_organization_threshold_doctrine).
narrative_ontology:constraint_vindicates(common_article_3_scope__state_centric_reading, law_enforcement_primacy_for_internal_disturbance).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Governments party to Common Article 3 that administer its classification. They decide whether an internal situation is an armed conflict at all, whether the intensity and organization tests are met, and which detainees are protected persons. They fund the military detention systems, control the alternative domestic-law regimes they would exit to, and staff the treaty-body reporting process. Exit is easy for them because they set the rules on both sides of the threshold.
narrative_ontology:constraint_stakeholder(common_article_3_scope__state_centric_reading, state_parties_to_ca3, agenda_setter,
    institutional, generational, arbitrage, global).

% Operate the detention and targeting apparatus under whichever classification their government adopts. Where Common Article 3 applies they carry humanitarian-law obligations and face war-crimes scrutiny; where it does not they work under domestic rules with far more latitude. They collect the operational benefit of the reading and carry part of its legal risk in both directions.
narrative_ontology:constraint_stakeholder(common_article_3_scope__state_centric_reading, counterinsurgency_security_forces, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(common_article_3_scope__state_centric_reading, counterinsurgency_security_forces, payer).

% Held in internal security operations that states classify as law enforcement or low-intensity conflict. Because Common Article 3 is held not to apply, they have no humanitarian-law treatment floor and no guaranteed ICRC access; what protects them is whatever domestic law and human rights derogations allow, often administrative detention without charge. They cannot contest the classification itself, and the reviewing forum is the same court system that defers to the state's determination.
narrative_ontology:constraint_stakeholder(common_article_3_scope__state_centric_reading, below_threshold_detainees, payer,
    powerless, immediate, trapped, national).

% Fighters in armed groups that states treat as criminals or terrorists rather than as parties to an armed conflict, or whose group fails the organization test. Under this reading they are not protected persons: they can be prosecuted for ordinary crimes, held under domestic law, or targeted as threats. Their own conduct resists the arrangement, but their legal position is fixed by the state's classification, not by theirs.
narrative_ontology:constraint_stakeholder(common_article_3_scope__state_centric_reading, irregular_armed_group_members, payer,
    powerless, immediate, trapped, regional).

% Residents of areas where violence sits between crime and war. They are exposed to military-style operations without the protections war would trigger, and to entrenched criminal violence without effective policing. They have no voice in the classification that decides which body of law protects them, and their ability to leave is bounded by the same violence.
narrative_ontology:constraint_stakeholder(common_article_3_scope__state_centric_reading, civilians_in_gray_zone_violence, payer,
    powerless, biographical, trapped, regional).

% Receive the detainees the classification sends to them. They apply ordinary criminal law, try terrorism offenses, and review detention under domestic standards. Their deference to the executive's conflict determination is the last practical exit for below-threshold detainees, and their caseload is the downstream receipt of the reading.
narrative_ontology:constraint_stakeholder(common_article_3_scope__state_centric_reading, domestic_courts_and_prosecutors, agenda_setter,
    institutional, biographical, constrained, national).

% Monitors and interprets Common Article 3, visits detainees where states permit, and publishes commentaries urging wider application. It has no authority to classify a situation or bind a state; it is heard as an expert voice, not as a party. Its only exit is continued argument in the interpretive arena.
narrative_ontology:constraint_stakeholder(common_article_3_scope__state_centric_reading, icrc, observer,
    institutional, generational, analytical, global).

% Review states' conduct under human rights treaties and regularly find that derogation and administrative detention fail human rights standards even where Common Article 3 is held not to apply. They have no seat at the classification table and their findings are non-binding; they would object to the threshold's effect but are structurally outside the decision.
narrative_ontology:constraint_stakeholder(common_article_3_scope__state_centric_reading, human_rights_treaty_bodies, excluded,
    organized, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(common_article_3_scope__state_centric_reading, state_parties_to_ca3).
narrative_ontology:fixing_cost_class(common_article_3_scope__state_centric_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a common legal threshold for when humanitarian law governs internal violence, letting states, courts, and armed actors distinguish war from crime and policing. The humanitarian floor attaches to actual hostilities while ordinary law enforcement stays under domestic and human rights law.
% TRANSFER_FUNCTION: Above the threshold it moves protection and legal status from states to detainees and civilians; below it, it moves discretion to states and legal exposure, detention, and targeting risk to irregular fighters, detainees, and gray-zone civilians. Interpretive authority and enforcement capacity also flow toward the state parties who staff the classification apparatus.
% ABSENT_VOICES: Below-threshold detainees, irregular armed group members, and civilians in gray-zone violence have the largest stake and the least voice: they are held without access and are not represented when states and courts fix the classification. Human rights treaty bodies and the ICRC argue for wider application but have no seat that can decide; they are heard as amici, not as parties.
% DISAPPEARANCE_RATIONALE: Without the threshold, the domestic-law basis for detaining irregular fighters would collapse into humanitarian law; every police operation against organized crime could be argued to be armed conflict; military detention systems, terrorism prosecutions, ICRC visits, and targeting decisions would all have to reorganize. States would lose the discretion the arrangement supplies, and detainees would gain humanitarian-law review.
% FOUNDING_PROBLEM: Asymmetric internal conflict after 1949: states were unwilling to treat every insurgency, riot, or police action as war (which would legitimize insurgents and trigger humanitarian law), yet some humane-treatment floor was needed where civil war was real. Common Article 3 was drafted as a compromise minimum for internal armed conflict.
% FOUNDING_PROBLEM_CORROBORATION: The ICRC Commentary tradition, outside the benefiting state set, attests the humanitarian-floor purpose; human rights treaty bodies and NGOs attest the exclusion effect; the ICTY's Tadic decision, an outside judicial voice, attests the indeterminacy of the threshold. State parties attest that the problem is still live in counterterrorism and gray-zone conflict, but no corroborating source outside the benefiting parties accepts that the current threshold is the minimum actually needed.
narrative_ontology:disappearance_verdict(common_article_3_scope__state_centric_reading, world_rearranges).
narrative_ontology:founding_problem_status(common_article_3_scope__state_centric_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(common_article_3_scope__state_centric_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(common_article_3_scope__state_centric_reading, 'none', 1).
narrative_ontology:epsilon_provenance(common_article_3_scope__state_centric_reading, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(common_article_3_scope__state_centric_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(common_article_3_scope__state_centric_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(common_article_3_scope__state_centric_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.60) measures the cost borne by people the threshold excludes from the humanitarian floor while states keep classification discretion: substantial but not total, because above-threshold conflict genuinely receives protection and domestic law sometimes substitutes. Suppression (0.75) is higher because the classification decision is effectively unreviewable: detainees cannot contest the state's conflict determination, courts defer, and derogated human rights regimes reinforce the closure. Theater (0.52) is moderate-high: the humanitarian vocabulary of elementary considerations of humanity is real, but a growing share of classification activity defends discretion rather than persons. Accessibility collapse (0.55) and resistance (0.45) reflect that alternatives (treaty bodies, habeas, ICRC, advocacy) persist but are non-binding. The series trace the arc from narrow post-1949 application through the 1990s jurisprudential challenge (extraction and suppression dip, theater rises) to post-9/11 reassertion and contemporary gray-zone classification (all three rise), ending at the base_properties values.
 *
 * PERSPECTIVAL GAP:
 *   From the state seat the arrangement is a workable line between war and policing, with the state absorbing the cost of fighting by rules where they apply. From the detainee seat the same structure is a classification machine that decides whether they have any rights at all, operated by the party detaining them. The engine computes this divergence from the declared power and exit data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   state_parties_to_ca3 sits nearest the beneficiary pole: they collect the discretion and control the classification. counterinsurgency_security_forces is beneficiary-side but carries humanitarian-law exposure when the article applies, so it sits nearer the middle. below_threshold_detainees, irregular_armed_group_members, and civilians_in_gray_zone_violence are full targets: trapped exit, powerless, costs flowing from the constraint. domestic_courts_and_prosecutors sit near the middle, administering the alternative regime and institutionally bound by the state's determination. icrc and human_rights_treaty_bodies are analytical seats with no collection, no payment, and no binding voice.
 *
 * MANDATROPHY ANALYSIS:
 *   Without the reading decomposition, the Common Article 3 regime could be misread in two opposite ways: as a pure coordination floor everyone benefits from, or as pure legal cover for state violence. The threshold structure shows both functions in one mechanism: a genuine coordination standard for distinguishing war from crime, and an asymmetric allocation of its costs onto persons with no voice in classification. Whether the mandate has outlived its function is what the R5 interview records as contested: states attest the problem is live, outside voices attest the arrangement now runs largely as discretion.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the kernel disagreement located: in the intensity/organization threshold itself, or in who is authorized to determine classification?',
    'Compare the three readings'' treatment of classification authority: if courts or the ICRC could determine armed-conflict status, would the state-centric scope rule still matter? Treaty-body jurisprudence and Article 15-style detention jurisprudence provide the test materials.',
    'If the disagreement is about authority rather than threshold, this constraint is better modeled as an authority-allocation constraint than a scope constraint: the beneficiary set shifts toward states-as-adjudicators and the operative harm becomes denial of review rather than the threshold itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This story is one reading of the common_article_3_scope kernel (state_centric_reading); sibling readings (expansive_human_rights_reading, icrc_customary_reading) locate the same text differently and would shift the victim set and extractiveness.').

omega_variable(
    threshold_indeterminacy,
    'Is the intensity/organization threshold determinate enough to be applied consistently, or does it function as a grant of discretion to the classifying state?',
    'Cross-jurisdictional comparison of classification decisions for similar violence profiles (cartel violence, sustained insurgency, urban unrest), alongside the ICTY''s own characterization of the test as practical rather than formal.',
    'If indeterminate, the reading''s coordination function is partly a discretion grant, which raises effective extraction and supports a more extractive classification; if determinate, the coordination function supports the hybrid claim.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(threshold_indeterminacy, empirical, 'Whether the threshold operates as a rule or as discretion.').

omega_variable(
    domestic_law_adequacy,
    'Does domestic law plus human rights law provide protection for below-threshold detainees comparable to Common Article 3''s floor, or is exclusion the operative harm?',
    'Comparative data on detention conditions, habeas availability, derogation practices, and ICRC access for persons held outside CA3''s scope in states with strong versus weak domestic legal systems.',
    'If domestic law is adequate, the state-centric reading is closer to coordination; if not, exclusion is the extraction mechanism and the constraint sits nearer the extraction pole.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(domestic_law_adequacy, empirical, 'Whether the domestic-law alternative actually protects.').

omega_variable(
    suppression_locus,
    'Is the high suppression attributable to the classification rule itself or to the detention and targeting apparatus that rides on it?',
    'Compare suppression measures in states that apply CA3 expansively but maintain robust detention systems against states with narrow classification and similar detention capacity.',
    'If the apparatus dominates, widening the scope would not by itself relieve suppression, and part of the authored suppression is misattributed to the threshold.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(suppression_locus, empirical, 'Attribution of suppression between rule and apparatus.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(common_article_3_scope__state_centric_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comm_tr_t0, common_article_3_scope__state_centric_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(comm_tr_t6, common_article_3_scope__state_centric_reading, theater_ratio, 6, 0.3).
narrative_ontology:measurement(comm_tr_t12, common_article_3_scope__state_centric_reading, theater_ratio, 12, 0.4).
narrative_ontology:measurement(comm_tr_t18, common_article_3_scope__state_centric_reading, theater_ratio, 18, 0.48).
narrative_ontology:measurement(comm_tr_t24, common_article_3_scope__state_centric_reading, theater_ratio, 24, 0.5).
narrative_ontology:measurement(comm_tr_t30, common_article_3_scope__state_centric_reading, theater_ratio, 30, 0.52).

% Extraction over time
narrative_ontology:measurement(comm_be_t0, common_article_3_scope__state_centric_reading, base_extractiveness, 0, 0.5).
narrative_ontology:measurement(comm_be_t6, common_article_3_scope__state_centric_reading, base_extractiveness, 6, 0.52).
narrative_ontology:measurement(comm_be_t12, common_article_3_scope__state_centric_reading, base_extractiveness, 12, 0.45).
narrative_ontology:measurement(comm_be_t18, common_article_3_scope__state_centric_reading, base_extractiveness, 18, 0.56).
narrative_ontology:measurement(comm_be_t24, common_article_3_scope__state_centric_reading, base_extractiveness, 24, 0.58).
narrative_ontology:measurement(comm_be_t30, common_article_3_scope__state_centric_reading, base_extractiveness, 30, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(comm_su_t0, common_article_3_scope__state_centric_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(comm_su_t6, common_article_3_scope__state_centric_reading, suppression_requirement, 6, 0.58).
narrative_ontology:measurement(comm_su_t12, common_article_3_scope__state_centric_reading, suppression_requirement, 12, 0.5).
narrative_ontology:measurement(comm_su_t18, common_article_3_scope__state_centric_reading, suppression_requirement, 18, 0.65).
narrative_ontology:measurement(comm_su_t24, common_article_3_scope__state_centric_reading, suppression_requirement, 24, 0.7).
narrative_ontology:measurement(comm_su_t30, common_article_3_scope__state_centric_reading, suppression_requirement, 30, 0.75).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(common_article_3_scope__state_centric_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(common_article_3_scope__state_centric_reading, common_article_3_scope__expansive_human_rights_reading).
narrative_ontology:affects_constraint(common_article_3_scope__state_centric_reading, common_article_3_scope__icrc_customary_reading).

% DUAL FORMULATION NOTE:
% Constraint family: common_article_3_scope decomposes into three readings of one kernel. Each reading has its own extractiveness, beneficiary structure, and victim set, and each is a separate constraint under the epsilon-invariance principle. The state-centric reading is the historically operative default from which the expansive and customary readings depart; the three are linked so contamination and comparison analyses can see the family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
