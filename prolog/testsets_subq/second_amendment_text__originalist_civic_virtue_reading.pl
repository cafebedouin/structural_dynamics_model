% ============================================================================
% CONSTRAINT STORY: second_amendment_text__originalist_civic_virtue_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_second_amendment_text__originalist_civic_virtue_reading, []).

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
 *   constraint_id: second_amendment_text__originalist_civic_virtue_reading
 *   human_readable: Second Amendment as Civic Virtue: Universal Armed Citizenry and Citizen-Soldier Capacity
 *   domain: constitutional_law/political_theory/firearms_policy
 *
 * SUMMARY:
 *   This constraint is one reading of the Second Amendment's text: the
 *   civic-republican or civic-virtue reading, on which the militia is the
 *   whole body of the people able to bear arms and the right protects the
 *   citizens' capacity to serve as soldiers of the commonwealth rather than
 *   any private sphere of self-defense or any state's regulatory prerogative.
 *   On this reading the beneficiary is the political community itself, and
 *   the right is individual only in the sense that each citizen holds it; its
 *   content is civic. The reading is a minority position in contemporary
 *   doctrine (the Supreme Court adopted the individual-right reading in
 *   District of Columbia v. Heller, 2008) and a substantial position among
 *   historians of the founding-era militia who inform the debate. The
 *   authored metrics describe the arrangement's operation rather than the
 *   reading's self-presentation: the civic function is now largely ceremonial
 *   while the interpretive apparatus maintaining the text is substantial, and
 *   the burdens of the arms regime fall unevenly.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(second_amendment_text__originalist_civic_virtue_reading, 0.46).
domain_priors:suppression_score(second_amendment_text__originalist_civic_virtue_reading, 0.52).
domain_priors:theater_ratio(second_amendment_text__originalist_civic_virtue_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(second_amendment_text__originalist_civic_virtue_reading, extractiveness, 0.46).
narrative_ontology:constraint_metric(second_amendment_text__originalist_civic_virtue_reading, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(second_amendment_text__originalist_civic_virtue_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(second_amendment_text__originalist_civic_virtue_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(second_amendment_text__originalist_civic_virtue_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(second_amendment_text__originalist_civic_virtue_reading, tangled_rope).
narrative_ontology:human_readable(second_amendment_text__originalist_civic_virtue_reading, "Second Amendment as Civic Virtue: Universal Armed Citizenry and Citizen-Soldier Capacity").
narrative_ontology:topic_domain(second_amendment_text__originalist_civic_virtue_reading, "constitutional_law/political_theory/firearms_policy").

domain_priors:requires_active_enforcement(second_amendment_text__originalist_civic_virtue_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(second_amendment_text__originalist_civic_virtue_reading, '9223dc5e-d39d-4138-a6ec-197ffb16e713').
narrative_ontology:cs_kernel_codification('9223dc5e-d39d-4138-a6ec-197ffb16e713', fixed_text).
narrative_ontology:cs_authority_grounding('9223dc5e-d39d-4138-a6ec-197ffb16e713', lineage).
narrative_ontology:cs_interpretation_layer_present('9223dc5e-d39d-4138-a6ec-197ffb16e713').
narrative_ontology:cs_reading_relation('9223dc5e-d39d-4138-a6ec-197ffb16e713', second_amendment_text__collective_security_reading, influences).
narrative_ontology:cs_reading_relation('9223dc5e-d39d-4138-a6ec-197ffb16e713', second_amendment_text__individual_right_reading, coexists_with).
narrative_ontology:cs_axiom('9223dc5e-d39d-4138-a6ec-197ffb16e713', foundational, militia_is_the_universal_armed_citizenry).
narrative_ontology:cs_axiom_status(militia_is_the_universal_armed_citizenry, holdable).
narrative_ontology:cs_axiom_grounding('9223dc5e-d39d-4138-a6ec-197ffb16e713', militia_is_the_universal_armed_citizenry, empirically_contingent).
narrative_ontology:cs_axiom('9223dc5e-d39d-4138-a6ec-197ffb16e713', foundational, right_protects_citizen_soldier_capacity).
narrative_ontology:cs_axiom_status(right_protects_citizen_soldier_capacity, holdable).
narrative_ontology:cs_axiom_grounding('9223dc5e-d39d-4138-a6ec-197ffb16e713', right_protects_citizen_soldier_capacity, conventional).
narrative_ontology:cs_axiom('9223dc5e-d39d-4138-a6ec-197ffb16e713', secondary, self_defense_is_incidental_not_core).
narrative_ontology:cs_axiom_status(self_defense_is_incidental_not_core, holdable).
narrative_ontology:cs_axiom_grounding('9223dc5e-d39d-4138-a6ec-197ffb16e713', self_defense_is_incidental_not_core, conventional).
narrative_ontology:cs_reference_frame('9223dc5e-d39d-4138-a6ec-197ffb16e713', civic_republican_militia_ideal).
narrative_ontology:cs_drift_state('9223dc5e-d39d-4138-a6ec-197ffb16e713', contemporary_standing_military_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('9223dc5e-d39d-4138-a6ec-197ffb16e713', '').
narrative_ontology:cs_kernel_id(second_amendment_text__originalist_civic_virtue_reading, second_amendment_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(second_amendment_text__originalist_civic_virtue_reading, armed_citizenry).
narrative_ontology:constraint_beneficiary(second_amendment_text__originalist_civic_virtue_reading, organized_militia_establishment).
narrative_ontology:constraint_victim(second_amendment_text__originalist_civic_virtue_reading, militia_excluded_populations).
narrative_ontology:constraint_victim(second_amendment_text__originalist_civic_virtue_reading, non_arms_bearing_residents).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(second_amendment_text__originalist_civic_virtue_reading, arms_contest_advocacy_organizations).
narrative_ontology:constraint_vindicates(second_amendment_text__originalist_civic_virtue_reading, civic_republican_defense_tradition).
narrative_ontology:constraint_vindicates(second_amendment_text__originalist_civic_virtue_reading, militia_clause_prefatory_purpose).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The political community of persons the reading treats as the militia: in principle every able-bodied member of the commonwealth. Holds the protected capacity to keep and bear arms and, in the founding scheme, the obligation to turn out for defense. What flows to them is legal standing against disarmament and a share in the self-governing defense function; what flows from them is the service burden when the militia is embodied. Exit is constrained: leaving the polity is the only way out of the regime, and the capacity is constitutive of membership rather than optional.
narrative_ontology:constraint_stakeholder(second_amendment_text__originalist_civic_virtue_reading, armed_citizenry, beneficiary,
    organized, generational, constrained, national).

% The institutional residue of the militia: state-organized units (the National Guard and state defense forces) that inherited the muster rolls, armories, equipment, officer corps, and appropriations the militia system created. Collects the material and legal advantages the militia clauses legitimate, while its members remain federalizable and deployable at the federal executive's direction. Its position is dual: heir of the civic body and reserve component of the standing military.
narrative_ontology:constraint_stakeholder(second_amendment_text__originalist_civic_virtue_reading, organized_militia_establishment, beneficiary,
    organized, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(second_amendment_text__originalist_civic_virtue_reading, organized_militia_establishment, agenda_setter).

% Fix what the text authorizes. They adopted the individual-right reading in 2008 and have since settled the remaining regulatory questions case by case. They do not bear arms as a body and collect nothing directly, but they set the terms on which every other seat's claim is adjudicated. Exit is analytical: doctrine can be revised, but only incrementally and through the same institutional form that produces it.
narrative_ontology:constraint_stakeholder(second_amendment_text__originalist_civic_virtue_reading, constitutional_courts, agenda_setter,
    institutional, generational, analytical, national).

% Hold the militia power in the constitutional design: appointing officers, training the militia, and historically embodying it. Their authority has been progressively federalized since 1903, so they now administer a structure whose terms Congress sets. They set agendas within a narrowed range and absorb the administrative cost of a function they no longer control.
narrative_ontology:constraint_stakeholder(second_amendment_text__originalist_civic_virtue_reading, state_governments, agenda_setter,
    institutional, generational, constrained, regional).

% Administers the statutory arms regime: licensing, background checks, registration, and enforcement. Its mission and budget are tied to the arrangement's persistence, and it applies rules to the same population whose capacity the right protects. Its horizon is biographical and its exit is set by statute rather than by its own choice.
narrative_ontology:constraint_stakeholder(second_amendment_text__originalist_civic_virtue_reading, federal_arms_regulatory_administration, agenda_setter,
    institutional, biographical, constrained, national).

% Organized litigants and lobbies on both sides of the arms question. They collect memberships, donations, and institutional standing from the contest over the text, and their fundraising tracks which reading is ascendant. They benefit from the contest as such, not from any one reading's content, and their exit is comparatively easy because they can reposition to whichever reading the courts adopt.
narrative_ontology:constraint_stakeholder(second_amendment_text__originalist_civic_virtue_reading, arms_contest_advocacy_organizations, beneficiary,
    organized, biographical, mobile, national).

% Persons denied membership in the citizen-soldiery while subject to the same arms regime: enslaved and free Black Americans barred from or restricted in militia service, Native nations treated as enemies to be defended against rather than defenders, women excluded from the muster. They bore the armed society's costs without the protected capacity and without standing in the political community the right constituted. Exit was unavailable; the exclusion was a legal status, not a choice.
narrative_ontology:constraint_stakeholder(second_amendment_text__originalist_civic_virtue_reading, militia_excluded_populations, payer,
    powerless, generational, trapped, national).

% Residents who do not keep or carry arms and are not part of the citizen-soldier community in practice, but who live with the regime's consequences: how public safety is provided, the costs of armed violence, and the terms on which their security is organized by others. They have political exit through voting, but no individual standing in the right's own terms.
narrative_ontology:constraint_stakeholder(second_amendment_text__originalist_civic_virtue_reading, non_arms_bearing_residents, payer,
    moderate, biographical, constrained, national).

% Live under the same arms laws and bear the same public-safety consequences without membership in the political community the right was said to constitute. They would have something to say about the terms of armed civic membership but hold no seat in the constitutional conversation that defines it. Their exit is constrained by immigration status rather than by the arms regime itself.
narrative_ontology:constraint_stakeholder(second_amendment_text__originalist_civic_virtue_reading, noncitizen_residents, excluded,
    powerless, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(second_amendment_text__originalist_civic_virtue_reading, organized_militia_establishment).
narrative_ontology:fixing_cost_class(second_amendment_text__originalist_civic_virtue_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Constitutes a self-governing political community capable of its own defense: it fixes who the militia is, distributes authority over arming and disciplining between Congress and the states, and preserves the citizenry's capacity to check a standing army. The reading's claim is that this is the function, not that the function is currently performed.
% TRANSFER_FUNCTION: Moves the burden of armed defense onto the citizen body as a service obligation, and moves authority to define the terms of that service to legislatures and courts. Materially it shifts arms, training resources, and appropriations toward the organized militia establishment; interpretively it shifts standing toward courts and the advocacy organizations that litigate the text.
% ABSENT_VOICES: Those the founding militia community excluded would object that 'the citizenry' was constituted by their exclusion: enslaved and free Black Americans, Native nations, women. Noncitizen residents, who live under the same arms regime without membership, are absent from the conversation that defines it. Their absence is structural, not accidental: the reading's beneficiary is specified by who was admitted to the muster.
% DISAPPEARANCE_RATIONALE: If the Second Amendment and its interpretive apparatus vanished overnight, the constitutional allocation of militia authority between Congress and the states, the National Guard's legal foundation, the boundary of federal arms statutes, and a substantial litigation and advocacy industry would all have to reorganize. Armed residents would not vanish; what would rearrange is the authority structure that determines who may organize, arm, and regulate them.
% FOUNDING_PROBLEM: A republic needs defense without the standing army that could destroy self-government, and it needs a citizenry practiced in arms and civic discipline in order to be capable of resisting tyranny.
% FOUNDING_PROBLEM_CORROBORATION: Courts and state militia establishments attest the problem remains live, citing the militia clauses' continuing operation (Perpich v. Department of Defense, 1990). Military and constitutional historians outside the benefiting seats attest that the universal armed citizenry has been obsolete since the Dick Act of 1903 and the rise of the standing army, and that what remains is an interpretive tradition. No party inside the arms-bearing community attests that the civic function has died.
narrative_ontology:disappearance_verdict(second_amendment_text__originalist_civic_virtue_reading, world_rearranges).
narrative_ontology:founding_problem_status(second_amendment_text__originalist_civic_virtue_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(second_amendment_text__originalist_civic_virtue_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(second_amendment_text__originalist_civic_virtue_reading, 'none', 1).
narrative_ontology:epsilon_provenance(second_amendment_text__originalist_civic_virtue_reading, 0.46, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(second_amendment_text__originalist_civic_virtue_reading_tests).
:- end_tests(second_amendment_text__originalist_civic_virtue_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claim is tangled_rope: the constitutional commitment genuinely coordinates a collective problem (who bears defense, who may regulate arms) and simultaneously runs an asymmetric burden distribution through the same structure, requiring active judicial and legislative enforcement. Extractiveness is moderate (0.46): material transfers run to a militia establishment and an interpretive industry rather than to a broad rentier class, but the burdens of armed society and of service obligations fall on those outside the protected class. Suppression is moderate (0.52): exits are legal rather than physical and the text is contested rather than silenced. Theater is high (0.55) and rising, because the universal armed citizenry does not exist as a practical institution, so a growing share of activity around the constraint is interpretive and commemorative maintenance. Accessibility collapse is low-moderate (0.42) because rival readings remain fully available and litigable; resistance (0.45) is the continuous contestation by advocacy coalitions on both sides. The measurement series share one time grid (1791, 1868, 1903, 1939, 2008, 2024) so every metric is authored at every examined point. Claim and metrics are authored independently: if the engine computes a different type from these metrics and structural data, that divergence is the measurement, not an error to reconcile.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently. From the courts' seat the constraint is an authoritative rule they administer, near the beneficiary or symmetric end. From the excluded populations' seat it is a membership rule that extracted from them while denying them standing, near the target end. From the organized militia establishment's seat it is a legitimating charter supplying resources and authority. From the armed citizenry's seat it is a protective standing with real burdens. The sharpest divergence is between the armed citizenry and the militia establishment: both are named beneficiaries, but the establishment holds the material inheritance while the citizenry holds the rhetorical one.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the armed citizenry (the reading's own beneficiary, the political community qua citizen-soldiers) and the organized militia establishment (the institutional heir that collects the appropriations and authority the clause legitimates). Victims are militia-excluded populations, denied membership while subject to the regime and identity-locked by legal status, and non-arms-bearing residents, who bear the armed society's costs without the protected capacity but retain political exit and so sit above the full-target end. Courts, state governments, and the regulatory administration occupy the agenda-setting position with analytical or constrained exit. No directionality override is authored: the beneficiary and victim declarations already differentiate these seats, and the derived values follow from them rather than from a per-power-atom correction.
 *
 * MANDATROPHY ANALYSIS:
 *   The live risk here is mislabeling a genuine coordination function as pure extraction (the snare error), because the arrangement's burdens are visible while its coordination is abstract. The counter-risk is mislabeling it as pure coordination (the rope error), because the civic-republican framing is flattering and the founding-era function was real. The tangled_rope claim holds both: the arrangement does solve a real problem (a polity's management of armed force and defense obligations) and it does distribute costs asymmetrically through that same structure. The reading's own 'no specific victim set' self-presentation is exactly what the victim declarations test; if the exclusions were constitutive rather than incidental, the constraint is extractive from the excluded. That remains unresolved and is recorded as an omega rather than settled here.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'Which reading of the Second Amendment''s text is authoritative: the civic-virtue reading generated here, the collective-security reading, or the individual-right reading?',
    'Textual and historical analysis of founding-era militia statutes and practice, state ratifying conventions, and the subsequent doctrinal record; compare against the constraint files for the sibling readings.',
    'Under the individual_right_reading the protected object becomes personal self-defense and the beneficiary set narrows to individual right-holders; under the collective_security_reading the beneficiary shifts to the state-organized militia and the citizenry''s independent standing shrinks. Under this reading the beneficiary is the political community and the right''s content is citizen-soldier capacity.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'This constraint is one reading (originalist_civic_virtue_reading) of kernel second_amendment_text; the disagreement is located at what the prefatory clause''s ''militia'' refers to and whether the operative clause is independent of it.').

omega_variable(
    militia_identity_boundary,
    'In founding-era usage, did ''the militia'' denote the whole body of the people able to bear arms, or the organized companies enrolled under state authority?',
    'Comparative study of state militia statutes (e.g. Virginia 1775-1785), the Second Militia Act of 1792''s universal enrollment obligation, and 1780s dictionaries; followed by the 1903 Dick Act reorganization as the terminal comparison point.',
    'If the militia was the universal armed citizenry, this reading''s beneficiary is the whole political community and the collective-security reading''s state-conditioned structure is historically anachronistic. If it was the organized establishment, this reading collapses into the collective-security reading and the beneficiary narrows to the militia institution.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(militia_identity_boundary, empirical, 'What the founding-era militia actually was.').

omega_variable(
    victim_set_under_civic_reading,
    'Does a reading whose beneficiary is the political community as such have an identifiable victim set, or are the historical exclusions from the militia (enslaved people, free Black Americans, Native nations, women) artifacts of the surrounding social order rather than of the reading itself?',
    'Counterfactual analysis of the militia regime under a non-exclusionary membership rule: whether the burden and benefit structure would persist (service obligations, arms-regime costs) or dissolve.',
    'If the exclusion is constitutive, the constraint is a tangled rope with a real payers'' seat and the civic-virtue reading''s ''no victim'' self-presentation is cover. If it is separable, the constraint sits closer to rope and the extractiveness measure should fall substantially.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_set_under_civic_reading, conceptual, 'Whether the civic-virtue reading has victims of its own or only inherited ones.').

omega_variable(
    civic_function_obsolescence,
    'Has the citizen-soldier function the right protects atrophied into ceremonial maintenance, or does it survive in the National Guard and state defense forces?',
    'Assessment of actual civic-defense participation: National Guard membership relative to population, state defense force size, the absence of compulsory service, and the share of constitutional discourse that is interpretive rather than practical.',
    'If atrophied, the constraint is better described as inertial and theater-dominated, and the maintenance of the text is largely an interpretive industry''s. If it survives, the coordination function is genuine and extraction should be attributed to the burdens of armed society rather than to institutional decay.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(civic_function_obsolescence, empirical, 'Whether the civic militia function is live or vestigial.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(second_amendment_text__originalist_civic_virtue_reading, 1791, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(seco_tr_t1791, second_amendment_text__originalist_civic_virtue_reading, theater_ratio, 1791, 0.18).
narrative_ontology:measurement(seco_tr_t1868, second_amendment_text__originalist_civic_virtue_reading, theater_ratio, 1868, 0.3).
narrative_ontology:measurement(seco_tr_t1903, second_amendment_text__originalist_civic_virtue_reading, theater_ratio, 1903, 0.4).
narrative_ontology:measurement(seco_tr_t1939, second_amendment_text__originalist_civic_virtue_reading, theater_ratio, 1939, 0.46).
narrative_ontology:measurement(seco_tr_t2008, second_amendment_text__originalist_civic_virtue_reading, theater_ratio, 2008, 0.52).
narrative_ontology:measurement(seco_tr_t2024, second_amendment_text__originalist_civic_virtue_reading, theater_ratio, 2024, 0.55).

% Extraction over time
narrative_ontology:measurement(seco_be_t1791, second_amendment_text__originalist_civic_virtue_reading, base_extractiveness, 1791, 0.42).
narrative_ontology:measurement(seco_be_t1868, second_amendment_text__originalist_civic_virtue_reading, base_extractiveness, 1868, 0.5).
narrative_ontology:measurement(seco_be_t1903, second_amendment_text__originalist_civic_virtue_reading, base_extractiveness, 1903, 0.44).
narrative_ontology:measurement(seco_be_t1939, second_amendment_text__originalist_civic_virtue_reading, base_extractiveness, 1939, 0.4).
narrative_ontology:measurement(seco_be_t2008, second_amendment_text__originalist_civic_virtue_reading, base_extractiveness, 2008, 0.45).
narrative_ontology:measurement(seco_be_t2024, second_amendment_text__originalist_civic_virtue_reading, base_extractiveness, 2024, 0.46).

% Suppression requirement over time
narrative_ontology:measurement(seco_su_t1791, second_amendment_text__originalist_civic_virtue_reading, suppression_requirement, 1791, 0.32).
narrative_ontology:measurement(seco_su_t1868, second_amendment_text__originalist_civic_virtue_reading, suppression_requirement, 1868, 0.52).
narrative_ontology:measurement(seco_su_t1903, second_amendment_text__originalist_civic_virtue_reading, suppression_requirement, 1903, 0.5).
narrative_ontology:measurement(seco_su_t1939, second_amendment_text__originalist_civic_virtue_reading, suppression_requirement, 1939, 0.55).
narrative_ontology:measurement(seco_su_t2008, second_amendment_text__originalist_civic_virtue_reading, suppression_requirement, 2008, 0.48).
narrative_ontology:measurement(seco_su_t2024, second_amendment_text__originalist_civic_virtue_reading, suppression_requirement, 2024, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(second_amendment_text__originalist_civic_virtue_reading, identity_coordination).
narrative_ontology:affects_constraint(second_amendment_text__originalist_civic_virtue_reading, collective_security_reading).
narrative_ontology:affects_constraint(second_amendment_text__originalist_civic_virtue_reading, individual_right_reading).

% DUAL FORMULATION NOTE:
% The three readings of second_amendment_text are separate constraints with separate epsilon values, not one constraint viewed from three angles: each has a different beneficiary structure (political community / state militia / individual right-holder) and a different victim set. They are linked as a family because the doctrinal settlement of one changes the legitimacy environment of the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
