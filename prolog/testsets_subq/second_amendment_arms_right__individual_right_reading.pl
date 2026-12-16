% ============================================================================
% CONSTRAINT STORY: second_amendment_arms_right__individual_right_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-01
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_second_amendment_arms_right__individual_right_reading, []).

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
 *   constraint_id: second_amendment_arms_right__individual_right_reading
 *   human_readable: Second Amendment Individual Right to Keep and Bear Arms (Individual-Right Reading)
 *   domain: constitutional_law/political_philosophy
 *
 * SUMMARY:
 *   The individual-right reading holds that the Second Amendment secures a
 *   liberty antecedent to government: each person may keep and bear arms, and
 *   the federal government (and, after incorporation, the states) may not
 *   infringe that liberty without strong justification. On this reading
 *   individual owners are the beneficiaries, firearms regulation authorities
 *   are the constrained party, and prohibition measures carry high
 *   extractiveness against the right. The interval tracks the modern
 *   enforcement era (0 = 1934, National Firearms Act; 90 = 2024): a long
 *   stretch in which the right was largely recited while the regulatory
 *   apparatus expanded, then the Heller (2008) and Bruen (2022) revival in
 *   which judicial enforcement became functional and the conflict with
 *   regulators sharpened. The claimed type is tangled rope: a genuine
 *   coordination function (timely self-defense, a distributed check on state
 *   force, credible mutual restraint) runs through the same structure that
 *   transfers authority away from regulators and safety costs onto exposed
 *   communities.
 *
 * KEY AGENTS:
 *   - individual_arms_owners: primary beneficiary (organized/constrained) - holds the protected liberty and bears residual legal risk
 *   - firearms_manufacturers_and_dealers: commercial beneficiary (powerful/mobile) - market legality is constitutionally shielded
 *   - constitutional_courts: agenda setter (institutional/analytical) - adjudicates the scope of the right and gains authority from its enforceability
 *   - firearms_regulation_authorities: constrained party and structural target (institutional/constrained) - administers restrictions whose statutory basis is progressively curtailed
 *   - communities_exposed_to_firearm_harm: cost bearer (powerless/trapped) - concentrated exposure with no exit and no seat
 *   - public_health_researchers: excluded voice (moderate/constrained) - can measure the costs but is not a party to the argument
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(second_amendment_arms_right__individual_right_reading, 0.55).
domain_priors:suppression_score(second_amendment_arms_right__individual_right_reading, 0.58).
domain_priors:theater_ratio(second_amendment_arms_right__individual_right_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(second_amendment_arms_right__individual_right_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(second_amendment_arms_right__individual_right_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(second_amendment_arms_right__individual_right_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(second_amendment_arms_right__individual_right_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(second_amendment_arms_right__individual_right_reading, resistance, 0.65).

% --- Constraint claim ---
narrative_ontology:constraint_claim(second_amendment_arms_right__individual_right_reading, tangled_rope).
narrative_ontology:human_readable(second_amendment_arms_right__individual_right_reading, "Second Amendment Individual Right to Keep and Bear Arms (Individual-Right Reading)").
narrative_ontology:topic_domain(second_amendment_arms_right__individual_right_reading, "constitutional_law/political_philosophy").

domain_priors:requires_active_enforcement(second_amendment_arms_right__individual_right_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(second_amendment_arms_right__individual_right_reading, '129e02f4-8ae0-4bd5-a9c4-e41241de2155').
narrative_ontology:cs_kernel_codification('129e02f4-8ae0-4bd5-a9c4-e41241de2155', fixed_text).
narrative_ontology:cs_authority_grounding('129e02f4-8ae0-4bd5-a9c4-e41241de2155', lineage).
narrative_ontology:cs_interpretation_layer_present('129e02f4-8ae0-4bd5-a9c4-e41241de2155').
narrative_ontology:cs_reading_relation('129e02f4-8ae0-4bd5-a9c4-e41241de2155', second_amendment_arms_right__collective_right_reading, forecloses).
narrative_ontology:cs_reading_relation('129e02f4-8ae0-4bd5-a9c4-e41241de2155', second_amendment_arms_right__civic_republican_reading, coexists_with).
narrative_ontology:cs_axiom('129e02f4-8ae0-4bd5-a9c4-e41241de2155', foundational, arms_liberty_precedes_government).
narrative_ontology:cs_axiom_status(arms_liberty_precedes_government, holdable).
narrative_ontology:cs_axiom_grounding('129e02f4-8ae0-4bd5-a9c4-e41241de2155', arms_liberty_precedes_government, deontological).
narrative_ontology:cs_axiom('129e02f4-8ae0-4bd5-a9c4-e41241de2155', foundational, self_defense_is_core_protected_purpose).
narrative_ontology:cs_axiom_status(self_defense_is_core_protected_purpose, holdable).
narrative_ontology:cs_axiom_grounding('129e02f4-8ae0-4bd5-a9c4-e41241de2155', self_defense_is_core_protected_purpose, deontological).
narrative_ontology:cs_axiom('129e02f4-8ae0-4bd5-a9c4-e41241de2155', secondary, militia_service_conditions_the_right).
narrative_ontology:cs_axiom_status(militia_service_conditions_the_right, overridden).
narrative_ontology:cs_axiom_grounding('129e02f4-8ae0-4bd5-a9c4-e41241de2155', militia_service_conditions_the_right, conventional).
narrative_ontology:cs_reference_frame('129e02f4-8ae0-4bd5-a9c4-e41241de2155', preexisting_individual_liberty).
narrative_ontology:cs_drift_state('129e02f4-8ae0-4bd5-a9c4-e41241de2155', post_bruen_era, gap(revival_pressure, substantial, true)).
narrative_ontology:cs_created_at('129e02f4-8ae0-4bd5-a9c4-e41241de2155', '').
narrative_ontology:cs_kernel_id(second_amendment_arms_right__individual_right_reading, second_amendment_arms_right).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(second_amendment_arms_right__individual_right_reading, individual_arms_owners).
narrative_ontology:constraint_beneficiary(second_amendment_arms_right__individual_right_reading, firearms_manufacturers_and_dealers).
narrative_ontology:constraint_victim(second_amendment_arms_right__individual_right_reading, communities_exposed_to_firearm_harm).
narrative_ontology:constraint_victim(second_amendment_arms_right__individual_right_reading, firearms_regulation_authorities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold and exercise the protected liberty: they keep and carry firearms for self-defense, sport, and collection under a patchwork of licensing, background checks, permitting regimes, and prohibited-place rules that vary by state. The right gives them standing to challenge those rules, but litigation is expensive and outcomes depend on the circuit. No one who wishes to remain armed can exit the legal regime; the only exits are compliance, prosecution risk, or abandonment of the practice.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__individual_right_reading, individual_arms_owners, beneficiary,
    organized, biographical, constrained, national).

% Produce, import, and sell arms in a market whose legality is constitutionally shielded. They finance rights litigation and lobbying, and their commercial interest in a broad protected market aligns with owners' liberty interest without being identical to it. Regulatory change threatens product lines directly, so they hold a concentrated stake and the resources to litigate where individual owners cannot.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__individual_right_reading, firearms_manufacturers_and_dealers, beneficiary,
    powerful, generational, mobile, national).

% Adjudicate what the right protects: they set the standard of review, decide which regulations survive, and thereby determine how much regulatory authority the constraint actually extracts. Their institutional authority grows as the right becomes enforceable, and each decision reshapes the operating environment for every other seat.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__individual_right_reading, constitutional_courts, agenda_setter,
    institutional, generational, analytical, national).

% Administer the firearms code through federal rulemaking and state licensing and permitting. They must enforce restrictions while their statutory authority is progressively curtailed by constitutional litigation, and they bear the cost of defending statutes that courts may enjoin. They are a structural target of the constraint: the authority they lose is what the right transfers, not a moral injury.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__individual_right_reading, firearms_regulation_authorities, payer,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(second_amendment_arms_right__individual_right_reading, firearms_regulation_authorities, agenda_setter).

% Bear the concentrated costs of an armed populace: homicide, suicide, and accidental injury cluster in specific neighborhoods and households, and the regulatory tools that might address the cluster are the very tools the right constrains. They have no seat in constitutional argument and cannot exit the exposure; their interests appear only through regulators and dissenting opinions.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__individual_right_reading, communities_exposed_to_firearm_harm, payer,
    powerless, biographical, trapped, local).

% Would measure firearm injury and evaluate interventions, but funding restrictions and data-access limits keep them out of the policy conversation. Their evidence is precisely what the constitutional argument would need in order to adjudicate the costs the right imposes, and they are not a party to it.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__individual_right_reading, public_health_researchers, excluded,
    moderate, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(second_amendment_arms_right__individual_right_reading, individual_arms_owners).
narrative_ontology:fixing_cost_class(second_amendment_arms_right__individual_right_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Protects a defensive capability that no private party can secure alone and that a monopoly state cannot credibly commit to leave intact: timely self-defense, a distributed check on standing force, and stable expectations that lawful arms possession will not be revoked arbitrarily.
% TRANSFER_FUNCTION: Transfers regulatory authority from federal and state firearms authorities to individual owners and to courts; guarantees a lawful commercial market to manufacturers and dealers; and shifts the incidence of firearm risk from armed owners onto the wider public and onto specific communities.
% ABSENT_VOICES: Those most exposed to firearm harm and the public-health researchers who would measure it are largely absent from constitutional argument; their objections enter through the regulatory authority and dissenting opinions rather than as parties. The non-owning majority, whose policy preferences are constrained by the right, is also absent as a seat, though it speaks through legislatures whose statutes are enjoined.
% DISAPPEARANCE_RATIONALE: If the protection vanished overnight, federal and state firearms codes would expand within a session, millions of owners' arrangements and a multi-billion-dollar commercial sector would reorganize, and the litigation apparatus built around the right would collapse. The rearrangement is immediate and reaches every seat, from owners to regulators to exposed communities.
% FOUNDING_PROBLEM: An armed citizenry was needed for local defense when no standing army could be relied upon, and a federal government able to disarm the people was feared as a threat to liberty; the Amendment was built to secure both a militia and an individual's means of self-defense and resistance to tyranny.
% FOUNDING_PROBLEM_CORROBORATION: Founding-era historians outside the beneficiary set document both the militia rationale and an older individual-protection tradition running through the 1689 English precedent and colonial self-defense practice. The continuing need for self-defense is corroborated by crime victims and by residents of jurisdictions with slow police response; it is contested by public-health scholarship documenting firearm mortality. Neither genealogy is attested by the benefiting parties alone.
narrative_ontology:disappearance_verdict(second_amendment_arms_right__individual_right_reading, world_rearranges).
narrative_ontology:founding_problem_status(second_amendment_arms_right__individual_right_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(second_amendment_arms_right__individual_right_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(second_amendment_arms_right__individual_right_reading, 'none', 1).
narrative_ontology:epsilon_provenance(second_amendment_arms_right__individual_right_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(second_amendment_arms_right__individual_right_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(second_amendment_arms_right__individual_right_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(second_amendment_arms_right__individual_right_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored descriptively, independently of the claimed type. Extractiveness 0.55: the protection transfers real regulatory authority and imposes concentrated safety costs while delivering a genuine coordination benefit; it is neither negligible nor total. Suppression 0.58: a constitutional right forecloses ordinary legislation and the amendment path is practically unavailable, though circuits and states retain substantial discretion. Theater 0.35 at the endpoint, falling from 0.70: for most of the interval the Amendment was recited while individual protection went unenforced, so the series records a performative-to-functional transition rather than a steady state. Accessibility collapse 0.60: once the right is understood, the remaining alternatives are judicial reversal or Article V amendment. Resistance 0.65: states, regulators, and public-health advocates actively contest each expansion. All three series share one time grid (0, 15, 30, 45, 60, 75, 90) so no metric is sampled on a different clock.
 *
 * PERSPECTIVAL GAP:
 *   From the owner's seat the constraint is a shield and the only coercion is the regulatory apparatus the right is meant to check; from the community seat the same structure is an exposure with no exit; from the regulatory seat it is a loss of capacity to act on a statutory mission; from the courts' seat it is doctrine to be managed and a source of institutional authority. The engine computes these divergences from power and exit; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Owners are beneficiaries with constrained exit: protected, but still navigating permits and prosecution risk, so their d sits well below the midpoint rather than at zero. Manufacturers are mobile and commercially concentrated: a strong beneficiary position with arbitrage-grade exit. Communities exposed to firearm harm are trapped and powerless: d near the full-target end. Regulation authorities are targets of the constraint, since the authority they lose is what it extracts, but they are institutionally capable of shaping implementation: high d, moderated. Courts sit at a mixed middle: empowered by enforceability, constrained by text and precedent.
 *
 * MANDATROPHY ANALYSIS:
 *   The militia rationale is the candidate mandatrophy: the founding function of local defense without a standing army has been absorbed by the professional military and the National Guard, and the preamble no longer describes the operation. The individual-right reading relocates the mandate to self-defense, which keeps the constraint's function live; whether that relocation is a continuation of the founding problem or a post-hoc rationalization is recorded as contested in the R5 fields. The classification does not resolve it: it records the asymmetry that the ambiguity is worth most to concentrated commercial and political interests while its costs fall on diffuse communities and constrained agencies.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    second_amendment_reading_identity,
    'This constraint is one reading (individual_right_reading) of the kernel second_amendment_arms_right. Would the sibling readings (collective_right_reading, civic_republican_reading) relocate the holder of the right from the individual to the state militia or to the armed citizen-body, and the constrained party from the federal government to the states or to the political community?',
    'Compile each reading as a separate constraint and compare beneficiary sets, victim sets, constrained parties, and extractiveness; the readings share the constitutional text but not their structural data.',
    'If the collective-right reading held, individual owners would leave the beneficiary set, state militia organizations would enter it, and regulatory authority would be constrained differently; the measured extraction would attach to a different arrangement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(second_amendment_reading_identity, conceptual, 'Kernel-reading identity: which reading of the Second Amendment this constraint instantiates.').

omega_variable(
    preexisting_right_naturalness,
    'Is the arms right genuinely pre-political, a natural liberty that would exist absent the Constitution, or is it a positive legal construct that the reading naturalizes?',
    'Comparative law and founding-era usage: check whether any protection persists without a textual provision, and whether the ''pre-existing'' claim does structural work beyond rhetorical loading.',
    'If constructed rather than natural, the constraint''s claim to be a limit on government rather than a political allocation is a cover story, and its extraction from regulatory authority is a choice rather than a bound.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(preexisting_right_naturalness, conceptual, 'Natural-right versus positive-law status of the protected liberty.').

omega_variable(
    net_public_safety_effect,
    'Does an enforced individual right to keep and bear arms increase or decrease firearm injury and homicide at the population level?',
    'Panel comparisons across states with different carry and permitting regimes, plus natural experiments from abrupt regime changes; pooled analysis of firearm mortality against regulatory stringency.',
    'If costs are large the victim set expands and extractiveness rises; if protective the victim set narrows and the constraint approaches rope. Either resolution changes who is counted as a cost-bearer, not merely the magnitude.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(net_public_safety_effect, empirical, 'Direction and magnitude of the right''s public-safety externalities.').

omega_variable(
    institutional_seat_split,
    'The institutional power atom contains both the adjudicating courts (empowered by the right''s enforceability) and the firearms regulation authorities (constrained by it); what single directionality should that atom carry?',
    'Seat-level directionality derivation if the engine resolves per stakeholder; otherwise a documented atom-level override.',
    'A blended value masks the opposed positions: an override toward the regulator overstates the courts'' constraint, an override toward the courts erases the regulator''s loss.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(institutional_seat_split, conceptual, 'Opposed institutional seats collapsed into one directionality atom.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(second_amendment_arms_right__individual_right_reading, 0, 90).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(seco_tr_t0, second_amendment_arms_right__individual_right_reading, theater_ratio, 0, 0.7).
narrative_ontology:measurement(seco_tr_t15, second_amendment_arms_right__individual_right_reading, theater_ratio, 15, 0.68).
narrative_ontology:measurement(seco_tr_t30, second_amendment_arms_right__individual_right_reading, theater_ratio, 30, 0.65).
narrative_ontology:measurement(seco_tr_t45, second_amendment_arms_right__individual_right_reading, theater_ratio, 45, 0.6).
narrative_ontology:measurement(seco_tr_t60, second_amendment_arms_right__individual_right_reading, theater_ratio, 60, 0.55).
narrative_ontology:measurement(seco_tr_t75, second_amendment_arms_right__individual_right_reading, theater_ratio, 75, 0.42).
narrative_ontology:measurement(seco_tr_t90, second_amendment_arms_right__individual_right_reading, theater_ratio, 90, 0.35).

% Extraction over time
narrative_ontology:measurement(seco_be_t0, second_amendment_arms_right__individual_right_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(seco_be_t15, second_amendment_arms_right__individual_right_reading, base_extractiveness, 15, 0.32).
narrative_ontology:measurement(seco_be_t30, second_amendment_arms_right__individual_right_reading, base_extractiveness, 30, 0.36).
narrative_ontology:measurement(seco_be_t45, second_amendment_arms_right__individual_right_reading, base_extractiveness, 45, 0.4).
narrative_ontology:measurement(seco_be_t60, second_amendment_arms_right__individual_right_reading, base_extractiveness, 60, 0.44).
narrative_ontology:measurement(seco_be_t75, second_amendment_arms_right__individual_right_reading, base_extractiveness, 75, 0.5).
narrative_ontology:measurement(seco_be_t90, second_amendment_arms_right__individual_right_reading, base_extractiveness, 90, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(seco_su_t0, second_amendment_arms_right__individual_right_reading, suppression_requirement, 0, 0.15).
narrative_ontology:measurement(seco_su_t15, second_amendment_arms_right__individual_right_reading, suppression_requirement, 15, 0.18).
narrative_ontology:measurement(seco_su_t30, second_amendment_arms_right__individual_right_reading, suppression_requirement, 30, 0.25).
narrative_ontology:measurement(seco_su_t45, second_amendment_arms_right__individual_right_reading, suppression_requirement, 45, 0.3).
narrative_ontology:measurement(seco_su_t60, second_amendment_arms_right__individual_right_reading, suppression_requirement, 60, 0.35).
narrative_ontology:measurement(seco_su_t75, second_amendment_arms_right__individual_right_reading, suppression_requirement, 75, 0.48).
narrative_ontology:measurement(seco_su_t90, second_amendment_arms_right__individual_right_reading, suppression_requirement, 90, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(second_amendment_arms_right__individual_right_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(second_amendment_arms_right__individual_right_reading, second_amendment_arms_right__collective_right_reading).
narrative_ontology:affects_constraint(second_amendment_arms_right__individual_right_reading, second_amendment_arms_right__civic_republican_reading).

% DUAL FORMULATION NOTE:
% Constraint family second_amendment_arms_right: individual_right_reading (this story), collective_right_reading, civic_republican_reading. The readings share one constitutional text but differ in who holds the right, who is constrained, and who benefits; they are decomposed rather than averaged because their beneficiary sets and extractiveness values differ.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
