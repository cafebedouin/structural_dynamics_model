% ============================================================================
% CONSTRAINT STORY: nuclear_impossibility_kernel__credibility_paradox_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_nuclear_impossibility_kernel__credibility_paradox_reading, []).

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
 *   constraint_id: nuclear_impossibility_kernel__credibility_paradox_reading
 *   human_readable: Nuclear Deterrence Credibility Paradox
 *   domain: strategic/international_relations/security
 *
 * SUMMARY:
 *   Nuclear deterrence rests on a threat that must be believed to work and
 *   that would be catastrophic to execute. This reading takes the paradox at
 *   face value: because execution destroys the ends the threat serves, the
 *   use-threat is inherently incredible, and deterrence is unstable rather
 *   than self-sustaining. The observable consequences are a permanent search
 *   for usable options - counterforce targeting, limited-war plans, flexible
 *   response - and the rhetorical maintenance of unthinkability alongside
 *   those plans. The constraint is the standing arrangement of nuclear
 *   posture and its credibility enterprise, assessed here as a hybrid of
 *   genuine coordination (mutual restraint, crisis management, alliance
 *   assurance) and asymmetric extraction (existential risk imposed on
 *   populations, resources and authority captured by the strategic
 *   establishment, decision power concentrated in launch chains). The reading
 *   does not claim the arrangement protects nothing; it claims the protection
 *   is unstable and that the credibility problem is managed rather than
 *   solved.
 *
 * KEY AGENTS:
 *   - nuclear_weapons_states: agenda setter and beneficiary (institutional/constrained) - hold the arsenals and set doctrine
 *   - strategic_deterrence_establishment: beneficiary (organized/mobile) - budgets, careers, and authority scale with the credibility problem
 *   - allied_protected_states: beneficiary (institutional/constrained) - receive assurance without controlling the posture
 *   - rival_nuclear_commands: counterpart agenda setter (institutional/constrained) - mirrored launch apparatus
 *   - urban_target_populations: primary target (powerless/trapped) - bear the hostage risk
 *   - non_nuclear_states: target (moderate/constrained) - exposed to a conflict among others
 *   - nuclear_alert_crews: target (moderate/constrained) - maintain and would execute under secrecy
 *   - disarmament_civil_society: excluded (organized/mobile) - would object but is outside posture decisions
 *   - strategic_studies_scholars: analytical observer (analytical/analytical) - model credibility and escalation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(nuclear_impossibility_kernel__credibility_paradox_reading, 0.62).
domain_priors:suppression_score(nuclear_impossibility_kernel__credibility_paradox_reading, 0.66).
domain_priors:theater_ratio(nuclear_impossibility_kernel__credibility_paradox_reading, 0.58).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(nuclear_impossibility_kernel__credibility_paradox_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(nuclear_impossibility_kernel__credibility_paradox_reading, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(nuclear_impossibility_kernel__credibility_paradox_reading, theater_ratio, 0.58).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(nuclear_impossibility_kernel__credibility_paradox_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(nuclear_impossibility_kernel__credibility_paradox_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(nuclear_impossibility_kernel__credibility_paradox_reading, tangled_rope).
narrative_ontology:human_readable(nuclear_impossibility_kernel__credibility_paradox_reading, "Nuclear Deterrence Credibility Paradox").
narrative_ontology:topic_domain(nuclear_impossibility_kernel__credibility_paradox_reading, "strategic/international_relations/security").

domain_priors:requires_active_enforcement(nuclear_impossibility_kernel__credibility_paradox_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(nuclear_impossibility_kernel__credibility_paradox_reading, 'a2837d05-59aa-4729-b73e-461acdaad7e7').
narrative_ontology:cs_kernel_codification('a2837d05-59aa-4729-b73e-461acdaad7e7', distributed).
narrative_ontology:cs_authority_grounding('a2837d05-59aa-4729-b73e-461acdaad7e7', practice).
narrative_ontology:cs_interpretation_layer_present('a2837d05-59aa-4729-b73e-461acdaad7e7').
narrative_ontology:cs_reading_relation('a2837d05-59aa-4729-b73e-461acdaad7e7', nuclear_impossibility_kernel__structural_contraction_reading, influences).
narrative_ontology:cs_reading_relation('a2837d05-59aa-4729-b73e-461acdaad7e7', nuclear_impossibility_kernel__rational_dropout_reading, coexists_with).
narrative_ontology:cs_axiom('a2837d05-59aa-4729-b73e-461acdaad7e7', foundational, use_threat_inherently_incredible).
narrative_ontology:cs_axiom_status(use_threat_inherently_incredible, holdable).
narrative_ontology:cs_axiom_grounding('a2837d05-59aa-4729-b73e-461acdaad7e7', use_threat_inherently_incredible, instrumental).
narrative_ontology:cs_axiom('a2837d05-59aa-4729-b73e-461acdaad7e7', foundational, unthinkability_is_rhetorical_convention).
narrative_ontology:cs_axiom_status(unthinkability_is_rhetorical_convention, holdable).
narrative_ontology:cs_axiom_grounding('a2837d05-59aa-4729-b73e-461acdaad7e7', unthinkability_is_rhetorical_convention, empirically_contingent).
narrative_ontology:cs_axiom('a2837d05-59aa-4729-b73e-461acdaad7e7', secondary, escalation_ladders_remain_traversable).
narrative_ontology:cs_axiom_status(escalation_ladders_remain_traversable, holdable).
narrative_ontology:cs_axiom_grounding('a2837d05-59aa-4729-b73e-461acdaad7e7', escalation_ladders_remain_traversable, empirically_contingent).
narrative_ontology:cs_reference_frame('a2837d05-59aa-4729-b73e-461acdaad7e7', assured_retaliation_framework).
narrative_ontology:cs_drift_state('a2837d05-59aa-4729-b73e-461acdaad7e7', contemporary_modernization_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('a2837d05-59aa-4729-b73e-461acdaad7e7', '').
narrative_ontology:cs_kernel_id(nuclear_impossibility_kernel__credibility_paradox_reading, nuclear_impossibility_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(nuclear_impossibility_kernel__credibility_paradox_reading, nuclear_weapons_states).
narrative_ontology:constraint_beneficiary(nuclear_impossibility_kernel__credibility_paradox_reading, strategic_deterrence_establishment).
narrative_ontology:constraint_beneficiary(nuclear_impossibility_kernel__credibility_paradox_reading, allied_protected_states).
narrative_ontology:constraint_victim(nuclear_impossibility_kernel__credibility_paradox_reading, urban_target_populations).
narrative_ontology:constraint_victim(nuclear_impossibility_kernel__credibility_paradox_reading, non_nuclear_states).
narrative_ontology:constraint_victim(nuclear_impossibility_kernel__credibility_paradox_reading, nuclear_alert_crews).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Possess the arsenals, set declaratory doctrine and alert posture, and adjudicate what counts as a credible threat. They hold coercive leverage and status from the weapons, but they also sit inside the hostage structure they maintain: their cities are targetable and their authority depends on sustaining a belief in use that their own planners doubt. Exit into a non-nuclear security order is available in principle and costly in practice.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__credibility_paradox_reading, nuclear_weapons_states, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(nuclear_impossibility_kernel__credibility_paradox_reading, nuclear_weapons_states, beneficiary).

% The laboratories, contractors, war colleges, think tanks, and career officers who produce the analyses, options, and doctrines that make the use-threat appear credible. Their budgets, prestige, and professional identity scale with the perceived severity of the credibility problem; they are rewarded for generating usable options and for warning against vulnerabilities. They could leave for adjacent technical or academic work, but the institutional returns to staying are high.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__credibility_paradox_reading, strategic_deterrence_establishment, beneficiary,
    organized, biographical, mobile, national).

% Shelter under extended deterrence without controlling the arsenals or the decision to use them. They receive assurance and status within the alliance, while their territory may become a theater in a conflict they did not choose. Alternatives such as independent arsenals or neutral security arrangements are expensive and slow, so they stay inside the umbrella.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__credibility_paradox_reading, allied_protected_states, beneficiary,
    institutional, generational, constrained, global).

% The mirrored decision apparatus whose launch choices are the object of the threat. They face the credibility problem from the other side: their threats must appear usable while their own survival is at stake. They cannot exit the mutual-hostage relation unilaterally without accepting a perceived strategic disadvantage.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__credibility_paradox_reading, rival_nuclear_commands, agenda_setter,
    institutional, generational, constrained, global).

% Their cities are the objects in which retaliation is denominated - the hostage that gives the threat its meaning. They have no voice in posture decisions, no exit from being targeted, and no practical way to verify the protective claims made on their behalf. They bear the existential risk whether or not the deterrent ever fires.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__credibility_paradox_reading, urban_target_populations, payer,
    powerless, biographical, trapped, global).

% Live under arsenals they do not control and treaty bargains they did not set. Some are pressed toward proliferation by the security environment, others toward disarmament diplomacy; both paths are constrained by the recognized possessors' continued armament. Their territory, economy, and political order are exposed to a conflict among others.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__credibility_paradox_reading, non_nuclear_states, payer,
    moderate, biographical, constrained, global).

% The officers and crews who maintain, guard, and would execute the weapons. They are trained to make the incredible credible under extreme time pressure and strict secrecy, bearing the paradox directly in their professional lives. Exit is possible but slow, and the duties follow them into family life and career identity.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__credibility_paradox_reading, nuclear_alert_crews, payer,
    moderate, biographical, constrained, national).

% Survivor communities, scientists, legal advocates, and treaty campaigns - including the humanitarian-disarmament states and the hibakusha - who argue that the credibility paradox shows deterrence to be a source of danger rather than a guarantee. They can organize, litigate, and testify, but they do not set posture or doctrine. Their exits are open: they pursue treaties, courts, and public opinion instead of the strategic command.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__credibility_paradox_reading, disarmament_civil_society, excluded,
    organized, generational, mobile, global).

% The academic and policy analysts who model credibility, escalation, and stability. They produce the frameworks that the establishment uses and that critics contest; they neither bear the existential costs directly nor collect the procurement gains. Their exit is the analytical distance from the operational chain.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__credibility_paradox_reading, strategic_studies_scholars, observer,
    analytical, generational, analytical, universal).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(nuclear_impossibility_kernel__credibility_paradox_reading, strategic_deterrence_establishment).
narrative_ontology:fixing_cost_class(nuclear_impossibility_kernel__credibility_paradox_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Sustains a shared expectation of non-use among nuclear-armed adversaries: crisis communication, mutual restraint from deliberate first strike, and management of accidental or unauthorized use. It also coordinates security assurance for allied states that cannot defend themselves alone.
% TRANSFER_FUNCTION: Moves existential risk onto urban populations and non-nuclear states, transfers resources and decision authority to arsenals, command systems, and the strategic establishment, and moves assurance to allies and status to possessors. The threat itself is the currency.
% ABSENT_VOICES: Urban target populations, non-nuclear states without an umbrella, alert crews, and future generations would object if seated at the table. Their objections are carried only indirectly, by humanitarian-disarmament campaigns, the hibakusha, the treaty-on-prohibition states, and advisory legal proceedings such as the 1996 International Court of Justice opinion. They are outside the posture decisions.
% DISAPPEARANCE_RATIONALE: If the deterrence posture and its credibility machinery vanished overnight, alliance guarantees would lose their backing, several states would face immediate security crises, the strategic establishment would lose its function, and the material arsenals would become an unmanaged hazard. The security order would reorganize around some other arrangement - defense, disarmament regimes, or new alliances - rather than remain unchanged.
% FOUNDING_PROBLEM: After 1945, states sought to prevent great-power war and nuclear use by making aggression costlier than any possible gain, and to secure themselves against a rival with the same ambition. The arrangement was built to make the cost of war unmistakable and retaliation assured.
% FOUNDING_PROBLEM_CORROBORATION: Nuclear-armed states and their strategic establishments attest the problem is live, citing proliferation and adversary modernization. Outside the benefiting parties, the hibakusha, humanitarian-disarmament coalitions, treaty-on-prohibition states, the 1996 International Court of Justice advisory opinion, and declassified accident histories - Goldsboro, the 1983 Soviet false alarm, the 1995 Norway rocket - attest that the protective claim is unstable and that the arrangement has partly outlived its stated purpose. Historians and escalation scholars dispute both readings.
narrative_ontology:disappearance_verdict(nuclear_impossibility_kernel__credibility_paradox_reading, world_rearranges).
narrative_ontology:founding_problem_status(nuclear_impossibility_kernel__credibility_paradox_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(nuclear_impossibility_kernel__credibility_paradox_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(nuclear_impossibility_kernel__credibility_paradox_reading, 'none', 1).
narrative_ontology:epsilon_provenance(nuclear_impossibility_kernel__credibility_paradox_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(nuclear_impossibility_kernel__credibility_paradox_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(nuclear_impossibility_kernel__credibility_paradox_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(nuclear_impossibility_kernel__credibility_paradox_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.62 rather than higher because the arrangement delivers a real if contested coordination good - no great-power nuclear war has occurred - while imposing hostage risk and sustaining a large enterprise; the credibility reading holds the protective function to be unstable, not zero. Suppression (0.66) reflects the absence of exit: populations cannot opt out of being targeted, states cannot easily leave the system, and secrecy and classification limit contestation. Theater (0.58) is substantial because declaratory unthinkability coexists with operational plans for use; the gap between the rhetoric and the war plan is the performative component. Accessibility collapse (0.60) reflects that defense, disarmament, and opt-out alternatives exist but are constrained; resistance (0.45) reflects active disarmament advocacy, non-nuclear state pressure, and internal professional dissent. The interval spans 1945-2025 at one unit per year, and the measurement series run on one shared six-point grid, so no metric is silently backfilled at a time point where it was not authored; the series shows Cold War enforcement intensification, post-Cold War decline, and contemporary modernization.
 *
 * PERSPECTIVAL GAP:
 *   From the weapons-state seat and the establishment seat the arrangement looks like a managed security dilemma with real coordination benefits and a survivable credibility problem. From the urban-population seat and the non-nuclear-state seat the same structure is an imposed hostage relation whose protective claims cannot be verified by those who bear them. From the alert-crew seat the paradox is a daily professional condition - train to make the incredible credible. The engine computes these divergences from power, exit options, and beneficiary/victim declarations; the claimed type does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Nuclear weapons states are declared beneficiaries for the leverage and status the arsenals provide, but they also sit inside the hostage structure, so their derived directionality should land between beneficiary and symmetric; no override is authored because their constrained exit and institutional power already modulate the derivation. The strategic establishment and allied protected states are beneficiaries with low d. Urban populations, non-nuclear states, and alert crews are victims with high d, and trapped or constrained exit pushes them toward the target end. Disarmament civil society is excluded and mobile, near symmetric. Scholars are analytical.
 *
 * MANDATROPHY ANALYSIS:
 *   The open question is whether the credibility enterprise still serves its founding coordination function or has become an inertial apparatus sustained by budgets and institutional identity. If theater continues to rise while extractiveness rises and resistance falls, the arrangement drifts toward an administered-for-its-own-sake condition rather than a tangled rope with a live coordination core. Requiring both a named coordination function and named victims keeps those possibilities distinct: the protective narrative alone cannot certify the arrangement as coordination, and the real avoidance of great-power war keeps it from reading as pure extraction. Fixing is prohibitive: whoever could dismantle the arrangement would first need an alternative security order, and the cost of building one exceeds what any single actor would bear.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_credibility,
    'Where does this reading locate the kernel''s contest: in the credibility of the use-threat, in the physical impossibility of victory, or in the cost calculus?',
    'Hold the kernel fixed and compare the three readings'' structural outputs - beneficiary and victim sets, epsilon, and the claimed locus of failure.',
    'If the contest is genuinely about credibility, extraction is borne by those inside the credibility enterprise and by hostage populations; if it is about physics or cost, the victim set shifts toward all of humanity and the extraction toward states'' decision structures.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location_credibility, conceptual, 'Where this reading locates the kernel contest.').

omega_variable(
    sibling_reading_structural_delta,
    'What would the sibling readings change structurally if authored as their own constraints?',
    'Author structural_contraction_reading and rational_dropout_reading separately and diff their beneficiary/victim declarations, exit options, and extraction against this file.',
    'The structural contraction reading would likely lower extractiveness, since an impossibility no one administers, and raise accessibility collapse; the rational dropout reading would shift victims toward decision-makers and raise the weight of cost calculation. This reading''s higher theater ratio and establishment-beneficiary set would then be measurable as the credibility-specific delta.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'Structural delta predicted for sibling readings.').

omega_variable(
    unthinkability_rhetorical_or_structural,
    'Is unthinkability a structural fact about nuclear use or a rhetorical convention that coexists with detailed war planning?',
    'Declassified war plans, targeting lists, exercise scenarios, and launch-officer testimony; compare declaratory doctrine against operational planning documents.',
    'If rhetorical, the theater ratio is higher than authored and the arrangement is more extractive; if structural, the credibility paradox is less destabilizing and the arrangement moves toward rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(unthinkability_rhetorical_or_structural, empirical, 'Whether unthinkability is rhetorical or structural.').

omega_variable(
    limited_nuclear_war_traversability,
    'Are escalation ladders actually traversable in a controlled way, or does any nuclear use collapse into general exchange?',
    'Command-and-control modeling, historical near-miss analysis, and study of decision timelines and communication degradation under nuclear use.',
    'If ladders are traversable, the search for usable options is instrumentally rational and extraction is more about arms racing than hostage risk; if not, the credibility paradox is sharpened and the usable-options enterprise is largely theater.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(limited_nuclear_war_traversability, empirical, 'Whether limited nuclear options are real or theatrical.').

omega_variable(
    gain_capture_ambiguity,
    'Do the gains of the credibility enterprise accrue primarily to the strategic establishment or to the weapons states'' coercive leverage?',
    'Budget and procurement traces, revolving-door data between laboratories or contractors and policy, and comparison of states with and without large strategic establishments.',
    'If the establishment captures the gains, the receipt surface points at an organized beneficiary and the arrangement reads as a professional-rent structure; if states capture them, the gains are geopolitical and the establishment is a service provider. The piton-versus-tangled-rope distinction turns on this.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(gain_capture_ambiguity, empirical, 'Who captures the gains of the credibility enterprise.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(nuclear_impossibility_kernel__credibility_paradox_reading, 0, 80).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(nucl_tr_t0, nuclear_impossibility_kernel__credibility_paradox_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(nucl_tr_t16, nuclear_impossibility_kernel__credibility_paradox_reading, theater_ratio, 16, 0.3).
narrative_ontology:measurement(nucl_tr_t32, nuclear_impossibility_kernel__credibility_paradox_reading, theater_ratio, 32, 0.38).
narrative_ontology:measurement(nucl_tr_t48, nuclear_impossibility_kernel__credibility_paradox_reading, theater_ratio, 48, 0.42).
narrative_ontology:measurement(nucl_tr_t64, nuclear_impossibility_kernel__credibility_paradox_reading, theater_ratio, 64, 0.5).
narrative_ontology:measurement(nucl_tr_t80, nuclear_impossibility_kernel__credibility_paradox_reading, theater_ratio, 80, 0.58).

% Extraction over time
narrative_ontology:measurement(nucl_be_t0, nuclear_impossibility_kernel__credibility_paradox_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(nucl_be_t16, nuclear_impossibility_kernel__credibility_paradox_reading, base_extractiveness, 16, 0.42).
narrative_ontology:measurement(nucl_be_t32, nuclear_impossibility_kernel__credibility_paradox_reading, base_extractiveness, 32, 0.52).
narrative_ontology:measurement(nucl_be_t48, nuclear_impossibility_kernel__credibility_paradox_reading, base_extractiveness, 48, 0.4).
narrative_ontology:measurement(nucl_be_t64, nuclear_impossibility_kernel__credibility_paradox_reading, base_extractiveness, 64, 0.45).
narrative_ontology:measurement(nucl_be_t80, nuclear_impossibility_kernel__credibility_paradox_reading, base_extractiveness, 80, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(nucl_su_t0, nuclear_impossibility_kernel__credibility_paradox_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(nucl_su_t16, nuclear_impossibility_kernel__credibility_paradox_reading, suppression_requirement, 16, 0.78).
narrative_ontology:measurement(nucl_su_t32, nuclear_impossibility_kernel__credibility_paradox_reading, suppression_requirement, 32, 0.88).
narrative_ontology:measurement(nucl_su_t48, nuclear_impossibility_kernel__credibility_paradox_reading, suppression_requirement, 48, 0.62).
narrative_ontology:measurement(nucl_su_t64, nuclear_impossibility_kernel__credibility_paradox_reading, suppression_requirement, 64, 0.55).
narrative_ontology:measurement(nucl_su_t80, nuclear_impossibility_kernel__credibility_paradox_reading, suppression_requirement, 80, 0.66).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(nuclear_impossibility_kernel__credibility_paradox_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(nuclear_impossibility_kernel__credibility_paradox_reading, nuclear_impossibility_kernel__structural_contraction_reading).
narrative_ontology:affects_constraint(nuclear_impossibility_kernel__credibility_paradox_reading, nuclear_impossibility_kernel__rational_dropout_reading).

% DUAL FORMULATION NOTE:
% The nuclear_impossibility_kernel decomposes into three readings - credibility paradox, structural contraction, and rational dropout - because the colloquial label nuclear impossibility conflates a claim about the incredibility of use-threats, a claim about physical annihilation, and a claim about rational cost dominance. Each reading has a distinct epsilon, victim set, and failure mode; they are linked rather than merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
