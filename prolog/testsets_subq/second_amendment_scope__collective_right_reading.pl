% ============================================================================
% CONSTRAINT STORY: second_amendment_scope__collective_right_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [CONTESTED]
% ============================================================================

:- module(constraint_second_amendment_scope__collective_right_reading, []).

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
 *   constraint_id: second_amendment_scope__collective_right_reading
 *   human_readable: Second Amendment as State Militia Authority (collective-right reading)
 *   domain: constitutional_law/rights_jurisprudence
 *
 * SUMMARY:
 *   This story instantiates the collective-right reading of the
 *   second_amendment_scope kernel: the Amendment protects the states'
 *   authority to maintain organized militias rather than an individual
 *   ownership right. It is one of three linked readings
 *   (individual_right_reading, civic_right_reading) generated under the
 *   epsilon-invariance principle; each reading is a separate constraint with
 *   its own beneficiary/victim structure and its own extractiveness. The
 *   referent is the standing arrangement under contest, namely who holds the
 *   protected right over the means of armed force. By this reading's lights
 *   the arrangement is narrow institutional coordination between the states
 *   and the militia establishment, so extractiveness is low relative to the
 *   individual-right reading, which must measure the same arrangement as a
 *   burden on rights-holders. The expected structural delta is realized:
 *   states and militias sit in the beneficiary set, individuals are excluded
 *   from protection and appear only as payers, and regulatory authority is
 *   correspondingly broad.
 *
 * KEY AGENTS:
 *   - state_governments: beneficiary and agenda setter [institutional / arbitrage]
 *   - organized_militia: beneficiary [organized / constrained]
 *   - federal_arms_regulators: agenda setter [institutional / constrained]
 *   - individual_firearm_owners: payer [moderate / constrained]
 *   - black_gun_owners: payer [powerless / trapped]
 *   - gun_rights_litigants: excluded [organized / constrained]
 *   - constitutional_historians: analytical observer [analytical / analytical]
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(second_amendment_scope__collective_right_reading, 0.3).
domain_priors:suppression_score(second_amendment_scope__collective_right_reading, 0.3).
domain_priors:theater_ratio(second_amendment_scope__collective_right_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(second_amendment_scope__collective_right_reading, extractiveness, 0.3).
narrative_ontology:constraint_metric(second_amendment_scope__collective_right_reading, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(second_amendment_scope__collective_right_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(second_amendment_scope__collective_right_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(second_amendment_scope__collective_right_reading, resistance, 0.7).

% --- Constraint claim ---
narrative_ontology:constraint_claim(second_amendment_scope__collective_right_reading, tangled_rope).
narrative_ontology:human_readable(second_amendment_scope__collective_right_reading, "Second Amendment as State Militia Authority (collective-right reading)").
narrative_ontology:topic_domain(second_amendment_scope__collective_right_reading, "constitutional_law/rights_jurisprudence").

domain_priors:requires_active_enforcement(second_amendment_scope__collective_right_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(second_amendment_scope__collective_right_reading, 'c875a4fa-4ef5-4f98-9e03-77104b14fa1b').
narrative_ontology:cs_kernel_codification('c875a4fa-4ef5-4f98-9e03-77104b14fa1b', fixed_text).
narrative_ontology:cs_authority_grounding('c875a4fa-4ef5-4f98-9e03-77104b14fa1b', lineage).
narrative_ontology:cs_interpretation_layer_present('c875a4fa-4ef5-4f98-9e03-77104b14fa1b').
narrative_ontology:cs_reading_relation('c875a4fa-4ef5-4f98-9e03-77104b14fa1b', second_amendment_scope__individual_right_reading, forecloses).
narrative_ontology:cs_reading_relation('c875a4fa-4ef5-4f98-9e03-77104b14fa1b', second_amendment_scope__civic_right_reading, coexists_with).
narrative_ontology:cs_axiom('c875a4fa-4ef5-4f98-9e03-77104b14fa1b', foundational, militia_authority_is_the_amendment_object).
narrative_ontology:cs_axiom_status(militia_authority_is_the_amendment_object, holdable).
narrative_ontology:cs_axiom_grounding('c875a4fa-4ef5-4f98-9e03-77104b14fa1b', militia_authority_is_the_amendment_object, conventional).
narrative_ontology:cs_axiom('c875a4fa-4ef5-4f98-9e03-77104b14fa1b', foundational, individual_ownership_stands_outside_amendment_protection).
narrative_ontology:cs_axiom_status(individual_ownership_stands_outside_amendment_protection, holdable).
narrative_ontology:cs_axiom_grounding('c875a4fa-4ef5-4f98-9e03-77104b14fa1b', individual_ownership_stands_outside_amendment_protection, empirically_contingent).
narrative_ontology:cs_reference_frame('c875a4fa-4ef5-4f98-9e03-77104b14fa1b', state_militia_security_framework).
narrative_ontology:cs_drift_state('c875a4fa-4ef5-4f98-9e03-77104b14fa1b', post_heller_mcdonald_jurisprudence, gap(repudiation_pressure, severe, true)).
narrative_ontology:cs_created_at('c875a4fa-4ef5-4f98-9e03-77104b14fa1b', '').
narrative_ontology:cs_kernel_id(second_amendment_scope__collective_right_reading, second_amendment_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(second_amendment_scope__collective_right_reading, state_governments).
narrative_ontology:constraint_beneficiary(second_amendment_scope__collective_right_reading, organized_militia).
narrative_ontology:constraint_victim(second_amendment_scope__collective_right_reading, individual_firearm_owners).
narrative_ontology:constraint_victim(second_amendment_scope__collective_right_reading, black_gun_owners).
narrative_ontology:constraint_vindicates(second_amendment_scope__collective_right_reading, state_militia_authority).
narrative_ontology:constraint_vindicates(second_amendment_scope__collective_right_reading, plenary_legislative_power_over_arms).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Maintains the state's defense establishment: charters and officers militia units, funds armories, sets licensing and carry rules, and under this reading holds the Amendment's protection for that establishment. The authority flows to it; it can arm or disarm and chooses how much of the state's police power to spend on firearms. As a sovereign it has wide discretion within its own constitution and federal limits rather than a meaningful exit.
narrative_ontology:constraint_stakeholder(second_amendment_scope__collective_right_reading, state_governments, beneficiary,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(second_amendment_scope__collective_right_reading, state_governments, agenda_setter).

% The state's organized militia (National Guard and state defense forces): the 'well-regulated militia' this reading treats as the Amendment's object. It receives arms, funding, and legal recognition, but its equipment and pay come through the state and federal governments and it can be federalized without state consent. It cannot choose the government that defines its existence.
narrative_ontology:constraint_stakeholder(second_amendment_scope__collective_right_reading, organized_militia, beneficiary,
    organized, generational, constrained, national).

% Congress and the federal arms-regulatory agencies administer the National Firearms Act, the Gun Control Act, licensing, and the background-check system. Under this reading no individual right stands between them and the regulated public, so their authority is broad. They are bounded by politics, appropriations, and, after Heller, a now-recognized individual right, but they administer the arrangement rather than exiting it.
narrative_ontology:constraint_stakeholder(second_amendment_scope__collective_right_reading, federal_arms_regulators, agenda_setter,
    institutional, generational, constrained, national).

% Own, keep, and carry firearms for self-defense, hunting, and community; they must comply with licensing, registration, and prohibition regimes or face criminal liability. Under this reading they have no federal constitutional claim against those regimes, and their recourse is the political process, state constitutions, or state courts. They can move states or give up possession, but they cannot leave the regulated class while keeping arms.
narrative_ontology:constraint_stakeholder(second_amendment_scope__collective_right_reading, individual_firearm_owners, payer,
    moderate, biographical, constrained, national).

% Black firearm owners, whose possession has been the explicit object of disarmament from Reconstruction through the Black Panther era. Under this reading no federal claim stood between them and state or federal disarmament, and they had the least political power to obtain relief. They cannot rely on the courts, and they face enforcement patterns in their communities that they cannot change.
narrative_ontology:constraint_stakeholder(second_amendment_scope__collective_right_reading, black_gun_owners, payer,
    powerless, biographical, trapped, national).

% Advocacy organizations and individual plaintiffs who assert a personal self-defense right in federal court. Under this reading their claims are dismissed for lack of standing or for failure to state a claim, so they sit outside the adjudicative conversation even though admitting them would change it. They can litigate in state court, in friendlier circuits, or in scholarship.
narrative_ontology:constraint_stakeholder(second_amendment_scope__collective_right_reading, gun_rights_litigants, excluded,
    organized, biographical, constrained, national).

% Study the founding-era militia system, the English Bill of Rights, the state ratifying conventions, and the drafting history. They neither collect from nor pay for the arrangement; they supply the evidence each reading cites and can move between readings as the evidence is weighed.
narrative_ontology:constraint_stakeholder(second_amendment_scope__collective_right_reading, constitutional_historians, observer,
    analytical, civilizational, analytical, universal).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(second_amendment_scope__collective_right_reading, state_governments).
narrative_ontology:fixing_cost_class(second_amendment_scope__collective_right_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Organizes the common defense by preserving the states' capacity to raise, arm, and discipline militia forces, and settles the founding-era allocation question of who controls the means of armed force: states keep their defense establishments while Congress is barred from dissolving them.
% TRANSFER_FUNCTION: Moves authority over the means of armed force from individuals to state and federal legislatures: the individual yields compliance with licensing, registration, and prohibition regimes and receives no federal constitutional claim in return, while the state receives the power to arm or disarm.
% ABSENT_VOICES: Individual rights claimants are absent from the adjudicative conversation: under this reading they lack standing, so the courts that shaped the doctrine heard governments and militia officers. Also absent are the disarmed minority communities whose interests were never represented in those courts.
% DISAPPEARANCE_RATIONALE: The reading is the constitutional warrant for the arms-regulatory apparatus: if it vanished, every licensing, registration, and prohibition scheme would face an individual-rights challenge, a large share of federal and state firearms regulation would be litigated for validity, and the allocation of militia authority between states and individuals would shift. In its dominance era this would have been a constitutional revolution; after Heller and McDonald the rearrangement is smaller but still real, because the reading still supplies the state-militia premise behind the National Guard structure and the 'presumptively lawful' regulatory perimeter.
% FOUNDING_PROBLEM: The Anti-Federalist problem: a federal standing army plus congressional power over arming the militia could dissolve the states' security establishments and leave the new government with a monopoly on force. The Amendment was demanded as an assurance that the states would keep their militias and the means to arm them.
% FOUNDING_PROBLEM_CORROBORATION: The founding-era record (Anti-Federalist papers, the ratifying conventions' recommended amendments, Madison's Federalist 46) attests the militia-security problem from outside the benefiting parties. Contemporary attestation is split: the Heller majority acknowledged the militia purpose while rejecting the collective reading; constitutional historians in the republican-tradition school attest the militia-security reading; the states' adjutants general attest a continuing federalism interest; individual-right scholars attest that the militia problem was secondary. No seat inside the benefiting set is treated as sufficient corroboration on its own.
narrative_ontology:disappearance_verdict(second_amendment_scope__collective_right_reading, world_rearranges).
narrative_ontology:founding_problem_status(second_amendment_scope__collective_right_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(second_amendment_scope__collective_right_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(second_amendment_scope__collective_right_reading, 'none', 1).
narrative_ontology:epsilon_provenance(second_amendment_scope__collective_right_reading, 0.3, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(second_amendment_scope__collective_right_reading_tests).
:- end_tests(second_amendment_scope__collective_right_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored descriptively and independently of the claim. Extractiveness (0.30 at interval end) is low because the reading's object is narrow: it allocates authority between state and federal governments rather than governing individuals directly, and the extraction it carries is the burden individuals bear with no federal claim (licensing, registration, prohibition, disarmament risk). Suppression (0.30 at interval end) tracks the active force needed to keep the alternative reading out of the federal courts: minimal in 1939 when few litigants existed, peaking around 2008 when a mature individual-right litigation movement had to be dismissed, and falling after Heller and McDonald. Theater ratio (0.45) records that the militia premise was already substantially ceremonial in the twentieth century: the National Guard is a federally funded reserve component and the universal militia is gone, while the doctrine's real work was allocating regulatory power. Resistance (0.70) is high because the reading was displaced by a sustained scholarly and litigative campaign. Accessibility collapse (0.55) is moderate: federal individual-right claims were foreclosed under the reading, but state constitutions, electoral channels, and scholarship remained open. The series share one eight-point grid (1939, 1960, 1975, 1990, 2000, 2008, 2010, 2026) so every metric is authored at every examined point, and the endpoint values equal the base properties.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge structurally rather than rhetorically. State governments (institutional power, wide policy discretion, generational horizon) sit near the beneficiary end: the reading hands them the protected authority and they choose how much to arm or disarm. The organized militia sits near the beneficiary end too but with constrained exit, since it is funded and equipped by the governments that define it. Individual firearm owners (moderate power, biographical horizon, constrained exit) sit nearer the target end: they carry the regulatory burden and can obtain relief only outside the reading's federal forum. Black gun owners (powerless, trapped) sit nearest the full-target end, since the same doctrine that denied a federal claim was applied to disarm them with no realistic exit. Gun-rights litigants are excluded rather than coordinated, and historians occupy the analytical seat.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: state_governments and organized_militia, because the protected object is the states' defense establishment; their directionality is low, on the subsidy side. Victims and payers: individual_firearm_owners and black_gun_owners, because the reading denies them a federal claim and leaves the whole regulatory burden on them; their directionality is high, on the target side. No directionality overrides are authored: the structural derivation from beneficiary/victim declarations plus exit options already produces the ordering (arbitrage-exit beneficiaries lowest, trapped payers highest).
 *
 * MANDATROPHY ANALYSIS:
 *   The R5 question is whether the reading's founding problem, federal dissolution of the state militia, is still live. It is at best contested: the militia is now the National Guard, federally funded and deployable without state consent, and the universal militia is extinct, yet states retain defense forces and the militia clauses remain in the text. Because founding_problem_status is contested and the disappearance verdict is world_rearranges, the mismatch consumer fires no zombie flag; the question is carried as an omega rather than settled by assertion. The classification also prevents two mislabels: because the reading really does coordinate a federalism problem it is not a pure snare, and because individuals bear real costs through the same structure it is not a pure rope either.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    right_holder_location,
    'Is the Second Amendment''s protected right located in individuals or in the states'' militia establishments?',
    'Textual-structural analysis of the preamble and operative clause together with founding-era ratification evidence and the early pattern of legislative and judicial treatment.',
    'This is the kernel question. If the individual-right reading is correct, the beneficiary set inverts (individuals become rights-holders and regulatory authority contracts); if the civic reading is correct, an individual right exists but is conditioned on militia participation; if this reading is correct, states and militias are the beneficiaries and individuals bear regulation without a federal claim.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(right_holder_location, conceptual, 'Location of the Second Amendment right-holder: individual versus state militia authority.').

omega_variable(
    militia_institutional_obsolescence,
    'Does the extinction of the universal militia and the federal integration of the National Guard leave the reading''s protected object empty?',
    'Institutional analysis of the National Guard''s dual status, state defense forces, and the militia clauses'' current operation, including Perpich v. Department of Defense and post-Bruen state militia provisions.',
    'If the militia is extinct as an independent state establishment, the reading protects an empty set and the arrangement is nearer an inertial shell than a coordination mechanism; if it is live, the federalism coordination is genuine and the tangled-rope classification holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(militia_institutional_obsolescence, empirical, 'Whether the reading''s militia object still exists as an institution.').

omega_variable(
    disarmament_attribution,
    'Is the disarmament of disfavored groups caused by the collective-right reading, or would it have occurred under any reading through the general police power?',
    'Comparative analysis of pre-Heller Second Amendment litigation outcomes for minority defendants, state constitutional claims, and the historical record of disarmament episodes (Reconstruction, the Black Panthers, Japanese-American confiscation).',
    'If the reading is causally inert, the extraction should be attributed to the underlying police power and extractiveness should be lowered; if the reading licensed disarmament by removing any federal check, extractiveness rises and black_gun_owners sit at the full-target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(disarmament_attribution, empirical, 'Whether the doctrine causes or merely fails to prevent disarmament of disfavored groups.').

omega_variable(
    normative_allocation_of_force,
    'Should constitutional protection over the means of force attach to individual self-defense or to the states'' organized defense establishments?',
    'Normative argument rather than empirical data; the framework records the question without adjudicating it.',
    'A preference for individual protection lowers the assessed extractiveness of the individual-right reading; a preference for popular-militia republicanism raises the value of the collective reading''s coordination function.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(normative_allocation_of_force, preference, 'Normative question of where constitutional protection over force should attach.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(second_amendment_scope__collective_right_reading, 1939, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(seco_tr_t1939, second_amendment_scope__collective_right_reading, theater_ratio, 1939, 0.3).
narrative_ontology:measurement(seco_tr_t1960, second_amendment_scope__collective_right_reading, theater_ratio, 1960, 0.35).
narrative_ontology:measurement(seco_tr_t1975, second_amendment_scope__collective_right_reading, theater_ratio, 1975, 0.42).
narrative_ontology:measurement(seco_tr_t1990, second_amendment_scope__collective_right_reading, theater_ratio, 1990, 0.48).
narrative_ontology:measurement(seco_tr_t2000, second_amendment_scope__collective_right_reading, theater_ratio, 2000, 0.52).
narrative_ontology:measurement(seco_tr_t2008, second_amendment_scope__collective_right_reading, theater_ratio, 2008, 0.55).
narrative_ontology:measurement(seco_tr_t2010, second_amendment_scope__collective_right_reading, theater_ratio, 2010, 0.53).
narrative_ontology:measurement(seco_tr_t2026, second_amendment_scope__collective_right_reading, theater_ratio, 2026, 0.45).

% Extraction over time
narrative_ontology:measurement(seco_be_t1939, second_amendment_scope__collective_right_reading, base_extractiveness, 1939, 0.18).
narrative_ontology:measurement(seco_be_t1960, second_amendment_scope__collective_right_reading, base_extractiveness, 1960, 0.23).
narrative_ontology:measurement(seco_be_t1975, second_amendment_scope__collective_right_reading, base_extractiveness, 1975, 0.31).
narrative_ontology:measurement(seco_be_t1990, second_amendment_scope__collective_right_reading, base_extractiveness, 1990, 0.39).
narrative_ontology:measurement(seco_be_t2000, second_amendment_scope__collective_right_reading, base_extractiveness, 2000, 0.44).
narrative_ontology:measurement(seco_be_t2008, second_amendment_scope__collective_right_reading, base_extractiveness, 2008, 0.42).
narrative_ontology:measurement(seco_be_t2010, second_amendment_scope__collective_right_reading, base_extractiveness, 2010, 0.38).
narrative_ontology:measurement(seco_be_t2026, second_amendment_scope__collective_right_reading, base_extractiveness, 2026, 0.3).

% Suppression requirement over time
narrative_ontology:measurement(seco_su_t1939, second_amendment_scope__collective_right_reading, suppression_requirement, 1939, 0.12).
narrative_ontology:measurement(seco_su_t1960, second_amendment_scope__collective_right_reading, suppression_requirement, 1960, 0.18).
narrative_ontology:measurement(seco_su_t1975, second_amendment_scope__collective_right_reading, suppression_requirement, 1975, 0.3).
narrative_ontology:measurement(seco_su_t1990, second_amendment_scope__collective_right_reading, suppression_requirement, 1990, 0.42).
narrative_ontology:measurement(seco_su_t2000, second_amendment_scope__collective_right_reading, suppression_requirement, 2000, 0.55).
narrative_ontology:measurement(seco_su_t2008, second_amendment_scope__collective_right_reading, suppression_requirement, 2008, 0.6).
narrative_ontology:measurement(seco_su_t2010, second_amendment_scope__collective_right_reading, suppression_requirement, 2010, 0.48).
narrative_ontology:measurement(seco_su_t2026, second_amendment_scope__collective_right_reading, suppression_requirement, 2026, 0.3).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(second_amendment_scope__collective_right_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(second_amendment_scope__collective_right_reading, second_amendment_scope__individual_right_reading).
narrative_ontology:affects_constraint(second_amendment_scope__collective_right_reading, second_amendment_scope__civic_right_reading).

% DUAL FORMULATION NOTE:
% The three readings of the second_amendment_scope kernel form a constraint family: the same text supports structurally distinct constraints with different extractiveness, beneficiary sets, and metrics. The collective reading is the federalism formulation, the civic reading the intermediate conditioned-right formulation, and the individual reading the formulation that displaced both in Heller and McDonald. Each is linked to the others so that drift or contamination in one reading can propagate to its siblings.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
