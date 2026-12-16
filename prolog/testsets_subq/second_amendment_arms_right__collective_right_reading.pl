% ============================================================================
% CONSTRAINT STORY: second_amendment_arms_right__collective_right_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_second_amendment_arms_right__collective_right_reading, []).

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
 *   constraint_id: second_amendment_arms_right__collective_right_reading
 *   human_readable: Collective-Right Reading of the Second Amendment (State Militia Authority)
 *   domain: constitutional_law/political_philosophy/legal_interpretation
 *
 * SUMMARY:
 *   The Second Amendment is a single sentence with a prefatory clause ('A
 *   well regulated Militia, being necessary to the security of a free State')
 *   and an operative clause ('the right of the people to keep and bear arms,
 *   shall not be infringed'). This story is the collective-right reading: the
 *   protected right belongs to the states as authority over their militia,
 *   and individuals outside organized militia service have no federal
 *   constitutional claim against plenary regulation. The reading's
 *   institutional career runs from state militia practice and the 1792
 *   Militia Act, through United States v. Miller (1939), which tested the
 *   weapon against its militia relationship and upheld the National Firearms
 *   Act, through the circuit decisions of the 1970s and 1980s, to its
 *   rejection in District of Columbia v. Heller (2008) and McDonald v.
 *   Chicago (2010). The measurement interval 1939-2026 covers the doctrinal
 *   settlement and its collapse. The story is one reading of the
 *   second_amendment_arms_right kernel; sibling readings are separate
 *   constraints linked through the network.
 *
 * KEY AGENTS:
 *   - state_governments: rights-holders under this reading (institutional power, constrained exit) - the protected militia authority
 *   - organized_militia_members: those the reading arms and trains (organized power, constrained exit)
 *   - unorganized_militia_obligors: carry militia obligations with no arms or training (powerless, trapped)
 *   - individual_firearm_owners: denied a federal claim outside militia service (moderate power, constrained exit)
 *   - black_self_defense_organizations: excluded from the militia and disarmed as private force (powerless, trapped)
 *   - federal_firearms_regulators: administer the prohibition regime (institutional power, mobile exit)
 *   - gun_control_advocacy_coalitions: constitutional argument supplied by the reading (organized power, mobile exit)
 *   - federal_courts: author and reverse the doctrine (institutional power, analytical exit)
 *   - second_amendment_scholars: observe and contest all three readings (analytical power, analytical exit)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(second_amendment_arms_right__collective_right_reading, 0.42).
domain_priors:suppression_score(second_amendment_arms_right__collective_right_reading, 0.6).
domain_priors:theater_ratio(second_amendment_arms_right__collective_right_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(second_amendment_arms_right__collective_right_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(second_amendment_arms_right__collective_right_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(second_amendment_arms_right__collective_right_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(second_amendment_arms_right__collective_right_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(second_amendment_arms_right__collective_right_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(second_amendment_arms_right__collective_right_reading, tangled_rope).
narrative_ontology:human_readable(second_amendment_arms_right__collective_right_reading, "Collective-Right Reading of the Second Amendment (State Militia Authority)").
narrative_ontology:topic_domain(second_amendment_arms_right__collective_right_reading, "constitutional_law/political_philosophy/legal_interpretation").

domain_priors:requires_active_enforcement(second_amendment_arms_right__collective_right_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(second_amendment_arms_right__collective_right_reading, 'dd75e9ce-f86a-445b-95a3-f0c6b8473ff0').
narrative_ontology:cs_kernel_codification('dd75e9ce-f86a-445b-95a3-f0c6b8473ff0', fixed_text).
narrative_ontology:cs_authority_grounding('dd75e9ce-f86a-445b-95a3-f0c6b8473ff0', lineage).
narrative_ontology:cs_interpretation_layer_present('dd75e9ce-f86a-445b-95a3-f0c6b8473ff0').
narrative_ontology:cs_reading_relation('dd75e9ce-f86a-445b-95a3-f0c6b8473ff0', second_amendment_arms_right__individual_right_reading, coexists_with).
narrative_ontology:cs_reading_relation('dd75e9ce-f86a-445b-95a3-f0c6b8473ff0', second_amendment_arms_right__civic_republican_reading, influences).
narrative_ontology:cs_axiom('dd75e9ce-f86a-445b-95a3-f0c6b8473ff0', foundational, right_vests_in_states_for_militia_authority).
narrative_ontology:cs_axiom_status(right_vests_in_states_for_militia_authority, holdable).
narrative_ontology:cs_axiom_grounding('dd75e9ce-f86a-445b-95a3-f0c6b8473ff0', right_vests_in_states_for_militia_authority, conventional).
narrative_ontology:cs_axiom('dd75e9ce-f86a-445b-95a3-f0c6b8473ff0', foundational, individual_possession_outside_militia_regulable).
narrative_ontology:cs_axiom_status(individual_possession_outside_militia_regulable, holdable).
narrative_ontology:cs_axiom_grounding('dd75e9ce-f86a-445b-95a3-f0c6b8473ff0', individual_possession_outside_militia_regulable, conventional).
narrative_ontology:cs_axiom('dd75e9ce-f86a-445b-95a3-f0c6b8473ff0', secondary, militia_is_primary_national_defense).
narrative_ontology:cs_axiom_status(militia_is_primary_national_defense, overridden).
narrative_ontology:cs_axiom_grounding('dd75e9ce-f86a-445b-95a3-f0c6b8473ff0', militia_is_primary_national_defense, empirically_contingent).
narrative_ontology:cs_reference_frame('dd75e9ce-f86a-445b-95a3-f0c6b8473ff0', state_militia_authority_framework).
narrative_ontology:cs_drift_state('dd75e9ce-f86a-445b-95a3-f0c6b8473ff0', post_heller_settlement, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('dd75e9ce-f86a-445b-95a3-f0c6b8473ff0', '').
narrative_ontology:cs_kernel_id(second_amendment_arms_right__collective_right_reading, second_amendment_arms_right).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(second_amendment_arms_right__collective_right_reading, state_governments).
narrative_ontology:constraint_beneficiary(second_amendment_arms_right__collective_right_reading, organized_militia_members).
narrative_ontology:constraint_beneficiary(second_amendment_arms_right__collective_right_reading, gun_control_advocacy_coalitions).
narrative_ontology:constraint_victim(second_amendment_arms_right__collective_right_reading, individual_firearm_owners).
narrative_ontology:constraint_victim(second_amendment_arms_right__collective_right_reading, unorganized_militia_obligors).
narrative_ontology:constraint_victim(second_amendment_arms_right__collective_right_reading, black_self_defense_organizations).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(second_amendment_arms_right__collective_right_reading, federal_firearms_regulators).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the right this reading locates in the Second Amendment: authority to organize, arm, officer, and call out militia. Their organized militia is the National Guard, which they command for state purposes but which the federal government funds, equips, and can call into federal service. They defend this authority against individual-right claims that would move the constitutional baseline toward private ownership, and they remain bound by federal supremacy even when they prevail.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__collective_right_reading, state_governments, beneficiary,
    institutional, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(second_amendment_arms_right__collective_right_reading, state_governments, agenda_setter).

% Serve in the units the statute defines as the organized militia, receiving arms, training, pay, and the legal status the reading protects. Their service is dual: state active duty under governors and federal reserve status under the President, with enlistment obligations that limit when they can walk away.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__collective_right_reading, organized_militia_members, beneficiary,
    organized, biographical, constrained, national).

% Fall inside the statutory militia (able-bodied persons aged seventeen to forty-five) and therefore carry militia obligations, but receive no arms, no training, and no organization from the state. The reading treats their nominal membership as evidence that no individual right is needed outside militia service, while they get none of the institution's benefits. They cannot opt out of the status.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__collective_right_reading, unorganized_militia_obligors, payer,
    powerless, biographical, trapped, national).

% Must justify possession inside whatever exceptions their state defines, because the reading denies a federal claim outside militia service. They retain state constitutional protections in most states, can relocate, can vote, and can litigate, so their position is burdensome but not closed.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__collective_right_reading, individual_firearm_owners, payer,
    moderate, biographical, constrained, national).

% Black militia companies, the Deacons for Defense, and the Black Panther Party organized armed self-defense outside the state militia structure. The same framework that protected state militia authority treated them as unlawful private force: they were disarmed, raided, prosecuted, and in some cases killed by state and private violence, while being excluded from the organized militia they were nominally part of. No legal exit existed for them within the framework.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__collective_right_reading, black_self_defense_organizations, payer,
    powerless, biographical, trapped, national).

% Administer the federal prohibition regime: registration, licensing, background checks, prohibited-person categories, and prosecution. Under the collective reading their rules face no Second Amendment obstacle outside militia context; after Heller and Bruen they must justify each regulation against historical tradition, which changes what they can enforce but not their institutional capacity.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__collective_right_reading, federal_firearms_regulators, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(second_amendment_arms_right__collective_right_reading, federal_firearms_regulators, beneficiary).

% Argue that public safety requires regulation and that the amendment was never meant to bar it. The reading supplies their constitutional argument; as it erodes they must defend regulations on historical grounds, on state law, or on the empirical public-safety record, and they can shift venue among courts, legislatures, and ballot measures.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__collective_right_reading, gun_control_advocacy_coalitions, beneficiary,
    organized, generational, mobile, national).

% Interpret the clause and settle disputes. They adopted the collective reading in Miller (1939), applied it across the circuits for decades, and reversed it in Heller (2008) and McDonald (2010). Individual justices treat the militia clause as either the purpose or the limit of the right, and the doctrine moves with the composition of the bench.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__collective_right_reading, federal_courts, agenda_setter,
    institutional, generational, analytical, national).

% Produce historical and textual argument for all three readings: collective-right and civic-republican histories (Bogus, Cornell), individual-right histories (Volokh, Barnett, Halbrook). They influence courts and the public record but collect nothing from the arrangement and bear none of its costs directly.
narrative_ontology:constraint_stakeholder(second_amendment_arms_right__collective_right_reading, second_amendment_scholars, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(second_amendment_arms_right__collective_right_reading, state_governments).
narrative_ontology:fixing_cost_class(second_amendment_arms_right__collective_right_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes who may raise, organize, arm, and command armed force in the federal system. It addresses a coordination problem the founding generation identified: a republic needs armed force for defense and internal order, standing armies threaten liberty, and private armed bodies threaten government. The state-organized militia was the constitutional middle term.
% TRANSFER_FUNCTION: Moves authority over armed force from individuals to state institutions, and moves the legal risk of arms possession onto individuals, who must find protection in state law, state constitutions, or legislative grace rather than in a federal right outside militia service. It also moves the material benefits of armed organization (arms, training, pay) to the organized militia.
% ABSENT_VOICES: The unorganized militia, disarmed Black communities, and people who need arms for self-defense where the state does not protect them. They would object that the militia whose authority is protected never included them and never armed them. They are absent because they hold no seat in the militia structure; in the Black self-defense case they were actively excluded and suppressed.
% DISAPPEARANCE_RATIONALE: If the reading vanished overnight and the individual-right reading fully governed, every federal and state firearm regulation would face a constitutional burden it now does not, the National Guard's constitutional status would rest on ordinary statutory federalism rather than a rights clause, and the regulatory agencies would lose a presumption of validity. The two decades since Heller already show a partial version of this rearrangement.
% FOUNDING_PROBLEM: How a republic maintains armed force without a standing army that threatens liberty, and without private armed bodies that threaten order: the militia was to be the constitutional middle term, organized by the states and armed from the people.
% FOUNDING_PROBLEM_CORROBORATION: Historians of the founding (Cornell, Rakove, Bogus) attest the militia rationale's centrality and contest its meaning; governors and adjutants general attest that state militia authority remains operative for state active duty; individual-right scholars and post-Heller courts attest that the founding problem is dead because a permanent standing military and a federalized Guard replaced the militia. No source outside the benefiting parties attests that the arrangement presently performs its founding function as claimed.
narrative_ontology:disappearance_verdict(second_amendment_arms_right__collective_right_reading, world_rearranges).
narrative_ontology:founding_problem_status(second_amendment_arms_right__collective_right_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(second_amendment_arms_right__collective_right_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(second_amendment_arms_right__collective_right_reading, 'none', 1).
narrative_ontology:epsilon_provenance(second_amendment_arms_right__collective_right_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(second_amendment_arms_right__collective_right_reading_tests).
:- end_tests(second_amendment_arms_right__collective_right_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored independently of the claimed type. Extractiveness (0.42 at 2026): the reading removes a federal claim from individuals but leaves state constitutional protections in most states, and its own authority has eroded, so extraction is moderate rather than total. Suppression (0.60): maintaining the arrangement required legal coercion (NFA and GCA prosecution, licensing, registration) and, for disfavored groups, extralegal force; the series peaks as the regulatory state matured and falls as the doctrine lost authority, tracking the constraint's coercive requirement rather than gun-control enforcement overall. Theater ratio (0.55): the militia the reading protects was federalized in 1903-1916, is funded and equipped federally, and is deployable by the President, so the coordination story increasingly describes an institution the states do not independently command; the performative share rises across the interval. Accessibility collapse (0.50): the individual-right alternative stayed litigable and politically available, and state constitutional claims never closed. Resistance (0.62): an organized individual-right movement, litigants, and scholars contested the reading and won at the Court. Claim/metric divergence: I claim tangled rope because a real coordination function (state defense, civilian control of armed force) coexists with asymmetric extraction (individuals, unorganized obligors, disarmed minorities). The theater series crossing 0.5 at the interval end means the modern operation at individual seats has a piton-like quality: the militia rationale is increasingly maintained performatively. That divergence is the measurement, not an error.
 *
 * PERSPECTIVAL GAP:
 *   From the state-government seat the clause is a federalism guarantee, a protection of self-government that costs little. From the individual-owner seat the same clause is a denial of a right most state constitutions recognize, so the federal floor sits below the state floor. From the Black self-defense seat it is the legal form of a disarmament regime: the militia was the institution that excluded them, and the private-force label justified the violence used against them. The regulator seat experiences the clause as permission. These seats are structurally opposed, and the engine computes their classifications from declared roles, power, and exit options rather than from any authored verdict.
 *
 * DIRECTIONALITY LOGIC:
 *   State governments are declared beneficiaries with constrained exit: they hold the right but are bound by federal supremacy, so their d sits below the midpoint rather than at the far beneficiary end. Organized militia members benefit materially. Individual owners, unorganized-militia obligors, and Black self-defense organizations are payers; the latter two have trapped exit (no opt-out from statutory militia status, no legal channel for excluded armed groups), which pushes their d toward the full-target end. Regulators and courts are agenda setters with mobile or analytical exit and sit nearer the beneficiary side because the reading leaves their authority presumptively valid. The expected structural delta's 'low epsilon on prohibition measures' is realized as low effective extraction at those regulatory seats, not as low extraction overall: the same reading concentrates extraction on individual and powerless seats. No directionality overrides are authored because exit-option differences already separate the institutional seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate was state-organized defense as a counterweight to standing armies. That mandate is substantially atrophied: the National Guard is a federal reserve component, the standing military is permanent, and the Supreme Court rejected the reading as the governing interpretation in 2008. Yet the arrangement persists: statutory militia definitions (10 U.S.C. section 311), state active duty, state constitutional provisions, and a scholarly tradition keep it alive. It is not classified as a piton because concentrated parties still profit (state authority, regulatory beneficiaries) and a party was hurt enough to fix it (the individual-right litigation that produced Heller). It is not a pure rope because the coordination function is paired with extraction from identified seats. Tangled rope is the honest middle: the coordination is real and the extraction is real, and both run through the same clause.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_second_amendment_reading_location,
    'This constraint is one reading of the second_amendment_arms_right kernel: which structural element distinguishes the collective right reading from its sibling readings?',
    'Compare this story against the sibling constraints individual_right_reading and civic_republican_reading on the declared right-holder (state institutions vs. individuals vs. armed citizens), the function assigned to the prefatory clause (limit vs. purpose vs. civic description), and the scope of the militia-service exception.',
    'If right-holder is the only differing element, the readings are close variants that could share a kernel decomposition; if the militia-function element also differs, they are structurally distinct constraints with independent extraction profiles.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_second_amendment_reading_location, conceptual, 'Locates the kernel contest: state-institution right-holder versus individual liberty versus civic-republican middle position.').

omega_variable(
    original_understanding_contest,
    'Is the collective right reading the founding-era understanding, or a twentieth-century doctrinal construction crystallized in United States v. Miller (1939)?',
    'Founding-era militia statutes, ratification debates, and early state case law assessed by historians of both camps; the 1792 Militia Act''s arming requirements and the exclusion of Black men from enrollment are direct evidence.',
    'If original, the measured extraction is the price of a principled federalism allocation. If constructed in 1939, the extraction was imposed by instrumental doctrine and the reading''s claim to naturalness weakens sharply, raising the case for a constructed rather than structural classification.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(original_understanding_contest, empirical, 'Whether the state-centered reading is original understanding or a Miller-era artifact.').

omega_variable(
    militia_function_hollowness,
    'After the Dick Act (1903), the National Defense Act (1916), dual enlistment, and presidential call-up authority, does the state militia authority this reading protects still perform a genuine coordination function?',
    'Examine state active-duty deployments, funding and equipment streams, and whether governors exercise independent command against federal preferences; compare the statutory organized militia with the unorganized militia that receives nothing.',
    'If hollow, the coordination story is largely a form and the theater ratio should be read as high, supporting a more extractive classification. If real, the coordination function supports lower extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(militia_function_hollowness, empirical, 'Whether state militia authority remains a live coordination function after federalization.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression this constraint exercises primarily legal-structural (prosecution, licensing, registration) or extralegal and enforced through private and state violence against disfavored groups?',
    'Compare enforcement records across racial and political groups: prosecutions, disarmament incidents, and state-sanctioned violence (Colfax 1873, Hamburg 1876, the Mulford Act 1967, the MOVE bombing 1985). Post-exit trajectory: whether disarmament pressure persists after legal authority changes.',
    'If extralegal violence is a substantial share, the scalar suppression understates the coercive force experienced by powerless seats and the target directionality for black_self_defense_organizations approaches the full-target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus extralegal suppression mechanism.').

omega_variable(
    plenary_scope_of_regulation,
    'Does the reading''s plenary-regulation premise extend to total prohibition of individual possession outside militia service, or only to reasonable regulation?',
    'Read pre-Heller circuit holdings (First, Fourth, Fifth, Tenth, Eleventh Circuits) and post-Heller dicta on which regulations remain permissible; compare with the ''sophisticated collective right'' scholarship.',
    'If total prohibition is permitted, extractiveness for individual seats is near the maximum. If only regulation, extraction is nearer the midpoint and the reading converges partly with the civic republican sibling.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(plenary_scope_of_regulation, conceptual, 'How far the plenary-regulation premise reaches.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(second_amendment_arms_right__collective_right_reading, 1939, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(seco_tr_t1939, second_amendment_arms_right__collective_right_reading, theater_ratio, 1939, 0.25).
narrative_ontology:measurement(seco_tr_t1950, second_amendment_arms_right__collective_right_reading, theater_ratio, 1950, 0.28).
narrative_ontology:measurement(seco_tr_t1968, second_amendment_arms_right__collective_right_reading, theater_ratio, 1968, 0.35).
narrative_ontology:measurement(seco_tr_t1986, second_amendment_arms_right__collective_right_reading, theater_ratio, 1986, 0.4).
narrative_ontology:measurement(seco_tr_t2000, second_amendment_arms_right__collective_right_reading, theater_ratio, 2000, 0.46).
narrative_ontology:measurement(seco_tr_t2008, second_amendment_arms_right__collective_right_reading, theater_ratio, 2008, 0.5).
narrative_ontology:measurement(seco_tr_t2022, second_amendment_arms_right__collective_right_reading, theater_ratio, 2022, 0.54).
narrative_ontology:measurement(seco_tr_t2026, second_amendment_arms_right__collective_right_reading, theater_ratio, 2026, 0.55).

% Extraction over time
narrative_ontology:measurement(seco_be_t1939, second_amendment_arms_right__collective_right_reading, base_extractiveness, 1939, 0.55).
narrative_ontology:measurement(seco_be_t1950, second_amendment_arms_right__collective_right_reading, base_extractiveness, 1950, 0.57).
narrative_ontology:measurement(seco_be_t1968, second_amendment_arms_right__collective_right_reading, base_extractiveness, 1968, 0.64).
narrative_ontology:measurement(seco_be_t1986, second_amendment_arms_right__collective_right_reading, base_extractiveness, 1986, 0.68).
narrative_ontology:measurement(seco_be_t2000, second_amendment_arms_right__collective_right_reading, base_extractiveness, 2000, 0.66).
narrative_ontology:measurement(seco_be_t2008, second_amendment_arms_right__collective_right_reading, base_extractiveness, 2008, 0.55).
narrative_ontology:measurement(seco_be_t2022, second_amendment_arms_right__collective_right_reading, base_extractiveness, 2022, 0.45).
narrative_ontology:measurement(seco_be_t2026, second_amendment_arms_right__collective_right_reading, base_extractiveness, 2026, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(seco_su_t1939, second_amendment_arms_right__collective_right_reading, suppression_requirement, 1939, 0.3).
narrative_ontology:measurement(seco_su_t1950, second_amendment_arms_right__collective_right_reading, suppression_requirement, 1950, 0.34).
narrative_ontology:measurement(seco_su_t1968, second_amendment_arms_right__collective_right_reading, suppression_requirement, 1968, 0.5).
narrative_ontology:measurement(seco_su_t1986, second_amendment_arms_right__collective_right_reading, suppression_requirement, 1986, 0.55).
narrative_ontology:measurement(seco_su_t2000, second_amendment_arms_right__collective_right_reading, suppression_requirement, 2000, 0.62).
narrative_ontology:measurement(seco_su_t2008, second_amendment_arms_right__collective_right_reading, suppression_requirement, 2008, 0.65).
narrative_ontology:measurement(seco_su_t2022, second_amendment_arms_right__collective_right_reading, suppression_requirement, 2022, 0.62).
narrative_ontology:measurement(seco_su_t2026, second_amendment_arms_right__collective_right_reading, suppression_requirement, 2026, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(second_amendment_arms_right__collective_right_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(second_amendment_arms_right__collective_right_reading, second_amendment_arms_right__individual_right_reading).
narrative_ontology:affects_constraint(second_amendment_arms_right__collective_right_reading, second_amendment_arms_right__civic_republican_reading).

% DUAL FORMULATION NOTE:
% The three readings form one constraint family under the second_amendment_arms_right kernel, decomposed per the epsilon-invariance principle: each reading authors its own epsilon over the shared referent (the standing Second Amendment arrangement under contest). This collective reading predicts low extraction at the prohibition-measure seats and high extraction at individual-owner seats; the individual right reading inverts that profile, and the civic-republican reading distributes it across armed-citizen seats. The ordering is historical rather than evidential: the collective reading was the doctrinal settlement (1939-2008) that the other two readings were formulated against.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
