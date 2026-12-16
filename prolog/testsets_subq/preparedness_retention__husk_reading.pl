% ============================================================================
% CONSTRAINT STORY: preparedness_retention__husk_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_preparedness_retention__husk_reading, []).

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
 *   constraint_id: preparedness_retention__husk_reading
 *   human_readable: Preparedness Drill and Inspection Regime as Memorial Performance
 *   domain: governance/disaster_preparedness/institutional_memory
 *
 * SUMMARY:
 *   This constraint is the husk reading of the preparedness_retention kernel:
 *   the drill-and-inspection regime keeps producing scenarios, after-action
 *   reports, corrective-action plans, and accreditation artifacts long after
 *   the tacit competence those forms were built to maintain has gone stale.
 *   On this reading, exercises are memorial performance. They rehearse the
 *   vocabulary of response and reproduce institutional memory of past
 *   incidents as narrative, but they do not exercise the capacities that
 *   extreme events demand: improvisation under degraded communications,
 *   decision-making with incomplete authority, and the physical logistics of
 *   mass evacuation. The regime is not a fraud in the ordinary sense. It
 *   genuinely coordinates agencies that would otherwise never share a radio
 *   channel, and it genuinely records the same recurring gaps year after
 *   year. What it does not do is retain competence. Resource allocation
 *   follows visible compliance: documentation, scenario facilitation, and
 *   inspection readiness are funded, while unglamorous skill maintenance is
 *   not. The beneficiary named in this reading is institutional legitimacy;
 *   the victim is actual response capacity in a D5-scale event. This story is
 *   ONE reading: the competence reading and the hybrid reading are separate
 *   constraints with their own Îµ.
 *
 * KEY AGENTS:
 *   - emergency_management_leadership: agenda setter (institutional/constrained) â administers the regime and converts compliance into budget security
 *   - exercise_and_compliance_contractors: beneficiary (organized/mobile) â collects contract revenue proportional to documentation, not capability
 *   - elected_officials_and_budget_authorizers: beneficiary (powerful/mobile) â consumes the appearance of preparedness as oversight answer
 *   - frontline_responders: payer (organized/constrained) â surrenders training time to scripted scenarios
 *   - local_emergency_managers: payer with agenda-setter duties (moderate/constrained) â carries the known gap between plan and capability
 *   - residents_in_hazard_zones: payer (powerless/trapped) â bears residual risk with no visibility into the difference
 *   - veteran_response_operators: excluded (moderate/identity_locked) â knows which failures are real and is structurally unheard
 *   - incident_after_action_analysts: observer (moderate/analytical) â records the recurring gap without authority to close it
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(preparedness_retention__husk_reading, 0.71).
domain_priors:suppression_score(preparedness_retention__husk_reading, 0.66).
domain_priors:theater_ratio(preparedness_retention__husk_reading, 0.78).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(preparedness_retention__husk_reading, extractiveness, 0.71).
narrative_ontology:constraint_metric(preparedness_retention__husk_reading, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(preparedness_retention__husk_reading, theater_ratio, 0.78).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(preparedness_retention__husk_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(preparedness_retention__husk_reading, resistance, 0.44).

% --- Constraint claim ---
narrative_ontology:constraint_claim(preparedness_retention__husk_reading, tangled_rope).
narrative_ontology:human_readable(preparedness_retention__husk_reading, "Preparedness Drill and Inspection Regime as Memorial Performance").
narrative_ontology:topic_domain(preparedness_retention__husk_reading, "governance/disaster_preparedness/institutional_memory").

domain_priors:requires_active_enforcement(preparedness_retention__husk_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(preparedness_retention__husk_reading, '6e10b5c2-fadd-4f0e-9625-901e31ec2932').
narrative_ontology:cs_kernel_codification('6e10b5c2-fadd-4f0e-9625-901e31ec2932', formalized).
narrative_ontology:cs_authority_grounding('6e10b5c2-fadd-4f0e-9625-901e31ec2932', extraction).
narrative_ontology:cs_interpretation_layer_present('6e10b5c2-fadd-4f0e-9625-901e31ec2932').
narrative_ontology:cs_reading_relation('6e10b5c2-fadd-4f0e-9625-901e31ec2932', preparedness_retention__competence_reading, coexists_with).
narrative_ontology:cs_reading_relation('6e10b5c2-fadd-4f0e-9625-901e31ec2932', preparedness_retention__hybrid_reading, influences).
narrative_ontology:cs_axiom('6e10b5c2-fadd-4f0e-9625-901e31ec2932', foundational, ceremony_preserves_form_not_capacity).
narrative_ontology:cs_axiom_status(ceremony_preserves_form_not_capacity, holdable).
narrative_ontology:cs_axiom_grounding('6e10b5c2-fadd-4f0e-9625-901e31ec2932', ceremony_preserves_form_not_capacity, empirically_contingent).
narrative_ontology:cs_axiom('6e10b5c2-fadd-4f0e-9625-901e31ec2932', secondary, legitimacy_is_the_residual_function).
narrative_ontology:cs_axiom_status(legitimacy_is_the_residual_function, holdable).
narrative_ontology:cs_axiom_grounding('6e10b5c2-fadd-4f0e-9625-901e31ec2932', legitimacy_is_the_residual_function, conventional).
narrative_ontology:cs_reference_frame('6e10b5c2-fadd-4f0e-9625-901e31ec2932', operational_capability_as_readiness_standard).
narrative_ontology:cs_drift_state('6e10b5c2-fadd-4f0e-9625-901e31ec2932', contemporary_accreditation_era, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('6e10b5c2-fadd-4f0e-9625-901e31ec2932', '').
narrative_ontology:cs_kernel_id(preparedness_retention__husk_reading, preparedness_retention).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(preparedness_retention__husk_reading, emergency_management_leadership).
narrative_ontology:constraint_beneficiary(preparedness_retention__husk_reading, exercise_and_compliance_contractors).
narrative_ontology:constraint_beneficiary(preparedness_retention__husk_reading, elected_officials_and_budget_authorizers).
narrative_ontology:constraint_victim(preparedness_retention__husk_reading, frontline_responders).
narrative_ontology:constraint_victim(preparedness_retention__husk_reading, local_emergency_managers).
narrative_ontology:constraint_victim(preparedness_retention__husk_reading, residents_in_hazard_zones).
narrative_ontology:constraint_vindicates(preparedness_retention__husk_reading, preparedness_legitimacy_doctrine).
narrative_ontology:constraint_vindicates(preparedness_retention__husk_reading, compliance_as_capability_assumption).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets exercise schedules, approves scenarios and after-action reports, and answers for preparedness to appropriators and the public. Its budgets and reputations are tied to documented compliance with exercise and inspection requirements: a well-documented exercise program is the visible evidence of readiness, and the absence of documentation is a funding and career risk regardless of actual capability.
narrative_ontology:constraint_stakeholder(preparedness_retention__husk_reading, emergency_management_leadership, agenda_setter,
    institutional, generational, constrained, national).

% Convert exercise documentation into grant eligibility, accreditation, and statutory findings. Their standards define what counts as preparedness evidence; the paperwork they require is the currency of the system, and their own standing rests on those standards being accepted as valid measures of readiness.
narrative_ontology:constraint_stakeholder(preparedness_retention__husk_reading, accreditation_and_grant_authorities, agenda_setter,
    institutional, generational, mobile, national).

% Are paid to design scenarios, facilitate drills, and produce the documentation packages that inspections consume. Revenue scales with exercise volume and documentation rigor rather than with measured response capability, and their services are procured by the very agencies whose compliance they document.
narrative_ontology:constraint_stakeholder(preparedness_retention__husk_reading, exercise_and_compliance_contractors, beneficiary,
    organized, biographical, mobile, national).

% Give up shifts and training hours to play scripted scenarios, then are evaluated on how well they played them. The capacities that real incidents demand â improvisation under degraded communications, deciding with incomplete authority, physical logistics under stress â are rarely exercised. Refusing or contesting a drill is not a realistic option inside a chain of command.
narrative_ontology:constraint_stakeholder(preparedness_retention__husk_reading, frontline_responders, payer,
    organized, biographical, constrained, regional).

% Sit between the standards and the community: they write plans, run exercises, and produce the artifacts that keep grant money flowing, while privately knowing the gap between what the plans assert and what the community could actually do. Their careers depend on projecting readiness upward to authorities and credibility downward to the public.
narrative_ontology:constraint_stakeholder(preparedness_retention__husk_reading, local_emergency_managers, payer,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(preparedness_retention__husk_reading, local_emergency_managers, agenda_setter).

% Depend on the warning, evacuation, and sheltering systems that exercises are supposed to test. They see drill announcements and agency press releases, not the difference between a passing exercise and real capability; the residual risk of that difference lands on them, and relocation is not a realistic option for most.
narrative_ontology:constraint_stakeholder(preparedness_retention__husk_reading, residents_in_hazard_zones, payer,
    powerless, biographical, trapped, local).

% Know from experience which parts of a scenario are scripted and which failures are real, and file their objections into after-action processes that rarely change scenario design. Their professional identity is bound up with the institution, so leaving is not a career move but a self-denial; the cost of pressing the objection is being read as disloyal rather than as evidence.
narrative_ontology:constraint_stakeholder(preparedness_retention__husk_reading, veteran_response_operators, excluded,
    moderate, biographical, identity_locked, local).

% Compile findings and improvement plans after exercises and incidents. They can name the same recurring gaps year after year, but implementation depends on budgets and authorities outside their control, so their product is a record of the gap rather than a fix for it.
narrative_ontology:constraint_stakeholder(preparedness_retention__husk_reading, incident_after_action_analysts, observer,
    moderate, biographical, analytical, national).

% Consume preparedness as an answer to oversight: a funded exercise program and a clean inspection record are the public proof that risk is being managed. They bear little cost when that proof fails to predict an actual event, and they can always point to the documentation as good-faith management.
narrative_ontology:constraint_stakeholder(preparedness_retention__husk_reading, elected_officials_and_budget_authorizers, beneficiary,
    powerful, immediate, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(preparedness_retention__husk_reading, emergency_management_leadership).
narrative_ontology:fixing_cost_class(preparedness_retention__husk_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Standardizes what would otherwise be improvised at the moment of a disaster: a common command vocabulary, contact paths, and legal authorities across agencies that do not routinely work together, plus a no-fault format for discovering procedural gaps without waiting for a real event to reveal them.
% TRANSFER_FUNCTION: Moves responder shifts, agency budgets, grant money, and public attention into exercise production, documentation, and inspection compliance; converts that input into institutional legitimacy for agency leadership and political principals (and contract revenue for the exercise industry), while the tacit skills that only live practice maintains are left to decay and the residual risk is transferred to residents in hazard zones.
% ABSENT_VOICES: Field operators who could testify that scenarios are scripted to a passing outcome, and residents of hazard zones who would bear the consequences of a wrong readiness assessment, are absent from exercise design and after-action review; both the design and the evaluation are controlled by the agencies being evaluated.
% DISAPPEARANCE_RATIONALE: Grant conditions, statutory mandates, liability protections, and interagency contact lists are built on the exercise and inspection regime. If it vanished overnight, agencies would have to reconstruct both the coordination residue it genuinely provides and the political cover it currently supplies, and the real readiness gap it papered over would become immediately visible. The ceremony would not be missed; the scaffolding would.
% FOUNDING_PROBLEM: Large-scale disasters require coordinated action by organizations that rarely operate together, and emergency management needed a repeatable, no-fault way to test communications, authorities, and evacuation paths without waiting for a real disaster to reveal failures.
% FOUNDING_PROBLEM_CORROBORATION: The agencies attest the problem is live and that the exercise regime addresses it. Outside the benefiting parties, the attestation thins: recurring after-action findings across decades of real incidents show the same failures repeating, independent audit offices document preparedness spending without capability measures, scholarly work on drill learning decay finds weak transfer, and veteran responders who have worked both scripted exercises and real events describe the difference. No one outside the apparatus attests that drill performance tracks actual capability; the dispute is over whether the problem the regime was built for is still the problem it addresses.
narrative_ontology:disappearance_verdict(preparedness_retention__husk_reading, world_rearranges).
narrative_ontology:founding_problem_status(preparedness_retention__husk_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(preparedness_retention__husk_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(preparedness_retention__husk_reading, 'none', 1).
narrative_ontology:epsilon_provenance(preparedness_retention__husk_reading, 0.71, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(preparedness_retention__husk_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(preparedness_retention__husk_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(preparedness_retention__husk_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness ends at 0.71: the regime's demands on responder time, agency budget, and public attention are large and are not matched by measurable capability output, though they are not total (real coordination residue exists). Theater ratio ends at 0.78: most activity is documentation, scenario facilitation, and inspection preparation, while a minority tests live capacity; the series rises because the documentation share has grown with each grant and accreditation cycle. Suppression ends at 0.66: participation is mandatory through funding conditions, statute, liability exposure, and chain of command, and the series rises because the enforcement machinery intensified over the interval rather than because coercion of persons did. Accessibility collapse is 0.52: realistic alternatives (unannounced exercises, live training, staff continuity investment) are available in principle but expensive and politically unrewarding. Resistance is 0.44: dissenting practitioners, audit offices, and post-disaster reform commissions push back, but they do not control budgets. The measurement series run on one shared time grid so that every metric is authored at every examined time point.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the regime is a genuine coordination mechanism that keeps agencies connected and the public informed, and its costs are the ordinary overhead of public safety. From the payer seats the same structure is scripted theater that consumes the training time it claims to use, with criticism carrying career risk. From the residents' seat it is invisible either way: they receive assurance, not evidence. The engine computes these per-seat differences from power, exit options, and beneficiary/victim position; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries of the arrangement (leadership, contractors, elected officials) sit near the beneficiary pole: the constraint subsidizes their legitimacy, revenue, or political cover, and their exit options are comparatively good. Victims sit near the target pole: responders and local managers pay in time and career risk with constrained exit, and residents, who are powerless and trapped, sit nearest full-target because they bear the residual risk with no mobility and no information. Accreditation authorities are agenda setters whose own standing depends on the standards being accepted, which places them nearer the beneficiary side than the payer side. No overrides are declared because the beneficiary/victim declarations plus exit options already produce this ordering.
 *
 * MANDATROPHY ANALYSIS:
 *   The claim is tangled_rope rather than snare because the coordination residue is real: contact paths, shared vocabulary, legal authorities, and the no-fault discovery of procedural gaps are genuine collective-action goods that the regime does provide. It is not claimed as rope because the extraction is structural rather than incidental: the same compliance machinery that funds the ceremony displaces investment in tacit skill, and the parties who capture the legitimacy are not the parties who bear the risk. A high theater ratio on a tangled_rope claim is the point of this reading, not an inconsistency. If the engine computes a piton-like or snare-like profile from these metrics, that divergence is the measurement the corpus exists to take. The mandate question is split: the legitimacy mandate is live and well funded, while the retention mandate is the one this reading holds to have outlived its function.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_husk,
    'This constraint is the husk_reading of kernel preparedness_retention. What would a sibling reading change structurally, and where is the disagreement located?',
    'Compare against preparedness_retention__competence_reading (drills as competence-preserving practice) and preparedness_retention__hybrid_reading (stratified: technical competence in specialized institutions, ceremonial memory in broader society) on the same practice, identifying which structural element the readings actually disagree about.',
    'If the disagreement is about measurement (same structure, different observables), the readings reconcile; if it is about which function dominates the same drills, they instantiate distinct constraints with distinct Îµ and must stay separate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_husk, conceptual, 'Committer structure: husk reading of the preparedness_retention kernel; siblings competence_reading and hybrid_reading.').

omega_variable(
    ceremony_competence_separability,
    'Can performance in scripted drills and inspections be separated from actual response capability in an extreme event?',
    'Compare exercise ratings against performance in unannounced, scenario-blind evaluations and against after-action findings from real incidents; track whether specific exercise-learned lessons transfer to later events.',
    'If drill ratings do not predict real performance, the retention function is not being served and the husk reading''s extraction account is supported; if they do predict it, the competence reading gains evidence and this story''s Îµ is too high.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ceremony_competence_separability, empirical, 'Whether the ceremony-competence gap is real and measurable.').

omega_variable(
    legitimacy_beneficiary_concentration,
    'Does the legitimacy produced by visible compliance accrue concentratedly to agency leadership, political principals, and the exercise industry, or is it a diffuse public good that also protects residents?',
    'Trace budget, career, and contract outcomes following exercise successes and failures, and compare them with whatever independent capability measures exist.',
    'If legitimacy accrues concentratedly, the constraint is capture-flavored and the beneficiary structure drives per-seat classification toward the extractive pole; if it is diffuse, the extraction is better read as the overhead cost of a real coordination function.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(legitimacy_beneficiary_concentration, empirical, 'Concentration of the legitimacy gains from ceremonial preparedness.').

omega_variable(
    tacit_competence_outside_formal_system,
    'How much live competence persists outside the formal drill system, in veteran operators, informal networks, and actual incident experience?',
    'Field studies of emergent response behavior, operator interviews, and comparison of formal versus informal coordination in real incidents.',
    'If tacit competence persists informally, the husk reading describes the formal system only and the victim claim about response capacity needs qualification; if it does not, the victim claim is stronger than this story records.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(tacit_competence_outside_formal_system, empirical, 'Whether live competence survives outside the ceremonial system.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(preparedness_retention__husk_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(prep_tr_t0, preparedness_retention__husk_reading, theater_ratio, 0, 0.52).
narrative_ontology:measurement(prep_tr_t6, preparedness_retention__husk_reading, theater_ratio, 6, 0.58).
narrative_ontology:measurement(prep_tr_t12, preparedness_retention__husk_reading, theater_ratio, 12, 0.64).
narrative_ontology:measurement(prep_tr_t18, preparedness_retention__husk_reading, theater_ratio, 18, 0.7).
narrative_ontology:measurement(prep_tr_t24, preparedness_retention__husk_reading, theater_ratio, 24, 0.75).
narrative_ontology:measurement(prep_tr_t30, preparedness_retention__husk_reading, theater_ratio, 30, 0.78).

% Extraction over time
narrative_ontology:measurement(prep_be_t0, preparedness_retention__husk_reading, base_extractiveness, 0, 0.46).
narrative_ontology:measurement(prep_be_t6, preparedness_retention__husk_reading, base_extractiveness, 6, 0.52).
narrative_ontology:measurement(prep_be_t12, preparedness_retention__husk_reading, base_extractiveness, 12, 0.58).
narrative_ontology:measurement(prep_be_t18, preparedness_retention__husk_reading, base_extractiveness, 18, 0.63).
narrative_ontology:measurement(prep_be_t24, preparedness_retention__husk_reading, base_extractiveness, 24, 0.68).
narrative_ontology:measurement(prep_be_t30, preparedness_retention__husk_reading, base_extractiveness, 30, 0.71).

% Suppression requirement over time
narrative_ontology:measurement(prep_su_t0, preparedness_retention__husk_reading, suppression_requirement, 0, 0.38).
narrative_ontology:measurement(prep_su_t6, preparedness_retention__husk_reading, suppression_requirement, 6, 0.44).
narrative_ontology:measurement(prep_su_t12, preparedness_retention__husk_reading, suppression_requirement, 12, 0.5).
narrative_ontology:measurement(prep_su_t18, preparedness_retention__husk_reading, suppression_requirement, 18, 0.56).
narrative_ontology:measurement(prep_su_t24, preparedness_retention__husk_reading, suppression_requirement, 24, 0.62).
narrative_ontology:measurement(prep_su_t30, preparedness_retention__husk_reading, suppression_requirement, 30, 0.66).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(preparedness_retention__husk_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(preparedness_retention__husk_reading, preparedness_retention__competence_reading).
narrative_ontology:affects_constraint(preparedness_retention__husk_reading, preparedness_retention__hybrid_reading).

% DUAL FORMULATION NOTE:
% Kernel decomposition: one persisting commitment (drills maintain preparedness) read three ways. The husk reading holds the retention function is ceremonial; the competence reading holds it is live; the hybrid reading holds it is stratified. They share a referent but not an Îµ: the husk reading assesses the same drill regime as substantially extractive while the competence reading assesses it as largely coordinating.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
