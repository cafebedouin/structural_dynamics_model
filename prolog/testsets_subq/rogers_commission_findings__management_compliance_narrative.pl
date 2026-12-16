% ============================================================================
% CONSTRAINT STORY: rogers_commission_findings__management_compliance_narrative
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_rogers_commission_findings__management_compliance_narrative, []).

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
 *   constraint_id: rogers_commission_findings__management_compliance_narrative
 *   human_readable: Rogers Findings as Management Compliance Process
 *   domain: organizational_safety/technology_governance/regulatory_compliance
 *
 * SUMMARY:
 *   This story is about the pre-launch authorization process of the Space
 *   Shuttle program, read through the Rogers Commission's findings. On the
 *   night of 27 January 1986, Morton Thiokol's O-ring engineers presented the
 *   erosion and blow-by record, correlated with low temperature, and
 *   recommended against launching at the predicted 18 degrees F; Marshall's
 *   SRM project office challenged the recommendation; Thiokol management
 *   recessed, reversed itself, and NASA's review chain certified flight;
 *   Challenger broke up 73 seconds after launch on 28 January and all seven
 *   crew died. The Rogers findings support at least three structurally
 *   different readings: that they establish a technical boundary (no flight
 *   until the seal is redesigned and certified), a quantified acceptance
 *   requirement (flight is acceptable when failure probability is documented
 *   and accepted by informed decision-makers), or a management compliance
 *   process (flight proceeds when documented risk awareness and mitigation
 *   have been reviewed). This constraint is the third reading. Its referent
 *   is not the O-ring's physics but the certification-and-waiver process that
 *   authorized flight, assessed over 1980-1986 as the evidence against the
 *   seal accumulated while the same deviations were re-accepted. The reading
 *   does not decide whether the process was sufficient; the authored metrics
 *   describe how it operated, and the claim about its type is authored
 *   independently of them.
 *
 * KEY AGENTS:
 *   - nasa_program_management: Level I launch authority; institutional power, constrained exit; certifies flight readiness and carries the schedule commitment
 *   - marshall_srm_project_management: Level III SRM project office; powerful, constrained exit; administers the launch-constraint waivers and pressed the Thiokol reversal
 *   - thiokol_senior_management: SRM contractor executives; organized, constrained exit; hold the production contract and the engineering sign-off NASA's certification consumes
 *   - thiokol_structural_engineers: O-ring analysts; powerless, constrained exit; recommended no-launch and were overruled by their own management
 *   - sts_51l_flight_crew: powerless, trapped; no seat in the launch decision; the residual risk is transferred to them at ignition
 *   - nasa_safety_quality_assurance: excluded; safety review without an independent reporting line to the Administrator
 *   - rogers_commission: institutional observer; reconstructs the decision trail and reports, but cannot launch or ground
 *   - congressional_oversight_committees: institutional observer; hearings, subpoena power, and the budget
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(rogers_commission_findings__management_compliance_narrative, 0.62).
domain_priors:suppression_score(rogers_commission_findings__management_compliance_narrative, 0.68).
domain_priors:theater_ratio(rogers_commission_findings__management_compliance_narrative, 0.52).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(rogers_commission_findings__management_compliance_narrative, extractiveness, 0.62).
narrative_ontology:constraint_metric(rogers_commission_findings__management_compliance_narrative, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(rogers_commission_findings__management_compliance_narrative, theater_ratio, 0.52).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(rogers_commission_findings__management_compliance_narrative, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(rogers_commission_findings__management_compliance_narrative, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(rogers_commission_findings__management_compliance_narrative, tangled_rope).
narrative_ontology:human_readable(rogers_commission_findings__management_compliance_narrative, "Rogers Findings as Management Compliance Process").
narrative_ontology:topic_domain(rogers_commission_findings__management_compliance_narrative, "organizational_safety/technology_governance/regulatory_compliance").

domain_priors:requires_active_enforcement(rogers_commission_findings__management_compliance_narrative).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(rogers_commission_findings__management_compliance_narrative, '80e1fe90-a356-4e6b-b2d5-9e4dcccd9683').
narrative_ontology:cs_kernel_codification('80e1fe90-a356-4e6b-b2d5-9e4dcccd9683', formalized).
narrative_ontology:cs_authority_grounding('80e1fe90-a356-4e6b-b2d5-9e4dcccd9683', practice).
narrative_ontology:cs_interpretation_layer_present('80e1fe90-a356-4e6b-b2d5-9e4dcccd9683').
narrative_ontology:cs_reading_relation('80e1fe90-a356-4e6b-b2d5-9e4dcccd9683', rogers_commission_findings__engineering_absolute_threshold, forecloses).
narrative_ontology:cs_reading_relation('80e1fe90-a356-4e6b-b2d5-9e4dcccd9683', rogers_commission_findings__actuarial_risk_acceptance, influences).
narrative_ontology:cs_axiom('80e1fe90-a356-4e6b-b2d5-9e4dcccd9683', foundational, documented_risk_awareness_satisfies_authorization).
narrative_ontology:cs_axiom_status(documented_risk_awareness_satisfies_authorization, holdable).
narrative_ontology:cs_axiom_grounding('80e1fe90-a356-4e6b-b2d5-9e4dcccd9683', documented_risk_awareness_satisfies_authorization, conventional).
narrative_ontology:cs_axiom('80e1fe90-a356-4e6b-b2d5-9e4dcccd9683', foundational, management_certification_is_authoritative_risk_judgment).
narrative_ontology:cs_axiom_status(management_certification_is_authoritative_risk_judgment, holdable).
narrative_ontology:cs_axiom_grounding('80e1fe90-a356-4e6b-b2d5-9e4dcccd9683', management_certification_is_authoritative_risk_judgment, conventional).
narrative_ontology:cs_axiom('80e1fe90-a356-4e6b-b2d5-9e4dcccd9683', secondary, critical_item_waivers_are_administratively_valid).
narrative_ontology:cs_axiom_status(critical_item_waivers_are_administratively_valid, overridden).
narrative_ontology:cs_axiom_grounding('80e1fe90-a356-4e6b-b2d5-9e4dcccd9683', critical_item_waivers_are_administratively_valid, conventional).
narrative_ontology:cs_reference_frame('80e1fe90-a356-4e6b-b2d5-9e4dcccd9683', documented_risk_acceptance_process).
narrative_ontology:cs_drift_state('80e1fe90-a356-4e6b-b2d5-9e4dcccd9683', post_challenger_investigation, gap(axiom_overriding, substantial, true)).
narrative_ontology:cs_created_at('80e1fe90-a356-4e6b-b2d5-9e4dcccd9683', '').
narrative_ontology:cs_kernel_id(rogers_commission_findings__management_compliance_narrative, rogers_commission_findings).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(rogers_commission_findings__management_compliance_narrative, nasa_program_management).
narrative_ontology:constraint_beneficiary(rogers_commission_findings__management_compliance_narrative, thiokol_senior_management).
narrative_ontology:constraint_victim(rogers_commission_findings__management_compliance_narrative, thiokol_structural_engineers).
narrative_ontology:constraint_victim(rogers_commission_findings__management_compliance_narrative, sts_51l_flight_crew).
narrative_ontology:constraint_vindicates(rogers_commission_findings__management_compliance_narrative, management_certification_sufficiency).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds Level I launch authority and signs the flight-readiness certification at the top of the review chain. It carries the shuttle's payload and schedule commitments to Congress and customers, receives the SRM project office's waiver recommendations, and authorizes flight when the documented review is complete. It cannot easily stop flying: the shuttle was declared operational with no backup launcher, so grounding is a program-level decision, not a routine one.
narrative_ontology:constraint_stakeholder(rogers_commission_findings__management_compliance_narrative, nasa_program_management, agenda_setter,
    institutional, generational, constrained, national).

% Administers the SRM contract and the launch-constraint waiver system and chairs the Level III review that recommends flight. On the 27 January 1986 teleconference it challenged Thiokol's no-launch recommendation and pressed for data proving the seal unsafe rather than treating the seal as unproven-safe. Its authority over the contractor is real, and its own standing inside NASA depends on the program's flight rate.
narrative_ontology:constraint_stakeholder(rogers_commission_findings__management_compliance_narrative, marshall_srm_project_management, agenda_setter,
    powerful, biographical, constrained, national).

% Holds the SRM production contract and the engineering sign-off NASA's certification consumes. Its executives heard the engineers' no-launch case, took a recess after NASA's challenge, and returned a go recommendation; the contract, the flight schedule, and the relationship with its customer all depend on not being the contractor that grounds the fleet.
narrative_ontology:constraint_stakeholder(rogers_commission_findings__management_compliance_narrative, thiokol_senior_management, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(rogers_commission_findings__management_compliance_narrative, thiokol_senior_management, agenda_setter).

% Analyzed the O-ring erosion and blow-by record, showed it correlated with low temperature, and recommended against launching below 53 degrees F on the night of 27 January. Their recommendation was reversed by their own management within hours and their dissent entered the record only through later investigation. They keep working on the hardware they judged unsafe, because leaving the contractor means leaving the only technical seat from which they can affect it.
narrative_ontology:constraint_stakeholder(rogers_commission_findings__management_compliance_narrative, thiokol_structural_engineers, payer,
    powerless, biographical, constrained, national).

% Flies the vehicle that the certification chain authorizes. The crew receives the authorization, not the O-ring documentation, and holds no seat in the launch decision; the risk accepted on their behalf transfers to them at ignition. On 28 January 1986 all seven died: the vehicle broke up 73 seconds after launch and the crew compartment struck the ocean.
narrative_ontology:constraint_stakeholder(rogers_commission_findings__management_compliance_narrative, sts_51l_flight_crew, payer,
    powerless, immediate, trapped, national).

% Staffs the safety and quality review inside the same center structure whose project offices advocate for flight. Its findings compete with schedule-driven offices, and it has no independent reporting line to the Administrator; the Rogers Commission concluded that a stronger, independent safety organization was needed. Its voice arrives downstream of the launch decision, after the program office has already recommended.
narrative_ontology:constraint_stakeholder(rogers_commission_findings__management_compliance_narrative, nasa_safety_quality_assurance, excluded,
    powerless, biographical, constrained, national).

% Appointed by the President in February 1986 and chaired by William Rogers, with members including Neil Armstrong, Sally Ride, and Richard Feynman. It reconstructs the decision trail, hears testimony from every seat, and writes findings and recommendations; its members disagree about how far the findings reach, and Feynman's Appendix F on management's reliability numbers is the visible dissent. It can report and recommend but cannot launch or ground.
narrative_ontology:constraint_stakeholder(rogers_commission_findings__management_compliance_narrative, rogers_commission, observer,
    institutional, generational, analytical, national).

% Holds hearings in the House and Senate, subpoenas documents, and can legislate or defund. It receives the Commission's findings and re-litigates them in public; NASA's budget and program structure are in its hands, but the launch decision itself is not.
narrative_ontology:constraint_stakeholder(rogers_commission_findings__management_compliance_narrative, congressional_oversight_committees, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(rogers_commission_findings__management_compliance_narrative, nasa_program_management).
narrative_ontology:fixing_cost_class(rogers_commission_findings__management_compliance_narrative, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Produces a shared, auditable decision trail for authorizing crewed flight under uncertainty: engineering concerns about a critical failure mode are surfaced in review, assessed against flight history, formally accepted or waived at named levels, and certified by a management chain that bears accountability for the decision.
% TRANSFER_FUNCTION: Moves launch authority, and the burden of proof, from the engineers who analyze the hardware to the management chain that certifies flight readiness; transfers the residual risk of loss from the program's schedule and continuity to the crew who fly the vehicle.
% ABSENT_VOICES: The flight crew has no seat in the flight-readiness chain and receives none of the O-ring documentation; the safety assurance offices lack an independent line to the Administrator and sit downstream of the program offices that advocate flight; Thiokol's engineers are in the room but not in the decision. They would object on the record if the decision were theirs.
% DISAPPEARANCE_RATIONALE: If the certification-and-waiver process vanished overnight, the shuttle could not be authorized for flight at all: every launch, every waiver, and every contractor deliverable is routed through it, and Congress, the contractor, and the crew office would have to construct a different authorization basis immediately. The program's flight rate, the SRM contract, and the accountability chain would all reorganize.
% FOUNDING_PROBLEM: A crewed vehicle with partly understood critical failure modes must be authorized for flight by someone, at some evidentiary standard, with some allocation of accountability. The shuttle could not launch without a decision procedure, and the O-ring's low-temperature behavior made the decision consequential.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting parties by the Rogers Commission itself (which found the decision to launch flawed), by Feynman's Appendix F (which found the management reliability numbers untethered from engineering estimates), by congressional oversight hearings, and later by the Columbia Accident Investigation Board (2003), which found the same authorization process still exposed to schedule pressure. NASA management attests it from inside the process; no party in the record claims the authorization problem is gone.
narrative_ontology:disappearance_verdict(rogers_commission_findings__management_compliance_narrative, world_rearranges).
narrative_ontology:founding_problem_status(rogers_commission_findings__management_compliance_narrative, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(rogers_commission_findings__management_compliance_narrative, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(rogers_commission_findings__management_compliance_narrative, 'none', 1).
narrative_ontology:epsilon_provenance(rogers_commission_findings__management_compliance_narrative, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(rogers_commission_findings__management_compliance_narrative_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(rogers_commission_findings__management_compliance_narrative, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(rogers_commission_findings__management_compliance_narrative_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is tangled_rope and the metrics were authored without reference to it. Extractiveness (0.62 at the end of the interval) is set by the gap between documentation and control: the O-ring was a critical item whose failure meant loss of vehicle and crew, the erosion history was known and reviewed, and flights continued on a rationale (secondary-seal redundancy) that the post-accident investigation found unsupported. Suppression (0.68) is mostly structural rather than legal: the dissenters worked for a single contractor, the customer controlled the schedule, and the no-launch recommendation was reversed inside one evening after the project office asked the engineers to prove the seal unsafe. Theater (0.52) is near parity at the end: the reviews did real analysis, but the certification increasingly renewed prior decisions rather than reopening them. Accessibility collapse (0.58): grounding until redesign was technically available and discussed in 1985, but unreachable through the review chain without a reversal at the top. Resistance (0.55): engineers argued, Thiokol initially refused, and the Commission later excavated the record, but the resistance lost the night. Assumption: the interval 0-6 maps to calendar years 1980-1986. Every tracked metric is authored at all seven points on one shared grid, so no end-state value is substituted into an earlier time.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From nasa_program_management and marshall_srm_project_management the process is genuine coordination: real data, real reviews, a decision only managers can make, and accountability for the program. From thiokol_structural_engineers the same process is a one-way ratchet: every flight's data was reviewed and every flight went, with the burden of proof shifted onto the person saying no. From sts_51l_flight_crew the process is not even visible: they receive the authorization and none of the documentation. The engine derives these per-seat classifications from the beneficiary/victim declarations and exit options; this story does not assign them.
 *
 * DIRECTIONALITY LOGIC:
 *   nasa_program_management and thiokol_senior_management sit near the beneficiary end: they keep launch authority, schedule, and contract by means of the process, and their exit is constrained only by program commitments. thiokol_structural_engineers and sts_51l_flight_crew sit near the target end: the engineers absorbed the reversal, and the crew absorbed the risk. The crew's trapped exit places them closer to full target than their formal status as certified participants would suggest; the engineers' constrained but not trapped exit keeps them somewhat below the crew. nasa_safety_quality_assurance is declared excluded rather than a victim: its problem is the absence of a seat in the decision, not a measured transfer from it. The two observer seats are analytical.
 *
 * MANDATROPHY ANALYSIS:
 *   The question this classification has to get right is whether the compliance process was already a mandatrophy in 1986: a process whose founding mandate had outlived its function while the certifications kept issuing. A snare reading would say yes, that the coordination story is cover; a rope reading would say no, that the process was doing real work. The tangled-rope classification refuses both simplifications because both are documented: the decision trail was real and used, and the extraction was asymmetric and enforced. The R5 interview records the founding problem as live, not dead: the authorization problem did not disappear with the vehicle. Because the status is live, the dead-plus-world_rearranges mismatch that would flag a zombie process does not fire here, and the process should not be reclassified as inertial on that basis. The theater ratio near parity is the honest signature of a process that was half review and half renewal; if post-accident data showed the theater ratio falling after the SRM redesign, that would support the reading that the process can be repaired, and if it stayed flat, that the ritual is the persistent part.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_selection,
    'This constraint is the management_compliance_narrative reading of the rogers_commission_findings kernel: is the findings'' operative force the management compliance process (this reading), a technical certification boundary (engineering_absolute_threshold), or a quantified risk-acceptance requirement (actuarial_risk_acceptance)?',
    'Trace which part of the findings produced the operative post-1986 gate: process reform and an independent safety office, SRM redesign certification, or adoption of probabilistic risk assessment. Read the Commission''s recommendations against their implementation record.',
    'If the findings'' force is the physical configuration, this reading''s compliance process is a subordinate implementation detail; if the process, the engineering reading is one evidence stream inside it. The readings'' epsilon values would be reassigned accordingly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_selection, conceptual, 'Where the Rogers findings'' authority is located: process, configuration, or quantification.').

omega_variable(
    documentation_sufficiency,
    'Is documented risk awareness plus reviewed mitigation actually sufficient to authorize crewed flight, or does documentation create the appearance of control while transferring the residual risk to the crew?',
    'Compare the pre-accident acceptance record with the post-accident findings: if the same documentation practice coexists with loss of vehicle and crew, and later investigation (Columbia Accident Investigation Board, 2003) finds the same authorization pressure, the sufficiency premise is empirically refuted.',
    'If insufficient, the constraint is substantially extractive: a compliance ritual that legitimates risk transfer rather than a coordination mechanism that controls it. The claimed type would move toward snare over the same structural data.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(documentation_sufficiency, empirical, 'Whether documentation is a real control or a legitimating ritual.').

omega_variable(
    engineering_veto_normative_status,
    'Should engineering dissent have veto authority over launch, or is it properly one input into a management decision that bears the accountability?',
    'Normative argument plus comparison with regimes where technical staff hold formal stop authority (range safety, airworthiness certification): what outcomes and what accountability do the two regimes produce?',
    'Determines whether management''s retention of authority is the constraint''s coordination function (accountable decision-making) or its extraction mechanism (authority preserved by overriding expertise).',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(engineering_veto_normative_status, preference, 'Whether the engineering veto is a legitimate gate or a subordinate input.').

omega_variable(
    waiver_ritualization,
    'How much of the launch-constraint waiver process was functional risk review versus repeated renewal of the same accepted deviations?',
    'Count waivers whose rationale or configuration changed between flights against those renewed unchanged; compare the engineering time and data presented with the certification language actually signed.',
    'High ritualization raises the theater ratio and pushes the constraint toward degraded/inertial classification; genuine review keeps it a hybrid with a real coordination core.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(waiver_ritualization, empirical, 'Functional review versus ritual renewal in the waiver process.').

omega_variable(
    reversal_causality,
    'Did NASA''s schedule pressure cause Thiokol management''s reversal of the no-launch recommendation, or was the reversal an independent management judgment about the evidence?',
    'Teleconference transcripts and participant testimony: the sequence of NASA challenges, the recess, the management-hat instruction, and whether any new technical data appeared in the interval.',
    'If pressure caused the reversal, suppression is structural rather than incidental and the engineers'' seat is a full target of enforcement; if independent judgment, the process was functioning as designed with a disagreement inside it.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(reversal_causality, empirical, 'Causal origin of the management reversal of the no-launch recommendation.').

omega_variable(
    crew_consent,
    'Did the flight crew participate in or consent to the risk acceptance, or was the risk transferred to them without a decision seat?',
    'Review what the crew and the astronaut office were told about the O-ring erosion history and the waivers before launch.',
    'If informed consent existed, the crew''s directionality shifts toward a symmetric participant; if not, they are near full targets of the constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(crew_consent, empirical, 'Whether the crew were participants or passive risk bearers.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(rogers_commission_findings__management_compliance_narrative, 0, 6).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(roge_tr_t0, rogers_commission_findings__management_compliance_narrative, theater_ratio, 0, 0.18).
narrative_ontology:measurement(roge_tr_t1, rogers_commission_findings__management_compliance_narrative, theater_ratio, 1, 0.24).
narrative_ontology:measurement(roge_tr_t2, rogers_commission_findings__management_compliance_narrative, theater_ratio, 2, 0.31).
narrative_ontology:measurement(roge_tr_t3, rogers_commission_findings__management_compliance_narrative, theater_ratio, 3, 0.37).
narrative_ontology:measurement(roge_tr_t4, rogers_commission_findings__management_compliance_narrative, theater_ratio, 4, 0.43).
narrative_ontology:measurement(roge_tr_t5, rogers_commission_findings__management_compliance_narrative, theater_ratio, 5, 0.48).
narrative_ontology:measurement(roge_tr_t6, rogers_commission_findings__management_compliance_narrative, theater_ratio, 6, 0.52).

% Extraction over time
narrative_ontology:measurement(roge_be_t0, rogers_commission_findings__management_compliance_narrative, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(roge_be_t1, rogers_commission_findings__management_compliance_narrative, base_extractiveness, 1, 0.38).
narrative_ontology:measurement(roge_be_t2, rogers_commission_findings__management_compliance_narrative, base_extractiveness, 2, 0.44).
narrative_ontology:measurement(roge_be_t3, rogers_commission_findings__management_compliance_narrative, base_extractiveness, 3, 0.5).
narrative_ontology:measurement(roge_be_t4, rogers_commission_findings__management_compliance_narrative, base_extractiveness, 4, 0.55).
narrative_ontology:measurement(roge_be_t5, rogers_commission_findings__management_compliance_narrative, base_extractiveness, 5, 0.59).
narrative_ontology:measurement(roge_be_t6, rogers_commission_findings__management_compliance_narrative, base_extractiveness, 6, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(roge_su_t0, rogers_commission_findings__management_compliance_narrative, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(roge_su_t1, rogers_commission_findings__management_compliance_narrative, suppression_requirement, 1, 0.36).
narrative_ontology:measurement(roge_su_t2, rogers_commission_findings__management_compliance_narrative, suppression_requirement, 2, 0.43).
narrative_ontology:measurement(roge_su_t3, rogers_commission_findings__management_compliance_narrative, suppression_requirement, 3, 0.49).
narrative_ontology:measurement(roge_su_t4, rogers_commission_findings__management_compliance_narrative, suppression_requirement, 4, 0.55).
narrative_ontology:measurement(roge_su_t5, rogers_commission_findings__management_compliance_narrative, suppression_requirement, 5, 0.61).
narrative_ontology:measurement(roge_su_t6, rogers_commission_findings__management_compliance_narrative, suppression_requirement, 6, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(rogers_commission_findings__management_compliance_narrative, enforcement_mechanism).
narrative_ontology:affects_constraint(rogers_commission_findings__management_compliance_narrative, rogers_commission_findings__engineering_absolute_threshold).
narrative_ontology:affects_constraint(rogers_commission_findings__management_compliance_narrative, rogers_commission_findings__actuarial_risk_acceptance).

% DUAL FORMULATION NOTE:
% The Rogers findings kernel is one commitment read three ways. This reading (management compliance) makes the documented authorization process the gate; the engineering reading makes the physical configuration the gate; the actuarial reading makes quantified acceptance the gate. They share one referent - the pre-launch decision of 27-28 January 1986 - but differ in epsilon: the engineering reading assesses the arrangement as unsafe-by-configuration (high extraction against the crew), the actuarial reading assesses the rationality of the decision (moderate extraction when numbers were informed and accepted), and the management reading assesses the documentation process (moderate-to-high extraction when documentation legitimates without controlling). The family is linked so contamination can propagate: if the process reading degrades into ritual, it discounts the evidence available to both sibling readings.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
