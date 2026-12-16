% ============================================================================
% CONSTRAINT STORY: exercise_as_competence_maintenance__lived_catastrophe_necessity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-20
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, []).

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
 *   constraint_id: exercise_as_competence_maintenance__lived_catastrophe_necessity_reading
 *   human_readable: Exercise-Based Competence Maintenance Regime (lived-catastrophe-necessity reading)
 *   domain: safety/engineering/organizational
 *
 * SUMMARY:
 *   This story is about the commitment that exercises maintain competence in
 *   hazardous operations, and it takes the
 *   lived_catastrophe_necessity_reading of that commitment. Organizations
 *   that run hazardous systems rehearse their people: tabletop drills,
 *   simulator check rides, no-notice evacuations, certification rides. The
 *   rehearsal genuinely standardizes procedure, role assignment and
 *   communication, and it surfaces procedural defects before an event does.
 *   This reading holds that the rehearsal is not the thing itself: the
 *   competence kernel is exercised only when the stakes are real, and without
 *   real-stakes activation competence decays covertly, in a way exercises are
 *   structurally unable to see because they measure execution against a
 *   script someone already knows. The constraint's referent is the standing
 *   exercise-based assurance arrangement, assessed by this reading's own
 *   lights. What that arrangement produces is not exercised competence but
 *   documented assurance, consumed by license holders, regulators and
 *   insurers, and paid for in operator time and in the tail risk carried by
 *   exposed communities.
 *
 * KEY AGENTS:
 *   - - regulatory_licensing_authority: Agenda setter (institutional/constrained) -- mandates exercises and consumes their records as assurance
 *   - - operating_license_holders: Primary beneficiary (institutional/mobile) -- converts documented compliance into continued operation
 *   - - simulation_training_vendors: Secondary beneficiary (organized/mobile) -- supplies the fidelity and the sufficiency claim
 *   - - frontline_operators: Target and partial beneficiary (moderate/constrained) -- rehearses, is judged, is blamed
 *   - - exposed_host_communities: Primary target (powerless/trapped) -- carries the tail risk with no seat at design
 *   - - emergency_responders: Target (organized/mobile) -- meets the real event and absorbs non-transfer
 *   - - insurance_underwriters: Beneficiary (institutional/mobile) -- prices risk from the record
 *   - - accident_investigators: Analytical observer (analytical/analytical) -- documents the drill-versus-event gap after the cost is paid
 *   - - incident_veterans_and_whistleblowers: Excluded (moderate/identity_locked) -- testify that the rehearsal missed the point
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, 0.62).
domain_priors:suppression_score(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, 0.55).
domain_priors:theater_ratio(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, tangled_rope).
narrative_ontology:human_readable(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, "Exercise-Based Competence Maintenance Regime (lived-catastrophe-necessity reading)").
narrative_ontology:topic_domain(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, "safety/engineering/organizational").

domain_priors:requires_active_enforcement(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, '9bcdfcc8-1589-48ae-9cde-b192e20d1b35').
narrative_ontology:cs_kernel_codification('9bcdfcc8-1589-48ae-9cde-b192e20d1b35', formalized).
narrative_ontology:cs_authority_grounding('9bcdfcc8-1589-48ae-9cde-b192e20d1b35', expertise).
narrative_ontology:cs_interpretation_layer_present('9bcdfcc8-1589-48ae-9cde-b192e20d1b35').
narrative_ontology:cs_reading_relation('9bcdfcc8-1589-48ae-9cde-b192e20d1b35', exercise_as_competence_maintenance__simulation_sufficiency_reading, forecloses).
narrative_ontology:cs_reading_relation('9bcdfcc8-1589-48ae-9cde-b192e20d1b35', exercise_as_competence_maintenance__hybrid_decay_reading, influences).
narrative_ontology:cs_axiom('9bcdfcc8-1589-48ae-9cde-b192e20d1b35', foundational, only_real_stakes_activate_competence_kernel).
narrative_ontology:cs_axiom_status(only_real_stakes_activate_competence_kernel, holdable).
narrative_ontology:cs_axiom_grounding('9bcdfcc8-1589-48ae-9cde-b192e20d1b35', only_real_stakes_activate_competence_kernel, empirically_contingent).
narrative_ontology:cs_axiom('9bcdfcc8-1589-48ae-9cde-b192e20d1b35', foundational, competence_decays_covertly_absent_real_stakes).
narrative_ontology:cs_axiom_status(competence_decays_covertly_absent_real_stakes, holdable).
narrative_ontology:cs_axiom_grounding('9bcdfcc8-1589-48ae-9cde-b192e20d1b35', competence_decays_covertly_absent_real_stakes, empirically_contingent).
narrative_ontology:cs_reference_frame('9bcdfcc8-1589-48ae-9cde-b192e20d1b35', real_stakes_authentication_baseline).
narrative_ontology:cs_drift_state('9bcdfcc8-1589-48ae-9cde-b192e20d1b35', contemporary_simulation_certification_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('9bcdfcc8-1589-48ae-9cde-b192e20d1b35', '').
narrative_ontology:cs_kernel_id(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, exercise_as_competence_maintenance).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, operating_license_holders).
narrative_ontology:constraint_beneficiary(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, simulation_training_vendors).
narrative_ontology:constraint_victim(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, frontline_operators).
narrative_ontology:constraint_victim(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, exposed_host_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, frontline_operators).
narrative_ontology:constraint_beneficiary(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, insurance_underwriters).
narrative_ontology:constraint_victim(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, emergency_responders).
narrative_ontology:constraint_vindicates(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, procedural_fluency_transfers_from_rehearsal).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Writes the drill and documentation requirements that condition a license to operate, reviews exercise records as evidence of competence, and inherits the political cost of any accident at a licensed site. Its assurance is produced by the licensee it oversees, and it has no independent way to observe whether the competence kernel was exercised. Exit from the exercise-based model would require a substitute assurance technology it does not have.
narrative_ontology:constraint_stakeholder(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, regulatory_licensing_authority, agenda_setter,
    institutional, generational, constrained, national).

% Hold the license and the liability arrangement; convert documented exercise compliance into continued operation, insurance terms and public acceptance. They fund the exercise program and are audited on it. The assurance product is worth more to them than the program costs, which is why the program persists at its documented scale.
narrative_ontology:constraint_stakeholder(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, operating_license_holders, beneficiary,
    institutional, generational, mobile, national).

% Control-room crews, flight crews, surgical teams, refinery operators. They rehearse the procedures and genuinely become faster and more reliable at executing them. They are also the people whose judgment under unscripted stakes is assumed from that rehearsal and attributed to them after a failure. Their exit is constrained by certification and career, and the experience they would need to actually be tested is available only in the events everyone is trying to prevent.
narrative_ontology:constraint_stakeholder(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, frontline_operators, payer,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, frontline_operators, beneficiary).

% Live inside the consequence radius. They carry the catastrophic tail risk the exercise regime is supposed to bound, have no seat at drill design, and generally learn whether the competence was real only afterwards. They cannot exit the exposure radius and cannot observe the difference between rehearsed and exercised competence.
narrative_ontology:constraint_stakeholder(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, exposed_host_communities, payer,
    powerless, generational, trapped, local).

% Build simulators, scenario libraries and certification curricula, and supply instructors. They are paid for fidelity and for documented hours. Their product genuinely trains procedure; their commercial interest runs toward the sufficiency claim, since a finding that simulation cannot exercise the kernel would shrink the market they serve.
narrative_ontology:constraint_stakeholder(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, simulation_training_vendors, beneficiary,
    organized, biographical, mobile, national).

% Arrive when the event is real. They find out whether the drilled interface, the drilled handoff and the drilled decision structure hold under stakes. They absorb consequence when the rehearsed competence does not transfer, and they are rarely consulted when drill adequacy is set.
narrative_ontology:constraint_stakeholder(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, emergency_responders, payer,
    organized, immediate, mobile, regional).

% Reconstruct after the fact. They routinely find crews who executed trained procedures correctly while failing at judgment in the novel situation, and they document the gap between drill performance and event performance. Their findings are the closest thing to a measurement of the kernel that exists, and they arrive only after the cost has been paid.
narrative_ontology:constraint_stakeholder(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, accident_investigators, observer,
    analytical, generational, analytical, national).

% Price risk using the documentation the exercise regime produces. They do not observe the kernel either; they observe the record. The regime gives them a legible basis for premiums and exclusions, which is valuable independent of whether the competence it certifies exists.
narrative_ontology:constraint_stakeholder(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, insurance_underwriters, beneficiary,
    institutional, generational, mobile, global).

% Operators who have lived a real event, or who have reported that the drills do not transfer, say the simulation did not rehearse the thing that mattered. Their testimony is unwelcome inside the assurance loop because it is not documentation and cannot be audited; they are ordinarily outside the room where drill adequacy is set. Exit for them means leaving the profession they are identified with.
narrative_ontology:constraint_stakeholder(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, incident_veterans_and_whistleblowers, excluded,
    moderate, biographical, identity_locked, local).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: It standardizes emergency procedure, role assignment, communication protocol and interface handling across shifts, sites and agencies, and it surfaces procedural defects before an event tests them. Crews that rehearse execute known sequences more reliably than crews that do not.
% TRANSFER_FUNCTION: It moves operator time and attention, organizational budget and public risk tolerance into a documented assurance product: exercise hours and drill records flow from frontline crews to license holders, regulators and insurers, and in exchange the exposed public receives a bounded-risk claim rather than an exercised competence.
% ABSENT_VOICES: The people who would object are those who say the rehearsal did not rehearse the thing that mattered: operators who have lived a real event, whistleblowers inside the assurance loop, and the exposed communities who bear the tail risk and have no seat at drill design. They are excluded because their objection is testimony rather than documentation, and testimony cannot be audited.
% DISAPPEARANCE_RATIONALE: If the exercise regime vanished overnight, the procedural coordination it provides would have to be rebuilt by other means: standardized emergency protocols, cross-shift role expectations and the defect-surfacing that rehearsals do would all degrade within a few shift turnovers. The assurance product that regulators, insurers and license holders currently consume would disappear with them, forcing a different and probably more conservative licensing posture. The competence kernel itself would be roughly unchanged, which is precisely this reading's claim.
% FOUNDING_PROBLEM: Post-accident analysis repeatedly found that crews facing novel emergencies lacked practiced procedures, shared role expectations and a communication protocol. Exercises were built to transmit those without waiting for the next disaster, and to give the regulator something inspectable in the meantime.
% FOUNDING_PROBLEM_CORROBORATION: The procedural half is corroborated from outside the benefiting seats by human-factors research and by investigators who document reliable execution of trained sequences during events. The kernel half is disputed: investigators and incident veterans corroborate that judgment under real stakes is not what drills develop, while regulators and training providers attest the opposite -- and the training providers sit inside the benefiting set. No independent measurement of the kernel exists that does not require the event itself.
narrative_ontology:disappearance_verdict(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, world_rearranges).
narrative_ontology:founding_problem_status(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.62: the arrangement delivers a real procedural good while transferring risk to parties who did not agree to it, and the assurance it sells is worth more than the exercises cost. Suppression is 0.55: coercion is regulatory and career-shaped -- drill hours are mandatory and dissent about drill adequacy is not career-positive -- rather than violent, so it sits mid-range. Accessibility collapse is 0.5: alternatives exist (no-notice drills, live-fire, red teams, apprenticeship in real incidents) but the one alternative that would settle the question, a real catastrophe, is by construction inaccessible, and the cheaper alternatives are rarely used because they are disruptive. Resistance is 0.45: researchers, incident veterans and some unionized crews resist the sufficiency claim while the drill industry and licensing apparatus defend it. Theater is 0.42: much drill activity is scripted and documented rather than diagnostic, though the procedural practice is not nothing. The eight-point series oscillates rather than drifting: a post-incident reform tightens the coupling between exercises and failure analysis, the coupling decays as the incident recedes and the documentation layer thickens, and the next event resets it. The oscillation is itself part of the extraction mechanism -- each reform is paid for by those exposed during the decay phase -- so it is authored as a cycle with a rising envelope, not as noise. Claim and metrics are authored independently: tangled_rope is what the structure is (real coordination plus asymmetric extraction plus active enforcement), and the metrics are what the operation looks like.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently. From the license holder's and the regulator's position the arrangement is a working coordination device that turns scattered practice into inspectable assurance. From the frontline operator's position it is mandatory rehearsal whose results are used to judge them and whose failures are attributed to them. From the exposed community's position it is a risk transfer dressed as oversight. The widest divergence is between the license holder (institutional power, mobile exit, low directionality) and the exposed community (powerless, trapped, high directionality). Operators sit in between and move: they are the only seat that both benefits from the training and pays for its insufficiency.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are operating_license_holders and simulation_training_vendors: the first converts documented compliance into continued operation and reduced scrutiny, the second converts the sufficiency claim into revenue. Both have mobile exits and sit near the beneficiary end. Victims are frontline_operators and exposed_host_communities. The operators are declared victims even though they benefit from procedural training: they carry the burden, the blame and the unmeasured decay, and their exit is constrained by certification and career. The exposed community is the pure target seat: powerless, trapped, no seat at design. The regulatory authority is agenda setter but not rent collector -- its gain is legitimacy, not extraction -- so it is not listed as a beneficiary. No per-power-atom directionality override is authored: the institutional atom contains seats on both sides (license holders, insurers, regulators, investigators), and an override keyed to that atom would flatten a real divergence.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the exercise commitment has outlived its function. Here the founding problem is contested rather than dead: the procedural half was genuinely solved by the exercise regime, and the kernel half was never solved by it. Reading the arrangement as pure extraction would mislabel it, since the coordination is real and crews really do execute drilled sequences more reliably; reading it as pure coordination would be the opposite mislabel, since the assurance is consumed by parties who do not bear the consequence. tangled_rope keeps both facts in view. The piton alternative is rejected because concentrated beneficiaries exist: license holders and training vendors profit from the arrangement's persistence, so it is not an inertia-maintained vestige.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the contest over exercise_as_competence_maintenance actually sit: in what the competence kernel IS, or in how much of it simulation can reach?',
    'Compare the sibling readings'' structural data. The simulation_sufficiency_reading locates the question in simulation fidelity, the hybrid_decay_reading in a two-component kernel, this reading in the claim that the kernel is unitary and real-stakes-only. Resolution would require an operationalization of the kernel that all three readings accept.',
    'If the kernel is componentwise, this reading collapses into hybrid_decay_reading; if fidelity is the binding variable, it collapses into simulation_sufficiency_reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This story is one reading of a contested kernel; the disagreement is located at the kernel''s referent.').

omega_variable(
    simulation_fidelity_ceiling,
    'Can high-fidelity simulation with stress inoculation, unexpected events and physiological load exercise the same kernel as a lived catastrophe?',
    'Compare unscripted real-emergency performance between crews trained with stress-inoculation simulation and crews trained conventionally, controlling for procedural fluency.',
    'If high-fidelity stress simulation transfers, this reading weakens toward hybrid_decay_reading; if transfer is absent even at maximum fidelity, the reading is corroborated.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(simulation_fidelity_ceiling, empirical, 'Whether fidelity, rather than stakes, is the binding variable.').

omega_variable(
    covert_decay_rate,
    'How fast does the competence kernel decay without real-stakes activation, and why do exercises fail to detect the decay?',
    'Longitudinal records of operators who have and have not faced real emergencies, scored on unscripted performance rather than checklist execution.',
    'Fast covert decay makes the exercise regime''s assurance substantially false; slow decay makes the regime mostly harmless. The direction of classification turns on this.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(covert_decay_rate, empirical, 'The decay half-life and why simulation-based measurement cannot see it.').

omega_variable(
    exposed_victim_boundary,
    'Who is inside the victim set: only the operators whose competence is untested, or everyone exposed to them?',
    'Normative argument plus legal analysis of where the duty of care sits; not resolvable by measurement.',
    'If only operators are victims, this is a labor-burden story; if the exposed public is included, the extraction is a risk transfer to non-consenting parties and the classification shifts toward the pure-extraction end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exposed_victim_boundary, preference, 'The boundary of who bears the cost.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(exer_tr_t0, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(exer_tr_t4, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, theater_ratio, 4, 0.24).
narrative_ontology:measurement(exer_tr_t8, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, theater_ratio, 8, 0.34).
narrative_ontology:measurement(exer_tr_t12, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, theater_ratio, 12, 0.46).
narrative_ontology:measurement(exer_tr_t16, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, theater_ratio, 16, 0.22).
narrative_ontology:measurement(exer_tr_t20, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, theater_ratio, 20, 0.28).
narrative_ontology:measurement(exer_tr_t24, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, theater_ratio, 24, 0.36).
narrative_ontology:measurement(exer_tr_t30, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(exer_be_t0, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, base_extractiveness, 0, 0.52).
narrative_ontology:measurement(exer_be_t4, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, base_extractiveness, 4, 0.55).
narrative_ontology:measurement(exer_be_t8, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, base_extractiveness, 8, 0.6).
narrative_ontology:measurement(exer_be_t12, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, base_extractiveness, 12, 0.66).
narrative_ontology:measurement(exer_be_t16, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, base_extractiveness, 16, 0.54).
narrative_ontology:measurement(exer_be_t20, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, base_extractiveness, 20, 0.57).
narrative_ontology:measurement(exer_be_t24, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, base_extractiveness, 24, 0.62).
narrative_ontology:measurement(exer_be_t30, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(exer_su_t0, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, suppression_requirement, 0, 0.42).
narrative_ontology:measurement(exer_su_t4, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, suppression_requirement, 4, 0.46).
narrative_ontology:measurement(exer_su_t8, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, suppression_requirement, 8, 0.5).
narrative_ontology:measurement(exer_su_t12, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, suppression_requirement, 12, 0.55).
narrative_ontology:measurement(exer_su_t16, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, suppression_requirement, 16, 0.47).
narrative_ontology:measurement(exer_su_t20, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, suppression_requirement, 20, 0.5).
narrative_ontology:measurement(exer_su_t24, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, suppression_requirement, 24, 0.54).
narrative_ontology:measurement(exer_su_t30, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, information_standard).
narrative_ontology:affects_constraint(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, exercise_as_competence_maintenance__simulation_sufficiency_reading).
narrative_ontology:affects_constraint(exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, exercise_as_competence_maintenance__hybrid_decay_reading).

% DUAL FORMULATION NOTE:
% Constraint family: exercise_as_competence_maintenance. This story is the lived_catastrophe_necessity_reading; the sibling readings share the same kernel and are linked by the kernel__reading identifier convention. The family decomposes because the readings do not share a single epsilon: the simulation_sufficiency_reading assesses the standing arrangement as substantially coordinating (low extraction), the hybrid_decay_reading as mixed, and this reading as substantially extractive because the assurance is sold for a competence the arrangement cannot see. The edges point from this reading to both siblings because this reading's claim about the kernel's referent is what the others must answer.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
