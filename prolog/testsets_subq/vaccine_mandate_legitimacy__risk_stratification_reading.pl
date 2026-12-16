% ============================================================================
% CONSTRAINT STORY: vaccine_mandate_legitimacy__risk_stratification_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_vaccine_mandate_legitimacy__risk_stratification_reading, []).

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
 *   constraint_id: vaccine_mandate_legitimacy__risk_stratification_reading
 *   human_readable: Vaccine Mandate Legitimacy Under Actuarial Risk Stratification
 *   domain: public_health_policy/constitutional_law/bioethics
 *
 * SUMMARY:
 *   This story is one reading of the vaccine-mandate-legitimacy kernel. The
 *   risk-stratification reading holds that the state's coercive vaccination
 *   power is legitimate only where it is proportioned to actuarial risk:
 *   blanket mandates fail proportionality review, targeted ones survive it.
 *   The referent for extractiveness is the standing mandate arrangement as
 *   this reading sees it, not the narrower arrangement the reading would
 *   prefer. Structurally the arrangement is a hybrid: it performs a genuine
 *   coordination function (one evidentiary standard instead of arbitrary
 *   per-institution rules) while placing a real coercive burden on the
 *   individuals who fall above the line, and it persists only because
 *   agencies keep drawing the line and courts keep ratifying it. The key
 *   structural fact is that the threshold itself is a discretionary artifact:
 *   the same population is 'targeted' or 'blanket' depending on where the cut
 *   is made, which is why the victim set is not a property of the mandate but
 *   of the number.
 *
 * KEY AGENTS:
 *   - constitutional_courts: ratifier of the threshold (institutional/analytical) â sets the standard without bearing either outcome
 *   - public_health_agencies: threshold-setter and enforcer (institutional/mobile) â draws the bands, controls exemptions
 *   - healthcare_employers: front-line enforcer (organized/mobile) â converts doctrine into employment conditions, absorbs none of the coercion cost
 *   - immunocompromised_persons: primary protected party (powerless/constrained) â receives risk reduction, no leverage over the band
 *   - threshold_crossing_healthcare_workers: primary coerced party (moderate/constrained) â bears the mandate
 *   - young_low_risk_mandate_subjects: coerced party with low personal risk (moderate/constrained) â bears the mandate without the matching personal benefit
 *   - vaccine_manufacturers: market beneficiary (powerful/arbitrage) â guaranteed demand, no enforcement role
 *   - bodily_autonomy_advocates: excluded from threshold-setting (organized/constrained) â contest the number after it is chosen
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(vaccine_mandate_legitimacy__risk_stratification_reading, 0.55).
domain_priors:suppression_score(vaccine_mandate_legitimacy__risk_stratification_reading, 0.62).
domain_priors:theater_ratio(vaccine_mandate_legitimacy__risk_stratification_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(vaccine_mandate_legitimacy__risk_stratification_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(vaccine_mandate_legitimacy__risk_stratification_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(vaccine_mandate_legitimacy__risk_stratification_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(vaccine_mandate_legitimacy__risk_stratification_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(vaccine_mandate_legitimacy__risk_stratification_reading, resistance, 0.66).

% --- Constraint claim ---
narrative_ontology:constraint_claim(vaccine_mandate_legitimacy__risk_stratification_reading, tangled_rope).
narrative_ontology:human_readable(vaccine_mandate_legitimacy__risk_stratification_reading, "Vaccine Mandate Legitimacy Under Actuarial Risk Stratification").
narrative_ontology:topic_domain(vaccine_mandate_legitimacy__risk_stratification_reading, "public_health_policy/constitutional_law/bioethics").

domain_priors:requires_active_enforcement(vaccine_mandate_legitimacy__risk_stratification_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(vaccine_mandate_legitimacy__risk_stratification_reading, '9e2701eb-5ac1-47b2-a4d1-a61b3cfa7597').
narrative_ontology:cs_kernel_codification('9e2701eb-5ac1-47b2-a4d1-a61b3cfa7597', fixed_text).
narrative_ontology:cs_authority_grounding('9e2701eb-5ac1-47b2-a4d1-a61b3cfa7597', lineage).
narrative_ontology:cs_interpretation_layer_present('9e2701eb-5ac1-47b2-a4d1-a61b3cfa7597').
narrative_ontology:cs_reading_relation('9e2701eb-5ac1-47b2-a4d1-a61b3cfa7597', vaccine_mandate_legitimacy__public_health_primacy_reading, influences).
narrative_ontology:cs_reading_relation('9e2701eb-5ac1-47b2-a4d1-a61b3cfa7597', vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, forecloses).
narrative_ontology:cs_axiom('9e2701eb-5ac1-47b2-a4d1-a61b3cfa7597', foundational, proportionality_requires_risk_tailoring).
narrative_ontology:cs_axiom_status(proportionality_requires_risk_tailoring, holdable).
narrative_ontology:cs_axiom_grounding('9e2701eb-5ac1-47b2-a4d1-a61b3cfa7597', proportionality_requires_risk_tailoring, deontological).
narrative_ontology:cs_axiom('9e2701eb-5ac1-47b2-a4d1-a61b3cfa7597', secondary, actuarial_threshold_tracks_transmission_risk).
narrative_ontology:cs_axiom_status(actuarial_threshold_tracks_transmission_risk, holdable).
narrative_ontology:cs_axiom_grounding('9e2701eb-5ac1-47b2-a4d1-a61b3cfa7597', actuarial_threshold_tracks_transmission_risk, empirically_contingent).
narrative_ontology:cs_reference_frame('9e2701eb-5ac1-47b2-a4d1-a61b3cfa7597', actuarially_tailored_coercion_framework).
narrative_ontology:cs_drift_state('9e2701eb-5ac1-47b2-a4d1-a61b3cfa7597', post_covid_mandate_litigation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('9e2701eb-5ac1-47b2-a4d1-a61b3cfa7597', '').
narrative_ontology:cs_kernel_id(vaccine_mandate_legitimacy__risk_stratification_reading, vaccine_mandate_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(vaccine_mandate_legitimacy__risk_stratification_reading, immunocompromised_persons).
narrative_ontology:constraint_beneficiary(vaccine_mandate_legitimacy__risk_stratification_reading, public_health_agencies).
narrative_ontology:constraint_beneficiary(vaccine_mandate_legitimacy__risk_stratification_reading, vaccine_manufacturers).
narrative_ontology:constraint_victim(vaccine_mandate_legitimacy__risk_stratification_reading, threshold_crossing_healthcare_workers).
narrative_ontology:constraint_victim(vaccine_mandate_legitimacy__risk_stratification_reading, young_low_risk_mandate_subjects).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(vaccine_mandate_legitimacy__risk_stratification_reading, healthcare_employers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Decide whether a coercive public health order is proportioned to the risk it addresses, and set the standard everyone else must live inside. They bear neither the shot nor the disease, and their own position is never at stake in the outcome: they can narrow, uphold, or strike the arrangement and then watch it from outside. That removeability is why their doctrinal choice is the pivot the whole structure turns on.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__risk_stratification_reading, constitutional_courts, agenda_setter,
    institutional, generational, analytical, national).

% Draw the actuarial bands, issue the order, and control the exemption process. They gain operational authority and budget from the arrangement, and they can redraw the threshold when challenged, which is the exit that keeps them from being trapped by their own rule. Their exposure is to credibility rather than to the needle.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__risk_stratification_reading, public_health_agencies, agenda_setter,
    institutional, generational, mobile, national).

% Enforce the mandate across a workforce while carrying liability if they do not. They get staffing stability and a managed exposure at the state's coercive cost, and they can revise their own policy faster than a court or an agency can, so they are never the party left holding the risk. Their enforcement is what converts a doctrinal threshold into an actual condition of employment.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__risk_stratification_reading, healthcare_employers, agenda_setter,
    organized, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(vaccine_mandate_legitimacy__risk_stratification_reading, healthcare_employers, beneficiary).

% Cannot mount a protective immune response and depend on other people being vaccinated for whatever safety they have. They receive the risk reduction but have almost no leverage over the threshold: they cannot make anyone comply, cannot set the band they fall into, and their protection is the first thing lost if the mandate is dropped.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__risk_stratification_reading, immunocompromised_persons, beneficiary,
    powerless, biographical, constrained, local).

% Fall above the threshold and must be vaccinated or leave the job. Their exposure is real, but so is their claim that their own risk from the disease is smaller than the burden placed on them. Their options are to take the shot, to apply for an exemption that may not be granted, or to leave a profession they trained for.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__risk_stratification_reading, threshold_crossing_healthcare_workers, payer,
    moderate, biographical, constrained, national).

% Are at very low personal risk of severe outcome but are pulled above the threshold by a transmission-based definition rather than a harm-based one. They carry the mandate without the corresponding personal protection it is supposed to buy, and the smaller their own risk, the more the burden looks like something they are carrying for other people.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__risk_stratification_reading, young_low_risk_mandate_subjects, payer,
    moderate, biographical, constrained, local).

% Receive guaranteed demand and liability protection to the extent mandates hold, while enforcing nothing themselves. They can move production and legal domicile across jurisdictions, so a change in one country's threshold doctrine is a market event they reprice rather than a constraint they must absorb.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__risk_stratification_reading, vaccine_manufacturers, beneficiary,
    powerful, generational, arbitrage, global).

% Argue that any coercive medical requirement violates self-sovereignty, but they sit outside the technical process that sets the actuarial bands: they can litigate after an order issues, yet they are not in the room where the risk cutoffs are drawn. Their objection therefore arrives as a challenge to a number they had no part in choosing, which is precisely the position the threshold-setting structure assigns them.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__risk_stratification_reading, bodily_autonomy_advocates, excluded,
    organized, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(vaccine_mandate_legitimacy__risk_stratification_reading, diffuse).
narrative_ontology:fixing_cost_class(vaccine_mandate_legitimacy__risk_stratification_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates the shared cost of epidemic risk reduction and supplies one common evidentiary standard for it. Instead of every employer, agency, and court improvising its own rule, a single actuarial threshold lets the coercive burden be placed on those whose exposure makes them net contributors to transmission, while leaving the low-risk population uncoerced. The coordination problem is real: without a shared cutoff, mandates are either blanket or arbitrary.
% TRANSFER_FUNCTION: Moves bodily autonomy and continued employment from the threshold-crossing individual into a pooled reduction of transmission risk, and moves legitimacy and discretionary authority to the agencies that set the bands and the courts that ratify them. Manufacturers receive guaranteed demand as a byproduct, and employers receive staffing stability without bearing the legal risk of coercion.
% ABSENT_VOICES: Those whose measured risk is elevated by social position rather than by choice (frontline and low-income workers who occupy the high-exposure bands) and those who are contraindicated and therefore cannot comply at all have no seat where the bands are drawn. Bodily-autonomy advocates have courtroom standing but no place in the technical determination; the excluded stakeholders here are excluded from the number, not from the argument.
% DISAPPEARANCE_RATIONALE: If the actuarial-threshold constraint vanished, mandate policy would snap to whichever pole is politically ascendant: sector-wide compulsion with no risk tailoring, or no mandate at all. Employers, agencies, and courts would lose the coordinating standard that lets them justify coercion at all, and the immunocompromised population would lose the argument that currently grounds any surviving mandate. Nothing about this arrangement is self-sustaining; it is maintained by institutions actively drawing and defending the bands.
% FOUNDING_PROBLEM: Epidemic transmission concentrates mortality on a vulnerable subgroup while the costs of prevention are diffuse, so a state that coerces vaccination must find some principled bound on whom it may coerce. The arrangement was built to supply that bound: coerce only those whose actuarial exposure justifies it.
% FOUNDING_PROBLEM_CORROBORATION: Courts and dissenting justices attest the proportionality problem from outside the benefiting institutions, and several post-2022 opinions dispute whether it has been answered or merely bracketed. Public health agencies attest it as an ongoing operational problem. Vaccine-mandate litigants and disability-rights advocates attest a different version: that the threshold encodes structural vulnerability rather than neutral risk. No party outside the benefiting set attests that the problem is solved.
narrative_ontology:disappearance_verdict(vaccine_mandate_legitimacy__risk_stratification_reading, world_rearranges).
narrative_ontology:founding_problem_status(vaccine_mandate_legitimacy__risk_stratification_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(vaccine_mandate_legitimacy__risk_stratification_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(vaccine_mandate_legitimacy__risk_stratification_reading, 'none', 1).
narrative_ontology:epsilon_provenance(vaccine_mandate_legitimacy__risk_stratification_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(vaccine_mandate_legitimacy__risk_stratification_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(vaccine_mandate_legitimacy__risk_stratification_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(vaccine_mandate_legitimacy__risk_stratification_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.55: the coercion is real and falls on identified people, but it is bounded by a risk rationale and a working exemption process, so it does not approach the pure-extraction range. Suppression is 0.62 because compliance is secured by employment consequences rather than by physical force, yet the consequence is severe enough that most people have no practical exit. Theater is 0.35: the actuarial exercise is partly genuine science and partly a legitimacy ritual, since the bands are drawn with discretionary judgment about which risk to measure (transmission versus personal harm) and then presented as a neutral fact. Resistance is 0.66 because the coerced population and its advocates actively litigated, and accessibility_collapse is 0.52 because exemption, litigation, and exit from the profession all remain available, though each is costly. The measurement series is a rise-and-retrenchment curve on a single shared grid: extraction and enforcement climb through the emergency period and fall back partially once courts reimpose proportionality review, without returning to the baseline. Theater, not extraction, is the metric that stayed high, which is the signature of a legitimacy apparatus that continues to perform its evidentiary work after the underlying risk picture changed.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute very differently. From the immunocompromised seat this is close to pure coordination: other people's vaccination is the only protection available, and the arrangement's burden falls elsewhere. From the threshold-crossing worker's seat the same arrangement is coercion whose justification is a number they did not choose and cannot audit. From the agency's seat it is a professional judgment under uncertainty that keeps being second-guessed by people with no actuarial training. From the manufacturer's seat it is a demand condition. The engine computes this divergence from the structural data; the authored claim does not adjudicate which seat is right.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where the arrangement's operation actually delivers something: immunocompromised persons receive reduced transmission exposure (powerless, constrained, no exit from dependence on others); public health agencies receive discretionary authority and budget; manufacturers receive guaranteed demand but no enforcement burden. Victims are the threshold-crossing workers and low-risk subjects who are coerced, constrained in exit, and bear the burden directly. Employers appear as agenda setters with a secondary beneficiary role because they enforce without bearing the coercion's legal risk. Courts are agenda setters with an analytical exit: they shape the constraint but never sit inside it. No directionality override is authored because the derivation from role plus exit already separates the institutional seats: the agency is mobile in policy, the court is analytical, and the employer is mobile in practice, which differentiates actors that share the institutional or organized power atoms.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate apparatus has not atrophied: mandates demonstrably changed vaccination rates, so this is not a theater-only constraint and not a piton. The theater ratio of 0.35 is a genuine partial-ritual reading, not a claim that the function is gone. On the receipt surface, gain_flow is authored as diffuse after checking each seat: the agency gets authority, the employer gets staffing stability, the manufacturer gets demand, and the immunocompromised get protection, but none of these is the receipt of the coercion itself, which is converted into a non-excludable reduction in transmission with only dispersed secondary rents. fixing_cost is prohibitive because every actor who could remove the arrangement (agency, court, legislature) faces concentrated preventable-mortality downside against diffuse liberty upside, and the historical record shows removal attempts producing partial and temporary relief rather than elimination. The receipt cell (diffuse plus prohibitive) is not a piton verdict here: concentrated beneficiaries exist and the enforcement machinery is functional, so the piton gate should fail on its own terms.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of kernel vaccine_mandate_legitimacy. Where is the disagreement with the sibling readings actually located structurally?',
    'Compare the compiled structural facts of the three readings: the permissibility threshold (none / actuarial / categorical), the victim set, and the beneficiary set. If the readings differ only in the threshold while sharing the same institutional beneficiaries, the kernel contest is about the bound on coercion rather than about who collects.',
    'If the sibling readings share this reading''s beneficiary structure, then the debate is distributional only at the margin and the middle reading is a genuine compromise. If they do not, the middle reading is a distinct institutional settlement rather than an interpolation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates the structural disagreement among the three readings of the vaccine-mandate-legitimacy kernel.').

omega_variable(
    threshold_definition_determines_victim_set,
    'What is being measured by the actuarial threshold: personal risk of severe outcome, transmission contribution, or occupational exposure?',
    'Re-derive the victim set under each definition using the same population and the same epidemic parameters. A harm-based threshold yields a small coerced set (the genuinely high-risk); a transmission-based threshold yields a large one (anyone who mixes); an exposure-based threshold yields a set shaped by occupation and income.',
    'Victim set size varies by an order of magnitude across definitions, and with it the classification: under a harm-based threshold the arrangement looks close to rope, under a transmission-based threshold it looks substantially extractive because it coerces people who bear little personal risk.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(threshold_definition_determines_victim_set, conceptual, 'Whether the threshold measures harm, transmission, or exposure, and how that choice sizes the coerced population.').

omega_variable(
    middle_reading_stability,
    'Is the risk-stratification reading a stable coordination mechanism between the two extreme readings, or does it collapse into one of them under pressure?',
    'Track how courts and agencies actually behave when the threshold is contested. If targeting requirements are routinely satisfied by sectoral proxies (healthcare workers as a class) rather than actuarial individualization, the reading has collapsed into public health primacy in practice. If exemption processes expand until the mandate binds no one, it has collapsed into autonomy primacy.',
    'If it collapses into public health primacy, the targeting requirement is decorative and the extractiveness is higher than the reading claims. If it collapses into autonomy primacy, the coordination function is lost and the constraint becomes a pure rights constraint.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(middle_reading_stability, conceptual, 'Whether the middle reading holds its position or degenerates into one of the extremes.').

omega_variable(
    actuarial_neutrality,
    'Do the risk bands track biological risk or social exposure, and therefore does risk stratification redistribute coercion onto the already-exposed?',
    'Compare band membership against occupational segregation and income data. If the high-exposure bands are disproportionately filled by workers who cannot telecommute, the threshold is measuring social position as much as immune vulnerability.',
    'If the bands encode structural exposure, the targeted mandate is not a proportionality improvement but a moralized allocation of an existing inequality, and the extractiveness falls disproportionately on the least powerful coerced group.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(actuarial_neutrality, empirical, 'Whether the actuarial threshold is neutral with respect to social position.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(vaccine_mandate_legitimacy__risk_stratification_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vacc_tr_t0, vaccine_mandate_legitimacy__risk_stratification_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(vacc_tr_t6, vaccine_mandate_legitimacy__risk_stratification_reading, theater_ratio, 6, 0.15).
narrative_ontology:measurement(vacc_tr_t12, vaccine_mandate_legitimacy__risk_stratification_reading, theater_ratio, 12, 0.2).
narrative_ontology:measurement(vacc_tr_t18, vaccine_mandate_legitimacy__risk_stratification_reading, theater_ratio, 18, 0.34).
narrative_ontology:measurement(vacc_tr_t24, vaccine_mandate_legitimacy__risk_stratification_reading, theater_ratio, 24, 0.46).
narrative_ontology:measurement(vacc_tr_t30, vaccine_mandate_legitimacy__risk_stratification_reading, theater_ratio, 30, 0.35).

% Extraction over time
narrative_ontology:measurement(vacc_be_t0, vaccine_mandate_legitimacy__risk_stratification_reading, base_extractiveness, 0, 0.32).
narrative_ontology:measurement(vacc_be_t6, vaccine_mandate_legitimacy__risk_stratification_reading, base_extractiveness, 6, 0.38).
narrative_ontology:measurement(vacc_be_t12, vaccine_mandate_legitimacy__risk_stratification_reading, base_extractiveness, 12, 0.44).
narrative_ontology:measurement(vacc_be_t18, vaccine_mandate_legitimacy__risk_stratification_reading, base_extractiveness, 18, 0.58).
narrative_ontology:measurement(vacc_be_t24, vaccine_mandate_legitimacy__risk_stratification_reading, base_extractiveness, 24, 0.68).
narrative_ontology:measurement(vacc_be_t30, vaccine_mandate_legitimacy__risk_stratification_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(vacc_su_t0, vaccine_mandate_legitimacy__risk_stratification_reading, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(vacc_su_t6, vaccine_mandate_legitimacy__risk_stratification_reading, suppression_requirement, 6, 0.46).
narrative_ontology:measurement(vacc_su_t12, vaccine_mandate_legitimacy__risk_stratification_reading, suppression_requirement, 12, 0.52).
narrative_ontology:measurement(vacc_su_t18, vaccine_mandate_legitimacy__risk_stratification_reading, suppression_requirement, 18, 0.7).
narrative_ontology:measurement(vacc_su_t24, vaccine_mandate_legitimacy__risk_stratification_reading, suppression_requirement, 24, 0.82).
narrative_ontology:measurement(vacc_su_t30, vaccine_mandate_legitimacy__risk_stratification_reading, suppression_requirement, 30, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(vaccine_mandate_legitimacy__risk_stratification_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(vaccine_mandate_legitimacy__risk_stratification_reading, vaccine_mandate_legitimacy__public_health_primacy_reading).
narrative_ontology:affects_constraint(vaccine_mandate_legitimacy__risk_stratification_reading, vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading).

% DUAL FORMULATION NOTE:
% The vaccine_mandate_legitimacy kernel decomposes into three readings that instantiate structurally distinct constraints over one commitment: public_health_primacy (permissibility threshold at none, large coerced set, externality framing), risk_stratification (permissibility threshold at actuarial risk, coerced set sized by threshold definition), and bodily_autonomy_primacy (permissibility threshold categorical, coerced set empty by principle). They do not share an epsilon; they should not be merged into one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
