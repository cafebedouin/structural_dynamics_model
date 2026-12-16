% ============================================================================
% CONSTRAINT STORY: tenure_contract__demographic_reproduction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_tenure_contract__demographic_reproduction_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: tenure_contract__demographic_reproduction_reading
 *   human_readable: Tenure Peer Review as Demographic Gatekeeping
 *   domain: education/labor/institutional
 *
 * SUMMARY:
 *   Tenure is the profession's membership boundary: a departmental committee,
 *   external letter writers, and deans jointly decide who becomes a permanent
 *   member of the faculty. This story is the demographic_reproduction_reading
 *   of the tenure_contract kernel. Its claim is that the discretionary
 *   criteria applied at the margin of the decision ('fit', 'collegiality',
 *   'trajectory') are indexed to similarity with the evaluators rather than
 *   to research productivity, and that the visible metric-based process
 *   supplies legitimacy for outcomes that track demographic composition. The
 *   referent is the standing arrangement, not any proposed reform:
 *   extractiveness is authored for tenure peer review as it operates,
 *   assessed by this reading's lights. The arrangement does real coordination
 *   work (peers do certify scholarship; departments do need functioning
 *   colleagues), which is why the reading claims a hybrid rather than pure
 *   extraction.
 *
 * KEY AGENTS:
 *   - underrepresented_tenure_candidates: Primary target (powerless/constrained) â judged on fit by committees demographically unlike them; cannot see letters or votes
 *   - women_tenure_candidates: Primary target (powerless/constrained) â tenure-clock collision, service loading, differential response to negotiation
 *   - contingent_faculty_exiles: Primary target (powerless/trapped) â pushed out; they teach the same students without security or standing
 *   - tenure_review_committees: Agenda setter (institutional/arbitrage) â applies the discretionary criteria; its members come from the beneficiary group
 *   - external_letter_writers: Agenda setter (powerful/mobile) â reputation-mediated gatekeeping at no personal cost
 *   - dominant_group_tenured_faculty: Primary beneficiary (powerful/mobile) â collects permanent position, prestige, and reproduction of shared norms
 *   - university_administration: Beneficiary (institutional/arbitrage) â collects prestige and a flexible contingent teaching pool
 *   - denied_candidates_appealing: Excluded (powerless/constrained) â have testimony but no standing
 *   - federal_anti_discrimination_agencies: Observer (institutional/analytical) â could audit disparate impact but depend on complaints and institution-held records
 *   - bias_research_associations: Observer (organized/analytical) â document the pattern from outside the beneficiary set
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(tenure_contract__demographic_reproduction_reading, 0.68).
domain_priors:suppression_score(tenure_contract__demographic_reproduction_reading, 0.62).
domain_priors:theater_ratio(tenure_contract__demographic_reproduction_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(tenure_contract__demographic_reproduction_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(tenure_contract__demographic_reproduction_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(tenure_contract__demographic_reproduction_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(tenure_contract__demographic_reproduction_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(tenure_contract__demographic_reproduction_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(tenure_contract__demographic_reproduction_reading, tangled_rope).
narrative_ontology:human_readable(tenure_contract__demographic_reproduction_reading, "Tenure Peer Review as Demographic Gatekeeping").
narrative_ontology:topic_domain(tenure_contract__demographic_reproduction_reading, "education/labor/institutional").

domain_priors:requires_active_enforcement(tenure_contract__demographic_reproduction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(tenure_contract__demographic_reproduction_reading, 'bb42cb8f-98b2-4e23-8faf-3b7afb6b68b4').
narrative_ontology:cs_kernel_codification('bb42cb8f-98b2-4e23-8faf-3b7afb6b68b4', distributed).
narrative_ontology:cs_authority_grounding('bb42cb8f-98b2-4e23-8faf-3b7afb6b68b4', practice).
narrative_ontology:cs_interpretation_layer_present('bb42cb8f-98b2-4e23-8faf-3b7afb6b68b4').
narrative_ontology:cs_reading_relation('bb42cb8f-98b2-4e23-8faf-3b7afb6b68b4', tenure_contract__academic_freedom_reading, influences).
narrative_ontology:cs_reading_relation('bb42cb8f-98b2-4e23-8faf-3b7afb6b68b4', tenure_contract__institutional_extraction_reading, coexists_with).
narrative_ontology:cs_axiom('bb42cb8f-98b2-4e23-8faf-3b7afb6b68b4', foundational, fit_and_collegiality_are_demographically_indexed).
narrative_ontology:cs_axiom_status(fit_and_collegiality_are_demographically_indexed, holdable).
narrative_ontology:cs_axiom_grounding('bb42cb8f-98b2-4e23-8faf-3b7afb6b68b4', fit_and_collegiality_are_demographically_indexed, empirically_contingent).
narrative_ontology:cs_axiom('bb42cb8f-98b2-4e23-8faf-3b7afb6b68b4', foundational, closure_under_freedom_is_still_closure).
narrative_ontology:cs_axiom_status(closure_under_freedom_is_still_closure, holdable).
narrative_ontology:cs_axiom_grounding('bb42cb8f-98b2-4e23-8faf-3b7afb6b68b4', closure_under_freedom_is_still_closure, deontological).
narrative_ontology:cs_axiom('bb42cb8f-98b2-4e23-8faf-3b7afb6b68b4', secondary, merit_only_criteria_are_a_legitimacy_condition).
narrative_ontology:cs_axiom_status(merit_only_criteria_are_a_legitimacy_condition, holdable).
narrative_ontology:cs_axiom_grounding('bb42cb8f-98b2-4e23-8faf-3b7afb6b68b4', merit_only_criteria_are_a_legitimacy_condition, deontological).
narrative_ontology:cs_reference_frame('bb42cb8f-98b2-4e23-8faf-3b7afb6b68b4', meritocratic_peer_review_ideal).
narrative_ontology:cs_drift_state('bb42cb8f-98b2-4e23-8faf-3b7afb6b68b4', post_bias_audit_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('bb42cb8f-98b2-4e23-8faf-3b7afb6b68b4', '').
narrative_ontology:cs_kernel_id(tenure_contract__demographic_reproduction_reading, tenure_contract).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(tenure_contract__demographic_reproduction_reading, dominant_group_tenured_faculty).
narrative_ontology:constraint_beneficiary(tenure_contract__demographic_reproduction_reading, university_administration).
narrative_ontology:constraint_victim(tenure_contract__demographic_reproduction_reading, underrepresented_tenure_candidates).
narrative_ontology:constraint_victim(tenure_contract__demographic_reproduction_reading, women_tenure_candidates).
narrative_ontology:constraint_victim(tenure_contract__demographic_reproduction_reading, contingent_faculty_exiles).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(tenure_contract__demographic_reproduction_reading, tenure_review_committees).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Departmental and college committees weigh publication records against 'fit', 'collegiality', 'trajectory', and 'promise'. They read the external letters, vote, and forward a recommendation. Their members are themselves tenured, so the criteria they apply describe people like themselves. A denied candidate never sees the deliberation, and a committee member bears almost no cost from a mistaken denial.
narrative_ontology:constraint_stakeholder(tenure_contract__demographic_reproduction_reading, tenure_review_committees, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(tenure_contract__demographic_reproduction_reading, tenure_review_committees, beneficiary).

% Senior scholars in the subfield, often the candidate's advisors' peers or competitors, write the evaluative letters that carry heavy weight. They judge visibility, familiarity with a research tradition, and 'presence' as readily as the work itself, and they incur no cost for a careless or hostile letter. Reciprocity and network position shape who receives a warm letter.
narrative_ontology:constraint_stakeholder(tenure_contract__demographic_reproduction_reading, external_letter_writers, agenda_setter,
    powerful, biographical, mobile, global).

% Share the demographic profile of the evaluators and move through review on the research record alone, while being credited with 'fit' at each discretionary margin. They hold the permanent positions, the prestige, the governance votes, and the reward of a discipline that continues to look like them. They can move between institutions if one proves uncongenial.
narrative_ontology:constraint_stakeholder(tenure_contract__demographic_reproduction_reading, dominant_group_tenured_faculty, beneficiary,
    powerful, generational, mobile, national).

% Funds and oversees the review process, collects the prestige of a distinguished faculty, and gains a flexible pool of contingent teachers from those denied permanence. Administrators face legal risk from discrimination claims but also political pressure against changing the criteria. They could reform the process and mostly do not.
narrative_ontology:constraint_stakeholder(tenure_contract__demographic_reproduction_reading, university_administration, beneficiary,
    institutional, generational, arbitrage, national).

% Meet the same productivity bar while carrying extra service, mentoring, isolation, and a scrutiny that dominant-group peers do not face, and are then judged on 'fit' and 'collegiality' by committees demographically unlike them. They cannot see the letters or the vote. Exit is to non-tenure-track work, to a different institution with the same structure, or out of academia altogether.
narrative_ontology:constraint_stakeholder(tenure_contract__demographic_reproduction_reading, underrepresented_tenure_candidates, payer,
    powerless, biographical, constrained, national).

% Face the collision between family formation and the tenure clock, disproportionate service and advising loads, and different responses to self-advocacy and negotiation. Their letters more often describe personality where men's describe achievement. Their exit options mirror the other candidate group's, with a heavier care-load cost.
narrative_ontology:constraint_stakeholder(tenure_contract__demographic_reproduction_reading, women_tenure_candidates, payer,
    powerless, biographical, constrained, national).

% Were denied permanence or never entered the tenure track; they now teach the same institution's students as adjuncts and lecturers without security, benefits, or governance standing. Their classroom labor subsidizes the tenured core whose composition the review reproduces. They are held by years invested and by a market that treats them as failed rather than excluded.
narrative_ontology:constraint_stakeholder(tenure_contract__demographic_reproduction_reading, contingent_faculty_exiles, payer,
    powerless, biographical, trapped, national).

% Have the most direct testimony about the decision and the least standing to use it. They cannot see the external letters or the votes, and the grievance process is a paper trail considered by the same administration. They would describe unequal application of the criteria if anyone with authority to act had to listen.
narrative_ontology:constraint_stakeholder(tenure_contract__demographic_reproduction_reading, denied_candidates_appealing, excluded,
    powerless, biographical, constrained, national).

% Could audit tenure outcomes for disparate impact, but depend on individual complaints, and the decision records are held by the institution. They can investigate and settle, and settlements can change record-keeping, but they never see the deliberations that produce the pattern.
narrative_ontology:constraint_stakeholder(tenure_contract__demographic_reproduction_reading, federal_anti_discrimination_agencies, observer,
    institutional, generational, analytical, national).

% Disciplinary societies, NSF ADVANCE programs, and science-of-science researchers document denial-rate gaps, gendered service loads, letter-language differences, and the effects of rubric-based reform. They work from aggregate and survey data because institutions do not release decision records. They attest the pattern from outside the beneficiary set.
narrative_ontology:constraint_stakeholder(tenure_contract__demographic_reproduction_reading, bias_research_associations, observer,
    organized, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(tenure_contract__demographic_reproduction_reading, dominant_group_tenured_faculty).
narrative_ontology:fixing_cost_class(tenure_contract__demographic_reproduction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Tenure review solves a genuine certification problem: someone must judge whether a scholar's work is sound and worth a permanent claim on institutional resources, and that judgment requires expert peers, confidentiality, a long horizon, and the department's ongoing ability to work together. The same criteria also coordinate the everyday allocation of responsibility among colleagues who will remain.
% TRANSFER_FUNCTION: Moves permanent employment, research autonomy, prestige, and governance standing to a small fraction of entrants; within that movement it shifts the unmeasured costs (service, mentoring, care work, isolation) onto women and underrepresented candidates while shifting the rewards of 'fit' to those who resemble the evaluators. It also delivers a contingent teaching labor supply to the administration.
% ABSENT_VOICES: Denied candidates cannot see the letters written about them and have no seat in the vote; the contingent faculty who left the track hold no governance role in the departments that set the criteria; graduate students and postdocs feeding the pipeline are not consulted. If any of them were in the room, the discussion of 'fit' would have to be stated in terms that survive their testimony.
% DISAPPEARANCE_RATIONALE: If the discretionary criteria were replaced by genuinely merit-only evaluation overnight, the composition of newly tenured cohorts would change measurably, service and care work would have to be reallocated rather than absorbed, the external-letter network would lose much of its weight, and departments would lose a self-reproduction they currently enjoy without argument. The administration's contingent labor supply would tighten. The certification function would remain, which is why this is a rearrangement rather than a collapse.
% FOUNDING_PROBLEM: Early twentieth-century faculty had no protection from dismissal for their scholarship or speech; the tenure system was built to make expert judgment collective, confidential, and irreversible so that a scholar could pursue unpopular inquiry without losing employment.
% FOUNDING_PROBLEM_CORROBORATION: The AAUP and the academic-freedom reading attest that the freedom problem is still live, citing recent legislative attacks on curricula and on tenure itself. Independent empirical work from outside the beneficiary set attests that the arrangement also reproduces composition: denial-rate analyses by gender and race, studies of gendered service loads and letter language, National Academies reports, NSF ADVANCE findings, and the AAUP's own 1999 statement that collegiality is not an adequate criterion for tenure. Institutions control the full decision records, so no outside party can settle the dispute with complete data.
narrative_ontology:disappearance_verdict(tenure_contract__demographic_reproduction_reading, world_rearranges).
narrative_ontology:founding_problem_status(tenure_contract__demographic_reproduction_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(tenure_contract__demographic_reproduction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(tenure_contract__demographic_reproduction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(tenure_contract__demographic_reproduction_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(tenure_contract__demographic_reproduction_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(tenure_contract__demographic_reproduction_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(tenure_contract__demographic_reproduction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness is high (0.68 at the interval end) because the discretionary margin transfers a permanent position and an entire career on criteria not exhausted by research productivity; it is not near 1.0 because the productivity record genuinely constrains outcomes and many denials track real scholarly differences. Suppression is 0.62: the mechanism is not physical coercion but control of the decision record, of letters the candidate cannot see, of the exit market, and of informal norms that make complaint costly. Accessibility collapse is 0.55 rather than higher because real alternatives exist (other institutions, non-academic work, contingent teaching) but they carry heavy costs and reproduce the same structure. Resistance is 0.58: bias audits, rubric-based reform, shared-care policies, contingent-faculty unionization, and litigation all press against the arrangement, which has been remarkably stable against them. Theater ratio is 0.42 and rising: the formalized metrics (publication counts, grant dollars, teaching scores) are real, but the holistic language in which fit and collegiality are delivered performs a meritocratic function it does not execute. The measurement series run on one shared grid (0, 6, 12, 18, 24, 30) so no metric is sampled on a finer grid than another.
 *
 * PERSPECTIVAL GAP:
 *   From the committee's seat the process is a difficult, conscientious weighing of scholarship and departmental need; from the candidate's seat it is a black box that determines a career and cannot be read; from the denied candidate's seat it is unaccountable discretion; from the contingent exile's seat it is a door that closed and took the years with it; from the administration's seat it is a prestige-and-labor mechanism it must defend. The same votes produce all five, and the payer and agenda-setter seats should compute differently from that structural asymmetry alone.
 *
 * DIRECTIONALITY LOGIC:
 *   The dominant-group tenured faculty and the administration are structural beneficiaries: they collect permanent position, prestige, discretion, and labor flexibility while bearing little of the cost, and their exit options are real (mobile for faculty, arbitrage for administrators), so their directionality sits near the beneficiary end. Underrepresented candidates, women candidates, and contingent exiles are targets: they bear the costs with constrained or trapped exit, so their directionality sits near the target end. Committees and letter writers are not declared beneficiaries or victims even though their members belong to the beneficiary group; their discretion is the mechanism rather than the receipt. The agencies and research associations are observers with analytical exit. No directionality overrides are declared because the beneficiary/victim declarations plus exit options already carry these relationships.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate of tenure review was to certify scholarship and protect inquiry. Much of that function is still live (the research record does constrain decisions), so this is not a pure mandatrophy. But the discretionary criteria have outlived their stated function: they were meant to judge whether a colleague could work with others and now operate as a similarity filter. The classification prevents two errors: calling the arrangement pure extraction (which would ignore the real certification work and the fact that many denials track scholarship) and calling it pure coordination (which would ignore that costs fall systematically on candidates outside the evaluators' demographic set and that the arrangement persists because its beneficiaries control its revision). On fixing cost: the technical interventions are cheap (structured rubrics, blinding, shared-care accounting, open letters), but the political cost to whoever could adopt them is prohibitive because the adopters are the beneficiaries of the discretion, which is why documented reforms diffuse slowly and unevenly. gain_flow names the dominant-group tenured faculty because the reproduction lands there; the administration's labor benefit is real but secondary.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'Is the tenure contract best read as inquiry protection, demographic reproduction, or rent extraction? This story instantiates only the demographic reproduction reading.',
    'Cross-reading comparison: all three readings share the referent (the standing tenure arrangement) but author different extractiveness, victim sets, and claimed types; their compiled per-seat classifications can be compared once all three stories exist.',
    'If the demographic reading is wrong, the extraction measured for dominant-group incumbents would fall and the arrangement would classify nearer a coordination constraint; if right, the academic-freedom reading''s coordination claim is substantially a cover for closure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'This constraint is one reading of the tenure_contract kernel; sibling readings are not part of this story.').

omega_variable(
    discretionary_criteria_measurement,
    'How much of tenure outcomes is attributable to fit and collegiality judgments rather than research productivity, and do those judgments track demographic similarity to the evaluators?',
    'Analysis of committee records and external-letter language; productivity-matched outcome comparisons; audit studies with identical CVs varying names; natural experiments in departments that adopted rubric-based review.',
    'If discretionary criteria explain little residual variance, extractiveness for this reading falls toward the academic-freedom reading; if they explain substantial variance, the tangled classification is confirmed and the extraction concentrates on candidates outside the evaluator group.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(discretionary_criteria_measurement, empirical, 'Whether the fit/collegiality channel is measurably decoupled from productivity.').

omega_variable(
    upstream_vs_review_extraction,
    'Is the cost located in the tenure review itself or upstream in hiring, resource allocation, service load, and advising?',
    'Decomposition of the tenure gap into pre-review and review-stage components using institution-level panel data.',
    'If most of the gap is upstream, this review node is less costly than the pipeline that feeds it and the reading would need to be re-instantiated on a different constraint; if the review adds its own share, the named constraint carries it.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(upstream_vs_review_extraction, empirical, 'Whether the gatekeeping mechanism is the review or the pipeline feeding it.').

omega_variable(
    cs_authority_framing,
    'Does tenure peer review''s authority ground in expertise, in practitioner practice, or in extraction from the stability of the merit narrative?',
    'Compare systems where peer review is genuinely expertise-driven (blinded panels with documented calibration) against systems where the merit narrative is maintained against evidence of demographic tracking.',
    'Different authority_grounding values change the commitment-system classification and the drift interpretation; this story declares practice.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(cs_authority_framing, conceptual, 'Framing under-determination for cs_structure.authority_grounding.').

omega_variable(
    attrition_versus_denial,
    'Does exclusion operate through formal tenure denial or through attrition, self-selection, and pre-tenure exit?',
    'Longitudinal tracking of tenure-track cohorts from hire through decision, including exits that never reach a vote.',
    'If attrition dominates, the review ratifies upstream exclusion and suppression is higher than the review''s own coercion suggests; if denial dominates, committee discretion is the operative gate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(attrition_versus_denial, empirical, 'Whether exclusion happens at the vote or before it.').

omega_variable(
    counterfactual_composition,
    'What would the tenured composition be under demographic-neutral evaluation?',
    'Simulation from productivity-matched pipelines; observed outcomes in departments that adopted structured rubrics and shared-care accounting.',
    'Sizes the reproduction effect: if the composition gap closes under neutral criteria, the beneficiary structure is confirmed; if not, other constraints dominate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(counterfactual_composition, empirical, 'Estimating the size of the reproduction effect.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(tenure_contract__demographic_reproduction_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tenu_tr_t0, tenure_contract__demographic_reproduction_reading, theater_ratio, 0, 0.3).
narrative_ontology:measurement(tenu_tr_t6, tenure_contract__demographic_reproduction_reading, theater_ratio, 6, 0.32).
narrative_ontology:measurement(tenu_tr_t12, tenure_contract__demographic_reproduction_reading, theater_ratio, 12, 0.35).
narrative_ontology:measurement(tenu_tr_t18, tenure_contract__demographic_reproduction_reading, theater_ratio, 18, 0.37).
narrative_ontology:measurement(tenu_tr_t24, tenure_contract__demographic_reproduction_reading, theater_ratio, 24, 0.4).
narrative_ontology:measurement(tenu_tr_t30, tenure_contract__demographic_reproduction_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(tenu_be_t0, tenure_contract__demographic_reproduction_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(tenu_be_t6, tenure_contract__demographic_reproduction_reading, base_extractiveness, 6, 0.58).
narrative_ontology:measurement(tenu_be_t12, tenure_contract__demographic_reproduction_reading, base_extractiveness, 12, 0.61).
narrative_ontology:measurement(tenu_be_t18, tenure_contract__demographic_reproduction_reading, base_extractiveness, 18, 0.64).
narrative_ontology:measurement(tenu_be_t24, tenure_contract__demographic_reproduction_reading, base_extractiveness, 24, 0.66).
narrative_ontology:measurement(tenu_be_t30, tenure_contract__demographic_reproduction_reading, base_extractiveness, 30, 0.68).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(tenure_contract__demographic_reproduction_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(tenure_contract__demographic_reproduction_reading, identity_coordination).
narrative_ontology:affects_constraint(tenure_contract__demographic_reproduction_reading, tenure_contract__academic_freedom_reading).
narrative_ontology:affects_constraint(tenure_contract__demographic_reproduction_reading, tenure_contract__institutional_extraction_reading).

% DUAL FORMULATION NOTE:
% The tenure_contract kernel decomposes into three readings sharing one referent (the standing tenure arrangement) with different extractiveness: academic_freedom_reading (low, protection of inquiry), demographic_reproduction_reading (this story; high and concentrated on candidates outside the dominant group), and institutional_extraction_reading (high on contingent labor and would-be entrants). Per the epsilon-invariance principle each keeps a single stable value; they are linked as a family rather than merged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
