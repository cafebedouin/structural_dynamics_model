% ============================================================================
% CONSTRAINT STORY: dignified_death__autonomy_primary
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dignified_death__autonomy_primary, []).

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
 *   constraint_id: dignified_death__autonomy_primary
 *   human_readable: Self-Determination at the End of Life: Individual Final Authority versus Medical Gatekeeping
 *   domain: bioethics/medical_law/political_philosophy
 *
 * SUMMARY:
 *   This story is the autonomy-primary reading of the dignified-death kernel:
 *   dignity resides in self-determination, and the suffering individual holds
 *   final authority over the timing and method of their death. The
 *   arrangement under contest is the legal-medical apparatus that governs
 *   dying: criminal prohibition in most jurisdictions and, where assistance
 *   is lawful, an eligibility structure of terminal prognosis, decisional
 *   capacity, waiting periods, coercion screening, and clinician approval.
 *   Judged by the autonomy principle, the apparatus displaces the one
 *   authority the principle recognizes. The suffering individual must
 *   persuade assessors that the request is rational, stable, and
 *   uncontaminated, while the institutions that set the criteria do not share
 *   the suffering they prolong. Some patients satisfy the criteria and obtain
 *   the death they ask for; many do not, and their suffering continues
 *   against their will. Clinicians hold the operative veto, the state holds
 *   the legal frame, the palliative sector is the designated alternative,
 *   families absorb care burdens and witness the prolongation, and patients
 *   who cannot articulate a request sit outside the process altogether.
 *
 * KEY AGENTS:
 *   - suffering_individuals_denied_exit: primary target (powerless/trapped) â bears the withheld authority and the prolonged suffering
 *   - autonomy_qualifying_patients: partial beneficiary (moderate/constrained) â obtains access, still pays gatekeeping costs
 *   - gatekeeping_clinicians: agenda-setter and beneficiary (organized/constrained) â holds the operative veto and legal protection
 *   - state_life_authority: sovereign agenda-setter (institutional/mobile) â sets eligibility, retains sovereignty, manages moral-legal liability
 *   - palliative_care_institutions: beneficiary of the sanctioned alternative (organized/mobile)
 *   - families_witnessing_suffering: secondary target (moderate/constrained) â witnesses and absorbs care burdens without decision authority
 *   - disability_advocacy_organizations: organized counter-power (organized/mobile) â shapes and tightens safeguards
 *   - nonverbal_suffering_patients: excluded (powerless/trapped) â cannot enter the request structure at all
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dignified_death__autonomy_primary, 0.55).
domain_priors:suppression_score(dignified_death__autonomy_primary, 0.72).
domain_priors:theater_ratio(dignified_death__autonomy_primary, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary, extractiveness, 0.55).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dignified_death__autonomy_primary, tangled_rope).
narrative_ontology:human_readable(dignified_death__autonomy_primary, "Self-Determination at the End of Life: Individual Final Authority versus Medical Gatekeeping").
narrative_ontology:topic_domain(dignified_death__autonomy_primary, "bioethics/medical_law/political_philosophy").

domain_priors:requires_active_enforcement(dignified_death__autonomy_primary).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dignified_death__autonomy_primary, 'b30e9411-c2f7-4015-9b2b-a23756eacc9f').
narrative_ontology:cs_kernel_codification('b30e9411-c2f7-4015-9b2b-a23756eacc9f', distributed).
narrative_ontology:cs_authority_grounding('b30e9411-c2f7-4015-9b2b-a23756eacc9f', distributed).
narrative_ontology:cs_reading_relation('b30e9411-c2f7-4015-9b2b-a23756eacc9f', dignified_death__sanctity_primary, forecloses).
narrative_ontology:cs_reading_relation('b30e9411-c2f7-4015-9b2b-a23756eacc9f', dignified_death__relational_autonomy, coexists_with).
narrative_ontology:cs_axiom('b30e9411-c2f7-4015-9b2b-a23756eacc9f', foundational, self_determination_grounds_dignity).
narrative_ontology:cs_axiom_status(self_determination_grounds_dignity, holdable).
narrative_ontology:cs_axiom_grounding('b30e9411-c2f7-4015-9b2b-a23756eacc9f', self_determination_grounds_dignity, deontological).
narrative_ontology:cs_axiom('b30e9411-c2f7-4015-9b2b-a23756eacc9f', foundational, competent_person_holds_final_authority_over_death).
narrative_ontology:cs_axiom_status(competent_person_holds_final_authority_over_death, holdable).
narrative_ontology:cs_axiom_grounding('b30e9411-c2f7-4015-9b2b-a23756eacc9f', competent_person_holds_final_authority_over_death, deontological).
narrative_ontology:cs_axiom('b30e9411-c2f7-4015-9b2b-a23756eacc9f', secondary, procedural_safeguards_may_not_displace_individual_authority).
narrative_ontology:cs_axiom_status(procedural_safeguards_may_not_displace_individual_authority, holdable).
narrative_ontology:cs_axiom_grounding('b30e9411-c2f7-4015-9b2b-a23756eacc9f', procedural_safeguards_may_not_displace_individual_authority, deontological).
narrative_ontology:cs_reference_frame('b30e9411-c2f7-4015-9b2b-a23756eacc9f', self_determination_final_authority).
narrative_ontology:cs_drift_state('b30e9411-c2f7-4015-9b2b-a23756eacc9f', contemporary_regulated_access, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('b30e9411-c2f7-4015-9b2b-a23756eacc9f', '').
narrative_ontology:cs_kernel_id(dignified_death__autonomy_primary, dignified_death).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary, gatekeeping_clinicians).
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary, state_life_authority).
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary, palliative_care_institutions).
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary, autonomy_qualifying_patients).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary, suffering_individuals_denied_exit).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary, families_witnessing_suffering).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary, autonomy_qualifying_patients).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary, state_interest_in_preserving_life).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary, professional_medical_gatekeeping_authority).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The person in intractable suffering who wants death on their own terms. In most jurisdictions no one may help them, and where assistance is lawful they must still show assessors a terminal prognosis within a set window, decisional capacity, a stable request, and the absence of depression or pressure. Refusals and delays are common and the suffering continues meanwhile. Their alternatives are illicit self-help, stopping food and fluids, palliative sedation, travel to a permissive jurisdiction, or endurance. They control neither timing nor method without someone else's approval.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary, suffering_individuals_denied_exit, payer,
    powerless, biographical, trapped, national).

% Patients whose circumstances fit the criteria: terminal prognosis inside the statutory window, capacity, a stable request, willing clinician sponsors. They obtain the death they ask for, after waiting periods and repeated assessments and only through clinicians willing to act. They experience the same apparatus as the denied group, but the criteria select them into access. Their benefit is real and bounded: the terms of their death are set by the criteria as much as by their own will.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary, autonomy_qualifying_patients, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(dignified_death__autonomy_primary, autonomy_qualifying_patients, payer).

% Attending physicians, consultants, and assessors who must certify capacity, prognosis, and the absence of coercion, and who may refuse. In prohibition jurisdictions they face criminal and professional exposure if they assist; in regulated ones they are the designated deciders whose approval makes death lawful. They carry genuine clinical and moral burdens, and the arrangement also gives them an effective veto over the patient's final decision and shields them when they use it. Professional norms and liability concerns shape the criteria they apply.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary, gatekeeping_clinicians, agenda_setter,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(dignified_death__autonomy_primary, gatekeeping_clinicians, beneficiary).

% Legislatures, prosecutors, courts, and medical boards that set and enforce the legal frame. The state retains sovereignty over whether death may be hastened, defines eligibility where it permits it, and deflects the moral-legal responsibility that a fully permissive regime would place on it. Its legitimacy has long rested on an interest in preserving life, and the gatekeeping apparatus is how that interest is administered while the state still claims to protect the vulnerable.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary, state_life_authority, agenda_setter,
    institutional, generational, mobile, national).

% Hospices, palliative services, and pain programs designated as the sanctioned alternative to hastened death. Mandatory palliative consultation requirements and end-of-life funding flow toward them, and their standing grows with the arrangement's insistence that suffering be answered by care rather than exit. They help many patients, and they also benefit from a structure that keeps the exit route gated.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary, palliative_care_institutions, beneficiary,
    organized, generational, mobile, national).

% Partners, children, and other intimates who watch the suffering and often carry the caregiving. In most jurisdictions they cannot authorize anything; their interests (grief, inheritance, fatigue, love) pull in different directions, and the patient's request may relieve or wound them. They are secondary bearers of the prolonged suffering and of the procedural burden, without decision authority.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary, families_witnessing_suffering, payer,
    moderate, biographical, constrained, local).

% Organized advocates who contest the assumption that a request for death expresses autonomy. They argue that pressure, inadequate support, and the devaluation of disabled lives contaminate requests, and they have shaped and tightened eligibility criteria. They are participants in setting safeguards rather than bystanders; their position is that gatekeeping protects people the autonomy framing leaves out.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary, disability_advocacy_organizations, agenda_setter,
    organized, generational, mobile, national).

% Patients who suffer without being able to articulate a request: advanced dementia, disorders of consciousness, severe communication impairment. The decision structure presumes an articulable, capacitated request, so they are outside it: they cannot ask, cannot be assessed as requesting, and their suffering is managed by others or not at all. If they could speak, they would be the most direct test of the claim that dignity is self-determination.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary, nonverbal_suffering_patients, excluded,
    powerless, biographical, trapped, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(dignified_death__autonomy_primary, gatekeeping_clinicians).
narrative_ontology:fixing_cost_class(dignified_death__autonomy_primary, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single, trusted process for end-of-life decisions: capacity assessment, coercion screening, prognosis verification, and professional accountability, so that a request for death is not acted on impulsively or under pressure and so that families, clinicians, and the state can distinguish a genuine request from abuse.
% TRANSFER_FUNCTION: Moves decision authority and moral-legal liability. Authority flows from the suffering individual to clinicians, review bodies, and the state; liability flows from those who would assist death to the regulatory apparatus; suffering time stays with the patient and family during assessment and after refusal; care resources flow to the sanctioned palliative alternative.
% ABSENT_VOICES: Patients who cannot articulate a request (nonverbal, cognitively impaired, sedated) are structurally outside the process; so are patients who want death but are deterred by criminal risk, those who die by self-help before any assessment, and families in prohibition jurisdictions with no standing. They would argue that the process tracks articulable competence and documented prognosis rather than actual suffering, and that those it excludes are exactly the people the protective rationale claims to serve.
% DISAPPEARANCE_RATIONALE: If the gatekeeping and legal authority vanished overnight, clinicians, boards, prosecutors, and palliative institutions would lose their power over dying; patients would decide and act with whoever they chose to involve; liability and trust arrangements would reorganize around a different allocation; and the coercion-protection question would reopen in a form the current criteria do not address. The suffering that motivates requests would remain, but the structure that administers it would not.
% FOUNDING_PROBLEM: End-of-life requests for death had to be handled without turning medicine into an instrument of murder: distinguish a genuine, informed, stable request from coercion, depression, or abuse; relieve unbearable suffering without making clinicians killers at will; and give families and the state a defensible process.
% FOUNDING_PROBLEM_CORROBORATION: The gatekeeping institutions attest that the coercion-protection problem is live, citing pressure on elderly and disabled patients. Patients' rights litigants, autonomy advocates, and some palliative clinicians outside those institutions attest that the founding problem of unbearable suffering persists and is prolonged by the criteria; review data from permissive jurisdictions report low rates of coercion complaints, while disability advocates dispute whether those data are sufficient. No single source outside the benefiting parties attests both halves of the genealogy.
narrative_ontology:disappearance_verdict(dignified_death__autonomy_primary, world_rearranges).
narrative_ontology:founding_problem_status(dignified_death__autonomy_primary, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dignified_death__autonomy_primary, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(dignified_death__autonomy_primary, 'none', 1).
narrative_ontology:epsilon_provenance(dignified_death__autonomy_primary, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dignified_death__autonomy_primary_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dignified_death__autonomy_primary, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dignified_death__autonomy_primary_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.55) is assessed against the standing arrangement, not against the permissive regime the reading would prefer: the individual's authority is real only after professional and legal approval, so much of the extraction is the withheld authority itself, compounded by prolonged suffering where access is denied. Suppression (0.72) is high because the arrangement is enforced by criminal law, professional discipline, institutional review, and the practical impossibility of a dignified self-help exit. Theater (0.40) is moderate: capacity and coercion screening do real work, but waiting periods, mandatory consultations, and palliative-alternative presentations also serve institutional risk management and public reassurance. Accessibility collapse (0.58) reflects that alternatives exist but are costly: illicit self-help, voluntary stopping of eating and drinking, palliative sedation, and travel to permissive jurisdictions. Resistance (0.62) is substantial: litigation, autonomy advocacy, clinicians willing to assist, and families who will not accept prolonged suffering. All three series share one time grid; over the interval, decriminalization lowered formal suppression while administrative gatekeeping absorbed the slack, and procedural theater rose as regulated regimes matured. Base extractiveness declines modestly because prohibition extraction fell where access was legalized, but the gatekeeping component kept the end value well above the coordination floor.
 *
 * PERSPECTIVAL GAP:
 *   From the gatekeeping seat the apparatus looks like prudence: a request for death is ambiguous, potentially coerced, and irreversible, and the clinician is the person legally and morally exposed if the assessment is wrong. From the suffering individual's seat the same apparatus is a veto over the one decision that is finally theirs: every assessment is a delay, every criterion is a reason someone else's judgment outranks theirs, and the suffering that motivates the request is not shared by the assessors. The state sees sovereignty and liability management; the patient sees authority held by strangers. The engine computes each seat's type from this structural data; the divergence is the measurement, not an error.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary-side seats are those the arrangement serves: gatekeeping clinicians collect the operative authority and the legal protection that comes with certifying or refusing; the state collects sovereignty and avoids the moral-legal burden of permitting death; palliative institutions collect the mandate and resources of the sanctioned alternative; and patients who satisfy the criteria collect access to death while still paying the procedural cost. The target-side seats are those the arrangement holds: patients denied exit are the fullest targets, trapped by illness, law, and criteria with no authorized route; families bear the prolonged witness and care burden without decision authority. Nonverbal patients sit outside the structure entirely. The autonomy reading's structural claim is that the individual should sit near the beneficiary end (d near 0), and in the standing arrangement the individual sits near the target end (d near 1) while the gatekeeping institutions sit near the beneficiary end.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the apparatus is genuine coordination with asymmetric extraction (tangled rope) or extraction wearing a protective story (snare). The protective function is not fictional: requests for death can be driven by depression, coercion, or reversible suffering, and someone must be accountable when they are. But the same structure gives assessors a veto they are not required to exercise in the requester's interest, and eligibility criteria track what medicine can document rather than what the patient endures. Keeping the coordination component visible while measuring the extraction is what a tangled-rope claim should do: if coercion screening were shown to be performative, this story would slide toward snare; if safeguards were shown to be tightly protective with minimal delay, it would slide toward rope.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among readings of the dignified-death kernel located, and what would change structurally if this constraint were read through a sibling reading?',
    'Compare the autonomy_primary reading against sanctity_primary and relational_autonomy on the same kernel: identify which structural element differs (locus of final authority, victim set, or beneficiary structure) and re-derive epsilon under each.',
    'Under sanctity_primary the requesting individual would appear as a potential victim of a wrongful act rather than the authority; under relational_autonomy authority would be distributed across patient, family, and clinician, changing the victim set and the directionality of the clinician seat.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This story is one reading (autonomy_primary) of the dignified_death kernel; sibling readings relocate the authority locus and change the victim and beneficiary structure.').

omega_variable(
    prohibition_versus_gatekeeping_extraction,
    'How much of the measured extraction comes from criminal prohibition versus from eligibility criteria and medical gatekeeping?',
    'Decompose suffering duration, refusal rates, and time-to-access across prohibition jurisdictions, permissive-with-gatekeeping jurisdictions, and any lower-gatekeeping regime; attribute extractiveness between the two components.',
    'If gatekeeping dominates, legalization alone leaves extraction nearly unchanged; if prohibition dominates, decriminalization is the main lever.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(prohibition_versus_gatekeeping_extraction, empirical, 'Decomposition of extraction between legal prohibition and administrative gatekeeping.').

omega_variable(
    coercion_screening_effectiveness,
    'Do the safeguards (capacity assessment, waiting periods, coercion screening) actually protect vulnerable patients, or are they performative?',
    'Independent case review for coercion markers, comparison with vulnerable-population controls, and post-death family interviews.',
    'If performative, the theater ratio is understated and the coordination component is thin, pushing the computed type toward snare; if effective, the suppression is partly protective rather than purely extractive.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coercion_screening_effectiveness, empirical, 'Whether gatekeeping safeguards genuinely screen for coercion.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dignified_death__autonomy_primary, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dign_tr_t0, dignified_death__autonomy_primary, theater_ratio, 0, 0.18).
narrative_ontology:measurement(dign_tr_t6, dignified_death__autonomy_primary, theater_ratio, 6, 0.24).
narrative_ontology:measurement(dign_tr_t12, dignified_death__autonomy_primary, theater_ratio, 12, 0.29).
narrative_ontology:measurement(dign_tr_t18, dignified_death__autonomy_primary, theater_ratio, 18, 0.33).
narrative_ontology:measurement(dign_tr_t24, dignified_death__autonomy_primary, theater_ratio, 24, 0.37).
narrative_ontology:measurement(dign_tr_t30, dignified_death__autonomy_primary, theater_ratio, 30, 0.4).

% Extraction over time
narrative_ontology:measurement(dign_be_t0, dignified_death__autonomy_primary, base_extractiveness, 0, 0.62).
narrative_ontology:measurement(dign_be_t6, dignified_death__autonomy_primary, base_extractiveness, 6, 0.6).
narrative_ontology:measurement(dign_be_t12, dignified_death__autonomy_primary, base_extractiveness, 12, 0.58).
narrative_ontology:measurement(dign_be_t18, dignified_death__autonomy_primary, base_extractiveness, 18, 0.57).
narrative_ontology:measurement(dign_be_t24, dignified_death__autonomy_primary, base_extractiveness, 24, 0.56).
narrative_ontology:measurement(dign_be_t30, dignified_death__autonomy_primary, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(dign_su_t0, dignified_death__autonomy_primary, suppression_requirement, 0, 0.84).
narrative_ontology:measurement(dign_su_t6, dignified_death__autonomy_primary, suppression_requirement, 6, 0.82).
narrative_ontology:measurement(dign_su_t12, dignified_death__autonomy_primary, suppression_requirement, 12, 0.8).
narrative_ontology:measurement(dign_su_t18, dignified_death__autonomy_primary, suppression_requirement, 18, 0.77).
narrative_ontology:measurement(dign_su_t24, dignified_death__autonomy_primary, suppression_requirement, 24, 0.74).
narrative_ontology:measurement(dign_su_t30, dignified_death__autonomy_primary, suppression_requirement, 30, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(dignified_death__autonomy_primary, enforcement_mechanism).
narrative_ontology:affects_constraint(dignified_death__autonomy_primary, dignified_death__sanctity_primary).
narrative_ontology:affects_constraint(dignified_death__autonomy_primary, dignified_death__relational_autonomy).

% DUAL FORMULATION NOTE:
% The dignified-death kernel decomposes into separate readings because the same vocabulary ('dignity', 'authority') picks out structurally different constraints: where final authority sits differs, and with it the victim set and the beneficiary structure. Each reading is authored as its own epsilon-invariant story and linked here as a family rather than averaged into one.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
