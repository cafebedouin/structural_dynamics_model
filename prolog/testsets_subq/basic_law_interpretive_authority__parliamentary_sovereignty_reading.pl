% ============================================================================
% CONSTRAINT STORY: basic_law_interpretive_authority__parliamentary_sovereignty_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_basic_law_interpretive_authority__parliamentary_sovereignty_reading, []).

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
 *   constraint_id: basic_law_interpretive_authority__parliamentary_sovereignty_reading
 *   human_readable: Legislative Finality over Constitutional Meaning (Parliamentary Sovereignty Reading)
 *   domain: constitutional_law/political_theory/institutional_design
 *
 * SUMMARY:
 *   The standing arrangement under contest is legislative finality in
 *   constitutional interpretation: the elected legislature, not the courts,
 *   has the last word on what the basic law means. This story is ONE READING
 *   of the basic_law_interpretive_authority kernel, the
 *   parliamentary_sovereignty_reading. It is decomposed from its siblings
 *   because the same kernel label yields structurally distinct constraints
 *   with different epsilon: the judicial_supremacy_reading locates finality
 *   in courts (and would put the judiciary in the beneficiary set and the
 *   legislature among those constrained by judicial veto), while the
 *   popular_constitutionalism_reading denies terminal institutional finality
 *   altogether and treats meaning as an ongoing product of contestation. This
 *   reading keeps a terminal institution, but the most accountable one. What
 *   it shares with its siblings is the referent, not the epsilon.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(basic_law_interpretive_authority__parliamentary_sovereignty_reading, 0.45).
domain_priors:suppression_score(basic_law_interpretive_authority__parliamentary_sovereignty_reading, 0.55).
domain_priors:theater_ratio(basic_law_interpretive_authority__parliamentary_sovereignty_reading, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(basic_law_interpretive_authority__parliamentary_sovereignty_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(basic_law_interpretive_authority__parliamentary_sovereignty_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(basic_law_interpretive_authority__parliamentary_sovereignty_reading, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(basic_law_interpretive_authority__parliamentary_sovereignty_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(basic_law_interpretive_authority__parliamentary_sovereignty_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(basic_law_interpretive_authority__parliamentary_sovereignty_reading, tangled_rope).
narrative_ontology:human_readable(basic_law_interpretive_authority__parliamentary_sovereignty_reading, "Legislative Finality over Constitutional Meaning (Parliamentary Sovereignty Reading)").
narrative_ontology:topic_domain(basic_law_interpretive_authority__parliamentary_sovereignty_reading, "constitutional_law/political_theory/institutional_design").

domain_priors:requires_active_enforcement(basic_law_interpretive_authority__parliamentary_sovereignty_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(basic_law_interpretive_authority__parliamentary_sovereignty_reading, '44109768-7117-4689-9cfe-6caa36878881').
narrative_ontology:cs_kernel_codification('44109768-7117-4689-9cfe-6caa36878881', formalized).
narrative_ontology:cs_authority_grounding('44109768-7117-4689-9cfe-6caa36878881', practice).
narrative_ontology:cs_interpretation_layer_present('44109768-7117-4689-9cfe-6caa36878881').
narrative_ontology:cs_reading_relation('44109768-7117-4689-9cfe-6caa36878881', basic_law_interpretive_authority__judicial_supremacy_reading, forecloses).
narrative_ontology:cs_reading_relation('44109768-7117-4689-9cfe-6caa36878881', basic_law_interpretive_authority__popular_constitutionalism_reading, influences).
narrative_ontology:cs_axiom('44109768-7117-4689-9cfe-6caa36878881', foundational, democratic_mandate_grounds_interpretive_finality).
narrative_ontology:cs_axiom_status(democratic_mandate_grounds_interpretive_finality, holdable).
narrative_ontology:cs_axiom_grounding('44109768-7117-4689-9cfe-6caa36878881', democratic_mandate_grounds_interpretive_finality, deontological).
narrative_ontology:cs_axiom('44109768-7117-4689-9cfe-6caa36878881', secondary, judicial_interpretation_remains_accountable_to_legislative_correction).
narrative_ontology:cs_axiom_status(judicial_interpretation_remains_accountable_to_legislative_correction, holdable).
narrative_ontology:cs_axiom_grounding('44109768-7117-4689-9cfe-6caa36878881', judicial_interpretation_remains_accountable_to_legislative_correction, conventional).
narrative_ontology:cs_reference_frame('44109768-7117-4689-9cfe-6caa36878881', legislative_finality_settlement).
narrative_ontology:cs_drift_state('44109768-7117-4689-9cfe-6caa36878881', contemporary_entrenched_rights_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('44109768-7117-4689-9cfe-6caa36878881', '').
narrative_ontology:cs_kernel_id(basic_law_interpretive_authority__parliamentary_sovereignty_reading, basic_law_interpretive_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(basic_law_interpretive_authority__parliamentary_sovereignty_reading, national_legislature).
narrative_ontology:constraint_beneficiary(basic_law_interpretive_authority__parliamentary_sovereignty_reading, majoritarian_electorate).
narrative_ontology:constraint_victim(basic_law_interpretive_authority__parliamentary_sovereignty_reading, rights_minorities).
narrative_ontology:constraint_victim(basic_law_interpretive_authority__parliamentary_sovereignty_reading, constitutional_courts).
narrative_ontology:constraint_vindicates(basic_law_interpretive_authority__parliamentary_sovereignty_reading, legislative_supremacy_doctrine).
narrative_ontology:constraint_vindicates(basic_law_interpretive_authority__parliamentary_sovereignty_reading, democratic_accountability_of_constitutional_meaning).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the last word on what the constitutional text means: it can restate a provision by ordinary statute, define the courts' jurisdiction, adjust the size and composition of the bench, and answer an adverse ruling with a corrected statute. Its claim to that authority is democratic mandate rather than legal expertise. It pays a reputational cost when an override looks self-serving, but it controls the agenda on which any override is debated and voted.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_authority__parliamentary_sovereignty_reading, national_legislature, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(basic_law_interpretive_authority__parliamentary_sovereignty_reading, national_legislature, beneficiary).

% Gets the final say indirectly, through the representatives it elects and removes: an unpopular ruling can be answered by electing a legislature that reverses it. It also pays, because constitutional settlements oscillate each time a new majority reverses the last one's, and it cannot leave the jurisdiction's constitutional order without leaving the country.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_authority__parliamentary_sovereignty_reading, majoritarian_electorate, beneficiary,
    organized, biographical, mobile, national).

% Win protections in court and lose them when the legislature overrides. Their only standing in the override debate is through courts whose jurisdiction can be narrowed, and their protections are the currency of majoritarian politics. Exit means leaving the jurisdiction or the political community that recognized them.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_authority__parliamentary_sovereignty_reading, rights_minorities, payer,
    powerless, generational, constrained, national).

% Interpret the basic law first and absorb the cost of legislative finality: they must decide hard constitutional questions without a stable final answer, then watch the answer reversed or their jurisdiction trimmed by the same body whose statutes they review. Their independence rests on tenure, norms, and public legitimacy rather than on control of the last word.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_authority__parliamentary_sovereignty_reading, constitutional_courts, payer,
    institutional, generational, constrained, national).

% Sit in the same chamber but do not control the override agenda. They can object, delay, and publicize, and their objections are recorded, but the final interpretive move belongs to the majority coalition, and they are rarely in the room when the terms of an override are settled.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_authority__parliamentary_sovereignty_reading, opposition_legislators, excluded,
    organized, biographical, constrained, national).

% Read the same text and the same override record from outside the seats, comparing this jurisdiction's finality arrangement with others. They neither collect the authority nor bear its costs, but they supply the comparative evidence about which reading of the kernel actually describes the working constitution.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_authority__parliamentary_sovereignty_reading, constitutional_law_scholars, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(basic_law_interpretive_authority__parliamentary_sovereignty_reading, national_legislature).
narrative_ontology:fixing_cost_class(basic_law_interpretive_authority__parliamentary_sovereignty_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles what the basic law means so that statutes, courts, and citizens can act on one authoritative reading: it supplies a single, revisable final answer instead of an open-ended contest among institutions.
% TRANSFER_FUNCTION: Moves interpretive finality from the judiciary to the elected legislature, and, whenever an override occurs, moves the practical protection of a constitutional right from the minority claimant to the discretion of the current majority coalition.
% ABSENT_VOICES: Rights minorities, unrepresented non-citizens, and future generations have no seat in the override decision; their case is heard only where courts are permitted to hear it. Opposition legislators are present but cannot reach the agenda. Scholars can speak but do not decide.
% DISAPPEARANCE_RATIONALE: If legislative finality vanished overnight, courts would become the effective last word within weeks, override statutes would become void for inconsistency, and the coalitions that use the legislature to reverse rulings would have to reorganize around amendment campaigns or judicial appointments instead.
% FOUNDING_PROBLEM: Written constitutional limits create a question no text answers by itself: which institution has the last word when a statute and the basic law conflict? The arrangement was built to keep that word with the most accountable branch while preserving courts as the reasoned first interpreter.
% FOUNDING_PROBLEM_CORROBORATION: The legislature attests that the problem remains live, citing government by unaccountable judges, and points to electoral accountability as the only legitimate answer. Constitutional courts, rights litigants, and comparative constitutional scholarship attest that the settlement problem has been substantially solved by other means and that legislative finality now mainly serves majority coalitions against minorities. Records of override episodes and of jurisdiction-stripping attempts corroborate the second account from outside the beneficiary set.
narrative_ontology:disappearance_verdict(basic_law_interpretive_authority__parliamentary_sovereignty_reading, world_rearranges).
narrative_ontology:founding_problem_status(basic_law_interpretive_authority__parliamentary_sovereignty_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(basic_law_interpretive_authority__parliamentary_sovereignty_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(basic_law_interpretive_authority__parliamentary_sovereignty_reading, 'none', 1).
narrative_ontology:epsilon_provenance(basic_law_interpretive_authority__parliamentary_sovereignty_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(basic_law_interpretive_authority__parliamentary_sovereignty_reading_tests).
:- end_tests(basic_law_interpretive_authority__parliamentary_sovereignty_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed tangled_rope and authored the metrics independently of that claim. Extractiveness 0.45: the arrangement genuinely settles meaning while shifting the cost of settlement onto those who lose overrides. Suppression 0.55 reflects the active enforcement machinery of finality -- jurisdiction limits, changes in bench composition, and corrective statutes -- none of which is self-executing. Accessibility collapse 0.45 is moderate: amendment, judicial review, and popular contestation remain live alternatives, so this is not a closed arrangement. Resistance 0.55 comes from courts and rights claimants. Theater 0.22: some deliberation around overrides is performative, but the override power is actually exercised, not merely displayed. The temporal series runs on one shared grid (0, 6, 12, 18, 24, 30) so every tracked metric has an authored value at every examined point; the drift is a gradual hardening of the override and jurisdiction-shaping toolkit rather than a step change.
 *
 * PERSPECTIVAL GAP:
 *   From the legislature's seat this is coordination: a contested text gets one revisable answer from the branch answerable to the voters. From the courts' seat the same structure is a standing threat of reversal, and from the rights-minority seat it is extraction with a hearing attached. The engine computes this divergence from the authored structural data; the claimed type does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   The legislature is the structural beneficiary of the finality it administers, and the majoritarian electorate benefits indirectly because its preferences can be enacted against a ruling. Rights minorities are the clearest targets: they bear the cost whenever an override reverses a protection and have no direct standing in the decision. Constitutional courts are targets in a different register -- they hold institutional power but lose finality, and the gridlock cost of unresolved questions lands on their dockets. Opposition legislators are excluded rather than coordinated; scholars are analytical observers with no stake in either direction.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem -- who settles a conflict between statute and basic law -- is not dead, but its solution may have migrated: in many jurisdictions the legislature's finality survives mainly because courts decline to press their claims and because the override is rarely used, not because the settlement question is genuinely answered by the legislature each time. Declaring the status contested rather than dead keeps that possibility open without asserting it; the mismatch consumer reads it against the world_rearranges verdict, which is not a zombie signal because the arrangement is still actively used and defended.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_locus_of_finality,
    'Is the locus of final interpretive authority the elected legislature (as this reading holds), the courts (judicial_supremacy_reading), or ongoing popular contestation (popular_constitutionalism_reading)?',
    'Comparative institutional records: how often overrides actually reverse rulings, whether jurisdiction-stripping succeeds, and whether courts'' interpretations survive legislative turnover.',
    'If the working constitution is judicial finality with occasional legislative correction, this reading''s beneficiary and victim sets invert: the courts hold effective authority and the legislature ratifies. If popular contestation drives both, neither institutional reading is the terminal description.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_locus_of_finality, conceptual, 'Committer structure: one reading of the basic_law_interpretive_authority kernel; siblings locate finality differently.').

omega_variable(
    override_frequency_and_target,
    'Does legislative finality actually extract from rights minorities, or is override rare and mostly rights-protective?',
    'Coding every override or jurisdiction-stripping episode by the right affected and the direction of the change.',
    'Frequent extractive overrides support the authored victim set and raise epsilon; rare, protective overrides would lower epsilon and move the constraint toward rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(override_frequency_and_target, empirical, 'Whether the authored extraction is observed in override practice or inferred from structural possibility.').

omega_variable(
    gridlock_cost_bearer,
    'When legislative finality leaves a constitutional question unresolved, who bears the cost of the delay?',
    'Track unresolved constitutional questions over time: which litigants remain in limbo, which courts must decide without guidance, and whether the legislature eventually acts.',
    'If the cost falls mainly on the judicial process and on litigants awaiting resolution, the court seat''s effective extraction is higher than the scalar suggests and the minority seat''s lower.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(gridlock_cost_bearer, empirical, 'Allocation of the gridlock cost that the expected structural delta attributes to the judicial process.').

omega_variable(
    kernel_referent_text_or_legitimacy_claim,
    'Is the kernel the constitutional text itself, or the legitimacy claim that the institution wielding it speaks for the people?',
    'Test which framing explains observed behavior in override episodes: does the legislature justify overrides by textual interpretation or by democratic mandate?',
    'On the text framing, authority_grounding would be lineage (continuity with the founding document); on the mandate framing it is practice. The framing changes the commitment-system pattern classification.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_referent_text_or_legitimacy_claim, conceptual, 'Under-determination between the textual and legitimacy framings of the kernel.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(basic_law_interpretive_authority__parliamentary_sovereignty_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(basi_tr_t0, basic_law_interpretive_authority__parliamentary_sovereignty_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(basi_tr_t6, basic_law_interpretive_authority__parliamentary_sovereignty_reading, theater_ratio, 6, 0.14).
narrative_ontology:measurement(basi_tr_t12, basic_law_interpretive_authority__parliamentary_sovereignty_reading, theater_ratio, 12, 0.17).
narrative_ontology:measurement(basi_tr_t18, basic_law_interpretive_authority__parliamentary_sovereignty_reading, theater_ratio, 18, 0.19).
narrative_ontology:measurement(basi_tr_t24, basic_law_interpretive_authority__parliamentary_sovereignty_reading, theater_ratio, 24, 0.21).
narrative_ontology:measurement(basi_tr_t30, basic_law_interpretive_authority__parliamentary_sovereignty_reading, theater_ratio, 30, 0.22).

% Extraction over time
narrative_ontology:measurement(basi_be_t0, basic_law_interpretive_authority__parliamentary_sovereignty_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(basi_be_t6, basic_law_interpretive_authority__parliamentary_sovereignty_reading, base_extractiveness, 6, 0.34).
narrative_ontology:measurement(basi_be_t12, basic_law_interpretive_authority__parliamentary_sovereignty_reading, base_extractiveness, 12, 0.38).
narrative_ontology:measurement(basi_be_t18, basic_law_interpretive_authority__parliamentary_sovereignty_reading, base_extractiveness, 18, 0.41).
narrative_ontology:measurement(basi_be_t24, basic_law_interpretive_authority__parliamentary_sovereignty_reading, base_extractiveness, 24, 0.43).
narrative_ontology:measurement(basi_be_t30, basic_law_interpretive_authority__parliamentary_sovereignty_reading, base_extractiveness, 30, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(basi_su_t0, basic_law_interpretive_authority__parliamentary_sovereignty_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(basi_su_t6, basic_law_interpretive_authority__parliamentary_sovereignty_reading, suppression_requirement, 6, 0.4).
narrative_ontology:measurement(basi_su_t12, basic_law_interpretive_authority__parliamentary_sovereignty_reading, suppression_requirement, 12, 0.45).
narrative_ontology:measurement(basi_su_t18, basic_law_interpretive_authority__parliamentary_sovereignty_reading, suppression_requirement, 18, 0.49).
narrative_ontology:measurement(basi_su_t24, basic_law_interpretive_authority__parliamentary_sovereignty_reading, suppression_requirement, 24, 0.52).
narrative_ontology:measurement(basi_su_t30, basic_law_interpretive_authority__parliamentary_sovereignty_reading, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(basic_law_interpretive_authority__parliamentary_sovereignty_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(basic_law_interpretive_authority__parliamentary_sovereignty_reading, basic_law_interpretive_authority__judicial_supremacy_reading).
narrative_ontology:affects_constraint(basic_law_interpretive_authority__parliamentary_sovereignty_reading, basic_law_interpretive_authority__popular_constitutionalism_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the basic_law_interpretive_authority kernel. The three readings share a referent (who settles constitutional meaning) but differ in epsilon, beneficiary structure, and institutional seat: parliamentary sovereignty puts the legislature in the beneficiary set and courts plus rights minorities in the victim set; judicial supremacy would invert that; popular constitutionalism disperses it. They are linked here rather than merged because epsilon changes with the reading, not with the observable.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
