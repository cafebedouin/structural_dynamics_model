% ============================================================================
% CONSTRAINT STORY: magna_carta_constraint_authority__living_constitutionalism_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_magna_carta_constraint_authority__living_constitutionalism_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: magna_carta_constraint_authority__living_constitutionalism_reading
 *   human_readable: Magna Carta as Inherited Due-Process Restraint (Living Constitutionalism Reading)
 *   domain: constitutional_history/legal_philosophy/political_theory
 *
 * SUMMARY:
 *   Magna Carta is treated here as a living inheritance: the 1215 settlement
 *   is read not as a feudal bargain frozen in its original clauses but as the
 *   origin of a continuous commitment to due process and lawful restraint,
 *   carried forward by juridical precedent and evolutionary interpretation.
 *   Under this reading the charter binds all subsequent rulers, including the
 *   Crown and, in its strong form, Parliament, while the common-law courts
 *   are its custodians. Extraction is low-to-moderate: the arrangement is
 *   largely coordinated restraint, but its protections were class-bound at
 *   origin and its interpretive authority concentrates in an unelected
 *   judiciary. The reading is one of three declared readings of the kernel
 *   magna_carta_constraint_authority; the siblings treat the charter as
 *   feudal obsolescence and as absorbed into parliamentary sovereignty.
 *
 * KEY AGENTS:
 *   - common_law_judiciary: agenda setter (institutional/constrained) â custodian and interpreter of the inherited text
 *   - subjects_under_law: beneficiary (powerless/constrained) â receive the due-process shield
 *   - royal_prerogative_holders: payer (institutional/constrained) â executive discretion is bound by review
 *   - parliament_legislators: agenda setter with secondary payer role (institutional/constrained) â rival custodian and bound legislator
 *   - human_rights_petitioners: beneficiary (powerless/constrained) â invoke the inheritance globally
 *   - unfree_commoners_1215: excluded (powerless/trapped) â outside the charter's written protections
 *   - legal_historians: observer (analytical/analytical) â assess continuity versus invented tradition
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(magna_carta_constraint_authority__living_constitutionalism_reading, 0.25).
domain_priors:suppression_score(magna_carta_constraint_authority__living_constitutionalism_reading, 0.3).
domain_priors:theater_ratio(magna_carta_constraint_authority__living_constitutionalism_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(magna_carta_constraint_authority__living_constitutionalism_reading, extractiveness, 0.25).
narrative_ontology:constraint_metric(magna_carta_constraint_authority__living_constitutionalism_reading, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(magna_carta_constraint_authority__living_constitutionalism_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(magna_carta_constraint_authority__living_constitutionalism_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(magna_carta_constraint_authority__living_constitutionalism_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(magna_carta_constraint_authority__living_constitutionalism_reading, rope).
narrative_ontology:human_readable(magna_carta_constraint_authority__living_constitutionalism_reading, "Magna Carta as Inherited Due-Process Restraint (Living Constitutionalism Reading)").
narrative_ontology:topic_domain(magna_carta_constraint_authority__living_constitutionalism_reading, "constitutional_history/legal_philosophy/political_theory").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(magna_carta_constraint_authority__living_constitutionalism_reading, '681fad94-f419-47d6-9a93-e23b81168c8b').
narrative_ontology:cs_kernel_codification('681fad94-f419-47d6-9a93-e23b81168c8b', fixed_text).
narrative_ontology:cs_authority_grounding('681fad94-f419-47d6-9a93-e23b81168c8b', lineage).
narrative_ontology:cs_interpretation_layer_present('681fad94-f419-47d6-9a93-e23b81168c8b').
narrative_ontology:cs_reading_relation('681fad94-f419-47d6-9a93-e23b81168c8b', magna_carta_constraint_authority__feudal_obsolescence_reading, coexists_with).
narrative_ontology:cs_reading_relation('681fad94-f419-47d6-9a93-e23b81168c8b', magna_carta_constraint_authority__parliamentary_sovereignty_reading, influences).
narrative_ontology:cs_axiom('681fad94-f419-47d6-9a93-e23b81168c8b', foundational, due_process_restraint_binds_all_rulers).
narrative_ontology:cs_axiom_status(due_process_restraint_binds_all_rulers, holdable).
narrative_ontology:cs_axiom_grounding('681fad94-f419-47d6-9a93-e23b81168c8b', due_process_restraint_binds_all_rulers, deontological).
narrative_ontology:cs_axiom('681fad94-f419-47d6-9a93-e23b81168c8b', foundational, evolutionary_interpretation_carries_inherited_authority).
narrative_ontology:cs_axiom_status(evolutionary_interpretation_carries_inherited_authority, holdable).
narrative_ontology:cs_axiom_grounding('681fad94-f419-47d6-9a93-e23b81168c8b', evolutionary_interpretation_carries_inherited_authority, conventional).
narrative_ontology:cs_reference_frame('681fad94-f419-47d6-9a93-e23b81168c8b', continuous_inherited_due_process).
narrative_ontology:cs_drift_state('681fad94-f419-47d6-9a93-e23b81168c8b', contemporary_statutory_rights_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('681fad94-f419-47d6-9a93-e23b81168c8b', '').
narrative_ontology:cs_kernel_id(magna_carta_constraint_authority__living_constitutionalism_reading, magna_carta_constraint_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(magna_carta_constraint_authority__living_constitutionalism_reading, subjects_under_law).
narrative_ontology:constraint_beneficiary(magna_carta_constraint_authority__living_constitutionalism_reading, human_rights_petitioners).
narrative_ontology:constraint_victim(magna_carta_constraint_authority__living_constitutionalism_reading, royal_prerogative_holders).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(magna_carta_constraint_authority__living_constitutionalism_reading, parliament_legislators).
narrative_ontology:constraint_vindicates(magna_carta_constraint_authority__living_constitutionalism_reading, due_process_of_law_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Custodian of the inherited text: interprets the charter's clauses as living principles, applies them as due-process limits on executive action, and derives its authority from a continuous line of precedent rather than from any current political majority. It can expand or narrow the restraint by interpretation, but it cannot escape the charter's authority while claiming to apply it.
narrative_ontology:constraint_stakeholder(magna_carta_constraint_authority__living_constitutionalism_reading, common_law_judiciary, agenda_setter,
    institutional, generational, constrained, national).

% Receive the due-process shield: they can invoke lawful restraint when detained or deprived of property, and they bear the costs of litigating it. Exit from the jurisdiction is possible in principle but not a realistic remedy, so they depend on courts and on an inherited text they cannot themselves interpret.
narrative_ontology:constraint_stakeholder(magna_carta_constraint_authority__living_constitutionalism_reading, subjects_under_law, beneficiary,
    powerless, biographical, constrained, national).

% Bear the restraint: executive discretion is subject to judicial review grounded in the charter's inheritance, and prerogative acts must be justified in court. They can shift discretion into statute, delegated authority, or ouster clauses, but they cannot openly repudiate the due-process principle without legitimacy costs.
narrative_ontology:constraint_stakeholder(magna_carta_constraint_authority__living_constitutionalism_reading, royal_prerogative_holders, payer,
    institutional, generational, constrained, national).

% Legislate within the inherited framework and compete with the courts for custody of its meaning. They can revise or repeal charter provisions, but doing so invites the charge that they are repudiating the constitutional inheritance; their enactments are read against the charter's principles.
narrative_ontology:constraint_stakeholder(magna_carta_constraint_authority__living_constitutionalism_reading, parliament_legislators, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(magna_carta_constraint_authority__living_constitutionalism_reading, parliament_legislators, payer).

% Invoke the due-process inheritance beyond England: the charter's principles are cited in colonial charters, bills of rights, and international instruments. They receive the symbolic and legal benefit of the inheritance but have no seat in the interpretive community that controls its meaning.
narrative_ontology:constraint_stakeholder(magna_carta_constraint_authority__living_constitutionalism_reading, human_rights_petitioners, beneficiary,
    powerless, biographical, constrained, global).

% Were outside the charter's written protections: the 1215 settlement addressed free men and baronial grievances, while villeins and the unfree remained subject to seigneurial jurisdiction. Their absence marks the class-bound origin that the living reading must interpret past.
narrative_ontology:constraint_stakeholder(magna_carta_constraint_authority__living_constitutionalism_reading, unfree_commoners_1215, excluded,
    powerless, biographical, trapped, local).

% Examine whether the living reading is continuous with the charter's own history or an invented tradition. They have no material stake in the constraint's operation, but their findings shift its legitimacy by distinguishing 1215 meaning from later accretion.
narrative_ontology:constraint_stakeholder(magna_carta_constraint_authority__living_constitutionalism_reading, legal_historians, observer,
    analytical, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates a credible self-restraint equilibrium among rulers, courts, and subjects: the executive accepts judicial limits on its discretion, courts accept the inherited text as the basis of their authority, and subjects accept adjudication instead of resistance. It addresses the problem of binding a sovereign when no external enforcer exists.
% TRANSFER_FUNCTION: Moves discretionary authority from the Crown to the common-law courts, and moves the benefit of lawful process to subjects who invoke it. Symbolic authority is also transferred from the 1215 text to the interpretive tradition that cites it.
% ABSENT_VOICES: The unfree commoners of 1215, women, and the propertyless were outside the charter's written protections and would contest the reading's claim to have inherited a universal due-process shield. Parliament is present but dissents from judicial custody of the inheritance; the excluded seats are represented here by unfree_commoners_1215.
% DISAPPEARANCE_RATIONALE: The substantive due-process protections would largely survive in statute, common law, and international instruments, but the authority structure would reorganize: courts would lose the charter as a legitimacy anchor, the executive would gain discretion, and the interpretive tradition would need a new founding text. The reading's own claim is that the charter is load-bearing, not decorative.
% FOUNDING_PROBLEM: Baronial grievances against arbitrary royal taxation, imprisonment, disseisin, and the sale of justice in 1215: how to bind a sovereign who controlled courts, force, and revenue.
% FOUNDING_PROBLEM_CORROBORATION: Legal historians attest the 1215 grievances from records outside the baronial beneficiaries; contemporary corroboration comes from judicial review case law and from executive-initiated reforms of review, which show the executive still contesting the restraint. The charter's own beneficiaries do not corroborate it alone.
narrative_ontology:disappearance_verdict(magna_carta_constraint_authority__living_constitutionalism_reading, world_rearranges).
narrative_ontology:founding_problem_status(magna_carta_constraint_authority__living_constitutionalism_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(magna_carta_constraint_authority__living_constitutionalism_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(magna_carta_constraint_authority__living_constitutionalism_reading, 'none', 1).
narrative_ontology:epsilon_provenance(magna_carta_constraint_authority__living_constitutionalism_reading, 0.25, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(magna_carta_constraint_authority__living_constitutionalism_reading_tests).
:- end_tests(magna_carta_constraint_authority__living_constitutionalism_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is rope because the constraint solves a genuine self-restraint coordination problem with light coercive overhead: the Crown accepts review, courts accept the inherited text, and subjects accept adjudication. The metrics are authored independently of that claim. Extractiveness is 0.25: the arrangement mostly subsidizes liberty claims, with residual extraction from class-bound origins and interpretive concentration. Suppression is 0.3: judicial review binds the executive, but the norm is largely internalized and no mass coercion is required. Theater is 0.38: the original clauses are increasingly obsolete while citation remains ceremonial. Accessibility collapse is 0.5 and resistance 0.4: statutory rights, parliamentary sovereignty, and international law remain live alternatives, and the executive and rival interpreters push back. The measurement series share one time grid (1215, 1341, 1608, 1688, 1791, 1948, 2025) so no metric is silently substituted at a point where it was not authored. Base extractiveness falls as protections broaden beyond the baronial class and ticks up in the contemporary era as judicial review is contested; theater rises as the clauses lose operative force while citation grows more symbolic.
 *
 * PERSPECTIVAL GAP:
 *   The same structure looks different from each seat. Courts experience it as custodial duty and inherited authority; the Crown experiences it as restraint and legitimacy cost; subjects experience it as a shield they cannot themselves interpret; Parliament experiences it as a competing claim on the inheritance; human-rights petitioners experience it as a symbolic resource without a seat at the interpretive table; the excluded commoners of 1215 experience it as an absence. The engine computes these seats from power, exit options, and role rather than from the reading's self-description.
 *
 * DIRECTIONALITY LOGIC:
 *   Subjects and human-rights petitioners are declared beneficiaries: the constraint subsidizes their liberty claims, so their directionality sits toward the beneficiary end, though constrained exit keeps them from the extreme. Royal prerogative holders are declared victims: the restraint targets their discretion, so their directionality sits toward the target end, modulated by their ability to shift discretion elsewhere. The Crown's position is not the same as asymmetric extraction, because it accepts restraint in exchange for legitimacy, which is why the reading claims rope rather than snare. The judiciary is an agenda setter, neither declared beneficiary nor victim; its position follows from institutional power and constrained exit. Parliament is dual: it administers the inheritance and is bound by it. No overrides are authored because the beneficiary and victim declarations already carry the structural asymmetry.
 *
 * MANDATROPHY ANALYSIS:
 *   The live question is whether the charter's authority has atrophied into ceremony while the real protections migrated to statute and convention. The reading resists that verdict: the principles operate through interpretation even when the clauses are obsolete. But theater_ratio 0.38 and the practice-drift declaration record the honest tension. If the arrangement is atrophied, the correct classification is piton, performance maintained by inertia; if it is genuine coordination, rope. The reading's own claim is rope, and the metrics are not tuned to force that outcome.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_axis,
    'What structural changes if the kernel magna_carta_constraint_authority is read through a sibling reading rather than living constitutionalism?',
    'Compare this constraint with magna_carta_constraint_authority__feudal_obsolescence_reading and magna_carta_constraint_authority__parliamentary_sovereignty_reading: the readings differ on the authoritative interpreter (common-law courts, Parliament, or none) and on whether the charter''s restraint is inherited at all.',
    'The feudal reading would empty the due-process beneficiary set and raise theater; the parliamentary reading would relocate the agenda-setter seat from the judiciary to Parliament and could lower suppression while raising extractiveness. This reading''s rope claim depends on the inheritance being real.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_committer_axis, conceptual, 'Committer-axis: this constraint is the living_constitutionalism_reading of kernel magna_carta_constraint_authority.').

omega_variable(
    living_interpretation_historical_fidelity,
    'Is evolutionary interpretation of a 1215 text a legitimate inheritance of its meaning or an anachronistic projection?',
    'Historical scholarship on charter interpretation from Coke through Holt, plus the record of judicial citations: distinguish meaning at origin from meaning accreted by precedent.',
    'If anachronistic, the living reading''s authority rests on invented tradition and extractiveness rises toward the interpretive class; if legitimate, the rope characterization strengthens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(living_interpretation_historical_fidelity, empirical, 'Whether living interpretation preserves or invents the charter''s authority.').

omega_variable(
    interpretive_custody_incidence,
    'Does interpretive authority accrue disproportionately to the unelected judiciary and the legal profession rather than to the subjects the reading names as beneficiaries?',
    'Track who invokes the charter in litigation, who has counsel and standing, and who succeeds; compare the distribution of benefits with the distribution of access.',
    'If capture is shown, the beneficiary set is overstated and the constraint should move toward tangled_rope with the legal class as a beneficiary.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(interpretive_custody_incidence, empirical, 'Whether the due-process shield is captured by the interpretive class.').

omega_variable(
    royal_prerogative_cost_measure,
    'Does the executive actually bear the restraint, or does it adapt by shifting discretion into statute, prerogative instruments, and delegated authority?',
    'Measure outcomes of judicial review claims against the executive and track statutory delegation, ouster clauses, and the use of prerogative powers.',
    'If the Crown adapts rather than pays, the victim set is nominal and extractiveness drops further toward pure rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(royal_prerogative_cost_measure, empirical, 'Whether the constrained executive actually bears the constraint''s cost.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(magna_carta_constraint_authority__living_constitutionalism_reading, 1215, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(magn_tr_t1215, magna_carta_constraint_authority__living_constitutionalism_reading, theater_ratio, 1215, 0.1).
narrative_ontology:measurement(magn_tr_t1341, magna_carta_constraint_authority__living_constitutionalism_reading, theater_ratio, 1341, 0.15).
narrative_ontology:measurement(magn_tr_t1608, magna_carta_constraint_authority__living_constitutionalism_reading, theater_ratio, 1608, 0.22).
narrative_ontology:measurement(magn_tr_t1688, magna_carta_constraint_authority__living_constitutionalism_reading, theater_ratio, 1688, 0.27).
narrative_ontology:measurement(magn_tr_t1791, magna_carta_constraint_authority__living_constitutionalism_reading, theater_ratio, 1791, 0.3).
narrative_ontology:measurement(magn_tr_t1948, magna_carta_constraint_authority__living_constitutionalism_reading, theater_ratio, 1948, 0.34).
narrative_ontology:measurement(magn_tr_t2025, magna_carta_constraint_authority__living_constitutionalism_reading, theater_ratio, 2025, 0.38).

% Extraction over time
narrative_ontology:measurement(magn_be_t1215, magna_carta_constraint_authority__living_constitutionalism_reading, base_extractiveness, 1215, 0.48).
narrative_ontology:measurement(magn_be_t1341, magna_carta_constraint_authority__living_constitutionalism_reading, base_extractiveness, 1341, 0.44).
narrative_ontology:measurement(magn_be_t1608, magna_carta_constraint_authority__living_constitutionalism_reading, base_extractiveness, 1608, 0.36).
narrative_ontology:measurement(magn_be_t1688, magna_carta_constraint_authority__living_constitutionalism_reading, base_extractiveness, 1688, 0.3).
narrative_ontology:measurement(magn_be_t1791, magna_carta_constraint_authority__living_constitutionalism_reading, base_extractiveness, 1791, 0.26).
narrative_ontology:measurement(magn_be_t1948, magna_carta_constraint_authority__living_constitutionalism_reading, base_extractiveness, 1948, 0.22).
narrative_ontology:measurement(magn_be_t2025, magna_carta_constraint_authority__living_constitutionalism_reading, base_extractiveness, 2025, 0.25).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(magna_carta_constraint_authority__living_constitutionalism_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(magna_carta_constraint_authority__living_constitutionalism_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(magna_carta_constraint_authority__living_constitutionalism_reading, magna_carta_constraint_authority__feudal_obsolescence_reading).
narrative_ontology:affects_constraint(magna_carta_constraint_authority__living_constitutionalism_reading, magna_carta_constraint_authority__parliamentary_sovereignty_reading).

% DUAL FORMULATION NOTE:
% Three readings of one kernel, each a separate constraint with its own Îµ. Feudal obsolescence reads the arrangement as a dead feudal compact with high ceremony; parliamentary sovereignty reads it as absorbed into statute with Parliament as agenda setter; living constitutionalism reads it as inherited due-process restraint under judicial custody with low-to-moderate extraction. The family is linked so contamination analysis can propagate across the readings.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
