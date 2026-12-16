% ============================================================================
% CONSTRAINT STORY: sacrifice_obligation_kernel__messianic_suspension_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_sacrifice_obligation_kernel__messianic_suspension_reading, []).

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
 *   constraint_id: sacrifice_obligation_kernel__messianic_suspension_reading
 *   human_readable: Divinely Suspended Sacrificial Obligation with Readiness Study
 *   domain: religious/halakhic/commitment-system
 *
 * SUMMARY:
 *   This reading holds that the sacrificial obligation was neither annulled
 *   nor transformed when the Temple was destroyed: it is divinely suspended
 *   until messianic restoration, and the community's study of the sacrificial
 *   order is instrumental readiness rather than substitute performance. The
 *   constraint coordinates a transmissible account of the cult's procedure,
 *   personnel and purity requirements so that a functioning order remains
 *   reconstructible, and it orients a community's identity across generations
 *   of non-performance. No party is wronged during the suspension: the
 *   obligation is in abeyance, not violated. The beneficiaries are future
 *   generations, who inherit the preserved operational knowledge, and the
 *   practitioners who acquire mastery and communal capital through the study.
 *   The arrangement is explicitly transitional - its declared terminus is
 *   restoration - which is why it is claimed as a scaffold rather than a
 *   steady-state coordination; whether the transition justifies millennia of
 *   maintenance or has become an end in itself is left open in the omega set
 *   rather than settled here.
 *
 * KEY AGENTS:
 *   - rabbinic_authorities: agenda setter (institutional/constrained) - rule the obligation suspended rather than annulled and define what readiness requires
 *   - study_practitioners: beneficiary and bearer of study labor (moderate/constrained) - master and transmit the sacrificial order
 *   - future_generations: beneficiary (powerless/constrained) - inherit the operational knowledge preserved for restoration
 *   - kohanic_lineages: excluded seat (moderate/identity_locked) - carry priestly status and its restrictions without the function, and do not set readiness criteria
 *   - comparative_religion_scholars: analytical observer (analytical/analytical) - document continuity and shifts of the readiness apparatus from outside
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(sacrifice_obligation_kernel__messianic_suspension_reading, 0.24).
domain_priors:suppression_score(sacrifice_obligation_kernel__messianic_suspension_reading, 0.12).
domain_priors:theater_ratio(sacrifice_obligation_kernel__messianic_suspension_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(sacrifice_obligation_kernel__messianic_suspension_reading, extractiveness, 0.24).
narrative_ontology:constraint_metric(sacrifice_obligation_kernel__messianic_suspension_reading, suppression_requirement, 0.12).
narrative_ontology:constraint_metric(sacrifice_obligation_kernel__messianic_suspension_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(sacrifice_obligation_kernel__messianic_suspension_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(sacrifice_obligation_kernel__messianic_suspension_reading, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(sacrifice_obligation_kernel__messianic_suspension_reading, scaffold).
narrative_ontology:human_readable(sacrifice_obligation_kernel__messianic_suspension_reading, "Divinely Suspended Sacrificial Obligation with Readiness Study").
narrative_ontology:topic_domain(sacrifice_obligation_kernel__messianic_suspension_reading, "religious/halakhic/commitment-system").

narrative_ontology:has_sunset_clause(sacrifice_obligation_kernel__messianic_suspension_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(sacrifice_obligation_kernel__messianic_suspension_reading, '5a120a40-73c6-410e-82f6-1d4a858214d1').
narrative_ontology:cs_kernel_codification('5a120a40-73c6-410e-82f6-1d4a858214d1', fixed_text).
narrative_ontology:cs_authority_grounding('5a120a40-73c6-410e-82f6-1d4a858214d1', lineage).
narrative_ontology:cs_interpretation_layer_present('5a120a40-73c6-410e-82f6-1d4a858214d1').
narrative_ontology:cs_reading_relation('5a120a40-73c6-410e-82f6-1d4a858214d1', sacrifice_obligation_kernel__performance_only_reading, coexists_with).
narrative_ontology:cs_reading_relation('5a120a40-73c6-410e-82f6-1d4a858214d1', sacrifice_obligation_kernel__study_as_exercise_reading, coexists_with).
narrative_ontology:cs_reading_relation('5a120a40-73c6-410e-82f6-1d4a858214d1', sacrifice_obligation_kernel__symbolic_archive_reading, forecloses).
narrative_ontology:cs_axiom('5a120a40-73c6-410e-82f6-1d4a858214d1', foundational, obligation_abeyance_is_divine_decree_not_human_abrogation).
narrative_ontology:cs_axiom_status(obligation_abeyance_is_divine_decree_not_human_abrogation, holdable).
narrative_ontology:cs_axiom_grounding('5a120a40-73c6-410e-82f6-1d4a858214d1', obligation_abeyance_is_divine_decree_not_human_abrogation, theological).
narrative_ontology:cs_axiom('5a120a40-73c6-410e-82f6-1d4a858214d1', foundational, readiness_study_preserves_capacity_without_occupying_obligation).
narrative_ontology:cs_axiom_status(readiness_study_preserves_capacity_without_occupying_obligation, holdable).
narrative_ontology:cs_axiom_grounding('5a120a40-73c6-410e-82f6-1d4a858214d1', readiness_study_preserves_capacity_without_occupying_obligation, instrumental).
narrative_ontology:cs_reference_frame('5a120a40-73c6-410e-82f6-1d4a858214d1', obligation_in_divine_abeyance_with_instrumental_readiness).
narrative_ontology:cs_drift_state('5a120a40-73c6-410e-82f6-1d4a858214d1', contemporary_post_emancipation_secular_state, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('5a120a40-73c6-410e-82f6-1d4a858214d1', '').
narrative_ontology:cs_kernel_id(sacrifice_obligation_kernel__messianic_suspension_reading, sacrifice_obligation_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(sacrifice_obligation_kernel__messianic_suspension_reading, future_generations).
narrative_ontology:constraint_beneficiary(sacrifice_obligation_kernel__messianic_suspension_reading, study_practitioners).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(sacrifice_obligation_kernel__messianic_suspension_reading, study_practitioners).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Rule that the sacrificial obligation is suspended by divine decree rather than annulled, and administer the consequences: they define what may not be done (no offering outside the Temple, restricted ascent in impurity), shape the curriculum that preserves the order, and certify who and what would be fit if restoration came. Their authority depends on the suspension holding as a live obligation, so they carry the interpretive burden of distinguishing abeyance from abrogation.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_kernel__messianic_suspension_reading, rabbinic_authorities, agenda_setter,
    institutional, generational, constrained, global).

% Spend years mastering the sacrificial order, its procedures, disqualifications and purity rules, and transmit them to the next cohort. They give labor and time to the readiness apparatus and receive mastery, communal standing, and a social world that sustains them. They could leave the curriculum or the community, but the investment is not portable to another framework, which keeps them in place more than any formal barrier.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_kernel__messianic_suspension_reading, study_practitioners, beneficiary,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(sacrifice_obligation_kernel__messianic_suspension_reading, study_practitioners, payer).

% Are the eventual recipients of the preserved operational knowledge: a reconstructible account of the cult's procedure, personnel and purity requirements. They cannot speak in the current arrangement and cannot consent to it; when they arrive they may accept, reinterpret or abandon the inheritance. Nothing is taken from them now, and the arrangement exists on their behalf as much as on the current community's.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_kernel__messianic_suspension_reading, future_generations, beneficiary,
    powerless, generational, constrained, global).

% Carry an inherited priestly status and its restrictions (impurity prohibitions, disqualifying conditions, marriage rules) while the service that would give the status its function is suspended. They would perform the cult at restoration and would have something to say about what readiness requires, but the criteria are set by the interpretive authorities. The status cannot be renounced, so the costs and the genealogical uncertainty persist regardless of what any individual kohen chooses.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_kernel__messianic_suspension_reading, kohanic_lineages, excluded,
    moderate, generational, identity_locked, global).

% Study the arrangement from outside the halakhic framework: they document how the study apparatus was reorganized after the destruction, how readiness practices shifted (model building, heifer preparation, court revival attempts), and how the suspension ruling compares with other traditions' responses to cult loss. They can describe and compare but cannot adjudicate the divine-suspension claim, which is only evaluable from within the tradition's premises.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_kernel__messianic_suspension_reading, comparative_religion_scholars, observer,
    analytical, civilizational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a transmissible, community-wide account of the sacrificial order, its personnel and its purity requirements, so that a functioning cult remains reconstructible rather than being lost, and coordinates a community's identity, calendar and practice across generations that cannot perform it.
% TRANSFER_FUNCTION: Moves study labor, communal resources and interpretive authority across generations: practitioners invest time and money in mastering and teaching the order, and the resulting competence, legitimacy and standing accrue to the transmitting institutions and eventually to future generations who inherit them. Nothing is transferred from a victim, because no one is being denied a performance during the suspension.
% ABSENT_VOICES: Priestly lineages would perform the service at restoration but do not set the readiness criteria; the animals the restored cult would consume have no voice at all; and those who hold that a suspended obligation cannot be occupied by study are outside the deciding circle. The settlement is therefore attested mainly by the parties who administer and benefit from the study apparatus.
% DISAPPEARANCE_RATIONALE: If the suspension-and-readiness arrangement vanished overnight, the sacrificial-order curriculum, the authority that certifies fitness and purity, the disciplines of priestly status, and the community's orientation toward restoration would all have to be reconstituted or replaced. Arrangements would reorganize around actual performance, around a declared abrogation, or around a purely archival account of the law.
% FOUNDING_PROBLEM: The sacrificial cult ceased with the Temple's destruction, leaving a standing obligation with no performable object: the community needed an account of what the obligation then required and a way to keep the order reconstructible for restoration rather than losing it.
% FOUNDING_PROBLEM_CORROBORATION: The condition that produced the problem (no Temple, no functioning cult) is attested outside the administering circle by historians of Judaism documenting the post-70 CE reorganization around study, by priestly lineages who bear the status without the function, and by other traditions that dispute the account of what replaced the cult. The divine-suspension claim itself is corroborated by no source outside the tradition's own premises; only the problem and the community's response to it are externally attested.
narrative_ontology:disappearance_verdict(sacrifice_obligation_kernel__messianic_suspension_reading, world_rearranges).
narrative_ontology:founding_problem_status(sacrifice_obligation_kernel__messianic_suspension_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(sacrifice_obligation_kernel__messianic_suspension_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(sacrifice_obligation_kernel__messianic_suspension_reading, 'none', 1).
narrative_ontology:epsilon_provenance(sacrifice_obligation_kernel__messianic_suspension_reading, 0.24, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(sacrifice_obligation_kernel__messianic_suspension_reading_tests).
:- end_tests(sacrifice_obligation_kernel__messianic_suspension_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.24 at the end of the interval): during the suspension nobody is deprived of a performance that could have been theirs, and what the arrangement takes (study hours, communal funds) is recouped by practitioners as mastery, standing and community. Suppression is lower still (0.12): the suspension needs little coercive force because the alternative, performance, is unavailable for reasons independent of the arrangement. Theater rises from 0.12 to 0.30 on the shared six-point grid because preparation activity expands while the decisive prerequisites (site, purity, genealogy, authorization) remain unresolved, so a growing share of the activity expresses readiness rather than operating it. Accessibility collapse (0.45) is moderate: alternatives remain workable, including secular exit and other accounts of the law. Resistance (0.30) is moderate: parties dispute both the status of study and the criteria of readiness. The claimed type is scaffold because the arrangement's own justification is the transition to restoration rather than a steady-state service; the metrics are authored independently of that claim, not tuned to it.
 *
 * PERSPECTIVAL GAP:
 *   From the administering seat the arrangement looks like continuity maintenance with negligible extraction; from the practitioners' seat it is a demanding curriculum whose returns are communal and deferred; from the priestly seat it is a status burden with no function; from the future-generations seat, which cannot speak, it is an unrequested inheritance. The widest gap is between the administering seat and the excluded priestly seat: both sit inside the tradition's institutional structure, but their exit options differ sharply (constrained versus identity_locked), so the same arrangement reads as stewardship from one seat and as an unescapable burden from the other.
 *
 * DIRECTIONALITY LOGIC:
 *   The reading declares beneficiaries (future_generations, study_practitioners) and no victims, because during the suspension no one is denied a performance. Beneficiaries sit toward the low-d end. Kohanic lineages bear real costs - restrictions without function - but are not declared victims: the cost follows from inherited status rather than from extraction by the arrangement, and their identity-locked exit is what makes the seat salient; it is recorded as excluded rather than payer. The administering authorities are agenda setters rather than beneficiaries: they gain authority, but nothing material flows to them, which is why they are not listed among beneficiaries.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the readiness function has outlived its mandate: if restoration were not a live prospect, the study apparatus would persist by inertia and the constraint would compute closer to a piton. The reading resists that verdict - the founding problem (no performable object) is still live - but a scaffold is precisely the type whose justification is the transition, so its health depends on the transition remaining credible, and the readiness-sufficiency omega records where that credibility is thinnest. Claiming scaffold rather than rope prevents two mislabels: rope would treat the arrangement as a steady-state coordination and hide its transition-dependence, while snare would treat it as extraction even though no party profits at another's expense.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among readings of the sacrifice_obligation_kernel located, and what would a sibling reading change structurally?',
    'Compare this reading (messianic suspension) with its siblings (study as exercise, performance only, symbolic archive) on the shared kernel: each assigns a different status to the unperformed obligation, which changes the beneficiary set and the directionality of study practitioners.',
    'Under the study-as-exercise reading, practitioners move toward the obligation''s occupied position; under the performance-only reading, the suspension becomes a shortfall rather than a decree; under the archive reading, the halakhic claim disappears and the beneficiary set becomes identitarian rather than operational. The victim set and the directionality of every study seat change with the reading adopted.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'The readings disagree over the status of the unperformed obligation, not over the fact that the cult ceased.').

omega_variable(
    suspension_de_jure_vs_de_facto,
    'Is the obligation in force but unperformable (a deferral), or inoperative until restoration (an effective nullification)?',
    'Close reading of the sources this reading rests on: whether the suspension is described as the obligation remaining with performance withheld, or as the obligation being set aside, together with how the tradition treats involuntary non-performance during the interval.',
    'If it is a deferral, non-performance needs an account of excused omission and study is preparation for a live obligation; if it is a nullification, study is the only operative content and the reading drifts toward the archive position. The claimed type would shift between scaffold and rope accordingly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suspension_de_jure_vs_de_facto, conceptual, 'Deferral versus nullification: what exactly the suspension does to the obligation.').

omega_variable(
    readiness_sufficiency,
    'Is the preserved knowledge operationally sufficient for restoration, or has transmission loss (site identification, purity technology, genealogy, authorization) made readiness nominal?',
    'Assessment of each prerequisite''s state by the relevant expertise: textual reconstruction, the heifer and purity apparatus, priestly genealogy, and the authority to reconstitute a court; compare independent reconstructions of the same procedure for convergence.',
    'If readiness is nominal, the arrangement''s coordination function is weaker than claimed and the constraint leans toward a piton; if sufficient, the readiness function is genuine and the scaffold justification holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(readiness_sufficiency, empirical, 'Whether the transmitted order is actually reconstructible or only textually preserved.').

omega_variable(
    readiness_definition,
    'What counts as operational readiness when the decisive prerequisites are unavailable, and who decides?',
    'Track which preparations the interpretive authorities permit, forbid or ignore (ascent to the Mount, model building, heifer preparation, court revival, priestly training), and whether the criteria are stable across authorities.',
    'A narrow criterion keeps the arrangement close to textual study; a broad criterion expands the performative share and raises the theater ratio. The kohanic seat''s exclusion from this decision is the clearest structural consequence.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(readiness_definition, conceptual, 'The undefined boundary of readiness and who sets it.').

omega_variable(
    restoration_victim_set,
    'Does the restored performance introduce a victim set (sacrificial animals) that the suspension currently avoids, and should that set count prospectively?',
    'Normative analysis of the moral status of animals combined with the tradition''s own rules about their treatment, plus a decision about whether prospective victims count in classifying a suspended obligation.',
    'If counted, the restored arrangement carries a payer seat that the suspension does not, and the no-victim declaration is period-limited rather than structural. If not counted, the no-victim structure holds across restoration.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(restoration_victim_set, preference, 'Whether restoration would create the victim set the suspension avoids.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(sacrifice_obligation_kernel__messianic_suspension_reading, 0, 20).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sacr_tr_t0, sacrifice_obligation_kernel__messianic_suspension_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(sacr_tr_t4, sacrifice_obligation_kernel__messianic_suspension_reading, theater_ratio, 4, 0.15).
narrative_ontology:measurement(sacr_tr_t8, sacrifice_obligation_kernel__messianic_suspension_reading, theater_ratio, 8, 0.19).
narrative_ontology:measurement(sacr_tr_t12, sacrifice_obligation_kernel__messianic_suspension_reading, theater_ratio, 12, 0.23).
narrative_ontology:measurement(sacr_tr_t16, sacrifice_obligation_kernel__messianic_suspension_reading, theater_ratio, 16, 0.27).
narrative_ontology:measurement(sacr_tr_t20, sacrifice_obligation_kernel__messianic_suspension_reading, theater_ratio, 20, 0.3).

% Extraction over time
narrative_ontology:measurement(sacr_be_t0, sacrifice_obligation_kernel__messianic_suspension_reading, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(sacr_be_t4, sacrifice_obligation_kernel__messianic_suspension_reading, base_extractiveness, 4, 0.14).
narrative_ontology:measurement(sacr_be_t8, sacrifice_obligation_kernel__messianic_suspension_reading, base_extractiveness, 8, 0.17).
narrative_ontology:measurement(sacr_be_t12, sacrifice_obligation_kernel__messianic_suspension_reading, base_extractiveness, 12, 0.2).
narrative_ontology:measurement(sacr_be_t16, sacrifice_obligation_kernel__messianic_suspension_reading, base_extractiveness, 16, 0.22).
narrative_ontology:measurement(sacr_be_t20, sacrifice_obligation_kernel__messianic_suspension_reading, base_extractiveness, 20, 0.24).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(sacrifice_obligation_kernel__messianic_suspension_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(sacrifice_obligation_kernel__messianic_suspension_reading, identity_coordination).
narrative_ontology:affects_constraint(sacrifice_obligation_kernel__messianic_suspension_reading, sacrifice_obligation_kernel__study_as_exercise_reading).
narrative_ontology:affects_constraint(sacrifice_obligation_kernel__messianic_suspension_reading, sacrifice_obligation_kernel__performance_only_reading).
narrative_ontology:affects_constraint(sacrifice_obligation_kernel__messianic_suspension_reading, sacrifice_obligation_kernel__symbolic_archive_reading).

% DUAL FORMULATION NOTE:
% One constraint family, four readings of the sacrifice_obligation_kernel. Each reading instantiates a structurally distinct constraint with its own extractiveness and beneficiary/victim structure: this reading declares a real but suspended obligation with instrumental study and no victim set; the study-as-exercise reading moves study into the obligation's occupied position; the performance-only reading keeps the obligation in force awaiting performance; the symbolic-archive reading drops the halakhic claim. The stories are linked because they share the kernel and because each is cited as evidence for or against the others in the ongoing dispute.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
