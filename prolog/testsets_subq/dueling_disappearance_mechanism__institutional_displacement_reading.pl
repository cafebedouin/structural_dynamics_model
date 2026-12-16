% ============================================================================
% CONSTRAINT STORY: dueling_disappearance_mechanism__institutional_displacement_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dueling_disappearance_mechanism__institutional_displacement_reading, []).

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
 *   constraint_id: dueling_disappearance_mechanism__institutional_displacement_reading
 *   human_readable: Institutional Substitution of the Duel of Honor (Courts, Credit, Libel Law)
 *   domain: historical_sociology/legal_history
 *
 * SUMMARY:
 *   Between the late seventeenth and the early twentieth centuries the duel
 *   of honor lost its standing as the gentleman's last resort in disputes
 *   over credit, reputation, and insult, while civil courts, negotiable
 *   credit instruments, and libel actions took over the work. This story
 *   reads the disappearance as institutional displacement: the alternatives
 *   did not merely become forbidden or unthinkable, they became better at the
 *   job the duel was doing. A quarrel that once required seconds, a field,
 *   and mortal risk could be carried to a docket, answered in damages, and
 *   backed by enforceable paper. The duel survived longest where the
 *   substitutes were thinnest, in armies with their own honor courts, in
 *   parliaments, and in the dueling societies of southern Europe, which is
 *   the pattern a competitive-substitution account predicts. The constraint
 *   under analysis is that settlement: a coordination on adjudication whose
 *   extraction is low, whose coercion is modest, and whose hold on
 *   participants is mostly the relief of not having to fight.
 *
 * KEY AGENTS:
 *   - civil_courts: agenda setter (institutional/constrained) â administers the adjudication that absorbs honor disputes
 *   - commercial_creditors: beneficiary (institutional/mobile) â gains enforceable claims and predictable risk
 *   - gentlemen_disputants: beneficiary (powerful/constrained) â gains a non-lethal remedy at the cost of honor standing
 *   - newspaper_publishers: counterparty (organized/constrained) â pays libel damages, gains a forum without challenges
 *   - aristocratic_officer_corps: residual holdout (organized/constrained) â excluded from the civil settlement, keeps the field in military gaps
 *   - unpropertied_disputants: excluded (powerless/constrained) â never held standing to duel, spoken for but not seated
 *   - dueling_historians: analytical observer (analytical/analytical) â reconstructs the disappearance from the record
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dueling_disappearance_mechanism__institutional_displacement_reading, 0.24).
domain_priors:suppression_score(dueling_disappearance_mechanism__institutional_displacement_reading, 0.28).
domain_priors:theater_ratio(dueling_disappearance_mechanism__institutional_displacement_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dueling_disappearance_mechanism__institutional_displacement_reading, extractiveness, 0.24).
narrative_ontology:constraint_metric(dueling_disappearance_mechanism__institutional_displacement_reading, suppression_requirement, 0.28).
narrative_ontology:constraint_metric(dueling_disappearance_mechanism__institutional_displacement_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dueling_disappearance_mechanism__institutional_displacement_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(dueling_disappearance_mechanism__institutional_displacement_reading, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dueling_disappearance_mechanism__institutional_displacement_reading, rope).
narrative_ontology:human_readable(dueling_disappearance_mechanism__institutional_displacement_reading, "Institutional Substitution of the Duel of Honor (Courts, Credit, Libel Law)").
narrative_ontology:topic_domain(dueling_disappearance_mechanism__institutional_displacement_reading, "historical_sociology/legal_history").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dueling_disappearance_mechanism__institutional_displacement_reading, '60561e78-1e69-480a-9e58-506e61bc067a').
narrative_ontology:cs_kernel_codification('60561e78-1e69-480a-9e58-506e61bc067a', distributed).
narrative_ontology:cs_authority_grounding('60561e78-1e69-480a-9e58-506e61bc067a', expertise).
narrative_ontology:cs_reading_relation('60561e78-1e69-480a-9e58-506e61bc067a', dueling_disappearance_mechanism__contraction_reading, influences).
narrative_ontology:cs_reading_relation('60561e78-1e69-480a-9e58-506e61bc067a', dueling_disappearance_mechanism__overdetermined_composite_reading, coexists_with).
narrative_ontology:cs_axiom('60561e78-1e69-480a-9e58-506e61bc067a', foundational, institutional_substitutes_outcompete_honor_adjudication).
narrative_ontology:cs_axiom_status(institutional_substitutes_outcompete_honor_adjudication, holdable).
narrative_ontology:cs_axiom_grounding('60561e78-1e69-480a-9e58-506e61bc067a', institutional_substitutes_outcompete_honor_adjudication, instrumental).
narrative_ontology:cs_axiom('60561e78-1e69-480a-9e58-506e61bc067a', secondary, cultural_honor_decline_follows_institutional_capacity).
narrative_ontology:cs_axiom_status(cultural_honor_decline_follows_institutional_capacity, holdable).
narrative_ontology:cs_axiom_grounding('60561e78-1e69-480a-9e58-506e61bc067a', cultural_honor_decline_follows_institutional_capacity, empirically_contingent).
narrative_ontology:cs_reference_frame('60561e78-1e69-480a-9e58-506e61bc067a', honor_adjudication_equilibrium).
narrative_ontology:cs_drift_state('60561e78-1e69-480a-9e58-506e61bc067a', long_nineteenth_century, gap(practice_drift, severe, true)).
narrative_ontology:cs_created_at('60561e78-1e69-480a-9e58-506e61bc067a', '').
narrative_ontology:cs_kernel_id(dueling_disappearance_mechanism__institutional_displacement_reading, dueling_disappearance_mechanism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dueling_disappearance_mechanism__institutional_displacement_reading, gentlemen_disputants).
narrative_ontology:constraint_beneficiary(dueling_disappearance_mechanism__institutional_displacement_reading, commercial_creditors).
narrative_ontology:constraint_beneficiary(dueling_disappearance_mechanism__institutional_displacement_reading, civil_courts).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(dueling_disappearance_mechanism__institutional_displacement_reading, newspaper_publishers).
narrative_ontology:constraint_victim(dueling_disappearance_mechanism__institutional_displacement_reading, newspaper_publishers).
narrative_ontology:constraint_victim(dueling_disappearance_mechanism__institutional_displacement_reading, aristocratic_officer_corps).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Adjudicates the disputes that once ended on the field of honor: slander, breach of promise, debt, assault, contested wills. Converts a quarrel over reputation into a case with pleadings, a judgment, and a remedy in damages backed by the state. Its docket grows as disputants bring it cases; it recovers costs through fees rather than taking a share of the stakes. It cannot compel a gentleman to sue, and it cannot stop him from fighting instead.
narrative_ontology:constraint_stakeholder(dueling_disappearance_mechanism__institutional_displacement_reading, civil_courts, agenda_setter,
    institutional, generational, constrained, national).

% Merchant houses and banks that lend on enforceable paper rather than on a debtor's honor. Because a debt can be recovered in court and an insult answered in damages, risk is priced and litigated instead of being avenged personally. They gain from the widening of adjudication and can move capital toward jurisdictions that enforce contracts; they bear the losses where enforcement is slow.
narrative_ontology:constraint_stakeholder(dueling_disappearance_mechanism__institutional_displacement_reading, commercial_creditors, beneficiary,
    institutional, generational, mobile, continental).

% Men of standing who were expected to answer an insult with a challenge. They can now sue, or be sued, and a judgment can substitute for the satisfaction of the field. The choice is voluntary in form, but the peer circle still judges a man who litigates instead of fighting, so the alternative is available without being costless.
narrative_ontology:constraint_stakeholder(dueling_disappearance_mechanism__institutional_displacement_reading, gentlemen_disputants, beneficiary,
    powerful, biographical, constrained, national).

% Printers and editors whose columns carry the insults that once demanded satisfaction. They are defendants in libel actions, paying damages to men whose reputation they damaged, and they gain a predictable forum in which such complaints are settled by money rather than by a challenge. Their exposure is real but bounded: an editor can be sued, and only rarely is he called out.
narrative_ontology:constraint_stakeholder(dueling_disappearance_mechanism__institutional_displacement_reading, newspaper_publishers, payer,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(dueling_disappearance_mechanism__institutional_displacement_reading, newspaper_publishers, beneficiary).

% Officers whose honor courts run parallel to the civil courts and who keep the field of honor longest, in armies and in the dueling societies of southern Europe. They regard the courtroom settlement as a leveling of the gentleman's code; they carry the residual risk of the practice, and a few die in it. A commission and a place in the honor circle are hard to resign, but the civil settlement does not consult them.
narrative_ontology:constraint_stakeholder(dueling_disappearance_mechanism__institutional_displacement_reading, aristocratic_officer_corps, payer,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(dueling_disappearance_mechanism__institutional_displacement_reading, aristocratic_officer_corps, excluded).

% Laborers, servants, and the poor, whose quarrels were handled by criminal law before and after the settlement. They never held standing to demand satisfaction, and the courts that absorb the gentleman's disputes are for them a different institution: slower to serve, quicker to punish. They are spoken about in the debates over dueling but are not seated in them.
narrative_ontology:constraint_stakeholder(dueling_disappearance_mechanism__institutional_displacement_reading, unpropertied_disputants, excluded,
    powerless, biographical, constrained, local).

% Scholars who reconstruct the decline from statute books, court records, correspondence, and newspapers. They hold competing explanations of the disappearance and disagree about which mechanism carries the weight; they neither fight nor pay damages, and access to the record is their only constraint.
narrative_ontology:constraint_stakeholder(dueling_disappearance_mechanism__institutional_displacement_reading, dueling_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(dueling_disappearance_mechanism__institutional_displacement_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, reliable way to settle disputes of honor and credit without private violence: a court with enforceable judgments, credit instruments that make reputation fungible with capital, and a libel action that converts insult into damages. The duel solved the same coordination problem among the same parties; the institutions solve it at lower risk and higher reliability.
% TRANSFER_FUNCTION: Moves the settlement of disputes from seconds and opinion to judges and juries, and moves the backing of credit from a gentleman's honor to enforceable contract. Satisfaction is paid in damages rather than in blood, and the cost of a quarrel shifts from mortal risk to money and time.
% ABSENT_VOICES: Officers and honor traditionalists hold that a gentleman who litigates rather than fights is diminished; their honor courts are a parallel jurisdiction rather than a seat at the civil settlement. Unpropertied men and women were never parties to the honor protocol: they are spoken for in the debate but not seated in it, and their objection would be that the 'voluntary' settlement was voluntary only for those with standing.
% DISAPPEARANCE_RATIONALE: If the settlement vanished overnight, disputes over credit and reputation would reopen to private violence: debts would lose their enforceable backing, libel would have no remedy short of a challenge, and the field of honor would return as the only credible forum. The persistence of dueling in military and parliamentary circles, where the civil settlement is thin, is evidence of what fills the gap.
% FOUNDING_PROBLEM: Elite disputes over honor and credit had no authoritative resolution short of mortal combat. Reputation underwrote credit and political standing, and the threat of the duel was the only reliable guarantee of both.
% FOUNDING_PROBLEM_CORROBORATION: The officer corps and the dueling societies attest by continuing to fight that honor disputes still arise and still lack a civil remedy in some settings; legal historians attest the growth of institutional capacity from dockets and statute books. The courts' own records corroborate capacity rather than necessity, so they are not independent of the settlement.
narrative_ontology:disappearance_verdict(dueling_disappearance_mechanism__institutional_displacement_reading, world_rearranges).
narrative_ontology:founding_problem_status(dueling_disappearance_mechanism__institutional_displacement_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dueling_disappearance_mechanism__institutional_displacement_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(dueling_disappearance_mechanism__institutional_displacement_reading, 'none', 1).
narrative_ontology:epsilon_provenance(dueling_disappearance_mechanism__institutional_displacement_reading, 0.24, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dueling_disappearance_mechanism__institutional_displacement_reading_tests).
:- end_tests(dueling_disappearance_mechanism__institutional_displacement_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.24) because the settlement's costs, court fees, counsel, damages, creditor discipline, are small beside the mortal risk and the aristocratic monopoly they displaced, and because no seat takes a share of the stakes. Suppression is modest (0.28): the state prosecutes dueling and executes judgments, but the settlement holds mainly because disputants prefer it, and anti-dueling enforcement is late, uneven, and weak where honor courts still sit. Theater is moderate (0.32): the honor protocol was heavily performative and the courtroom keeps its ceremonies, yet the functional core, adjudication and enforcement, dominates. Accessibility collapse is partial (0.42): the field of honor stays reachable in institutional gaps, so the alternative never fully closes. Resistance is real but secondary (0.30): the officer corps and the dueling societies defend the code without stopping the substitution. The measurements share one time grid (1700, 1740, 1780, 1820, 1860, 1900, 1920): extraction falls from 0.45 to 0.24 and ceremony from 0.55 to 0.32 as more disputes move to the settlement. Both trajectories are read as the transfer of costly, status-heavy work to institutions that do it more cheaply, not as evidence that the duel was never functional.
 *
 * PERSPECTIVAL GAP:
 *   From the courts' seat the settlement is a coordination success: disputes arrive as cases, cases end in judgments, judgments are enforced. From the gentleman disputant's seat it is a mixed bargain: safety and a remedy in exchange for losing the field's power to settle a matter of standing in one stroke. From the officer corps' seat it is a leveling: a civil court does not understand honor, and damages cannot restore what an insult took. From the press's seat it is a predictable forum with a price list. From the unpropertied seat the whole debate concerns a protection they never held. These divergences are computed by the engine from the structural data; this reading does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Gentlemen disputants, commercial creditors, and the civil courts sit near the beneficiary end: the settlement lowers the cost of their disputes and gives them enforceable answers, so their directionality is low. The officer corps sits nearer the target end without being a victim of extraction: the settlement delegitimizes its code, its honor jurisdiction is the thing being crowded out, and constrained exit raises its directionality. The press sits near the middle, paying libel damages while gaining a non-lethal forum, so costs and benefits roughly balance. The unpropertied are outside the bargain, neither consulted nor much changed; their exclusion is structural rather than negotiated. The settlement's judgments are backed by the state, but the coordination itself is self-enforcing: disputants choose the forum because it serves them, and enforcement is directed at the residual duel rather than at holding the settlement together.
 *
 * MANDATROPHY ANALYSIS:
 *   The settlement is not mandatrophic: the problem it addresses, resolving disputes of standing without private violence, is still live and the institutions still carry it. The duel's late phase is mandatrophic: by 1900 the practice was largely theatrical in parliaments and student corporations, sustained by no concentrated beneficiary and ended by no concentrated sufferer, a residue maintained because the cost of ending it exceeded anyone's interest in ending it. Keeping the two apart is the point of the reading: treating the whole disappearance as cultural repudiation misses the institutional work, and treating the settlement as mere extraction misses that it is still doing the job.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_contest_location,
    'Where does the disagreement among the readings actually sit: in the demand for honor (contraction), the supply of substitute institutions (displacement), or the causal structure itself (overdetermination)?',
    'Comparative timing: measure the growth of court dockets, negotiable credit, and libel actions against the decline of dueling in each jurisdiction. If capacity grows first, displacement is favored; if repudiation of honor precedes capacity, contraction is favored; if several independent causes are each sufficient, overdetermination.',
    'The answer decides whether the kernel is one mechanism or several, and therefore whether the family is one constraint with a drift parameter or three constraints.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_contest_location, empirical, 'Locates the kernel''s disagreement on the demand/supply/causal-structure axis.').

omega_variable(
    voluntary_substitution_vs_coercion,
    'Was the move to the courts voluntary for disputants, or did prosecution and social pressure make the duel unavailable?',
    'Compare dueling rates and prosecution records in jurisdictions with weak and strong anti-dueling enforcement, and read the correspondence of men who chose to litigate instead of challenging.',
    'If coercion dominates, the rope claim fails and the settlement looks extractive from the honor class''s seat; if substitution is voluntary, the rope claim holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(voluntary_substitution_vs_coercion, empirical, 'Whether the settlement won by service or by force.').

omega_variable(
    institutional_gap_persistence,
    'Why did dueling persist longest where the civil substitute was weakest or parallel: in armies with honor courts, in parliaments, and in southern Europe?',
    'Compare the civil adjudication capacity of jurisdictions where dueling survived into the twentieth century against those where it ended in the nineteenth.',
    'Persistence in gaps is the strongest evidence for the displacement reading; equal persistence where courts were strong would weaken it and favor the contraction reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(institutional_gap_persistence, empirical, 'Persistence in institutional gaps as the test of the displacement reading.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dueling_disappearance_mechanism__institutional_displacement_reading, 1700, 1920).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(duel_tr_t1700, dueling_disappearance_mechanism__institutional_displacement_reading, theater_ratio, 1700, 0.55).
narrative_ontology:measurement(duel_tr_t1740, dueling_disappearance_mechanism__institutional_displacement_reading, theater_ratio, 1740, 0.52).
narrative_ontology:measurement(duel_tr_t1780, dueling_disappearance_mechanism__institutional_displacement_reading, theater_ratio, 1780, 0.48).
narrative_ontology:measurement(duel_tr_t1820, dueling_disappearance_mechanism__institutional_displacement_reading, theater_ratio, 1820, 0.43).
narrative_ontology:measurement(duel_tr_t1860, dueling_disappearance_mechanism__institutional_displacement_reading, theater_ratio, 1860, 0.38).
narrative_ontology:measurement(duel_tr_t1900, dueling_disappearance_mechanism__institutional_displacement_reading, theater_ratio, 1900, 0.34).
narrative_ontology:measurement(duel_tr_t1920, dueling_disappearance_mechanism__institutional_displacement_reading, theater_ratio, 1920, 0.32).

% Extraction over time
narrative_ontology:measurement(duel_be_t1700, dueling_disappearance_mechanism__institutional_displacement_reading, base_extractiveness, 1700, 0.45).
narrative_ontology:measurement(duel_be_t1740, dueling_disappearance_mechanism__institutional_displacement_reading, base_extractiveness, 1740, 0.42).
narrative_ontology:measurement(duel_be_t1780, dueling_disappearance_mechanism__institutional_displacement_reading, base_extractiveness, 1780, 0.39).
narrative_ontology:measurement(duel_be_t1820, dueling_disappearance_mechanism__institutional_displacement_reading, base_extractiveness, 1820, 0.35).
narrative_ontology:measurement(duel_be_t1860, dueling_disappearance_mechanism__institutional_displacement_reading, base_extractiveness, 1860, 0.3).
narrative_ontology:measurement(duel_be_t1900, dueling_disappearance_mechanism__institutional_displacement_reading, base_extractiveness, 1900, 0.26).
narrative_ontology:measurement(duel_be_t1920, dueling_disappearance_mechanism__institutional_displacement_reading, base_extractiveness, 1920, 0.24).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(dueling_disappearance_mechanism__institutional_displacement_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(dueling_disappearance_mechanism__institutional_displacement_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(dueling_disappearance_mechanism__institutional_displacement_reading, dueling_disappearance_mechanism__contraction_reading).
narrative_ontology:affects_constraint(dueling_disappearance_mechanism__institutional_displacement_reading, dueling_disappearance_mechanism__overdetermined_composite_reading).

% DUAL FORMULATION NOTE:
% Family decomposition: this story is one of three readings of the kernel dueling_disappearance_mechanism; see kernel_context and the omegas for where the readings diverge.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
