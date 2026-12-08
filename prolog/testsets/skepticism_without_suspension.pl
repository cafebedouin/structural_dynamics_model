% ============================================================================
% CONSTRAINT STORY: skepticism_without_suspension
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_skepticism_without_suspension, []).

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
    narrative_ontology:boltzmann_floor_override/2,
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
 *   constraint_id: skepticism_without_suspension
 *   human_readable: Suspension-of-Judgment-as-Incumbent-Seat (Practice Reading of Objectivity)
 *   domain: epistemology/philosophy of social science
 *
 * SUMMARY:
 *   This story treats 'withhold judgment under balanced considerations' not
 *   as a neutral epistemic default but as a structural move with a
 *   default-preserving effect: during the period of suspension, whatever
 *   arrangement was already running continues to run, which means the
 *   recommendation to suspend is never actually neutral between the incumbent
 *   and the challenger — it structurally favors whoever holds the seat the
 *   status quo already occupies. This is the practice_reading of the
 *   contested objectivity_ideal kernel: objectivity is an endless, repeated
 *   activity of visiting other seats, never a place arrived at, and a user of
 *   this reading must declare which seats have been checked rather than
 *   announce completion. The sibling readings (convergentist,
 *   standpoint_emancipatory, haackian_access) are NOT represented as live
 *   alternatives inside this constraint's classification — they are distinct
 *   constraints with their own ε, referenced here only as committer context.
 *   This story's upstream constraint, burden_of_inquiry_asymmetry
 *   (tangled_rope), establishes that the burden of further inquiry never
 *   discharges for the controlling seat; this story is the downstream
 *   application of that principle specifically to the recommendation to
 *   suspend judgment, showing that suspension itself inherits the
 *   burden-asymmetry rather than escaping it.
 *
 * KEY AGENTS:
 *   - incumbent_arrangement_administrators: Primary beneficiary (institutional/arbitrage) — the arrangement continues running during any suspension
 *   - parties_disadvantaged_by_status_quo: Primary target (powerless/trapped) — bears the cost of delay with no halting counterfactual available
 *   - analysts_claiming_neutral_vantage: Agenda-setter (analytical/analytical) — administers what counts as 'balanced considerations' and recommends suspension from an unacknowledged seat
 *   - standpoint_theorists_demanding_collective_correction: Secondary payer/excluded (organized/constrained) — objects that individual suspension is a private substitute for collective correction
 *   - convergentist_philosophers: Excluded (institutional/constrained) — their terminal-verdict claim is foreclosed by this reading's framework
 *   - haackian_critical_commonsensists: Analytical observer — regards the whole dispute as sociology of discovery misdescribed as epistemology
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(skepticism_without_suspension, 0.58).
domain_priors:suppression_score(skepticism_without_suspension, 0.35).
domain_priors:theater_ratio(skepticism_without_suspension, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(skepticism_without_suspension, extractiveness, 0.58).
narrative_ontology:constraint_metric(skepticism_without_suspension, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(skepticism_without_suspension, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(skepticism_without_suspension, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(skepticism_without_suspension, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(skepticism_without_suspension, rope).
narrative_ontology:human_readable(skepticism_without_suspension, "Suspension-of-Judgment-as-Incumbent-Seat (Practice Reading of Objectivity)").
narrative_ontology:topic_domain(skepticism_without_suspension, "epistemology/philosophy of social science").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(skepticism_without_suspension, '3f6b14b9-d786-4415-a4ff-b53e79495469').
narrative_ontology:cs_kernel_codification('3f6b14b9-d786-4415-a4ff-b53e79495469', distributed).
narrative_ontology:cs_authority_grounding('3f6b14b9-d786-4415-a4ff-b53e79495469', distributed).
narrative_ontology:cs_reading_relation('3f6b14b9-d786-4415-a4ff-b53e79495469', skepticism_without_suspension__convergentist_reading, forecloses).
narrative_ontology:cs_reading_relation('3f6b14b9-d786-4415-a4ff-b53e79495469', skepticism_without_suspension__standpoint_emancipatory_reading, influences).
narrative_ontology:cs_reading_relation('3f6b14b9-d786-4415-a4ff-b53e79495469', skepticism_without_suspension__haackian_access_reading, coexists_with).
narrative_ontology:cs_axiom('3f6b14b9-d786-4415-a4ff-b53e79495469', foundational, objectivity_is_endless_practice_not_terminal_place).
narrative_ontology:cs_axiom_status(objectivity_is_endless_practice_not_terminal_place, holdable).
narrative_ontology:cs_axiom_grounding('3f6b14b9-d786-4415-a4ff-b53e79495469', objectivity_is_endless_practice_not_terminal_place, conventional).
narrative_ontology:cs_axiom('3f6b14b9-d786-4415-a4ff-b53e79495469', foundational, suspension_is_a_seat_not_a_vantage_from_nowhere).
narrative_ontology:cs_axiom_status(suspension_is_a_seat_not_a_vantage_from_nowhere, holdable).
narrative_ontology:cs_axiom_grounding('3f6b14b9-d786-4415-a4ff-b53e79495469', suspension_is_a_seat_not_a_vantage_from_nowhere, empirically_contingent).
narrative_ontology:cs_axiom('3f6b14b9-d786-4415-a4ff-b53e79495469', secondary, burden_of_further_inquiry_never_fully_discharges).
narrative_ontology:cs_axiom_status(burden_of_further_inquiry_never_fully_discharges, holdable).
narrative_ontology:cs_axiom_grounding('3f6b14b9-d786-4415-a4ff-b53e79495469', burden_of_further_inquiry_never_fully_discharges, instrumental).
narrative_ontology:cs_reference_frame('3f6b14b9-d786-4415-a4ff-b53e79495469', ancient_skeptical_epoche_as_neutral_default).
narrative_ontology:cs_drift_state('3f6b14b9-d786-4415-a4ff-b53e79495469', contemporary_standpoint_critique_era, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('3f6b14b9-d786-4415-a4ff-b53e79495469', '').

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(skepticism_without_suspension, incumbent_arrangement_administrators).
narrative_ontology:constraint_beneficiary(skepticism_without_suspension, analysts_claiming_neutral_vantage).
narrative_ontology:constraint_victim(skepticism_without_suspension, parties_disadvantaged_by_status_quo).
narrative_ontology:constraint_victim(skepticism_without_suspension, standpoint_theorists_demanding_collective_correction).
narrative_ontology:constraint_vindicates(skepticism_without_suspension, objectivity_is_a_practice_not_a_place).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Run an arrangement already in force — a policy, an institutional practice, a disputed allocation. When a skeptic recommends 'withholding judgment' pending further balance of considerations, nothing about the administrator's operation changes: the arrangement continues to run by default while the recommendation is honored. They benefit from any framing that treats suspension as epistemically neutral, because neutrality-talk obscures that the status quo is the thing actually being protected by the delay.
narrative_ontology:constraint_stakeholder(skepticism_without_suspension, incumbent_arrangement_administrators, beneficiary,
    institutional, generational, arbitrage, global).

% Occupy the seat that recommends suspension itself — philosophers, journal editors, institutional ethicists who present 'withhold assent, the matter is contested' as the responsible move. They set the terms of what counts as balanced consideration and administer the practice of declaring one's own position (the seat-card practice) as the corrective mechanism, but the recommendation to suspend is issued from a seat, not from nowhere.
narrative_ontology:constraint_stakeholder(skepticism_without_suspension, analysts_claiming_neutral_vantage, agenda_setter,
    analytical, civilizational, analytical, universal).

% Live under the arrangement that continues running during the suspension. For them, 'withhold judgment until considerations are balanced' is indistinguishable in practical effect from 'the current arrangement stands' — the recommendation to wait costs them time, resources, or standing that the arrangement is actively extracting in the interim. No counterfactual exists in which suspension halted anything that was running.
narrative_ontology:constraint_stakeholder(skepticism_without_suspension, parties_disadvantaged_by_status_quo, payer,
    powerless, biographical, trapped, national).

% Argue that correcting for seatedness is a collective political achievement, not an individual act of epistemic hygiene performed by a lone analyst suspending judgment. Their objection (that the one-page 'seat card' is a private substitute for shared struggle) is partially conceded by the practice reading itself but not fully adopted — they bear the cost of having their emancipatory reading treated as one sibling reading among several rather than as dispositive.
narrative_ontology:constraint_stakeholder(skepticism_without_suspension, standpoint_theorists_demanding_collective_correction, payer,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(skepticism_without_suspension, standpoint_theorists_demanding_collective_correction, excluded).

% Hold that objectivity is a place eventually reached by stepping back far enough (Nagel's view from nowhere), licensing a terminal verdict. Within the practice reading's framework, their claim that completion is achievable is treated as foreclosed rather than merely disagreed with — they are structurally excluded from issuing the kind of terminal verdict their own reading requires.
narrative_ontology:constraint_stakeholder(skepticism_without_suspension, convergentist_philosophers, excluded,
    institutional, civilizational, constrained, universal).

% Hold that position bears only on sociology of discovery, never on justification, and watch the practice reading's central move (burden of inquiry never discharges) from outside, regarding it as a much weaker, merely sociological claim dressed in epistemological language.
narrative_ontology:constraint_stakeholder(skepticism_without_suspension, haackian_critical_commonsensists, observer,
    analytical, civilizational, analytical, universal).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(skepticism_without_suspension, incumbent_arrangement_administrators).
narrative_ontology:fixing_cost_class(skepticism_without_suspension, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: The practice reading coordinates a genuine check on premature closure: it obliges anyone claiming a corrected, position-inclusive view to say which seats they have actually visited, rather than announce arrival at a view from nowhere. This blocks a specific failure mode — declaring objectivity achieved after consulting only seats congenial to one's own position.
% TRANSFER_FUNCTION: What the constraint actually moves is time and default-preservation: a recommendation to suspend judgment transfers nothing from the incumbent arrangement to the disadvantaged party, but it does transfer the cost of delay onto whoever is paying under the status quo while the arrangement continues unexamined. The seat-card practice itself transfers interpretive authority to whoever administers 'which considerations count as balanced.'
% ABSENT_VOICES: The parties currently losing under the status quo arrangement rarely have a seat in the dialectic about whether suspension is warranted — the philosophical debate about objectivity proceeds among analysts, while the people the arrangement is extracting from in the meantime are not consulted on whether the delay is acceptable to them.
% DISAPPEARANCE_RATIONALE: If the norm of 'suspend judgment under balanced considerations' disappeared overnight, convergentists would say nothing changes because suspension was never load-bearing (they'd just issue verdicts sooner); standpoint theorists would say the underlying extraction continues regardless since the norm was never doing the work claimed for it; administrators of incumbent arrangements would quietly prefer the norm's persistence since it costs them nothing and offers rhetorical cover. Whether the world rearranges turns on which reading of the kernel is correct — hence contested rather than settled.
% FOUNDING_PROBLEM: The ancient skeptical problem: under genuinely balanced, undecidable considerations, assent risks dogmatism, so withholding judgment was recommended as an epistemically humble, costless default.
% FOUNDING_PROBLEM_CORROBORATION: The paper's own Section 10.5 partially corroborates, from outside the convergentist and Haackian traditions, that suspension-as-neutral is a cover for incumbency protection — this is the standpoint-theory objector voice conceding ground inside a text that does not otherwise adopt the emancipatory reading wholesale. No institutional body outside the philosophical dialectic itself has adjudicated the question; the corroboration is intra-philosophical and partial, which is itself worth flagging as thin.
narrative_ontology:disappearance_verdict(skepticism_without_suspension, contested).
narrative_ontology:founding_problem_status(skepticism_without_suspension, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(skepticism_without_suspension, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-07',
    'unspecified', 'agent/example_platform_commission.json',
    'claude-sonnet-5', 'unspecified').
narrative_ontology:story_seed(skepticism_without_suspension, 'none', 1).
narrative_ontology:epsilon_provenance(skepticism_without_suspension, 0.58, 'claude-sonnet-5', 'seated_skepticism_2026_20261207_230032', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(skepticism_without_suspension_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(skepticism_without_suspension, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(skepticism_without_suspension_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.58) reflects that suspension functions as a transfer mechanism once the counterfactual test is applied: does withholding judgment ever actually halt an arrangement already in motion? The authored answer is no — it never does, because arrangements are default-continuing, not default-paused. Suppression (0.35) is moderate rather than high: no one is coercively prevented from arguing the standpoint or convergentist case, but the seat-card practice's framing does make it harder to notice the asymmetry without first accepting the practice reading's own premises. Theater ratio rises over the interval (0.2 to 0.4) as the seat-card practice becomes institutionalized — declaring one's position becomes a genre convention that performs humility while the underlying arrangement keeps running regardless of how many seats are declared visited.
 *
 * PERSPECTIVAL GAP:
 *   From the incumbent administrator's seat, the practice reading looks like responsible epistemic hygiene with no bearing on their operations. From the disadvantaged party's seat, the identical recommendation looks like the mechanism by which their disadvantage persists uncontested under cover of philosophical caution. The engine should compute these as different effective extractions from the same structural facts — that divergence is the point of flagging suspension as a seat rather than a view from nowhere.
 *
 * DIRECTIONALITY LOGIC:
 *   Incumbent arrangement administrators sit near the full-beneficiary end: suspension costs them nothing and their arbitrage-grade exit options mean they are never structurally bound by the recommendation's consequences. Parties disadvantaged by the status quo sit near the full-target end: trapped exit options, powerless standing, and the arrangement actively running against them during the very period suspension is supposed to represent epistemic caution. The analysts recommending suspension occupy an unusual seat — analytical power, analytical exit — because they bear none of the arrangement's costs or benefits directly but set the terms under which suspension is recommended, which is precisely the structural-political point this constraint makes: suspension is a seat, and it is not innocent of whose seat it defaults to protecting.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification resists collapsing into pure extraction (snare) because the practice reading's coordination function is genuine: obliging a 'which seats have you visited' disclosure does catch premature declarations of corrected objectivity that would otherwise go unchallenged. It equally resists collapsing into pure coordination (clean rope) because the recommendation to suspend, applied to a contested arrangement already running, demonstrably favors the incumbent by default — this is not a side effect but the mechanism the constraint names. The rope/tangled_rope boundary here is close; this story is authored as rope because the primary observable (the counterfactual test of whether suspension ever halts a running arrangement) is framed as a diagnostic the practice itself supplies, not as proof that enforcement is required to extract — no party actively enforces suspension on anyone; the asymmetry is structural default-preservation, not coercion. Divergence between this claim and a tangled_rope computation from the engine would itself be the data point worth reading.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    suspension_zero_effect_test,
    'Can ''withholding judgment'' as a practical recommendation be shown to have zero distributional effect, or does it always have a default-preserving effect favoring whichever arrangement is already running?',
    'Counterfactual case survey: for a sample of disputes where authoritative suspension was recommended, determine whether the underlying arrangement halted, paused, or continued unaffected during the suspension period. If continuation is universal, the zero-effect claim fails empirically.',
    'If suspension never halts a running arrangement, the ''neutral epistemic default'' framing is unsustainable and the constraint is better read as tangled_rope (coordination cover for incumbent-favoring extraction) rather than rope; if genuine halting cases exist, the rope claim strengthens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suspension_zero_effect_test, empirical, 'Whether suspension-of-judgment has a demonstrable halting effect or only a default-preserving effect.').

omega_variable(
    practice_vs_convergentist_foreclosure,
    'Does the practice reading genuinely foreclose the convergentist reading''s terminal-verdict claim, or do the two readings coexist as live options held by different philosophical traditions?',
    'Examine whether any single analyst can coherently hold both that objectivity is achievable in principle as a completed conception AND that it is never achievable in principle, only an endless practice — if incoherent, foreclosure is correct; if different communities simply disagree without logical contradiction internal to either framework, coexistence is correct.',
    'Determines whether this story''s cs_structure reading_relations entry for convergentist_reading should be forecloses (as authored) or downgraded to coexists_with, which would also soften the excluded role assigned to convergentist_philosophers.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(practice_vs_convergentist_foreclosure, conceptual, 'Whether convergentist and practice readings are logically incompatible or merely held by different traditions.').

omega_variable(
    standpoint_concession_depth,
    'Does the paper''s partial concession to the standpoint_emancipatory_reading in Section 10.5 indicate the practice reading is actually a way-station toward full emancipatory correction, or a stable distinct position that merely borrows some of its vocabulary?',
    'Track whether later articulations of the practice reading, when pressed, collapse into requiring collective political action (vindicating emancipatory reading) or retain an individual-analyst seat-card format indefinitely (vindicating practice reading as distinct).',
    'If the practice reading collapses into the emancipatory reading under pressure, this constraint''s beneficiary/victim structure should be revised to center organized collective actors rather than individual analysts.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(standpoint_concession_depth, conceptual, 'Whether the practice reading is stable or a transitional form of the standpoint reading.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(skepticism_without_suspension, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(skep_tr_t0, skepticism_without_suspension, theater_ratio, 0, 0.2).
narrative_ontology:measurement(skep_tr_t8, skepticism_without_suspension, theater_ratio, 8, 0.26).
narrative_ontology:measurement(skep_tr_t16, skepticism_without_suspension, theater_ratio, 16, 0.31).
narrative_ontology:measurement(skep_tr_t24, skepticism_without_suspension, theater_ratio, 24, 0.35).
narrative_ontology:measurement(skep_tr_t32, skepticism_without_suspension, theater_ratio, 32, 0.38).
narrative_ontology:measurement(skep_tr_t40, skepticism_without_suspension, theater_ratio, 40, 0.4).

% Extraction over time
narrative_ontology:measurement(skep_be_t0, skepticism_without_suspension, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(skep_be_t8, skepticism_without_suspension, base_extractiveness, 8, 0.38).
narrative_ontology:measurement(skep_be_t16, skepticism_without_suspension, base_extractiveness, 16, 0.45).
narrative_ontology:measurement(skep_be_t24, skepticism_without_suspension, base_extractiveness, 24, 0.51).
narrative_ontology:measurement(skep_be_t32, skepticism_without_suspension, base_extractiveness, 32, 0.55).
narrative_ontology:measurement(skep_be_t40, skepticism_without_suspension, base_extractiveness, 40, 0.58).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(skepticism_without_suspension, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(skepticism_without_suspension, identity_coordination).
narrative_ontology:boltzmann_floor_override(skepticism_without_suspension, 0.1).
narrative_ontology:affects_constraint(skepticism_without_suspension, burden_of_inquiry_asymmetry).

% DUAL FORMULATION NOTE:
% skepticism_without_suspension is downstream of burden_of_inquiry_asymmetry (tangled_rope): the upstream constraint establishes that the burden of further inquiry never fully discharges for the controlling/analyzing seat; this constraint applies that principle specifically to the recommendation to suspend judgment, showing suspension is not an exit from the burden-asymmetry but an instance of it. Both are part of the objectivity_ideal kernel family alongside the (separately authored) convergentist_reading, standpoint_emancipatory_reading, and haackian_access_reading constraints, each with distinct ε and stakeholder structure per the ε-invariance principle.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
