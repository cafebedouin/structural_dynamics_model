% ============================================================================
% CONSTRAINT STORY: honor_violence_legitimacy__contraction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_honor_violence_legitimacy__contraction_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: honor_violence_legitimacy__contraction_reading
 *   human_readable: Aristocratic Honor Code Binding Reputation to Armed Satisfaction
 *   domain: historical/sociological/legal
 *
 * SUMMARY:
 *   For roughly three centuries European gentlemen were bound to a code that
 *   made reputation answerable in arms: an insult had to be met with a
 *   challenge, a challenge with an exchange of shots, and a refusal with
 *   social death. This story is the contraction reading of the kernel
 *   honor_violence_legitimacy. It holds that the duel disappeared because
 *   honor's own content was redefined: courage, self-command, civility, and
 *   moral character came to constitute honor, and violence came to destroy
 *   honor rather than vindicate it. The rival readings locate the change
 *   elsewhere: the drop reading holds that honor still demanded satisfaction
 *   but that external costs made the practice rare, and the composite reading
 *   holds that both operated. The disagreement is located in honor's content,
 *   not in its price. Interval units are years, 1600 to 1900; the measurement
 *   grid is shared across all three tracked metrics.
 *
 * KEY AGENTS:
 *   - aristocratic_elite: code administrators and status collectors (powerful / constrained) - define honor, rarely fight
 *   - sovereign_crown: rival adjudicator (institutional / arbitrage) - bans what it also licenses
 *   - young_aristocratic_officers: primary targets (moderate / constrained) - must answer or leave
 *   - duelists_families: collateral bearers (powerless / trapped) - no forum, full exposure
 *   - military_honor_courts: institutional residual (organized / identity_locked) - administer what constitutes them
 *   - clerical_opponents: long-defeated moral critics (organized / constrained) - vocabulary eventually wins
 *   - commoners_excluded_from_honor: outside the forum (powerless / constrained) - develop a parallel code
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(honor_violence_legitimacy__contraction_reading, 0.52).
domain_priors:suppression_score(honor_violence_legitimacy__contraction_reading, 0.58).
domain_priors:theater_ratio(honor_violence_legitimacy__contraction_reading, 0.62).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(honor_violence_legitimacy__contraction_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(honor_violence_legitimacy__contraction_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(honor_violence_legitimacy__contraction_reading, theater_ratio, 0.62).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(honor_violence_legitimacy__contraction_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(honor_violence_legitimacy__contraction_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(honor_violence_legitimacy__contraction_reading, tangled_rope).
narrative_ontology:human_readable(honor_violence_legitimacy__contraction_reading, "Aristocratic Honor Code Binding Reputation to Armed Satisfaction").
narrative_ontology:topic_domain(honor_violence_legitimacy__contraction_reading, "historical/sociological/legal").

domain_priors:requires_active_enforcement(honor_violence_legitimacy__contraction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(honor_violence_legitimacy__contraction_reading, '60034299-cc37-4b30-be77-8aa699fa49f9').
narrative_ontology:cs_kernel_codification('60034299-cc37-4b30-be77-8aa699fa49f9', implicit).
narrative_ontology:cs_authority_grounding('60034299-cc37-4b30-be77-8aa699fa49f9', practice).
narrative_ontology:cs_interpretation_layer_present('60034299-cc37-4b30-be77-8aa699fa49f9').
narrative_ontology:cs_reading_relation('60034299-cc37-4b30-be77-8aa699fa49f9', honor_violence_legitimacy__drop_reading, coexists_with).
narrative_ontology:cs_reading_relation('60034299-cc37-4b30-be77-8aa699fa49f9', honor_violence_legitimacy__composite_reading, influences).
narrative_ontology:cs_axiom('60034299-cc37-4b30-be77-8aa699fa49f9', foundational, honor_is_moral_character_not_combat_prowess).
narrative_ontology:cs_axiom_status(honor_is_moral_character_not_combat_prowess, holdable).
narrative_ontology:cs_axiom_grounding('60034299-cc37-4b30-be77-8aa699fa49f9', honor_is_moral_character_not_combat_prowess, deontological).
narrative_ontology:cs_axiom('60034299-cc37-4b30-be77-8aa699fa49f9', secondary, insult_requires_armed_satisfaction).
narrative_ontology:cs_axiom_status(insult_requires_armed_satisfaction, overridden).
narrative_ontology:cs_axiom_grounding('60034299-cc37-4b30-be77-8aa699fa49f9', insult_requires_armed_satisfaction, conventional).
narrative_ontology:cs_reference_frame('60034299-cc37-4b30-be77-8aa699fa49f9', honor_as_moral_character).
narrative_ontology:cs_drift_state('60034299-cc37-4b30-be77-8aa699fa49f9', late_military_honor_jurisdiction, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('60034299-cc37-4b30-be77-8aa699fa49f9', '').
narrative_ontology:cs_kernel_id(honor_violence_legitimacy__contraction_reading, honor_violence_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(honor_violence_legitimacy__contraction_reading, aristocratic_elite).
narrative_ontology:constraint_beneficiary(honor_violence_legitimacy__contraction_reading, sovereign_crown).
narrative_ontology:constraint_victim(honor_violence_legitimacy__contraction_reading, young_aristocratic_officers).
narrative_ontology:constraint_victim(honor_violence_legitimacy__contraction_reading, duelists_families).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Senior noblemen, courtiers, and generals who define what honor requires, sit on the tribunals that rule on challenges, and rarely stand on the ground themselves. Deference, office, and command flow to them; their juniors and clients take the risk. They can reinterpret the code, and eventually do, but while they hold elite standing they cannot opt out of it.
narrative_ontology:constraint_stakeholder(honor_violence_legitimacy__contraction_reading, aristocratic_elite, agenda_setter,
    powerful, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(honor_violence_legitimacy__contraction_reading, aristocratic_elite, beneficiary).

% Issues edicts against dueling, grants pardons, and presides over the legal ritual that follows a fatal encounter. It gains from an armed elite that polices its own reputation, and it loses authority every time its bans are ignored by the officers it commissions. Its position is to hold the right to judge honor without paying the cost of enforcing that judgment.
narrative_ontology:constraint_stakeholder(honor_violence_legitimacy__contraction_reading, sovereign_crown, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(honor_violence_legitimacy__contraction_reading, sovereign_crown, beneficiary).

% Lieutenants, ensigns, and junior gentlemen who must answer a challenge or leave the service and the society that recognizes them. They have the most exposure and the least standing to negotiate terms; the seconds who arrange the encounter are often older men. Refusal ends a career, and compliance may end a life.
narrative_ontology:constraint_stakeholder(honor_violence_legitimacy__contraction_reading, young_aristocratic_officers, payer,
    moderate, biographical, constrained, national).

% Wives, widows, children, and dependents whose standing and income depend on the duelist's compliance and who lose everything when he is killed or maimed. They have no voice in the forum that decides the question and cannot counsel refusal without dishonoring the household.
narrative_ontology:constraint_stakeholder(honor_violence_legitimacy__contraction_reading, duelists_families, payer,
    powerless, biographical, trapped, local).

% Officers' councils that rule on whether a challenge was required and whether a man may remain in the service. Their authority is made of the code they administer, so they formalize what honor demands as the civilian duel becomes ridiculous, and they keep the machinery running longest.
narrative_ontology:constraint_stakeholder(honor_violence_legitimacy__contraction_reading, military_honor_courts, agenda_setter,
    organized, generational, identity_locked, national).

% Churchmen who have condemned the duel for centuries through councils, casuistry, and the refusal of burial, and who are ignored for most of the interval. Their moral vocabulary migrates into nineteenth-century reform leagues and press campaigns, where it finally begins to win.
narrative_ontology:constraint_stakeholder(honor_violence_legitimacy__contraction_reading, clerical_opponents, agenda_setter,
    organized, civilizational, constrained, continental).

% Non-nobles who cannot claim honor at all: an insult gives them no forum, and a nobleman's violence against them requires no exchange of shots. They have no voice in the code's councils, and their commercial and professional reputations develop as a parallel code that eventually displaces the aristocratic one.
narrative_ontology:constraint_stakeholder(honor_violence_legitimacy__contraction_reading, commoners_excluded_from_honor, excluded,
    powerless, biographical, constrained, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Adjudicates reputation among armed men whose standing depended on the credible belief that they would defend it: it produced a public, legible verdict about courage and reliability when courts could not credibly rule on an insult, and it capped feuds by ritualizing satisfaction.
% TRANSFER_FUNCTION: Moves status and deference from the men who risk their lives to the men who administer the code, and moves the adjudication of honor from courts to a private forum; secondarily it transfers life, limb, and family income against the code's stakes.
% ABSENT_VOICES: Commoners and women stand outside the honor forum; the dead cannot testify; the men who refused and vanished from the record leave no archive. They would object that the code is a private war subsidized by the state and paid for by dependents.
% DISAPPEARANCE_RATIONALE: If the honor code's tie between reputation and violence vanished overnight, the aristocratic monopoly on honor jurisdiction, the military honor courts, the ritual of the encounter, and the state's delegation of reputation adjudication would all reorganize; the European officer corps would have to be disciplined on a different basis entirely.
% FOUNDING_PROBLEM: How to keep an armed elite from endless feud and to certify courage and reliability when the state could neither adjudicate insult credibly nor protect reputation by law.
% FOUNDING_PROBLEM_CORROBORATION: The elite attests the problem is still live, since reputation still needs a forum. Churchmen, jurists, and the anti-duel leagues attest from outside the benefiting set that courts and commercial credit now do the work and that the alleged remedy is worse than the problem. The seconds' own code books attest that most encounters were managed to produce honor without injury.
narrative_ontology:disappearance_verdict(honor_violence_legitimacy__contraction_reading, world_rearranges).
narrative_ontology:founding_problem_status(honor_violence_legitimacy__contraction_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(honor_violence_legitimacy__contraction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(honor_violence_legitimacy__contraction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(honor_violence_legitimacy__contraction_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(honor_violence_legitimacy__contraction_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(honor_violence_legitimacy__contraction_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(honor_violence_legitimacy__contraction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is substantial rather than total: the code did settle real questions (who is reliable, who may be trusted with command, how an insult is closed) while concentrating its lethal costs on men who did not write it. Suppression is high because refusal was punished by exclusion from service and society, not by any court. Theater rises from 0.20 to 0.62 across the interval: the later the encounter, the more its terms, distance, and outcome were negotiated in advance by seconds, which is exactly what the contraction reading predicts - a form whose function has drained is kept alive by its ritual. Extractiveness and suppression decline as alternatives (courts, credit, press, apology) become usable. The claimed type is authored independently of these numbers: the dueling-honor complex coordinates a genuine problem and extracts from a different population than it coordinates (juniors and families pay, seniors collect), which is the tangled structure. The late numbers are low because the constraint is dying, not because the claim is wrong - the honor courts of 1900 still cost real careers and lives. The same six time points are used for every metric so that no metric's end-state is silently substituted at an earlier date.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the elite's seat the code is a moral order they administer at no personal risk. From the lieutenant's seat it is a coerced lottery. From the crown's seat it is a delegation it cannot revoke. From the widow's seat it is an income risk with no forum. From the cleric's seat it is a sin that the powerful refuse to stop committing. The engine computes this divergence from the structural data; the story does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   The aristocratic elite collects deference and status while rarely standing on the ground, so it sits near the beneficiary end. The crown is declared a beneficiary - it gets a self-policing officer class - but is overridden toward the middle (d = 0.45 for the institutional atom) because it is partly captured by the code it condemns: monarchs were themselves sensitive to honor, issued pardons, and could not enforce their own edicts. Young officers (constrained) and families (trapped) are targets, with families nearest the full-target end because they have no forum at all. Commoners are excluded rather than targeted: the forum is simply closed to them.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two mislabels. First, it prevents reading the late period as pure theater: the theater ratio does rise, but the military honor courts still impose real costs on real people, so the late constraint is a decaying tangled structure with a genuine residual rather than an empty performance. Second, it prevents reading the whole complex as pure extraction: the coordination function is real, and the men who fought often believed in it. The R5 interview records the founding problem as contested - the elite attests it is live, churchmen and jurists attest it is settled by courts and credit - and a contested status does not trigger the capture flag. The residual military jurisdiction is why the answer is contested rather than dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_disagreement_locus,
    'In kernel honor_violence_legitimacy, is the disagreement between the contraction, drop, and composite readings located in honor''s content or in its price?',
    'Compare the readings'' structural data: if honor''s content is unchanged, the drop reading''s legitimacy-preserving account should fit the late-period evidence equally well; if it changed, the late honor courts should be reinterpreting what honor requires rather than merely pricing duels higher.',
    'If the content is unchanged, this reading collapses into the drop reading and its extractiveness should converge with that reading''s.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_disagreement_locus, conceptual, 'Where the contraction reading''s disagreement with its siblings is located.').

omega_variable(
    external_cost_vs_redefinition,
    'Can the causal weight of state repression, litigation costs, and falling military necessity be separated from the redefinition of honor''s content?',
    'Comparative cases with similar external costs but different conceptual trajectories (Britain versus Germany), together with the sequence of honor-court rulings on what counts as satisfaction.',
    'If external costs dominate, the contraction is an epiphenomenon of the drop and this reading is a cover story for it.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(external_cost_vs_redefinition, empirical, 'Causal separation of external costs from conceptual redefinition.').

omega_variable(
    residual_military_extraction,
    'How much does the residual officer honor jurisdiction of the late interval still extract, and is it theatrical?',
    'Honor-court and court-martial records, injury statistics from academic fencing, and the frequency of enforced resignations.',
    'If low, the late constraint is inertial performance rather than a live structure; if high, the military seat remains a genuine trap for officers.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(residual_military_extraction, empirical, 'Whether the late military remnant is live coercion or residue.').

omega_variable(
    suppression_internalization,
    'Is the honor code''s suppression structural (career, legal, social) or internalized (men genuinely believed refusal was shameful)?',
    'Post-exit trajectories: whether men who left the service for refusing remained ashamed, and whether the code''s grip persisted after the courts stopped enforcing it.',
    'If internalized, legal abolition does not end the constraint and the contraction of honor''s content is the only durable remedy - which is the core claim of this reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_internalization, empirical, 'Structural versus internalized suppression of the honor code.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(honor_violence_legitimacy__contraction_reading, 0, 300).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hono_tr_t0, honor_violence_legitimacy__contraction_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(hono_tr_t60, honor_violence_legitimacy__contraction_reading, theater_ratio, 60, 0.26).
narrative_ontology:measurement(hono_tr_t120, honor_violence_legitimacy__contraction_reading, theater_ratio, 120, 0.32).
narrative_ontology:measurement(hono_tr_t180, honor_violence_legitimacy__contraction_reading, theater_ratio, 180, 0.4).
narrative_ontology:measurement(hono_tr_t240, honor_violence_legitimacy__contraction_reading, theater_ratio, 240, 0.52).
narrative_ontology:measurement(hono_tr_t300, honor_violence_legitimacy__contraction_reading, theater_ratio, 300, 0.62).

% Extraction over time
narrative_ontology:measurement(hono_be_t0, honor_violence_legitimacy__contraction_reading, base_extractiveness, 0, 0.66).
narrative_ontology:measurement(hono_be_t60, honor_violence_legitimacy__contraction_reading, base_extractiveness, 60, 0.68).
narrative_ontology:measurement(hono_be_t120, honor_violence_legitimacy__contraction_reading, base_extractiveness, 120, 0.68).
narrative_ontology:measurement(hono_be_t180, honor_violence_legitimacy__contraction_reading, base_extractiveness, 180, 0.64).
narrative_ontology:measurement(hono_be_t240, honor_violence_legitimacy__contraction_reading, base_extractiveness, 240, 0.58).
narrative_ontology:measurement(hono_be_t300, honor_violence_legitimacy__contraction_reading, base_extractiveness, 300, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(hono_su_t0, honor_violence_legitimacy__contraction_reading, suppression_requirement, 0, 0.72).
narrative_ontology:measurement(hono_su_t60, honor_violence_legitimacy__contraction_reading, suppression_requirement, 60, 0.74).
narrative_ontology:measurement(hono_su_t120, honor_violence_legitimacy__contraction_reading, suppression_requirement, 120, 0.74).
narrative_ontology:measurement(hono_su_t180, honor_violence_legitimacy__contraction_reading, suppression_requirement, 180, 0.7).
narrative_ontology:measurement(hono_su_t240, honor_violence_legitimacy__contraction_reading, suppression_requirement, 240, 0.64).
narrative_ontology:measurement(hono_su_t300, honor_violence_legitimacy__contraction_reading, suppression_requirement, 300, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(honor_violence_legitimacy__contraction_reading, identity_coordination).
narrative_ontology:affects_constraint(honor_violence_legitimacy__contraction_reading, honor_violence_legitimacy__drop_reading).
narrative_ontology:affects_constraint(honor_violence_legitimacy__contraction_reading, honor_violence_legitimacy__composite_reading).

% DUAL FORMULATION NOTE:
% The kernel decomposes into three readings of one commitment: contraction (honor's content changed), drop (external costs), and composite (both). They share a kernel and differ in where they locate the change; each is invariant on its own.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(honor_violence_legitimacy__contraction_reading, institutional, 0.45).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
