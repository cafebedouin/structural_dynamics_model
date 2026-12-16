% ============================================================================
% CONSTRAINT STORY: honor_satisfaction_substrate__practice_decline_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_honor_satisfaction_substrate__practice_decline_reading, []).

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
 *   constraint_id: honor_satisfaction_substrate__practice_decline_reading
 *   human_readable: Honor Satisfaction Substrate (Practice-Decline Reading)
 *   domain: historical_sociology/cultural_anthropology/legal_history
 *
 * SUMMARY:
 *   This story models the honor satisfaction substrate: the standing norm
 *   that an affront must be answered, administered by courts of honor,
 *   seconds, and the opinion of the honor-bearing class, with the duel as its
 *   ultimate procedure. This is the practice-decline reading of the
 *   honor_satisfaction_substrate kernel. It holds that the honor code
 *   persists as a normative substrate and that dueling declined because of
 *   exogenous enforcement: legal prohibition backed by legislatures,
 *   institutional barriers such as office disqualification and military
 *   regulation, and rising opportunity cost for men whose careers could not
 *   survive a challenge. On this reading dueling remains thinkable but
 *   impractical, the code survives in attenuated forms (military courts of
 *   honor, Southern culture of honor, political standing), and the constraint
 *   is coordination under legal pressure rather than a natural fact eroding.
 *   The reading does not claim that the honor code transformed into a dignity
 *   ethic (the cultural-contraction reading) or that exogenous and endogenous
 *   causes operated non-independently (the composite reading); those are
 *   sibling constraints linked in the network.
 *
 * KEY AGENTS:
 *   - honor_bearing_gentry: Primary beneficiary and agenda-setter (powerful/mobile) - holds honor capital and adjudicates satisfaction
 *   - duelist_principals: Primary target (moderate/constrained) - bears the risk of the challenge
 *   - widows_and_dependents: Secondary target (powerless/trapped) - bears the material consequences without standing
 *   - women_of_the_honor_class: Excluded participant (moderate/constrained) - performs the shaming, bears the losses, cannot address the forum
 *   - state_legislatures: Institutional suppressor (institutional/constrained) - enacts prohibition and disqualification
 *   - county_juries_and_judges: Institutional enforcement bottleneck (institutional/identity_locked) - shares honor norms, refuses to convict
 *   - anti_dueling_clergy_and_reformers: Excluded moral entrepreneurs (organized/mobile) - pushes prohibition without standing in the honor tribunal
 *   - military_officer_corps: Secondary beneficiary (organized/constrained) - keeps the code in codified form
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(honor_satisfaction_substrate__practice_decline_reading, 0.36).
domain_priors:suppression_score(honor_satisfaction_substrate__practice_decline_reading, 0.45).
domain_priors:theater_ratio(honor_satisfaction_substrate__practice_decline_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(honor_satisfaction_substrate__practice_decline_reading, extractiveness, 0.36).
narrative_ontology:constraint_metric(honor_satisfaction_substrate__practice_decline_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(honor_satisfaction_substrate__practice_decline_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(honor_satisfaction_substrate__practice_decline_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(honor_satisfaction_substrate__practice_decline_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(honor_satisfaction_substrate__practice_decline_reading, rope).
narrative_ontology:human_readable(honor_satisfaction_substrate__practice_decline_reading, "Honor Satisfaction Substrate (Practice-Decline Reading)").
narrative_ontology:topic_domain(honor_satisfaction_substrate__practice_decline_reading, "historical_sociology/cultural_anthropology/legal_history").

domain_priors:requires_active_enforcement(honor_satisfaction_substrate__practice_decline_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(honor_satisfaction_substrate__practice_decline_reading, 'b3dd20b1-93ad-412f-ad0b-67144fae8935').
narrative_ontology:cs_kernel_codification('b3dd20b1-93ad-412f-ad0b-67144fae8935', distributed).
narrative_ontology:cs_authority_grounding('b3dd20b1-93ad-412f-ad0b-67144fae8935', practice).
narrative_ontology:cs_interpretation_layer_present('b3dd20b1-93ad-412f-ad0b-67144fae8935').
narrative_ontology:cs_reading_relation('b3dd20b1-93ad-412f-ad0b-67144fae8935', honor_satisfaction_substrate__cultural_contraction_reading, coexists_with).
narrative_ontology:cs_reading_relation('b3dd20b1-93ad-412f-ad0b-67144fae8935', honor_satisfaction_substrate__composite_overdetermined_reading, influences).
narrative_ontology:cs_axiom('b3dd20b1-93ad-412f-ad0b-67144fae8935', foundational, honor_norm_persists_without_dueling_practice).
narrative_ontology:cs_axiom_status(honor_norm_persists_without_dueling_practice, holdable).
narrative_ontology:cs_axiom_grounding('b3dd20b1-93ad-412f-ad0b-67144fae8935', honor_norm_persists_without_dueling_practice, empirically_contingent).
narrative_ontology:cs_axiom('b3dd20b1-93ad-412f-ad0b-67144fae8935', foundational, exogenous_suppression_drives_practice_decline).
narrative_ontology:cs_axiom_status(exogenous_suppression_drives_practice_decline, holdable).
narrative_ontology:cs_axiom_grounding('b3dd20b1-93ad-412f-ad0b-67144fae8935', exogenous_suppression_drives_practice_decline, empirically_contingent).
narrative_ontology:cs_reference_frame('b3dd20b1-93ad-412f-ad0b-67144fae8935', honor_satisfaction_normative_substrate).
narrative_ontology:cs_drift_state('b3dd20b1-93ad-412f-ad0b-67144fae8935', post_prohibition_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('b3dd20b1-93ad-412f-ad0b-67144fae8935', '').
narrative_ontology:cs_kernel_id(honor_satisfaction_substrate__practice_decline_reading, honor_satisfaction_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(honor_satisfaction_substrate__practice_decline_reading, honor_bearing_gentry).
narrative_ontology:constraint_beneficiary(honor_satisfaction_substrate__practice_decline_reading, military_officer_corps).
narrative_ontology:constraint_victim(honor_satisfaction_substrate__practice_decline_reading, duelist_principals).
narrative_ontology:constraint_victim(honor_satisfaction_substrate__practice_decline_reading, widows_and_dependents).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets and administers the code: what counts as an affront, whether a challenge is required, who may serve as second, and when a man is declared satisfied. Their standing is exactly what the code protects, and because they sit in judgment they can usually convert a quarrel into a bloodless settlement when it suits them. They can move between capitals and country estates, but leaving the class that recognizes their rank would cost them the thing the code exists to protect.
narrative_ontology:constraint_stakeholder(honor_satisfaction_substrate__practice_decline_reading, honor_bearing_gentry, agenda_setter,
    powerful, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(honor_satisfaction_substrate__practice_decline_reading, honor_bearing_gentry, beneficiary).

% The men actually obliged to answer. An insult obliges them to challenge or accept a challenge, and refusing brands them coward, closing marriage prospects, patronage, and public office. They may apologize if the offense was theirs, leave the region, or stand. Most quarrels end in a negotiated statement, but the ones that do not kill or maim young men who often have little property and everything to prove.
narrative_ontology:constraint_stakeholder(honor_satisfaction_substrate__practice_decline_reading, duelist_principals, payer,
    moderate, biographical, constrained, regional).

% Households that lose a provider, a patron, or a name to a challenge. They have no standing in the forum that decides whether a duel is required and cannot contest the settlement that seconds negotiate. Their circumstances are decided in a room they cannot enter, and the honor they inherit is the only compensation on offer.
narrative_ontology:constraint_stakeholder(honor_satisfaction_substrate__practice_decline_reading, widows_and_dependents, payer,
    powerless, generational, trapped, local).

% Carry and enforce the code from outside the forum: a woman's reputation is bound to her household's honor, she is expected to shame cowardice and to withdraw from a man who refuses, and she loses husbands, sons, and brothers to a procedure she cannot address. She can leave the circle by marriage, migration, or religious withdrawal, at the cost of the standing the circle alone confers.
narrative_ontology:constraint_stakeholder(honor_satisfaction_substrate__practice_decline_reading, women_of_the_honor_class, excluded,
    moderate, generational, constrained, regional).

% Enact statutes against challenging and fighting, disqualify duelists from office, and sometimes bar them from juries or public employment. They depend on honor-bound electorates and on local officials who share the code, so enforcement is selective and often symbolic; legislators themselves have fought duels. They can legislate for other jurisdictions, defer to local practice, or tighten enforcement when juries and opinion shift.
narrative_ontology:constraint_stakeholder(honor_satisfaction_substrate__practice_decline_reading, state_legislatures, agenda_setter,
    institutional, generational, constrained, national).

% Try the rare prosecutions that follow a fatal affair. Jurors come from the same honor-bearing class as the defendant, and to convict a man for answering an affront is to dishonor themselves; they acquit, convict on a lesser charge, or recommend mercy, and judges who share the culture impose symbolic penalties. Their standing depends on not being the man who hanged a gentleman for a duel, which binds them to the code they are asked to enforce against.
narrative_ontology:constraint_stakeholder(honor_satisfaction_substrate__practice_decline_reading, county_juries_and_judges, agenda_setter,
    institutional, generational, identity_locked, regional).

% Ministers, Quakers, and moral societies who press legislatures to outlaw challenges, circulate tracts, refuse communion to duelists, and publish the death toll. They are heard in politics and in print but not in the forum that decides honor: their judgment on a point of honor carries no weight with seconds or courts of honor, and clergy who decline to fight are themselves held in contempt. They organize across denominations and regions, but they cannot sit in the tribunal.
narrative_ontology:constraint_stakeholder(honor_satisfaction_substrate__practice_decline_reading, anti_dueling_clergy_and_reformers, excluded,
    organized, generational, mobile, national).

% Keep a codified version of the code: councils of honor, courts-martial for conduct unbecoming, and the expectation that certain charges be answered in person. The system protects their professional standing and regulates admission to the officer caste; an officer can resign, but not without losing career, pension, and often social position.
narrative_ontology:constraint_stakeholder(honor_satisfaction_substrate__practice_decline_reading, military_officer_corps, beneficiary,
    organized, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(honor_satisfaction_substrate__practice_decline_reading, diffuse).
narrative_ontology:fixing_cost_class(honor_satisfaction_substrate__practice_decline_reading, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared reputation ledger and a dispute-settlement procedure among honor-bearing men where the state cannot reliably adjudicate insult, injury, or credit: a man who answers an affront has posted a costly signal that third parties such as creditors, allies, and marriage partners can rely on, and seconds negotiate most settlements without violence.
% TRANSFER_FUNCTION: Moves status and risk. The affronted man's claim to standing is converted into a public performance of willingness to risk his life; the community receives a visible signal of its members' reliability; principals bear the risk and their households bear the material loss. No seat receives the dead man's loss as a transfer.
% ABSENT_VOICES: Women of the honor class, who bear the consequences and perform the shaming but cannot address the forum; servants, laborers, and the poor, who fall outside the honor class or are drawn into its quarrels without its protection; enslaved people in the Southern variant, whose exclusion is part of what the honor code constitutes; clergy and Quakers, who object but are heard as cowards.
% DISAPPEARANCE_RATIONALE: If the substrate vanished overnight, military discipline and the officer caste would have to be rebuilt on a different basis, Southern social hierarchy and political standing would reorganize, and the informal reputation order that the state and the market still lean on would have to be replaced by something else. The duel itself would barely be missed; the settlement machinery would be.
% FOUNDING_PROBLEM: How to secure reputation, deter insult, and settle disputes among elites in a polity that has neither a reliable monopoly on violence nor a trusted adjudicator for questions of standing and credit.
% FOUNDING_PROBLEM_CORROBORATION: Anti-dueling clergy and the legislators who repeatedly criminalized challenges attest the founding problem was real, and they are outside the honor class's rents; legal historians of the American South and of the German officer corps attest that the substrate persisted long after prohibition. Nobody outside the honor class attests that it is still the best answer: reformers attested the opposite from the nineteenth century on, which is why the status is contested rather than live. The participants' own courts of honor attest persistence, but they are beneficiaries and their testimony is not independent.
narrative_ontology:disappearance_verdict(honor_satisfaction_substrate__practice_decline_reading, world_rearranges).
narrative_ontology:founding_problem_status(honor_satisfaction_substrate__practice_decline_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(honor_satisfaction_substrate__practice_decline_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(honor_satisfaction_substrate__practice_decline_reading, 'none', 1).
narrative_ontology:epsilon_provenance(honor_satisfaction_substrate__practice_decline_reading, 0.36, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(honor_satisfaction_substrate__practice_decline_reading_tests).
:- end_tests(honor_satisfaction_substrate__practice_decline_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored independently of the rope claim. Extraction (0.36) is moderate rather than negligible: the substrate imposes real risk on the men it governs and material loss on households, and it is not higher because most quarrels were settled by seconds and participants received a genuine reputation service. Suppression (0.45) is the honor class's social coercion rather than physical force; refusal cost standing, but exit existed (religion, migration, withdrawal), which keeps it below the level of a closed trap. Theater (0.42) rises across the interval: courts of honor multiply the paperwork of satisfaction and the ritual of the affair while actual fighting declines, which is what a persisting substrate with a declining practice should look like. Accessibility collapse (0.45) is partial. Resistance (0.5) is the organized anti-dueling movement plus the state's prohibition. The measurement grid is shared across all three series (0, 50, 100, 150, 200, 250, 300) so no metric is sampled on a different clock: extraction drifts down, theater rises, suppression humps around the era of legal prohibition and then decays. Coordination type is declared identity_coordination because the honor code coordinates membership and reputation claims against evolving criteria; that is a structural description of what the code does, not an identity narrative offered as cover for extraction. The receipt surface is authored as diffuse: the honor good is a club good that exists only in collective recognition, and no seat receives the dead man's risk as a transfer; the gentry's advantage is in risk-bearing, not in receipt. Fixing cost is classed cheap because the lethal practice was ended at a cost the states could bear relative to the benefit, which is why exogenous enforcement eventually succeeded; the substrate itself was never the target and its persistence is not a failed fix.
 *
 * PERSPECTIVAL GAP:
 *   From the gentry's seat the code is a working institution they administer, and an affront is a matter to be settled well. From the principals' seat the same code is an obligation that can kill them. From the dependents' seat it is an unaccountable risk to a household. From the jurors' seat it is the thing that makes convicting a gentleman unthinkable. The engine computes these seats separately from the declared structure; the divergence is the point, not an error.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where the constraint's operation protects standing and reduces risk: the gentry (who adjudicate and can usually settle without fighting) and the officer corps (who keep a codified version that regulates their caste). Payers are declared where the risk and the material cost land: principals (who must answer or be ruined) and dependents (who bear the losses without standing). Excluded seats (women of the honor class, reform clergy) are structurally present but cannot address the forum. The institutional seats are constrained rather than free: legislators depend on honor-bound electorates, and jurors are identity-bound to the code they are asked to enforce against. No directionality override is authored: the beneficiary and victim declarations plus exit options already place the seats, and the jurors' identity lock is declared directly in their exit options rather than corrected afterward.
 *
 * MANDATROPHY ANALYSIS:
 *   The question is whether the substrate's mandate outlived its function. This reading says no: the substrate persists because it still coordinates reputation and settlement in the domains where state adjudication is thin (military discipline, Southern social order), while the dueling practice was suppressed. The R5 mismatch test reads founding_problem_status against disappearance_verdict: contested against world_rearranges fires no capture flag, which is right for this reading, since the substrate is maintained because it still does work rather than because a dead mandate is being theatrically kept alive. A dead status with a world_rearranges verdict would instead flag a zombie arrangement. base_properties.mandatrophy_resolved is deliberately not declared: the R5 interview supersedes it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between readings of the honor_satisfaction_substrate kernel located?',
    'Compare the three readings'' structural data: this reading locates the change in the practice under exogenous suppression, the cultural-contraction reading locates it in the honor code''s foundational transformation, and the composite reading locates it in non-independent multiple pathways.',
    'If the substrate transformed (contraction), this reading''s persistence claim is wrong and its extractiveness is understated; if only the practice was suppressed, the contraction reading overstates the normative change.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'One reading of the honor_satisfaction_substrate kernel (practice_decline_reading); siblings are cultural_contraction_reading and composite_overdetermined_reading; the disagreement is located on whether the persisting substrate or the transforming code is the object that declined.').

omega_variable(
    exogenous_endogenous_attribution,
    'Was the decline of dueling driven by legal and institutional suppression, or by an independent change in the honor code''s normative authority?',
    'Jurisdictional comparison: dueling persisted longest where legal enforcement was weakest (the American South, the German officer corps) despite shared normative shifts, and declined first where juries and legislatures enforced prohibition.',
    'If exogenous enforcement explains the decline, this reading''s claim holds and the substrate is coordination that persisted; if normative change did independent work, the composite reading is favored.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exogenous_endogenous_attribution, empirical, 'Attribution of dueling''s decline between exogenous suppression and endogenous delegitimation.').

omega_variable(
    suppression_decomposition,
    'How much of the measured suppression is the honor code''s own social sanction versus the state''s legal coercion?',
    'Separate the series: statutory intensity (bans, office disqualification) against social sanction measured by challenge rates, court-of-honor caseloads, and ostracism records.',
    'If most suppression is state coercion, the constraint''s own coercive force is lower than the combined series suggests; if honor''s sanction dominates, the substrate is more coercive than a coordination reading implies.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(suppression_decomposition, empirical, 'Decomposition ambiguity in the suppression series.').

omega_variable(
    substrate_coordination_versus_hybrid_extraction,
    'Is the honor substrate pure coordination with incidental costs, or a hybrid that coordinates the honor class while extracting from principals and dependents?',
    'Distributional accounting: compare honor gains by rank with the risk borne by young and poor principals and the material losses of dependents.',
    'If extraction is asymmetric, the constraint is a hybrid rather than pure coordination, and the rope claim understates the payer seats'' position.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(substrate_coordination_versus_hybrid_extraction, conceptual, 'Whether the substrate is coordination or coordination-plus-extraction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(honor_satisfaction_substrate__practice_decline_reading, 0, 300).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hono_tr_t0, honor_satisfaction_substrate__practice_decline_reading, theater_ratio, 0, 0.14).
narrative_ontology:measurement(hono_tr_t50, honor_satisfaction_substrate__practice_decline_reading, theater_ratio, 50, 0.17).
narrative_ontology:measurement(hono_tr_t100, honor_satisfaction_substrate__practice_decline_reading, theater_ratio, 100, 0.21).
narrative_ontology:measurement(hono_tr_t150, honor_satisfaction_substrate__practice_decline_reading, theater_ratio, 150, 0.26).
narrative_ontology:measurement(hono_tr_t200, honor_satisfaction_substrate__practice_decline_reading, theater_ratio, 200, 0.32).
narrative_ontology:measurement(hono_tr_t250, honor_satisfaction_substrate__practice_decline_reading, theater_ratio, 250, 0.38).
narrative_ontology:measurement(hono_tr_t300, honor_satisfaction_substrate__practice_decline_reading, theater_ratio, 300, 0.42).

% Extraction over time
narrative_ontology:measurement(hono_be_t0, honor_satisfaction_substrate__practice_decline_reading, base_extractiveness, 0, 0.52).
narrative_ontology:measurement(hono_be_t50, honor_satisfaction_substrate__practice_decline_reading, base_extractiveness, 50, 0.55).
narrative_ontology:measurement(hono_be_t100, honor_satisfaction_substrate__practice_decline_reading, base_extractiveness, 100, 0.5).
narrative_ontology:measurement(hono_be_t150, honor_satisfaction_substrate__practice_decline_reading, base_extractiveness, 150, 0.48).
narrative_ontology:measurement(hono_be_t200, honor_satisfaction_substrate__practice_decline_reading, base_extractiveness, 200, 0.45).
narrative_ontology:measurement(hono_be_t250, honor_satisfaction_substrate__practice_decline_reading, base_extractiveness, 250, 0.4).
narrative_ontology:measurement(hono_be_t300, honor_satisfaction_substrate__practice_decline_reading, base_extractiveness, 300, 0.36).

% Suppression requirement over time
narrative_ontology:measurement(hono_su_t0, honor_satisfaction_substrate__practice_decline_reading, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(hono_su_t50, honor_satisfaction_substrate__practice_decline_reading, suppression_requirement, 50, 0.53).
narrative_ontology:measurement(hono_su_t100, honor_satisfaction_substrate__practice_decline_reading, suppression_requirement, 100, 0.6).
narrative_ontology:measurement(hono_su_t150, honor_satisfaction_substrate__practice_decline_reading, suppression_requirement, 150, 0.66).
narrative_ontology:measurement(hono_su_t200, honor_satisfaction_substrate__practice_decline_reading, suppression_requirement, 200, 0.7).
narrative_ontology:measurement(hono_su_t250, honor_satisfaction_substrate__practice_decline_reading, suppression_requirement, 250, 0.6).
narrative_ontology:measurement(hono_su_t300, honor_satisfaction_substrate__practice_decline_reading, suppression_requirement, 300, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(honor_satisfaction_substrate__practice_decline_reading, identity_coordination).
narrative_ontology:affects_constraint(honor_satisfaction_substrate__practice_decline_reading, honor_satisfaction_substrate__cultural_contraction_reading).
narrative_ontology:affects_constraint(honor_satisfaction_substrate__practice_decline_reading, honor_satisfaction_substrate__composite_overdetermined_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the honor_satisfaction_substrate kernel. This reading (practice_decline) asserts the substrate persisted and the dueling practice declined under exogenous enforcement; the cultural-contraction reading asserts the honor code itself transformed toward a dignity ethic; the composite reading asserts both pathways operated non-independently. They are separate constraints because each locates the change differently, which shifts the beneficiary and victim structure and the extractiveness of the arrangement under contest. They share the kernel, not the constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
