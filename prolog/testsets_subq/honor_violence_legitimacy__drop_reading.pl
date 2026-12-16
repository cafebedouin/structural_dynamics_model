% ============================================================================
% CONSTRAINT STORY: honor_violence_legitimacy__drop_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_honor_violence_legitimacy__drop_reading, []).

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
 *   constraint_id: honor_violence_legitimacy__drop_reading
 *   human_readable: Gentlemanly Dueling Honor Code (Drop Reading: Legitimacy Held, Practice Attenuated by Cost)
 *   domain: historical_sociology/legal_anthropology
 *
 * SUMMARY:
 *   Dueling is the paradigm case of a norm whose legitimacy and whose
 *   frequency diverge. The kernel honor_violence_legitimacy asks whether
 *   violence is a legitimate honor mechanism; it decomposes into three linked
 *   readings of one referent, the standing dueling-honor arrangement. This
 *   story is drop_reading: the gentlemanly code that demanded satisfaction
 *   remained authoritative in the class that upheld it, while the practice
 *   became rare because the external costs of fighting rose. Criminal
 *   prosecution (killings in duels were legally murder), political scandal
 *   (Canning and Castlereagh both left office after their 1809 duel), press
 *   exposure, army discipline, and moral campaigns all raised the price of an
 *   affair without repealing the code. The contraction reading instead
 *   locates the change in honor's content (violence redefined as
 *   dishonorable), and the composite reading holds both mechanisms. Because
 *   the three share a referent but differ in mechanism, they author different
 *   epsilon for the same arrangement: contraction treats the late dueling
 *   form as increasingly empty of honor function, composite splits the
 *   difference, and this reading keeps the honor function intact and prices
 *   the change on the cost side, authoring a moderately extractive epsilon
 *   (0.62) for an arrangement that still delivered real reputation protection
 *   while killing real men. The interval indexes roughly 1760-1900.
 *
 * KEY AGENTS:
 *   - established_gentry: primary beneficiary (powerful/mobile) - collects the reputation trust the code produces
 *   - dueling_principals: primary target (moderate/constrained) - bears bodily and legal risk
 *   - duelists_families: secondary target (powerless/trapped) - bears household loss without a seat
 *   - honor_tribunal_arbiters: agenda setter (organized/constrained) - administers satisfaction
 *   - legal_authorities: rival agenda setter (institutional/arbitrage) - sets the cost structure
 *   - anti_dueling_reformers: excluded (moderate/constrained) - raises reputational cost without adjudicating
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(honor_violence_legitimacy__drop_reading, 0.62).
domain_priors:suppression_score(honor_violence_legitimacy__drop_reading, 0.72).
domain_priors:theater_ratio(honor_violence_legitimacy__drop_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(honor_violence_legitimacy__drop_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(honor_violence_legitimacy__drop_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(honor_violence_legitimacy__drop_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(honor_violence_legitimacy__drop_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(honor_violence_legitimacy__drop_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(honor_violence_legitimacy__drop_reading, tangled_rope).
narrative_ontology:human_readable(honor_violence_legitimacy__drop_reading, "Gentlemanly Dueling Honor Code (Drop Reading: Legitimacy Held, Practice Attenuated by Cost)").
narrative_ontology:topic_domain(honor_violence_legitimacy__drop_reading, "historical_sociology/legal_anthropology").

domain_priors:requires_active_enforcement(honor_violence_legitimacy__drop_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(honor_violence_legitimacy__drop_reading, '3284ea15-ed39-4d59-bf51-4160e97d2d37').
narrative_ontology:cs_kernel_codification('3284ea15-ed39-4d59-bf51-4160e97d2d37', formalized).
narrative_ontology:cs_authority_grounding('3284ea15-ed39-4d59-bf51-4160e97d2d37', practice).
narrative_ontology:cs_interpretation_layer_present('3284ea15-ed39-4d59-bf51-4160e97d2d37').
narrative_ontology:cs_reading_relation('3284ea15-ed39-4d59-bf51-4160e97d2d37', honor_violence_legitimacy__contraction_reading, influences).
narrative_ontology:cs_reading_relation('3284ea15-ed39-4d59-bf51-4160e97d2d37', honor_violence_legitimacy__composite_reading, coexists_with).
narrative_ontology:cs_axiom('3284ea15-ed39-4d59-bf51-4160e97d2d37', foundational, honor_legitimacy_outlives_duel_frequency).
narrative_ontology:cs_axiom_status(honor_legitimacy_outlives_duel_frequency, holdable).
narrative_ontology:cs_axiom_grounding('3284ea15-ed39-4d59-bf51-4160e97d2d37', honor_legitimacy_outlives_duel_frequency, empirically_contingent).
narrative_ontology:cs_axiom('3284ea15-ed39-4d59-bf51-4160e97d2d37', secondary, external_cost_explains_duel_attenuation).
narrative_ontology:cs_axiom_status(external_cost_explains_duel_attenuation, holdable).
narrative_ontology:cs_axiom_grounding('3284ea15-ed39-4d59-bf51-4160e97d2d37', external_cost_explains_duel_attenuation, instrumental).
narrative_ontology:cs_reference_frame('3284ea15-ed39-4d59-bf51-4160e97d2d37', honor_community_adjudication).
narrative_ontology:cs_drift_state('3284ea15-ed39-4d59-bf51-4160e97d2d37', late_nineteenth_century, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('3284ea15-ed39-4d59-bf51-4160e97d2d37', '').
narrative_ontology:cs_kernel_id(honor_violence_legitimacy__drop_reading, honor_violence_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(honor_violence_legitimacy__drop_reading, established_gentry).
narrative_ontology:constraint_victim(honor_violence_legitimacy__drop_reading, dueling_principals).
narrative_ontology:constraint_victim(honor_violence_legitimacy__drop_reading, duelists_families).
narrative_ontology:constraint_vindicates(honor_violence_legitimacy__drop_reading, honor_as_credible_collateral).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The class whose standing the code underwrites. Its members transact on reputation: credit, marriage, office, and army command all rest on the class's recognition that a gentleman will answer an affront. Most of them never fight; they sit as the audience and the tribunal, and they collect the trust the code produces. A member can withdraw to private life, but he leaves the class's best currency behind.
narrative_ontology:constraint_stakeholder(honor_violence_legitimacy__drop_reading, established_gentry, beneficiary,
    powerful, generational, mobile, national).

% Gentlemen who have been affronted and must issue or accept a challenge to stay in good standing. They bear the bodily risk, the legal exposure (a fatal wound is legally murder), and press scrutiny. Refusal is possible but reads as cowardice; the practical exits are a negotiated apology, a bloodless affair, or withdrawal from public life. The same code that protects their standing is the one that may kill them.
narrative_ontology:constraint_stakeholder(honor_violence_legitimacy__drop_reading, dueling_principals, payer,
    moderate, biographical, constrained, national).

% Wives, children, and dependents whose security is tied to the duelist's standing and survival. They inherit the consequences of a challenge they cannot prevent: widowhood, exile, or the loss of the reputation income the household depends on. Their objections reach the code only through the man who might listen to them.
narrative_ontology:constraint_stakeholder(honor_violence_legitimacy__drop_reading, duelists_families, payer,
    powerless, biographical, trapped, local).

% Seconds, senior gentlemen, and officers of the honor courts who decide whether a challenge lies, negotiate its terms, judge whether satisfaction has been given, and circulate findings. They administer the code's machinery and hold its interpretive authority; their own standing depends on enforcing it credibly. They can soften a quarrel into an apology, but they cannot declare the code void.
narrative_ontology:constraint_stakeholder(honor_violence_legitimacy__drop_reading, honor_tribunal_arbiters, agenda_setter,
    organized, generational, constrained, national).

% Judges, juries, and prosecutors bound to treat a killing in a duel as murder, while juries drawn from the same class convict of manslaughter or acquit; the 1838 Cardigan trial ended in acquittal on a technicality after a shooting. They can escalate prosecutions after a scandal or let the code police itself. Their enforcement is selective, so the threat of the law functions as a price on dueling rather than a prohibition.
narrative_ontology:constraint_stakeholder(honor_violence_legitimacy__drop_reading, legal_authorities, agenda_setter,
    institutional, generational, arbitrage, national).

% Clergy, moral societies, and women petitioners who preach, publish, and organize against the practice, arguing from murder and widowhood. They raise the reputational cost of fighting, but they are not seated where the decision whether a challenge lies is made; their case enters only through a gentleman's conscience or political interest.
narrative_ontology:constraint_stakeholder(honor_violence_legitimacy__drop_reading, anti_dueling_reformers, excluded,
    moderate, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(honor_violence_legitimacy__drop_reading, established_gentry).
narrative_ontology:fixing_cost_class(honor_violence_legitimacy__drop_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates elite reputation in a society where the state cannot yet enforce credit, political promises, and military discipline: a gentleman's willingness to risk death makes his word collateral, and the class's shared judgment of satisfaction settles insults without courts.
% TRANSFER_FUNCTION: Moves standing and risk: recognition and credit flow to the gentleman who answers an affront, while bodily risk, legal jeopardy, and household security flow away from him and his family; the gentry and the honor tribunal capture the trust the code produces.
% ABSENT_VOICES: Household dependents, women, servants, and the lower orders bear the consequences but sit outside the tribunal; anti-dueling clergy and moral societies speak without adjudicating. Their objections enter only through the conscience or political interest of a gentleman.
% DISAPPEARANCE_RATIONALE: Honor is the collateral behind credit, office, marriage, and command in this period; if the code vanished overnight those transactions would lose their enforcement technology until courts, markets, and professional reputation substituted. The gentry's standing, the arbiters' authority, and the duelists' obligations would all be reorganized.
% FOUNDING_PROBLEM: How can a gentleman make his promises credible and settle an insult without a court, in a society where centralized adjudication is weak and reputation is the main asset?
% FOUNDING_PROBLEM_CORROBORATION: The class's own seats (dueling manuals, honor courts) attest the problem remained live; outside the benefiting parties, the prosecuting state attests that law had partly absorbed it, anti-dueling clergy attest it had become a moral rather than a necessary one, and liberal critics attest honor had become a residual ritual. Frequency data attest the practice fell while the manuals kept circulating.
narrative_ontology:disappearance_verdict(honor_violence_legitimacy__drop_reading, world_rearranges).
narrative_ontology:founding_problem_status(honor_violence_legitimacy__drop_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(honor_violence_legitimacy__drop_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(honor_violence_legitimacy__drop_reading, 'none', 1).
narrative_ontology:epsilon_provenance(honor_violence_legitimacy__drop_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(honor_violence_legitimacy__drop_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(honor_violence_legitimacy__drop_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(honor_violence_legitimacy__drop_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is 0.62: the code transfers risk and legal jeopardy from the class's reputation account onto individual men and their households. It is not near-pure extraction because the same code delivers the reputation protection that makes the risk rational from inside. Suppression is 0.72: the compulsion is social rather than physical, but refusal is read as cowardice and closes office, marriage, and command. Theater is 0.48: by the later period many affairs were negotiated to bloodless outcomes, honor courts absorbed disputes, and the German Mensur ritualized risk; the series rises as practice becomes rarer and more formal. Accessibility collapse is 0.42: apology, arbitration, litigation, courts of honor, and withdrawal were known and used, but the code made them hard to see as honorable. Resistance is 0.55: clergy, moral societies, women, prosecutors, and some officers fought the practice, and individual men refused, but resistance never removed the code; cost did the work. The measurement series run on one shared time grid and track per-affair intensity: aggregate extraction falls with frequency while per-affair cost rises, which is the drop reading's signature.
 *
 * PERSPECTIVAL GAP:
 *   From the gentry's seat the code is a trust technology and its decline a loss of discipline; from the principal's seat the same code is a compulsion that may kill him; from the household's seat it is pure cost with no voice; from the tribunal's seat it is an office whose authority depends on credible enforcement; from the state's seat it is a rival jurisdiction whose killings must be both punished and excused. The engine computes per-seat classifications from this structural data; the authored claim does not adjudicate the divergence.
 *
 * DIRECTIONALITY LOGIC:
 *   established_gentry sits at the beneficiary end: the code subsidizes its reputation with other men's risk. dueling_principals and duelists_families sit toward the target end, the families nearer full-target because they are trapped and voiceless. The tribunal arbiters administer the code and collect deference, so they sit near the beneficiary side despite bearing enforcement burdens. The legal authorities are structurally ambivalent (same class as the duelists, selectively enforcing), so their directionality derives near symmetric; no override is authored because the beneficiary/victim declarations already carry the asymmetry this story turns on.
 *
 * MANDATROPHY ANALYSIS:
 *   The drop reading is the anti-mandatrophy reading of this kernel: it asserts that the mandate remained live while the practice declined, so the decline must not be misread as the function having died. The R5 answers are consistent with that: founding_problem_status live and disappearance_verdict world_rearranges, so no capture/zombie mismatch is flagged. The receipt surface records gains accruing to established_gentry and fixing cost as prohibitive: no seat could remove the code while honor had no substitute, which is why the outcome was attenuation rather than abolition. The contraction reading would populate the same fields differently, since it holds that the mandate itself was redefined.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment_structure,
    'This constraint is one reading (drop_reading) of the honor_violence_legitimacy kernel: is the decline of dueling located in the cost term, with legitimacy held fixed, or in the meaning of honor itself?',
    'Compare independent duel-frequency series against contemporaneous statements of honor''s content (manuals, sermons, honor-court rulings, literature) in the same jurisdictions; a frequency collapse with stable normative content supports the drop reading, while a normative shift preceding the collapse supports contraction.',
    'If the meaning shifted first, this story''s legitimacy atom would move and the seat classifications would describe a decaying rather than a continuing honor structure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment_structure, conceptual, 'Records the reading commitment for the honor_violence_legitimacy kernel and locates the disagreement at the legitimacy-versus-cost mechanism.').

omega_variable(
    external_cost_sufficiency,
    'Were external costs (prosecution, political scandal, press ridicule, army discipline, moral campaigns) sufficient to explain the frequency decline without any change in honor''s perceived legitimacy?',
    'Jurisdiction-by-jurisdiction comparison: where enforcement and political costs rose sharply, did frequency fall earlier than where they did not (Britain versus France versus Germany)? Did stated honor norms stay constant over the same period?',
    'If cost rises do not track frequency declines, the drop reading is incomplete and the contraction or composite reading gains support.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(external_cost_sufficiency, empirical, 'Whether external costs alone explain the attenuation of dueling.').

omega_variable(
    legitimacy_measurement_basis,
    'Is legitimacy measured by stated norms (manuals, honor-court jurisdiction, army regulations) or inferred from practice frequency?',
    'Independent coding of normative sources against behavioral sources; if normative sources keep treating satisfaction as obligatory while behavior falls, legitimacy and frequency dissociate as this reading claims.',
    'If legitimacy is only inferred from behavior, the drop reading is unfalsifiable and collapses into the contraction reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(legitimacy_measurement_basis, conceptual, 'Whether the legitimacy held fixed in this reading is independently measurable from practice.').

omega_variable(
    theater_versus_risk,
    'As duels became rarer, did they become more theatrical (bloodless affairs, courts of honor) rather than genuinely risk-bearing?',
    'Medical and press records of wounds per affair across periods and jurisdictions, plus coding of satisfaction outcomes.',
    'Rising theater would indicate the code''s function atrophying while legitimacy persisted, moving the constraint toward a piton-like profile; stable lethality would keep it at the authored tangled-rope profile.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(theater_versus_risk, empirical, 'Whether late dueling was performative satisfaction or continued risk-bearing.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(honor_violence_legitimacy__drop_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hono_tr_t0, honor_violence_legitimacy__drop_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(hono_tr_t20, honor_violence_legitimacy__drop_reading, theater_ratio, 20, 0.26).
narrative_ontology:measurement(hono_tr_t40, honor_violence_legitimacy__drop_reading, theater_ratio, 40, 0.32).
narrative_ontology:measurement(hono_tr_t60, honor_violence_legitimacy__drop_reading, theater_ratio, 60, 0.38).
narrative_ontology:measurement(hono_tr_t80, honor_violence_legitimacy__drop_reading, theater_ratio, 80, 0.44).
narrative_ontology:measurement(hono_tr_t100, honor_violence_legitimacy__drop_reading, theater_ratio, 100, 0.48).

% Extraction over time
narrative_ontology:measurement(hono_be_t0, honor_violence_legitimacy__drop_reading, base_extractiveness, 0, 0.48).
narrative_ontology:measurement(hono_be_t20, honor_violence_legitimacy__drop_reading, base_extractiveness, 20, 0.51).
narrative_ontology:measurement(hono_be_t40, honor_violence_legitimacy__drop_reading, base_extractiveness, 40, 0.54).
narrative_ontology:measurement(hono_be_t60, honor_violence_legitimacy__drop_reading, base_extractiveness, 60, 0.57).
narrative_ontology:measurement(hono_be_t80, honor_violence_legitimacy__drop_reading, base_extractiveness, 80, 0.6).
narrative_ontology:measurement(hono_be_t100, honor_violence_legitimacy__drop_reading, base_extractiveness, 100, 0.62).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(honor_violence_legitimacy__drop_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(honor_violence_legitimacy__drop_reading, identity_coordination).
narrative_ontology:affects_constraint(honor_violence_legitimacy__drop_reading, honor_violence_legitimacy__contraction_reading).
narrative_ontology:affects_constraint(honor_violence_legitimacy__drop_reading, honor_violence_legitimacy__composite_reading).

% DUAL FORMULATION NOTE:
% Constraint family: honor_violence_legitimacy decomposes into drop_reading, contraction_reading, and composite_reading, all linked here. This reading's cost-side evidence is one input to the composite account.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
