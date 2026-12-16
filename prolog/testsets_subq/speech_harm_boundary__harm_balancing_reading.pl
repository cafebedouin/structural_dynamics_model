% ============================================================================
% CONSTRAINT STORY: speech_harm_boundary__harm_balancing_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_speech_harm_boundary__harm_balancing_reading, []).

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
 *   constraint_id: speech_harm_boundary__harm_balancing_reading
 *   human_readable: Speech/Harm Boundary: Harm-Balancing Reading (Presumptive Protection, Proportionate Override)
 *   domain: constitutional_law/political_philosophy/communication_ethics
 *
 * SUMMARY:
 *   The harm-balancing reading is the constitutional doctrine under which
 *   speech is presumptively protected but the presumption is rebuttable by
 *   demonstrated harm, with any restriction required to be proportionate. It
 *   is one reading of the speech_harm_boundary kernel, and the reading that
 *   produced the modern proportionality apparatus (strict scrutiny, Oakes,
 *   necessity and least-restrictive-means) and the broader unprotected
 *   categories (hate speech, group libel, harassment). Its central structure
 *   is a burden: the claimant must demonstrate harm, the state must show the
 *   restriction fits, and the court must decide whether it is necessary and
 *   proportionate. The reading is not a single statute but a family of
 *   doctrinal tests applied by courts, legislatures, and now platforms.
 *
 * KEY AGENTS:
 *   - constitutional_court: Primary administrator (institutional/constrained) â draws the boundary
 *   - legislature: Agenda setter (institutional/constrained) â writes the speech codes
 *   - harm_claimants: Primary beneficiary (moderate/constrained) â receives the remedy
 *   - restricted_speakers: Primary target (moderate/constrained) â bears sanctions and chill
 *   - marginalized_speakers: Target (powerless/identity_locked) â bears the boundary's asymmetry
 *   - journalists_and_publishers: Target (organized/constrained) â bears liability exposure
 *   - digital_platforms: Inter-institutional agenda setter (institutional/arbitrage) â administers private speech norms
 *   - unrepresented_harm_claimants: Excluded (powerless/trapped) â the remedy does not reach them
 *   - international_human_rights_bodies: Analytical observer (institutional/analytical) â monitors compliance
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(speech_harm_boundary__harm_balancing_reading, 0.44).
domain_priors:suppression_score(speech_harm_boundary__harm_balancing_reading, 0.5).
domain_priors:theater_ratio(speech_harm_boundary__harm_balancing_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(speech_harm_boundary__harm_balancing_reading, extractiveness, 0.44).
narrative_ontology:constraint_metric(speech_harm_boundary__harm_balancing_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(speech_harm_boundary__harm_balancing_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(speech_harm_boundary__harm_balancing_reading, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(speech_harm_boundary__harm_balancing_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(speech_harm_boundary__harm_balancing_reading, tangled_rope).
narrative_ontology:human_readable(speech_harm_boundary__harm_balancing_reading, "Speech/Harm Boundary: Harm-Balancing Reading (Presumptive Protection, Proportionate Override)").
narrative_ontology:topic_domain(speech_harm_boundary__harm_balancing_reading, "constitutional_law/political_philosophy/communication_ethics").

domain_priors:requires_active_enforcement(speech_harm_boundary__harm_balancing_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(speech_harm_boundary__harm_balancing_reading, '5ed5ede2-5064-4e81-a5f4-d0582177599a').
narrative_ontology:cs_kernel_codification('5ed5ede2-5064-4e81-a5f4-d0582177599a', formalized).
narrative_ontology:cs_authority_grounding('5ed5ede2-5064-4e81-a5f4-d0582177599a', lineage).
narrative_ontology:cs_interpretation_layer_present('5ed5ede2-5064-4e81-a5f4-d0582177599a').
narrative_ontology:cs_reading_relation('5ed5ede2-5064-4e81-a5f4-d0582177599a', speech_harm_boundary__absolutist_reading, coexists_with).
narrative_ontology:cs_reading_relation('5ed5ede2-5064-4e81-a5f4-d0582177599a', speech_harm_boundary__dignity_reading, influences).
narrative_ontology:cs_axiom('5ed5ede2-5064-4e81-a5f4-d0582177599a', foundational, speech_presumption_rebuttable_by_demonstrated_harm).
narrative_ontology:cs_axiom_status(speech_presumption_rebuttable_by_demonstrated_harm, holdable).
narrative_ontology:cs_axiom_grounding('5ed5ede2-5064-4e81-a5f4-d0582177599a', speech_presumption_rebuttable_by_demonstrated_harm, empirically_contingent).
narrative_ontology:cs_axiom('5ed5ede2-5064-4e81-a5f4-d0582177599a', foundational, harm_override_must_satisfy_proportionality).
narrative_ontology:cs_axiom_status(harm_override_must_satisfy_proportionality, holdable).
narrative_ontology:cs_axiom_grounding('5ed5ede2-5064-4e81-a5f4-d0582177599a', harm_override_must_satisfy_proportionality, instrumental).
narrative_ontology:cs_reference_frame('5ed5ede2-5064-4e81-a5f4-d0582177599a', presumptive_protection_proportionate_override).
narrative_ontology:cs_drift_state('5ed5ede2-5064-4e81-a5f4-d0582177599a', contemporary_platform_speech_environment, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('5ed5ede2-5064-4e81-a5f4-d0582177599a', '').
narrative_ontology:cs_kernel_id(speech_harm_boundary__harm_balancing_reading, speech_harm_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(speech_harm_boundary__harm_balancing_reading, harm_claimants).
narrative_ontology:constraint_beneficiary(speech_harm_boundary__harm_balancing_reading, constitutional_court).
narrative_ontology:constraint_victim(speech_harm_boundary__harm_balancing_reading, restricted_speakers).
narrative_ontology:constraint_victim(speech_harm_boundary__harm_balancing_reading, marginalized_speakers).
narrative_ontology:constraint_victim(speech_harm_boundary__harm_balancing_reading, journalists_and_publishers).
narrative_ontology:constraint_vindicates(speech_harm_boundary__harm_balancing_reading, harm_principle).
narrative_ontology:constraint_vindicates(speech_harm_boundary__harm_balancing_reading, proportionality_review).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the balancing framework. It receives appeals in which claimants allege harm from speech and speakers invoke the presumption of protection, and it decides how much harm counts, what evidence suffices, and when a restriction is proportionate. Its opinions become the operating boundary for every other seat. Its authority grows with each boundary it fixes, and it can widen or narrow the unprotected categories without leaving its own institutional frame.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__harm_balancing_reading, constitutional_court, agenda_setter,
    institutional, generational, constrained, national).

% Writes the speech codes (hate speech, harassment, defamation, group libel) that the framework must then weigh, and can expand or contract the unprotected categories. It depends on the court's deference for its statutes to survive, and the court depends on it for the raw material of doctrine. Legislators answer to majorities but must forecast proportionality review before enacting.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__harm_balancing_reading, legislature, agenda_setter,
    institutional, generational, constrained, national).

% People who say they have been harmed by speech (harassment, defamation, threats, group vilification) and invoke the framework for remedy. They carry the burden of demonstrating harm, the cost of litigation, and years of delay; when they succeed they receive damages, injunctions, or vindication. Their protection depends on resources and evidence the framework requires them to produce.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__harm_balancing_reading, harm_claimants, beneficiary,
    moderate, biographical, constrained, national).

% People or organizations sanctioned under the framework: fined, enjoined, or prosecuted for speech. They can contest the harm showing, argue disproportionality, appeal, or change what they say. Their costs are concrete (counsel, damages, chill) and the boundary they face is drawn case by case, so they cannot know in advance where it lies.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__harm_balancing_reading, restricted_speakers, payer,
    moderate, biographical, constrained, national).

% Speakers whose speech is tied to their identity or experience, facing the framework from a weaker position: less counsel, higher social cost, and a boundary that has historically fallen on them unevenly. To exit they would have to stop speaking about who they are, which is an identity-level cost rather than a change of channel or topic. Depending on the case, they may also be the claimants the framework is meant to protect.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__harm_balancing_reading, marginalized_speakers, payer,
    powerless, biographical, identity_locked, national).

% Professional speakers who publish as a trade. They bear defamation exposure, litigation costs, and editorial chilling, and they have organizational resources to fight. Their interest is a stable rule that lets them publish without ruinous liability; they are often the seat that converts a single case into a doctrinal test.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__harm_balancing_reading, journalists_and_publishers, payer,
    organized, biographical, constrained, national).

% Private intermediaries that now administer speech norms at scale through terms of service and takedown systems. They can choose where to host and what to comply with, and they absorb the framework's boundary into private rule-making faster than courts can draw it. They bear some liability exposure but also set the practical limit on what is heard.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__harm_balancing_reading, digital_platforms, agenda_setter,
    institutional, generational, arbitrage, global).

% People harmed by speech who cannot afford counsel, face language or immigration barriers, or live where no effective remedy exists. The framework's protection reaches them only through machinery they cannot access; their interests are voiced, if at all, by advocates who are not them. They would argue the remedy is class-skewed.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__harm_balancing_reading, unrepresented_harm_claimants, excluded,
    powerless, immediate, trapped, local).

% Treaty bodies, special rapporteurs, and comparative courts that monitor whether speech restrictions meet international standards of legality, legitimate aim, necessity, and proportionality. They issue general comments, country reports, and parallel jurisprudence. They neither restrict nor are restricted, but their analysis of the framework's compliance is read by every other seat.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__harm_balancing_reading, international_human_rights_bodies, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(speech_harm_boundary__harm_balancing_reading, harm_claimants).
narrative_ontology:fixing_cost_class(speech_harm_boundary__harm_balancing_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Resolves collisions between speech and harm through a shared public procedure: a claimant must demonstrate harm, a speaker may contest it, and a court must find the restriction proportionate before it stands. This substitutes adjudication for private retaliation and for absolutist standoff.
% TRANSFER_FUNCTION: Moves speech and its costs: restrictions, damages, and chill flow from speakers to claimants and to the state's regulatory authority; when the proportionality test fails, protection flows back from the state to speakers. The court converts the dispute into a reasoned opinion that binds both parties.
% ABSENT_VOICES: Unrepresented harm claimants, who cannot afford to invoke the remedy, and speakers without counsel are absent from the doctrinal conversation; future audiences, who bear the long-run cost of narrowed speech, have no seat at all. The parties actually in court are typically repeat players: institutions, publishers, and organized advocacy groups.
% DISAPPEARANCE_RATIONALE: If the balancing framework vanished overnight, the legal order would reorganize around one of the alternatives: absolutist immunity (harm claimants lose their remedy and private or platform enforcement becomes the only boundary) or legislative supremacy (speakers lose the judicial check). Courts, claimants, publishers, and platforms would all re-strategize; nothing would stay the same.
% FOUNDING_PROBLEM: Words genuinely harm (reputation, safety, dignity, equal standing), yet a legal order that punishes harmful words can silence needed speech. The arrangement was built to adjudicate that collision without surrendering either value wholly.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting set: speaker advocates and civil libertarians document the ongoing collision from the speaker side; comparative human-rights bodies (observer seat) attest both the persistence of harmful speech and the danger of overbroad restriction; international and comparative courts apply the same test. No party claims the underlying problem is gone.
narrative_ontology:disappearance_verdict(speech_harm_boundary__harm_balancing_reading, world_rearranges).
narrative_ontology:founding_problem_status(speech_harm_boundary__harm_balancing_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(speech_harm_boundary__harm_balancing_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(speech_harm_boundary__harm_balancing_reading, 'none', 1).
narrative_ontology:epsilon_provenance(speech_harm_boundary__harm_balancing_reading, 0.44, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(speech_harm_boundary__harm_balancing_reading_tests).
:- end_tests(speech_harm_boundary__harm_balancing_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as the reading operates, not as it advertises. Extractiveness is moderate (0.44): restrictions are real, but proportionality genuinely strikes many down, so the framework is not a pure extraction device. Suppression is 0.50: legal sanctions, damages, and platform enforcement supply the coercion, while counter-speech, alternative forums, and other jurisdictions remain available, so accessibility collapse is moderate-low (0.38). Theater is 0.28: balancing is genuinely applied, but harm findings are often recited rather than measured, and proportionality language can outrun its function. Resistance is 0.58: absolutists, speaker advocates, and journalists actively contest the framework, which is why it must be defended case by case. The measurement series runs on one shared grid (0, 8, 16, 24, 32, 40) so every metric is authored at every point: extraction and suppression rise as unprotected categories broaden and enforcement migrates into private platforms, while theater rises more slowly because the test's core continues to be exercised.
 *
 * PERSPECTIVAL GAP:
 *   The court sees a disciplined filter that protects speakers from overbroad statutes and claimants from harmful speech. The restricted speaker sees an unpredictable cost: the boundary is drawn after the fact, case by case. The marginalized speaker sees a boundary that has landed unevenly and an exit that would require abandoning identity. The claimant sees a remedy that is slow, expensive, and contingent. The unrepresented claimant sees a remedy that exists only for people with lawyers. These are structural differences in position, not merely opinions, and the engine computes them from the seats' power, exit, and beneficiary/victim declarations.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are harm claimants (receive the remedy) and the constitutional court (accrues authority for drawing the boundary); they sit nearer the beneficiary end of d. Victims are restricted speakers (bear sanctions and chill), marginalized speakers (bear the boundary's asymmetry with identity-level exit), and journalists and publishers (bear liability exposure); they sit nearer the target end, with marginalized speakers nearest the full-target end because identity-locked exit amplifies effective extraction. Digital platforms are arbitrageurs: they can choose jurisdictions and set private rules, so their d is near the beneficiary end even though they are not declared beneficiaries. The unrepresented harm claimants are excluded rather than coordinated: the framework's protection does not reach them.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (words harm, and restricting words harms) is live, and the disappearance verdict is world_rearranges: the mismatch check shows no capture or zombie signature (status live plus world_rearranges is consistent). The classification task is to avoid two mislabels: reading the framework as pure coordination would ignore the real chill, cost, and enforcement asymmetry; reading it as pure extraction would ignore that proportionality genuinely narrows restrictions and that claimants genuinely need the remedy. The hybrid type records that the same structure that coordinates the dispute also transfers burdens to speakers, and the proportionality test is the mechanism by which both are true at once. Whether the extraction outruns the coordination is the question the omegas leave open.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_identity_and_sibling_divergence,
    'This constraint is one reading of the speech_harm_boundary kernel; which structural elements would the sibling readings change?',
    'Compare the compiled constraint stories for the sibling readings: the absolutist reading raises the override threshold; the dignity reading adds categorical unprotected categories. Diff the beneficiary and victim sets, the exit options, and the extractiveness values.',
    'If the readings differ only in the threshold, they are points on one continuum and the family is over-decomposed; if the dignity reading removes case-by-case balancing for a category, it forecloses this reading''s core axiom.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_identity_and_sibling_divergence, conceptual, 'Committer-structure omega: records that this story is the harm_balancing_reading of the speech_harm_boundary kernel and what the sibling readings would change structurally.').

omega_variable(
    harm_measurability_and_judicial_discretion,
    'Is demonstrated harm an empirical quantity that constrains courts, or a judicial construction that licenses discretion?',
    'Track how often harm findings rest on social-science evidence versus judicial characterization across the case law, and compare outcomes across courts applying nominally similar doctrine.',
    'If harm is constructed rather than measured, the proportionality test is a legitimation device and extractiveness is higher than the moderate value suggests.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(harm_measurability_and_judicial_discretion, empirical, 'Whether the harm determination is a measurement or a construction.').

omega_variable(
    enforcement_symmetry_across_speaker_groups,
    'Does the harm-balancing regime''s enforcement fall disproportionately on marginalized speakers, or does it protect them?',
    'Compare sanction rates and case outcomes for speakers of different power positions under the same doctrine (hate speech, harassment, defamation), and compare claimant success rates across resourced and unresourced claimants.',
    'If restrictions fall mostly on marginalized speakers, the directionality of the victim set inverts for that seat and the constraint is closer to a snare for them; if they protect marginalized claimants, the coordination function is stronger.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(enforcement_symmetry_across_speaker_groups, empirical, 'Who actually bears the restriction costs.').

omega_variable(
    identity_lock_of_marginalized_speakers,
    'Is the marginalized speaker''s exit genuinely identity-locked, or is that a rhetorical framing of ordinary constraint?',
    'Compare speech patterns and well-being of speakers who self-silence versus those who speak under sanction; examine whether the cost is a discrete penalty or a diffuse identity cost.',
    'If identity-locked, effective extraction for that seat is amplified beyond the structural measure; if merely constrained, the seat sits nearer the ordinary target position.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(identity_lock_of_marginalized_speakers, conceptual, 'Whether the marginalized speaker''s exit is identity-level.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(speech_harm_boundary__harm_balancing_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(spee_tr_t0, speech_harm_boundary__harm_balancing_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(spee_tr_t8, speech_harm_boundary__harm_balancing_reading, theater_ratio, 8, 0.16).
narrative_ontology:measurement(spee_tr_t16, speech_harm_boundary__harm_balancing_reading, theater_ratio, 16, 0.2).
narrative_ontology:measurement(spee_tr_t24, speech_harm_boundary__harm_balancing_reading, theater_ratio, 24, 0.24).
narrative_ontology:measurement(spee_tr_t32, speech_harm_boundary__harm_balancing_reading, theater_ratio, 32, 0.26).
narrative_ontology:measurement(spee_tr_t40, speech_harm_boundary__harm_balancing_reading, theater_ratio, 40, 0.28).

% Extraction over time
narrative_ontology:measurement(spee_be_t0, speech_harm_boundary__harm_balancing_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(spee_be_t8, speech_harm_boundary__harm_balancing_reading, base_extractiveness, 8, 0.33).
narrative_ontology:measurement(spee_be_t16, speech_harm_boundary__harm_balancing_reading, base_extractiveness, 16, 0.37).
narrative_ontology:measurement(spee_be_t24, speech_harm_boundary__harm_balancing_reading, base_extractiveness, 24, 0.4).
narrative_ontology:measurement(spee_be_t32, speech_harm_boundary__harm_balancing_reading, base_extractiveness, 32, 0.42).
narrative_ontology:measurement(spee_be_t40, speech_harm_boundary__harm_balancing_reading, base_extractiveness, 40, 0.44).

% Suppression requirement over time
narrative_ontology:measurement(spee_su_t0, speech_harm_boundary__harm_balancing_reading, suppression_requirement, 0, 0.25).
narrative_ontology:measurement(spee_su_t8, speech_harm_boundary__harm_balancing_reading, suppression_requirement, 8, 0.31).
narrative_ontology:measurement(spee_su_t16, speech_harm_boundary__harm_balancing_reading, suppression_requirement, 16, 0.37).
narrative_ontology:measurement(spee_su_t24, speech_harm_boundary__harm_balancing_reading, suppression_requirement, 24, 0.42).
narrative_ontology:measurement(spee_su_t32, speech_harm_boundary__harm_balancing_reading, suppression_requirement, 32, 0.46).
narrative_ontology:measurement(spee_su_t40, speech_harm_boundary__harm_balancing_reading, suppression_requirement, 40, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(speech_harm_boundary__harm_balancing_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(speech_harm_boundary__harm_balancing_reading, speech_harm_boundary__absolutist_reading).
narrative_ontology:affects_constraint(speech_harm_boundary__harm_balancing_reading, speech_harm_boundary__dignity_reading).

% DUAL FORMULATION NOTE:
% The speech_harm_boundary kernel decomposes into three readings that share a referent but differ in structure: the absolutist reading (threshold near unreachable), the dignity reading (categorical exclusions), and this harm-balancing reading (presumption plus proportionality). They are separate constraints because their extractiveness values and victim sets differ; they are linked here as a family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
