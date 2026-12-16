% ============================================================================
% CONSTRAINT STORY: dueling_disappearance_mechanism__contraction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dueling_disappearance_mechanism__contraction_reading, []).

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
    domain_priors:emerges_naturally/1,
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
 *   constraint_id: dueling_disappearance_mechanism__contraction_reading
 *   human_readable: Dignity-Order Displacement of the Honor Code (Contraction Reading)
 *   domain: historical_sociology/cultural_anthropology/legal_history
 *
 * SUMMARY:
 *   Dueling did not disappear because it lost an argument; it disappeared
 *   because the axioms that made it intelligible lost their hold. This
 *   constraint models the contraction reading: the dignity order that
 *   displaced the honor order became a substrate of modern moral cognition,
 *   so that a challenge to combat now reads as a proposal for assault rather
 *   than as a defense of standing. The story follows honor-culture
 *   practitioners as the primary targets of that shift, their families as
 *   collateral bearers of the old code's violence, and the professional,
 *   clerical, and state seats that inherited the work of reputation. It is
 *   claimed as a mountain because the reading holds the dignity order to be
 *   substrate-like, while the metrics record the coercion, status loss, and
 *   institutional enforcement that accompanied its consolidation. The claim
 *   and the metrics are authored independently; where the engine finds them
 *   divergent, that divergence is the measurement.
 *
 * KEY AGENTS:
 *   - honor_culture_practitioners: primary target (organized/identity_locked) â the framework that constituted their standing becomes illegible
 *   - duelists_families_and_survivors: collateral target (powerless/trapped) â bear the violence the honor code licensed
 *   - commercial_professional_class: primary beneficiary (organized/mobile) â inherit the status economy and the legal market for reputation
 *   - centralizing_state_and_courts: agenda setter and secondary beneficiary (institutional/mobile) â administer the machinery that converts honor injuries into legal claims
 *   - moral_reform_clergy: agenda setter and secondary beneficiary (organized/mobile) â supply the dignity vocabulary and gain authority as the honor code recedes
 *   - honor_culture_women: excluded (moderate/constrained) â spoken for in both regimes without a tribunal of their own
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dueling_disappearance_mechanism__contraction_reading, 0.35).
domain_priors:suppression_score(dueling_disappearance_mechanism__contraction_reading, 0.45).
domain_priors:theater_ratio(dueling_disappearance_mechanism__contraction_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dueling_disappearance_mechanism__contraction_reading, extractiveness, 0.35).
narrative_ontology:constraint_metric(dueling_disappearance_mechanism__contraction_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(dueling_disappearance_mechanism__contraction_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dueling_disappearance_mechanism__contraction_reading, accessibility_collapse, 0.78).
narrative_ontology:constraint_metric(dueling_disappearance_mechanism__contraction_reading, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dueling_disappearance_mechanism__contraction_reading, mountain).
narrative_ontology:human_readable(dueling_disappearance_mechanism__contraction_reading, "Dignity-Order Displacement of the Honor Code (Contraction Reading)").
narrative_ontology:topic_domain(dueling_disappearance_mechanism__contraction_reading, "historical_sociology/cultural_anthropology/legal_history").

domain_priors:emerges_naturally(dueling_disappearance_mechanism__contraction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dueling_disappearance_mechanism__contraction_reading, '27ecc35c-fff2-4f42-857b-551d4a305fce').
narrative_ontology:cs_kernel_codification('27ecc35c-fff2-4f42-857b-551d4a305fce', distributed).
narrative_ontology:cs_authority_grounding('27ecc35c-fff2-4f42-857b-551d4a305fce', distributed).
narrative_ontology:cs_reading_relation('27ecc35c-fff2-4f42-857b-551d4a305fce', dueling_disappearance_mechanism__institutional_displacement_reading, influences).
narrative_ontology:cs_reading_relation('27ecc35c-fff2-4f42-857b-551d4a305fce', dueling_disappearance_mechanism__overdetermined_composite_reading, coexists_with).
narrative_ontology:cs_axiom('27ecc35c-fff2-4f42-857b-551d4a305fce', foundational, dignity_axioms_supersede_honor_axioms).
narrative_ontology:cs_axiom_status(dignity_axioms_supersede_honor_axioms, holdable).
narrative_ontology:cs_axiom_grounding('27ecc35c-fff2-4f42-857b-551d4a305fce', dignity_axioms_supersede_honor_axioms, deontological).
narrative_ontology:cs_axiom('27ecc35c-fff2-4f42-857b-551d4a305fce', foundational, unthinkability_not_prohibition_explains_disappearance).
narrative_ontology:cs_axiom_status(unthinkability_not_prohibition_explains_disappearance, holdable).
narrative_ontology:cs_axiom_grounding('27ecc35c-fff2-4f42-857b-551d4a305fce', unthinkability_not_prohibition_explains_disappearance, empirically_contingent).
narrative_ontology:cs_reference_frame('27ecc35c-fff2-4f42-857b-551d4a305fce', honor_axiom_legibility).
narrative_ontology:cs_drift_state('27ecc35c-fff2-4f42-857b-551d4a305fce', contemporary_dignity_order, gap(axiom_overriding, severe, true)).
narrative_ontology:cs_created_at('27ecc35c-fff2-4f42-857b-551d4a305fce', '').
narrative_ontology:cs_kernel_id(dueling_disappearance_mechanism__contraction_reading, dueling_disappearance_mechanism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dueling_disappearance_mechanism__contraction_reading, commercial_professional_class).
narrative_ontology:constraint_beneficiary(dueling_disappearance_mechanism__contraction_reading, centralizing_state_and_courts).
narrative_ontology:constraint_beneficiary(dueling_disappearance_mechanism__contraction_reading, moral_reform_clergy).
narrative_ontology:constraint_victim(dueling_disappearance_mechanism__contraction_reading, honor_culture_practitioners).
narrative_ontology:constraint_victim(dueling_disappearance_mechanism__contraction_reading, duelists_families_and_survivors).
narrative_ontology:constraint_vindicates(dueling_disappearance_mechanism__contraction_reading, inherent_human_dignity_doctrine).
narrative_ontology:constraint_vindicates(dueling_disappearance_mechanism__contraction_reading, state_monopoly_on_legitimate_violence).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Officers, gentry, and gentlemen whose standing was verified by their willingness to answer an insult with personal risk. Their disputes were settled by seconds and written codes rather than by courts. Under the dignity order the skills and vocabulary that made them honorable become illegible: a duel is read as assault, and the refusal that once marked cowardice now marks maturity. Leaving means giving up the identity that made them who they were; many carry it into the army, the colonial frontier, or private nostalgia.
narrative_ontology:constraint_stakeholder(dueling_disappearance_mechanism__contraction_reading, honor_culture_practitioners, payer,
    organized, generational, identity_locked, national).

% Widows, orphans, seconds' families, and the maimed bear the physical and financial consequences of the honor code, which gave them no standing to object to a duel and no remedy against its outcome. The dignity order offers them a language of grievance, but the recognition and compensation they receive are administered by courts and professionals who set the terms of respectability.
narrative_ontology:constraint_stakeholder(dueling_disappearance_mechanism__contraction_reading, duelists_families_and_survivors, payer,
    powerless, biographical, trapped, local).

% Lawyers, merchants, physicians, journalists, and their households manage reputation through courts, credit, and the press rather than through personal combat. The dignity order lowers the risk of elite violence and expands the market for legal remedy; its status economy rewards credentials and probity, which this class sets and polices.
narrative_ontology:constraint_stakeholder(dueling_disappearance_mechanism__contraction_reading, commercial_professional_class, beneficiary,
    organized, biographical, mobile, national).

% Legislatures criminalize dueling, courts try it unevenly, and magistrates and police decide when to look away. State authority expands as private violence becomes illegible, but the authority is shared with professions, churches, and the press rather than held by the state alone.
narrative_ontology:constraint_stakeholder(dueling_disappearance_mechanism__contraction_reading, centralizing_state_and_courts, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(dueling_disappearance_mechanism__contraction_reading, centralizing_state_and_courts, beneficiary).

% Preachers, moral philosophers, and reform societies supply the vocabulary of dignity and press for anti-dueling pledges and laws. Their cultural authority rises as the honor code recedes, though they compete with secular professionals for the right to define respectability.
narrative_ontology:constraint_stakeholder(dueling_disappearance_mechanism__contraction_reading, moral_reform_clergy, agenda_setter,
    organized, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(dueling_disappearance_mechanism__contraction_reading, moral_reform_clergy, beneficiary).

% Their reputations were the currency of the honor code, yet they could neither duel nor sit on its tribunals. The dignity order re-scripts them as moral guardians rather than honor-bearers; they are spoken for in both regimes, and the change is described by some as liberation and by others as a different enclosure.
narrative_ontology:constraint_stakeholder(dueling_disappearance_mechanism__contraction_reading, honor_culture_women, excluded,
    moderate, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(dueling_disappearance_mechanism__contraction_reading, diffuse).
narrative_ontology:fixing_cost_class(dueling_disappearance_mechanism__contraction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: The honor code coordinated dispute resolution and status verification among elites where state enforcement was thin: a challenge, seconds, and a written code turned insults into a regulated and bounded contest, and the willingness to risk one's life certified who could be trusted. The dignity order solves the same problems through courts, credit, and reputation without licensed killing.
% TRANSFER_FUNCTION: It moves the authority to name an injury and set its price from the honor group to courts, professions, and the press; it moves status from martial courage to probity and credentials; and it moves the costs of the transition onto honor-culture practitioners and their families, whose skills, identities, and moral vocabulary are devalued.
% ABSENT_VOICES: The dead and maimed of the duels, their families, and the women of the honor class had no standing in the old code and only mediated standing in the new one; servants and tenants who carried the consequences of elite quarrels enter neither conversation. Honor practitioners themselves become the embarrassing remnant of the dignity public sphere, spoken of rather than heard.
% DISAPPEARANCE_RATIONALE: Under the contraction reading's own claim, the dignity order is substrate rather than arrangement: if it vanished, dueling would remain unthinkable for most people and little would rearrange. But courts, professional reputation, and the press all operate through it, so a sudden disappearance would force the machinery that replaced the duel to be rebuilt along other lines. The parties dispute whether the order is substrate or institution, and the verdict records that dispute rather than resolving it.
% FOUNDING_PROBLEM: How to answer an injury to standing when courts are weak and reputation is the basis of credit and trust.
% FOUNDING_PROBLEM_CORROBORATION: Legal and social historians attest the continuity of the problem through defamation law, professional discipline, and reputation markets, and honor practitioners' own memoirs attest the legibility loss from the other side. The duel's victims and the excluded women leave petitions, court testimony, and fiction rather than an institutional voice: no one outside the benefiting parties attests that the problem was solved, only that its violent solution was abandoned.
narrative_ontology:disappearance_verdict(dueling_disappearance_mechanism__contraction_reading, contested).
narrative_ontology:founding_problem_status(dueling_disappearance_mechanism__contraction_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dueling_disappearance_mechanism__contraction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(dueling_disappearance_mechanism__contraction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(dueling_disappearance_mechanism__contraction_reading, 0.35, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dueling_disappearance_mechanism__contraction_reading_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(dueling_disappearance_mechanism__contraction_reading, ExtMetricName, E),
    domain_priors:suppression_score(dueling_disappearance_mechanism__contraction_reading, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(dueling_disappearance_mechanism__contraction_reading),
    narrative_ontology:constraint_metric(dueling_disappearance_mechanism__contraction_reading, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(dueling_disappearance_mechanism__contraction_reading, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(dueling_disappearance_mechanism__contraction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Accessibility collapse is high (0.78) because the honor framework did not merely become illegal; it became hard to state: a gentleman's reason for fighting is no longer a reason anyone can hear. Resistance is moderate (0.30) because honor practitioners did resist, through dueling's persistence in France, Germany, and military circles into the twentieth century, while anti-dueling coalitions pushed from the other side. Extraction is moderate (0.35) rather than near zero: the dignity order redistributed status toward credentials, courts, and respectability, and it imposed its own disciplines on those who could not occupy that respectability. Suppression (0.45) is coercion plus the closing of alternatives; the measurement series separates the coercion trajectory (rising with criminalization, then falling as the norm became internalized) from the extraction trajectory (peaking when the honor economy was definitively broken). Theater is moderate (0.30): anti-dueling ritual and moralizing were real, but the order did solve the problem of adjudicating reputation without licensed killing. The six shared time points are the same grid for all three tracked metrics, so no metric is backfilled from its end state. The receipt is diffuse and the fixing cost prohibitive: no single seat receives the displaced status, and no one could restore the honor order without rebuilding the whole status economy that supported it.
 *
 * PERSPECTIVAL GAP:
 *   From the honor practitioner's seat the dignity order appears as total dispossession: his code is treated as barbarism, his restraint as cowardice, his identity as costume. From the commercial-professional seat the same order appears as release from elite violence and a widening of the field in which reputation can be defended by argument. From the state's seat it appears as a monopoly on legitimate adjudication. The engine computes these as different classifications from the same structural data; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (commercial_professional_class, moral_reform_clergy, centralizing_state_and_courts) derive toward the beneficiary end: the order subsidizes their status and authority. Victims (honor_culture_practitioners, duelists_families_and_survivors) derive toward the target end. Honor practitioners are identity-locked, which pushes them nearer the full-target end than a mobile agent with the same extraction: they cannot exit the framework without ceasing to be who they are. Families are trapped and powerless, the fullest target position. The state sits near the middle: it administers the order and shares in its authority, so its directionality is damped by beneficial position even though it bears enforcement costs.
 *
 * MANDATROPHY ANALYSIS:
 *   The honor code's mandate is dead: the problem it addressed is now handled by courts, credit, and reputational markets, and its practitioners cannot restore it by will. The dignity order itself is not mandatrophic: its function has migrated into defamation law, professional discipline, and reputation markets rather than atrophying. The residual anti-dueling statutes are a vestige that persists without function, but they are not this constraint; they are a piton-like remnant at its edge. No mandatrophy declaration is authored for the constraint because the mismatch consumer would be reading a live mandate, not a dead one.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_structure,
    'Which structural element is load-bearing in dueling''s disappearance: axiom illegibility (this reading), institutional substitution, or causal overdetermination?',
    'Comparative process-tracing across national cases: whether legal and market institutions changed before or after the honor framework lost legibility, and whether any single mechanism is sufficient in all cases.',
    'If institutional substitution is load-bearing, this constraint is a coordination arrangement of courts and markets rather than a substrate; if overdetermined, no single reading is Îµ-invariant and the family must be treated as a composite.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_committer_structure, conceptual, 'Committer structure: this is the contraction reading of kernel dueling_disappearance_mechanism; siblings are institutional_displacement_reading and overdetermined_composite_reading.').

omega_variable(
    dignity_substrate_vs_constructed_order,
    'Is the dignity order an irreversible substrate of modern moral cognition or a hegemonic construction maintained by courts, professions, and the press?',
    'Counterfactual stress tests: dueling''s persistence in honor enclaves (military, Mediterranean, frontier), and whether dignity norms survive where legal enforcement is weak.',
    'If constructed, the claimed mountain is a false summit and the extraction and suppression metrics are doing the persistence work; if substrate, the constraint is genuinely naturalized.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(dignity_substrate_vs_constructed_order, conceptual, 'Whether the dignity order is substrate or institution.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Was the suppression that ended dueling structural (criminalization, prosecution, military discipline) or internalized (the axiom shift making honor remedies unthinkable)?',
    'Compare dueling rates across jurisdictions with weak versus strong enforcement, and examine post-exit persistence of honor codes among practitioners after legal penalties were removed.',
    'If structural, the contraction reading''s unthinkability claim fails; if internalized, the constraint carries its suppression into agents after the legal machinery is removed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Structural versus internalized suppression mechanism.').

omega_variable(
    victim_set_boundary_honor_practitioners,
    'Are honor-culture practitioners victims of the dignity order, or net beneficiaries of the violence reduction it achieved?',
    'Read duelists'' and officers'' own accounts for whether the loss of the honor framework is experienced as dispossession or liberation; compare with the families'' and victims'' accounts.',
    'If practitioners are net beneficiaries, their directionality drops toward the beneficiary end and the authored victim set is wrong; if dispossessed, the identity-locked target reading holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_set_boundary_honor_practitioners, empirical, 'Whether honor practitioners belong in the victim set.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dueling_disappearance_mechanism__contraction_reading, 0, 200).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(duel_tr_t0, dueling_disappearance_mechanism__contraction_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(duel_tr_t40, dueling_disappearance_mechanism__contraction_reading, theater_ratio, 40, 0.14).
narrative_ontology:measurement(duel_tr_t80, dueling_disappearance_mechanism__contraction_reading, theater_ratio, 80, 0.22).
narrative_ontology:measurement(duel_tr_t120, dueling_disappearance_mechanism__contraction_reading, theater_ratio, 120, 0.31).
narrative_ontology:measurement(duel_tr_t160, dueling_disappearance_mechanism__contraction_reading, theater_ratio, 160, 0.33).
narrative_ontology:measurement(duel_tr_t200, dueling_disappearance_mechanism__contraction_reading, theater_ratio, 200, 0.3).

% Extraction over time
narrative_ontology:measurement(duel_be_t0, dueling_disappearance_mechanism__contraction_reading, base_extractiveness, 0, 0.15).
narrative_ontology:measurement(duel_be_t40, dueling_disappearance_mechanism__contraction_reading, base_extractiveness, 40, 0.24).
narrative_ontology:measurement(duel_be_t80, dueling_disappearance_mechanism__contraction_reading, base_extractiveness, 80, 0.38).
narrative_ontology:measurement(duel_be_t120, dueling_disappearance_mechanism__contraction_reading, base_extractiveness, 120, 0.47).
narrative_ontology:measurement(duel_be_t160, dueling_disappearance_mechanism__contraction_reading, base_extractiveness, 160, 0.41).
narrative_ontology:measurement(duel_be_t200, dueling_disappearance_mechanism__contraction_reading, base_extractiveness, 200, 0.35).

% Suppression requirement over time
narrative_ontology:measurement(duel_su_t0, dueling_disappearance_mechanism__contraction_reading, suppression_requirement, 0, 0.12).
narrative_ontology:measurement(duel_su_t40, dueling_disappearance_mechanism__contraction_reading, suppression_requirement, 40, 0.25).
narrative_ontology:measurement(duel_su_t80, dueling_disappearance_mechanism__contraction_reading, suppression_requirement, 80, 0.48).
narrative_ontology:measurement(duel_su_t120, dueling_disappearance_mechanism__contraction_reading, suppression_requirement, 120, 0.66).
narrative_ontology:measurement(duel_su_t160, dueling_disappearance_mechanism__contraction_reading, suppression_requirement, 160, 0.55).
narrative_ontology:measurement(duel_su_t200, dueling_disappearance_mechanism__contraction_reading, suppression_requirement, 200, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(dueling_disappearance_mechanism__contraction_reading, identity_coordination).
narrative_ontology:affects_constraint(dueling_disappearance_mechanism__contraction_reading, dueling_disappearance_mechanism__institutional_displacement_reading).
narrative_ontology:affects_constraint(dueling_disappearance_mechanism__contraction_reading, dueling_disappearance_mechanism__overdetermined_composite_reading).

% DUAL FORMULATION NOTE:
% Constraint family dueling_disappearance_mechanism: one kernel, three readings. Each reading authors its own Îµ over the same kernel and is linked rather than merged; the contraction reading's Îµ belongs to the axiom-displacement account and must not be averaged with the institutional or overdetermined accounts.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
