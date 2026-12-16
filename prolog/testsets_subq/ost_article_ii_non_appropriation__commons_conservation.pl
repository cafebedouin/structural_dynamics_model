% ============================================================================
% CONSTRAINT STORY: ost_article_ii_non_appropriation__commons_conservation
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ost_article_ii_non_appropriation__commons_conservation, []).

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
    constraint_indexing:directionality_override/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_non_agent/2,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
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
 *   constraint_id: ost_article_ii_non_appropriation__commons_conservation
 *   human_readable: OST Article II Non-Appropriation Wall (Commons-Conservation Reading)
 *   domain: international_law/space_governance
 *
 * SUMMARY:
 *   Article II of the 1967 Outer Space Treaty makes outer space, including
 *   the Moon and other celestial bodies, 'not subject to national
 *   appropriation by claim of sovereignty, by means of use or occupation, or
 *   by any other means.' This story is the commons_conservation reading of
 *   that kernel: the reading holds that 'use or occupation' reaches the
 *   extraction of resources, so removing and claiming space resources is
 *   appropriation in substance even without a sovereignty claim, and that
 *   Article VI's national supervision clause extends the non-appropriation
 *   principle to private actors. The standing arrangement the reading
 *   assesses is not its preferred prohibition but the present regime: a fixed
 *   treaty text, a consensus interpretive forum (the COPUOS Legal
 *   Subcommittee), and a licensing seam (US, Luxembourg, UAE, and Japanese
 *   authorization regimes) through which resource tenure has been granted
 *   while no state has conceded a sovereignty claim. The reading's endorsed
 *   alternative is a prohibition on extraction absent multilateral
 *   authorization; that alternative is not the referent of the authored
 *   metrics, which describe the present arrangement as the reading sees it.
 *   The claimed type is authored from what the reading holds the arrangement
 *   to be, the metrics from what I believe descriptively true of its
 *   operation, and the two are independent.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ost_article_ii_non_appropriation__commons_conservation, 0.55).
domain_priors:suppression_score(ost_article_ii_non_appropriation__commons_conservation, 0.48).
domain_priors:theater_ratio(ost_article_ii_non_appropriation__commons_conservation, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ost_article_ii_non_appropriation__commons_conservation, extractiveness, 0.55).
narrative_ontology:constraint_metric(ost_article_ii_non_appropriation__commons_conservation, suppression_requirement, 0.48).
narrative_ontology:constraint_metric(ost_article_ii_non_appropriation__commons_conservation, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ost_article_ii_non_appropriation__commons_conservation, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(ost_article_ii_non_appropriation__commons_conservation, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ost_article_ii_non_appropriation__commons_conservation, tangled_rope).
narrative_ontology:human_readable(ost_article_ii_non_appropriation__commons_conservation, "OST Article II Non-Appropriation Wall (Commons-Conservation Reading)").
narrative_ontology:topic_domain(ost_article_ii_non_appropriation__commons_conservation, "international_law/space_governance").

domain_priors:requires_active_enforcement(ost_article_ii_non_appropriation__commons_conservation).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ost_article_ii_non_appropriation__commons_conservation, '24212940-5996-4837-bc48-99d5705328cb').
narrative_ontology:cs_kernel_codification('24212940-5996-4837-bc48-99d5705328cb', fixed_text).
narrative_ontology:cs_authority_grounding('24212940-5996-4837-bc48-99d5705328cb', distributed).
narrative_ontology:cs_reading_relation('24212940-5996-4837-bc48-99d5705328cb', ost_article_ii_non_appropriation__extraction_permissive, forecloses).
narrative_ontology:cs_reading_relation('24212940-5996-4837-bc48-99d5705328cb', ost_article_ii_non_appropriation__international_regime, influences).
narrative_ontology:cs_axiom('24212940-5996-4837-bc48-99d5705328cb', foundational, article_ii_use_or_occupation_covers_extraction).
narrative_ontology:cs_axiom_status(article_ii_use_or_occupation_covers_extraction, holdable).
narrative_ontology:cs_axiom_grounding('24212940-5996-4837-bc48-99d5705328cb', article_ii_use_or_occupation_covers_extraction, conventional).
narrative_ontology:cs_axiom('24212940-5996-4837-bc48-99d5705328cb', secondary, extraction_requires_multilateral_authorization).
narrative_ontology:cs_axiom_status(extraction_requires_multilateral_authorization, holdable).
narrative_ontology:cs_axiom_grounding('24212940-5996-4837-bc48-99d5705328cb', extraction_requires_multilateral_authorization, conventional).
narrative_ontology:cs_reference_frame('24212940-5996-4837-bc48-99d5705328cb', res_communis_non_appropriation_wall).
narrative_ontology:cs_drift_state('24212940-5996-4837-bc48-99d5705328cb', contemporary_licensing_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('24212940-5996-4837-bc48-99d5705328cb', '').
narrative_ontology:cs_kernel_id(ost_article_ii_non_appropriation__commons_conservation, ost_article_ii_non_appropriation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ost_article_ii_non_appropriation__commons_conservation, non_spacefaring_states).
narrative_ontology:constraint_victim(ost_article_ii_non_appropriation__commons_conservation, commercial_resource_mining_consortiums).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(ost_article_ii_non_appropriation__commons_conservation, planetary_science_community).
narrative_ontology:constraint_vindicates(ost_article_ii_non_appropriation__commons_conservation, article_ii_use_or_occupation_covers_resource_extraction).
narrative_ontology:constraint_vindicates(ost_article_ii_non_appropriation__commons_conservation, res_communis_non_appropriation_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% States without launch or extraction capability, acting mostly through the G-77 bloc in COPUOS. They hold a procedural veto over any consensus-based authorization of extraction and a legal claim that the commons cannot be enclosed without their agreement, but no means of enforcing either against a state that licenses its operators unilaterally. The veto is real in the forum and nominal in the field; they bear enclosure risk while licensing proceeds.
narrative_ontology:constraint_stakeholder(ost_article_ii_non_appropriation__commons_conservation, non_spacefaring_states, beneficiary,
    powerless, generational, constrained, global).

% Private operators pursuing lunar and asteroid resource extraction. They hold title only under national law, and only to extracted material rather than to the site; if Article II is read as a prohibition on extraction-based appropriation, their first-mover investments are stranded because no multilateral authorization mechanism exists to license them. They depend on licensing states for legal cover, lobby for a permissive interpretation, and carry the legal risk of the interpretive contest. Exit is constrained: investment is sunk once a mission launches.
narrative_ontology:constraint_stakeholder(ost_article_ii_non_appropriation__commons_conservation, commercial_resource_mining_consortiums, payer,
    powerful, biographical, constrained, global).

% Launch-capable states with national resource laws (United States, Luxembourg, United Arab Emirates, Japan) that administer the licensing seam and thereby create de facto tenure. Formally bound by Article II, they capture the practical allocation: their operators gain rights while no state has to make a sovereignty claim. They can move between jurisdictions and interpretations, which is an arbitrage exit from any single reading, and they resist the prohibition reading as a moratorium by another name. They do not hold the extracted resources themselves; they hold the authority to grant them.
narrative_ontology:constraint_stakeholder(ost_article_ii_non_appropriation__commons_conservation, spacefaring_states_with_licensing_regimes, agenda_setter,
    institutional, generational, arbitrage, global).

% Agencies (US Commerce Department and FAA, Luxembourg's space resources directorate, the UAE Space Agency, Japan's Cabinet Office) that authorize missions, supervise private operators under Article VI, and certify that resource ownership is consistent with Article II. They are the enforcement seam: a prohibition that depends on national authorities to enforce it is one those authorities can open. They compete for operators and for the industry presence that follows.
narrative_ontology:constraint_stakeholder(ost_article_ii_non_appropriation__commons_conservation, national_licensing_authorities, agenda_setter,
    institutional, biographical, arbitrage, national).

% The consensus forum where Article II's meaning is negotiated, including the Working Group on legal aspects of space resource activities. It produces working papers, compilations of views, and agreed language that parties cite and none are bound by. It can authorize nothing and enforce nothing; its authority rests on continued willingness to talk. Its consensus rule gives every state, including the non-spacefaring, a veto over its outputs, and gives licensing states a veto over any output they dislike.
narrative_ontology:constraint_stakeholder(ost_article_ii_non_appropriation__commons_conservation, copuos_legal_subcommittee, agenda_setter,
    institutional, generational, constrained, global).

% Researchers and planetary-protection bodies who rely on open access to celestial surfaces and on non-appropriation to keep sites accessible and uncontaminated. They benefit from the prohibition reading, are consulted through scientific committees, and have no authority to grant or refuse extraction. Heritage and pristine sites are their stake, and exclusion zones around extraction sites constrain them.
narrative_ontology:constraint_stakeholder(ost_article_ii_non_appropriation__commons_conservation, planetary_science_community, beneficiary,
    moderate, generational, constrained, global).

% Not present, not represented, and not an actor in any forum; they will inherit whatever allocation is made now. Their interest is invoked by every party and owned by none.
narrative_ontology:constraint_stakeholder(ost_article_ii_non_appropriation__commons_conservation, future_generations, excluded,
    powerless, civilizational, trapped, universal).
narrative_ontology:stakeholder_non_agent(ost_article_ii_non_appropriation__commons_conservation, future_generations).

% Treaty lawyers and doctrinal scholars who read Article II's text, its travaux prÃ©paratoires, and state practice. They hold no authority but supply the categories every other seat uses; their readings are the raw material of the contest.
narrative_ontology:constraint_stakeholder(ost_article_ii_non_appropriation__commons_conservation, international_law_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ost_article_ii_non_appropriation__commons_conservation, spacefaring_states_with_licensing_regimes).
narrative_ontology:fixing_cost_class(ost_article_ii_non_appropriation__commons_conservation, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains outer space and celestial bodies as a domain outside sovereign jurisdiction: it prevents a territorial race, keeps access open for scientific investigation and for states without launch capability, and gives every treaty party a voice in how rivalrous space resources are allocated. The same structure coordinates the practical allocation of extraction rights through national authorization.
% TRANSFER_FUNCTION: Under present practice it moves resource tenure and interpretive authority from the multilateral commons to license-granting states and their operators, and it moves legal exposure onto operators who hold title only in national law. Under the reading's prohibition interpretation it would move extraction authority from first movers to a negotiated authorization process. In both configurations it moves compliance cost onto whoever cannot set the terms.
% ABSENT_VOICES: Future generations and the celestial bodies themselves have no seat; lunar heritage and pristine science sites are represented only argumentatively by the science community. Non-spacefaring states are present in COPUOS but absent from the licensing decisions that create facts, and operators from states outside the licensing club are absent from tenure arrangements that anticipate their exclusion.
% DISAPPEARANCE_RATIONALE: If the non-appropriation norm vanished overnight, states and companies would assert territorial claims around resource sites, lunar and orbital allocations would be settled by first-mover capability, scientific access would depend on the tolerance of whoever arrived first, and the COPUOS process would lose its object. The expectation that no one can claim the Moon structures real investment, real licensing, and real diplomacy; arrangements would have to be rebuilt around whatever replaced it.
% FOUNDING_PROBLEM: Space activity in the 1960s threatened to extend terrestrial sovereignty competition into orbit and onto celestial bodies: a first mover could claim the Moon the way terrestrial territory had been claimed. The Outer Space Treaty was built to stop that race before it started and to preserve space as a shared domain for all states.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the commons-beneficiary set by the licensing states themselves: the United States, Luxembourg, the UAE, and Japan defend their resource laws as Article II-compliant rather than claiming sovereignty, which concedes that non-appropriation is the operative frame. The COPUOS Working Group mandate (2022) attests that the question remains unresolved multilaterally, and the G-77/common-heritage states attest the enclosure risk. No party attests that the founding problem is dead: even the most permissive state argues within the non-appropriation frame.
narrative_ontology:disappearance_verdict(ost_article_ii_non_appropriation__commons_conservation, world_rearranges).
narrative_ontology:founding_problem_status(ost_article_ii_non_appropriation__commons_conservation, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ost_article_ii_non_appropriation__commons_conservation, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ost_article_ii_non_appropriation__commons_conservation, 'none', 1).
narrative_ontology:epsilon_provenance(ost_article_ii_non_appropriation__commons_conservation, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ost_article_ii_non_appropriation__commons_conservation_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ost_article_ii_non_appropriation__commons_conservation, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ost_article_ii_non_appropriation__commons_conservation_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.55) covers the arrangement's combined foreclosure: the prohibition forbids an entire economic use absent multilateral authorization, and the licensing seam converts that prohibition into jurisdiction-dependent tenure whose legal footing is contested, so operators carry title risk while the commons bears enclosure risk. Suppression (0.48) is legal-formal rather than physical: Article VI supervision and the absence of any internationally recognized title constrain conduct, but no coercive multilateral enforcement mechanism exists and the exit into national licensing is open. Theater (0.50) is substantial: the consensus process, the safety-zone practice, and the certification of Article VI compliance all perform non-appropriation while exclusion proceeds. Accessibility collapse (0.42) is moderate: national legislation, bilateral accords, unilateral interpretation, and the COPUOS working group all remain reachable alternatives. Resistance (0.62) is high: licensing states and their operators resist the prohibition reading as a moratorium, and the commons coalition resists the licensing practice as enclosure. The measurement series run on one shared grid (t = 0, 6, 12, 18, 24, 30) so every tracked metric is authored at every examined time point: extraction rises as licensing entrenches, theater rises as the performance outlives the function, and the suppression requirement falls as enforcement migrates from the multilateral prohibition to national authorities.
 *
 * PERSPECTIVAL GAP:
 *   From the licensing state's seat the arrangement is coordination it built and administers: a stable norm against sovereignty claims plus a workable authorization practice. From the non-spacefaring state's seat the same procedures are enclosure by procedure: the veto is real in the forum and nominal in the field. From the operator's seat it is legal exposure: title only in national law, sunk investment if the prohibition reading prevails. From the science community's seat it is access preserved in principle and constrained in practice by exclusion zones. The engine computes per-seat types from the structural data; the divergence between seats is the finding, and the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   non_spacefaring_states are declared beneficiaries: they collect the commons-protection and veto value of the arrangement, hold no capability, and derive a low d near the beneficiary end despite bearing enclosure risk in practice. commercial_resource_mining_consortiums are declared victims: they bear stranded-investment and title-uncertainty costs, hold real but jurisdiction-bound power, and derive a high d near the target end. planetary_science_community sits near symmetric: it collects open-access benefits and pays in constrained access. The institutional override (d = 0.35) covers COPUOS, the national licensing authorities, and the licensing states: all three administer the arrangement and their authority depends on its continuation, so the canonical per-power fallback would place them nearer the target end than their structural position warrants. The override is crude by design (per power atom, not per agent), and the three institutional seats' situations differentiate them where the atom cannot.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate is not dead. The sovereignty-race problem the Outer Space Treaty was built to solve remains live, and no state claims celestial territory. What has drifted is the mechanism, not the mandate: Article II was drafted against state territorial claims, and its application to private resource extraction is being settled by national licensing rather than by the multilateral process. The story therefore claims tangled_rope rather than piton: the arrangement still coordinates a real commons and still has concentrated payers and concentrated administrators, so it is not maintained by inertia alone. Labeling it pure coordination would mistake the commons rhetoric for the whole structure; labeling it a pure extraction scheme would mistake the licensing seam for the whole structure and discard the genuine non-sovereignty norm that the licensing states themselves rely on.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_decomposition,
    'How should this reading''s structural claims be located relative to the sibling readings of the same Article II kernel?',
    'Compare the three readings'' authored beneficiary and victim structures and their extractiveness values over the same referent (the standing resource-extraction arrangement); the readings disagree on the scope of ''use or occupation'' and on whether private title counts as national appropriation.',
    'If the sibling readings converge structurally once the referent is fixed, the kernel label is doing less work than the reading labels suggest; if they diverge, the decomposition is validated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_decomposition, conceptual, 'One reading (commons_conservation) of the ost_article_ii_non_appropriation kernel; siblings are extraction_permissive and international_regime.').

omega_variable(
    referent_wall_versus_practice,
    'Is the standing arrangement under contest the fixed treaty text (the prohibition) or the licensing practice that has grown around it?',
    'Author the same reading twice against each referent and compare; or observe a test case in which a state''s title to an extracted resource is or is not recognized multilaterally.',
    'If the practice is the referent, the beneficiary and victim lists invert (non-spacefaring states become payers, licensing states and operators beneficiaries) and extractiveness rises; if the text is the referent, the structure authored here holds and the practice is drift.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(referent_wall_versus_practice, conceptual, 'Whether the assessed arrangement is the treaty text or the licensing practice.').

omega_variable(
    multilateral_authorization_forum,
    'What would count as multilateral authorization for extraction, and does the non-spacefaring states'' veto survive in any such forum?',
    'Track the COPUOS working group''s output and any General Assembly vote; compare consensus-based authorization (which preserves a veto) with authorization by a subset of states (which does not).',
    'If authorization is consensus-based, the veto is real and the reading''s redistribution holds; if it is club-based or unilateral, the prohibition becomes a licensing cartel and the claimed tangled_rope drifts toward pure extraction at the non-spacefaring seat.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(multilateral_authorization_forum, empirical, 'Which forum can authorize extraction and whether the powerless veto is real.').

omega_variable(
    de_facto_appropriation_threshold,
    'At what point do extraction, safety zones, and surface infrastructure become appropriation ''by any other means''?',
    'Case-based legal analysis of actual exclusion practices (zone radius, duration, enforcement) against the Article II text and the travaux prÃ©paratoires.',
    'A low threshold makes nearly all extraction de facto appropriation and supports the prohibition; a high threshold (requiring durable exclusion of others) makes extraction and sovereignty separable and supports the permissive reading.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(de_facto_appropriation_threshold, conceptual, 'The threshold at which resource use becomes appropriation in substance.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ost_article_ii_non_appropriation__commons_conservation, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ost__tr_t0, ost_article_ii_non_appropriation__commons_conservation, theater_ratio, 0, 0.2).
narrative_ontology:measurement(ost__tr_t6, ost_article_ii_non_appropriation__commons_conservation, theater_ratio, 6, 0.26).
narrative_ontology:measurement(ost__tr_t12, ost_article_ii_non_appropriation__commons_conservation, theater_ratio, 12, 0.32).
narrative_ontology:measurement(ost__tr_t18, ost_article_ii_non_appropriation__commons_conservation, theater_ratio, 18, 0.38).
narrative_ontology:measurement(ost__tr_t24, ost_article_ii_non_appropriation__commons_conservation, theater_ratio, 24, 0.44).
narrative_ontology:measurement(ost__tr_t30, ost_article_ii_non_appropriation__commons_conservation, theater_ratio, 30, 0.5).

% Extraction over time
narrative_ontology:measurement(ost__be_t0, ost_article_ii_non_appropriation__commons_conservation, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(ost__be_t6, ost_article_ii_non_appropriation__commons_conservation, base_extractiveness, 6, 0.4).
narrative_ontology:measurement(ost__be_t12, ost_article_ii_non_appropriation__commons_conservation, base_extractiveness, 12, 0.45).
narrative_ontology:measurement(ost__be_t18, ost_article_ii_non_appropriation__commons_conservation, base_extractiveness, 18, 0.49).
narrative_ontology:measurement(ost__be_t24, ost_article_ii_non_appropriation__commons_conservation, base_extractiveness, 24, 0.52).
narrative_ontology:measurement(ost__be_t30, ost_article_ii_non_appropriation__commons_conservation, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(ost__su_t0, ost_article_ii_non_appropriation__commons_conservation, suppression_requirement, 0, 0.6).
narrative_ontology:measurement(ost__su_t6, ost_article_ii_non_appropriation__commons_conservation, suppression_requirement, 6, 0.56).
narrative_ontology:measurement(ost__su_t12, ost_article_ii_non_appropriation__commons_conservation, suppression_requirement, 12, 0.53).
narrative_ontology:measurement(ost__su_t18, ost_article_ii_non_appropriation__commons_conservation, suppression_requirement, 18, 0.51).
narrative_ontology:measurement(ost__su_t24, ost_article_ii_non_appropriation__commons_conservation, suppression_requirement, 24, 0.49).
narrative_ontology:measurement(ost__su_t30, ost_article_ii_non_appropriation__commons_conservation, suppression_requirement, 30, 0.48).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ost_article_ii_non_appropriation__commons_conservation, resource_allocation).
narrative_ontology:affects_constraint(ost_article_ii_non_appropriation__commons_conservation, ost_article_ii_non_appropriation__extraction_permissive).
narrative_ontology:affects_constraint(ost_article_ii_non_appropriation__commons_conservation, ost_article_ii_non_appropriation__international_regime).

% DUAL FORMULATION NOTE:
% This story is one of three readings of the ost_article_ii_non_appropriation kernel. The commons_conservation reading treats extraction as appropriation covered by 'use or occupation' and binds private actors through Article VI; extraction_permissive treats Article II as reaching sovereign claims only and locates extracted resources outside it; international_regime treats the question as deferred to a multilateral framework. The readings share the referent (the resource-extraction arrangement) and differ on where 'use or occupation' stops; they are linked rather than merged because their extractiveness values, beneficiary structures, and failure modes differ.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(ost_article_ii_non_appropriation__commons_conservation, institutional, 0.35).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
