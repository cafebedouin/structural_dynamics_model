% ============================================================================
% CONSTRAINT STORY: ost_article_ii_non_appropriation__extraction_permissive
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ost_article_ii_non_appropriation__extraction_permissive, []).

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
 *   constraint_id: ost_article_ii_non_appropriation__extraction_permissive
 *   human_readable: Article II Non-Appropriation Read as Extraction-Permissive Resource Title
 *   domain: international_law/space_resources/commons_governance
 *
 * SUMMARY:
 *   Article II of the Outer Space Treaty forbids national appropriation of
 *   outer space and celestial bodies by claim of sovereignty, by means of use
 *   or occupation, or by any other means. One reading holds that this
 *   prohibition addresses sovereign territorial claims only: a state that
 *   extracts and sells a mineral does not thereby appropriate the body, so
 *   private title in extracted resources is compatible with Article II,
 *   particularly where the state claims no territory and asserts no exclusion
 *   of others. On that reading, flag-state licensing regimes (United States
 *   2015, Luxembourg 2017, UAE 2019, Japan 2021) and the Artemis Accords
 *   (2020) implement the treaty rather than evade it. This story is one
 *   reading of the contested kernel ost_article_ii_non_appropriation; sibling
 *   readings (commons_conservation, international_regime) instantiate
 *   different constraints from the same text. The claimed type is
 *   tangled_rope: a genuine coordination function (no sovereign division of
 *   celestial bodies, free access) operates through the same structure that
 *   distributes extraction rights by technological capability and flag-state
 *   recognition, with no compensation channel for excluded states. Metrics
 *   describe that operation; the claim and the metrics are authored
 *   independently.
 *
 * KEY AGENTS:
 *   - flag_state_authorities: agenda setter and beneficiary (institutional/arbitrage) - license extraction and recognize title
 *   - space_resource_operators: primary beneficiary with payer exposure (organized/constrained) - hold title to extracted resources
 *   - non_spacefaring_states: target (moderate/trapped) - excluded from access and from compensation
 *   - moon_agreement_state_parties: target (organized/constrained) - common-heritage regime eroded by practice
 *   - un_copuos_legal_subcommittee: deliberative agenda setter (institutional/constrained) - consensus forum without enforcement
 *   - planetary_science_community: excluded (organized/constrained) - no seat at licensing
 *   - international_space_law_scholars: analytical observer (analytical/analytical) - produce and contest the readings
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ost_article_ii_non_appropriation__extraction_permissive, 0.72).
domain_priors:suppression_score(ost_article_ii_non_appropriation__extraction_permissive, 0.55).
domain_priors:theater_ratio(ost_article_ii_non_appropriation__extraction_permissive, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ost_article_ii_non_appropriation__extraction_permissive, extractiveness, 0.72).
narrative_ontology:constraint_metric(ost_article_ii_non_appropriation__extraction_permissive, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(ost_article_ii_non_appropriation__extraction_permissive, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ost_article_ii_non_appropriation__extraction_permissive, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(ost_article_ii_non_appropriation__extraction_permissive, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ost_article_ii_non_appropriation__extraction_permissive, tangled_rope).
narrative_ontology:human_readable(ost_article_ii_non_appropriation__extraction_permissive, "Article II Non-Appropriation Read as Extraction-Permissive Resource Title").
narrative_ontology:topic_domain(ost_article_ii_non_appropriation__extraction_permissive, "international_law/space_resources/commons_governance").

domain_priors:requires_active_enforcement(ost_article_ii_non_appropriation__extraction_permissive).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ost_article_ii_non_appropriation__extraction_permissive, '0c3bad93-7d33-4e09-ba64-bf835f322bf0').
narrative_ontology:cs_kernel_codification('0c3bad93-7d33-4e09-ba64-bf835f322bf0', fixed_text).
narrative_ontology:cs_authority_grounding('0c3bad93-7d33-4e09-ba64-bf835f322bf0', distributed).
narrative_ontology:cs_reading_relation('0c3bad93-7d33-4e09-ba64-bf835f322bf0', ost_article_ii_non_appropriation__commons_conservation, coexists_with).
narrative_ontology:cs_reading_relation('0c3bad93-7d33-4e09-ba64-bf835f322bf0', ost_article_ii_non_appropriation__international_regime, influences).
narrative_ontology:cs_axiom('0c3bad93-7d33-4e09-ba64-bf835f322bf0', foundational, article_ii_limits_appropriation_to_sovereign_claims).
narrative_ontology:cs_axiom_status(article_ii_limits_appropriation_to_sovereign_claims, holdable).
narrative_ontology:cs_axiom_grounding('0c3bad93-7d33-4e09-ba64-bf835f322bf0', article_ii_limits_appropriation_to_sovereign_claims, conventional).
narrative_ontology:cs_axiom('0c3bad93-7d33-4e09-ba64-bf835f322bf0', secondary, article_i_benefit_clause_is_nonbinding_aspiration).
narrative_ontology:cs_axiom_status(article_i_benefit_clause_is_nonbinding_aspiration, holdable).
narrative_ontology:cs_axiom_grounding('0c3bad93-7d33-4e09-ba64-bf835f322bf0', article_i_benefit_clause_is_nonbinding_aspiration, conventional).
narrative_ontology:cs_reference_frame('0c3bad93-7d33-4e09-ba64-bf835f322bf0', sovereignty_limited_non_appropriation).
narrative_ontology:cs_drift_state('0c3bad93-7d33-4e09-ba64-bf835f322bf0', contemporary_commercial_resource_licensing_era, gap(practice_drift, minor, true)).
narrative_ontology:cs_created_at('0c3bad93-7d33-4e09-ba64-bf835f322bf0', '').
narrative_ontology:cs_kernel_id(ost_article_ii_non_appropriation__extraction_permissive, ost_article_ii_non_appropriation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ost_article_ii_non_appropriation__extraction_permissive, flag_state_authorities).
narrative_ontology:constraint_beneficiary(ost_article_ii_non_appropriation__extraction_permissive, space_resource_operators).
narrative_ontology:constraint_victim(ost_article_ii_non_appropriation__extraction_permissive, non_spacefaring_states).
narrative_ontology:constraint_victim(ost_article_ii_non_appropriation__extraction_permissive, moon_agreement_state_parties).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(ost_article_ii_non_appropriation__extraction_permissive, space_resource_operators).
narrative_ontology:constraint_vindicates(ost_article_ii_non_appropriation__extraction_permissive, article_ii_sovereignty_only_interpretation).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Authorize and supervise commercial space resource activity under Article VI, grant operators national property rights in what they extract, and issue licenses that assert Article II is not violated by those grants. Their legislation and licensing decisions set the operative interpretation; they can shift position at low cost because the regime runs on national discretion rather than multilateral consent.
narrative_ontology:constraint_stakeholder(ost_article_ii_non_appropriation__extraction_permissive, flag_state_authorities, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(ost_article_ii_non_appropriation__extraction_permissive, flag_state_authorities, beneficiary).

% Prospect, extract, and sell celestial resources such as water ice, metals, and regolith under flag-state licenses. They obtain exclusive title to what they extract, but carry the capital risk, the unresolved status of their holdings against non-recognizing states, and the requirement to maintain a flag-state relationship at all times; they can reflag but cannot operate without some flag state.
narrative_ontology:constraint_stakeholder(ost_article_ii_non_appropriation__extraction_permissive, space_resource_operators, beneficiary,
    organized, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(ost_article_ii_non_appropriation__extraction_permissive, space_resource_operators, payer).

% Cannot reach or extract celestial resources, receive no compensation or sharing from those who do, and cannot exit the commons arrangement that governs the domain. They hold votes in the UN General Assembly and seats at COPUOS, where many argue that Article I's benefit-of-all-countries language and the common-heritage discourse impose obligations on extractors, but they have no technical or legal leverage to reverse licenses already granted.
narrative_ontology:constraint_stakeholder(ost_article_ii_non_appropriation__extraction_permissive, non_spacefaring_states, payer,
    moderate, generational, trapped, global).

% Are party to the 1979 Moon Agreement, which declares the moon and its resources common heritage and commits to an international regime. The permissive practice erodes the regime they contracted for; they can protest, negotiate, and vote in COPUOS, but cannot enforce their reading against the major spacefaring states, most of which have not ratified the Agreement.
narrative_ontology:constraint_stakeholder(ost_article_ii_non_appropriation__extraction_permissive, moon_agreement_state_parties, payer,
    organized, generational, constrained, global).

% Deliberates the legal framework for space resource activities in a consensus body; since 2022 a working group has studied the question. Consensus rules let permissive states block binding language while other delegations block formal endorsement of extraction, so the forum produces language rather than enforcement and is bound by the very disagreement it is meant to resolve.
narrative_ontology:constraint_stakeholder(ost_article_ii_non_appropriation__extraction_permissive, un_copuos_legal_subcommittee, agenda_setter,
    institutional, generational, constrained, global).

% Studies celestial bodies and holds interests in site preservation, sample integrity, and open data. It is not a party to licensing decisions, which are made between operators and flag states; its objections enter through advisory bodies and scholarly advocacy rather than through any control over where extraction happens.
narrative_ontology:constraint_stakeholder(ost_article_ii_non_appropriation__extraction_permissive, planetary_science_community, excluded,
    organized, generational, constrained, global).

% Interpret the treaty text and state practice, produce the competing readings, and track whether practice has crystallized into customary interpretation. They neither extract resources nor issue licenses, but their arguments are taken up by states, courts, and the operators' counsel.
narrative_ontology:constraint_stakeholder(ost_article_ii_non_appropriation__extraction_permissive, international_space_law_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ost_article_ii_non_appropriation__extraction_permissive, space_resource_operators).
narrative_ontology:fixing_cost_class(ost_article_ii_non_appropriation__extraction_permissive, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Article II's prohibition on national appropriation keeps celestial bodies from being divided into sovereign territory, preventing the territorial competition that would foreclose shared use, while Article I keeps them free for access and use. The extraction-permissive reading adds a property mechanism for rivalrous consumable resources, giving operators legal certainty to invest without annexing the body itself.
% TRANSFER_FUNCTION: Moves resource value from the celestial commons into private title held by operators and recognized by their flag states, and moves interpretive authority from multilateral treaty bodies toward unilateral national legislation and licensing.
% ABSENT_VOICES: Non-spacefaring states are present in COPUOS but hold no extraction capability and no compensation channel; future generations have no seat at all; the planetary science community speaks only through advisory channels. The excluded would argue that Article I's benefit clause and the common-heritage discourse condition or share extraction rights.
% DISAPPEARANCE_RATIONALE: If the extraction-permissive interpretation vanished overnight, national resource-title statutes and the licenses issued under them would lose their asserted legal basis; operators would hold no recognized title to extracted material, private investment would shift to state-run programs or stop, and the COPUOS regime question would become urgent rather than blocked.
% FOUNDING_PROBLEM: The 1967 treaty was drafted to prevent the extension of Cold War territorial competition into outer space: Article II bars national appropriation of celestial bodies so that no state can exclude others by claiming territory, while Article I keeps celestial bodies free for access and use by all.
% FOUNDING_PROBLEM_CORROBORATION: Flag-state governments and operator associations attest that the founding problem concerns sovereign claims only and is solved by non-appropriation plus private title; Moon Agreement parties, many non-spacefaring states, and a substantial segment of the legal academy attest that the founding problem includes unchecked private appropriation through the Article VI authorization route. COPUOS records, including the 2022 working-group mandate and the unresolved benefit-sharing debate, corroborate the contest from outside the benefiting parties, and no authoritative interpreter has resolved it.
narrative_ontology:disappearance_verdict(ost_article_ii_non_appropriation__extraction_permissive, world_rearranges).
narrative_ontology:founding_problem_status(ost_article_ii_non_appropriation__extraction_permissive, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ost_article_ii_non_appropriation__extraction_permissive, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ost_article_ii_non_appropriation__extraction_permissive, 'none', 1).
narrative_ontology:epsilon_provenance(ost_article_ii_non_appropriation__extraction_permissive, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ost_article_ii_non_appropriation__extraction_permissive_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ost_article_ii_non_appropriation__extraction_permissive, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ost_article_ii_non_appropriation__extraction_permissive_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.72 at the interval end) because resource access is gated by launch and extraction capability and by recognition from a handful of flag states, and no mechanism moves any share back to the excluded. Suppression (0.55) is moderate: the arrangement does not coerce non-extractors directly, but it forecloses their access through capability and legal non-recognition and offers them no exit. Theater (0.42) is the gap between the benefit-of-all-countries and common-heritage language and the actual distribution. Accessibility collapse (0.62) is partial: the conservation and regime readings remain legally articulable (the Moon Agreement, the 2022 COPUOS working group) but are hard to realize against a fait accompli. Resistance (0.58) is real but fragmented across states without extraction capability, Moon Agreement parties, scientific communities, and scholars. The measurement grid 1967/1979/1996/2015/2020/2026 is shared across all three tracked metrics; the 2015 inflection is the first national resource-title statute, and the suppression series tracks the licensing and supervisory machinery built after it.
 *
 * PERSPECTIVAL GAP:
 *   From the flag-state and operator seats, Article II is a stable coordination rule: no one claims territory, everyone may use, and title in what you extract provides the security that makes investment possible. From the non-spacefaring-state and Moon Agreement seats, the same structure reads as enclosure: the treaty's sharing language is declared aspirational while licenses convert the commons into recognized private holdings. The engine computes this divergence from the structural data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   flag_state_authorities are declared beneficiaries: they set the rules and their nationals collect, so their directionality sits near the beneficiary end. space_resource_operators are beneficiaries with payer exposure: they capture title but bear capital risk and legal uncertainty, so their d sits between symmetric and beneficiary. non_spacefaring_states and moon_agreement_state_parties are the declared targets: they bear the cost of exclusion, receive no compensation, and cannot exit the commons, so d sits near the full-target end for the trapped states and somewhat lower for the treaty parties that retain formal channels.
 *
 * MANDATROPHY ANALYSIS:
 *   The anti-territorial mandate is not atrophied: no state has claimed celestial territory and the norm is actively maintained, which is why this is not classified as a snare. The contested piece is the benefit-sharing mandate: the common-heritage discourse of the 1970s has thinned into non-binding language while the extraction regime has thickened. The tangled_rope claim records that the coordination function is real while the distribution is asymmetric; a rope claim would treat the exclusion as free, and a snare claim would deny the genuine coordination the no-sovereignty rule provides.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_scope_of_national_appropriation,
    'Does Article II''s prohibition of national appropriation reach private ownership of extracted resources, or only sovereign territorial claims?',
    'Multilateral codification at the COPUOS Working Group on Legal Aspects of Space Resource Activities, authoritative adjudication, or sustained and uniform state practice accepted as subsequent agreement under VCLT Article 31(3).',
    'If Article II reaches private actors, this reading''s beneficiary structure collapses: operators would hold no title and the arrangement would reduce to unilateral licensing. If it is limited to sovereign claims, the licensing regimes are lawful and extraction is a permitted use rather than an appropriation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_scope_of_national_appropriation, conceptual, 'Kernel contest over the scope of national appropriation; this constraint is the extraction_permissive reading, with commons_conservation and international_regime as sibling readings.').

omega_variable(
    article_i_benefit_sharing_enforceability,
    'Does Article I''s benefit-of-all-countries language impose a binding obligation on extraction, or is it aspirational?',
    'State practice and opinio juris evidence, or a multilateral instrument specifying benefit-sharing modalities.',
    'If binding, extraction is lawful only under a compensation or sharing mechanism, lowering the effective extraction borne by excluded states. If aspirational, the current distribution stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(article_i_benefit_sharing_enforceability, conceptual, 'Whether Article I''s benefit clause conditions resource extraction.').

omega_variable(
    safety_zones_territorial_character,
    'Do operational safety zones and deconfliction areas constitute de facto appropriation under Article II''s any-other-means clause?',
    'Case-by-case assessment of zone size, duration, and exclusion authority as practice accumulates, compared with analogous area-management regimes such as the Antarctic Treaty.',
    'If zones amount to appropriation in fact, the non-territorial character of the extraction regime is overstated and effective extraction rises further. If not, they remain ordinary use under Article I.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(safety_zones_territorial_character, empirical, 'Whether exclusionary operational zones cross the non-appropriation line.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ost_article_ii_non_appropriation__extraction_permissive, 1967, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ost__tr_t1967, ost_article_ii_non_appropriation__extraction_permissive, theater_ratio, 1967, 0.1).
narrative_ontology:measurement(ost__tr_t1979, ost_article_ii_non_appropriation__extraction_permissive, theater_ratio, 1979, 0.2).
narrative_ontology:measurement(ost__tr_t1996, ost_article_ii_non_appropriation__extraction_permissive, theater_ratio, 1996, 0.28).
narrative_ontology:measurement(ost__tr_t2015, ost_article_ii_non_appropriation__extraction_permissive, theater_ratio, 2015, 0.34).
narrative_ontology:measurement(ost__tr_t2020, ost_article_ii_non_appropriation__extraction_permissive, theater_ratio, 2020, 0.38).
narrative_ontology:measurement(ost__tr_t2026, ost_article_ii_non_appropriation__extraction_permissive, theater_ratio, 2026, 0.42).

% Extraction over time
narrative_ontology:measurement(ost__be_t1967, ost_article_ii_non_appropriation__extraction_permissive, base_extractiveness, 1967, 0.45).
narrative_ontology:measurement(ost__be_t1979, ost_article_ii_non_appropriation__extraction_permissive, base_extractiveness, 1979, 0.4).
narrative_ontology:measurement(ost__be_t1996, ost_article_ii_non_appropriation__extraction_permissive, base_extractiveness, 1996, 0.5).
narrative_ontology:measurement(ost__be_t2015, ost_article_ii_non_appropriation__extraction_permissive, base_extractiveness, 2015, 0.63).
narrative_ontology:measurement(ost__be_t2020, ost_article_ii_non_appropriation__extraction_permissive, base_extractiveness, 2020, 0.68).
narrative_ontology:measurement(ost__be_t2026, ost_article_ii_non_appropriation__extraction_permissive, base_extractiveness, 2026, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(ost__su_t1967, ost_article_ii_non_appropriation__extraction_permissive, suppression_requirement, 1967, 0.2).
narrative_ontology:measurement(ost__su_t1979, ost_article_ii_non_appropriation__extraction_permissive, suppression_requirement, 1979, 0.25).
narrative_ontology:measurement(ost__su_t1996, ost_article_ii_non_appropriation__extraction_permissive, suppression_requirement, 1996, 0.28).
narrative_ontology:measurement(ost__su_t2015, ost_article_ii_non_appropriation__extraction_permissive, suppression_requirement, 2015, 0.45).
narrative_ontology:measurement(ost__su_t2020, ost_article_ii_non_appropriation__extraction_permissive, suppression_requirement, 2020, 0.52).
narrative_ontology:measurement(ost__su_t2026, ost_article_ii_non_appropriation__extraction_permissive, suppression_requirement, 2026, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ost_article_ii_non_appropriation__extraction_permissive, resource_allocation).
narrative_ontology:affects_constraint(ost_article_ii_non_appropriation__extraction_permissive, ost_article_ii_non_appropriation__commons_conservation).
narrative_ontology:affects_constraint(ost_article_ii_non_appropriation__extraction_permissive, ost_article_ii_non_appropriation__international_regime).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the single colloquial claim that Article II non-appropriation governs space resource extraction. The extraction_permissive reading (this story) treats Article II as a sovereignty-only prohibition and is the upstream, practice-dominant member; it influences the international_regime reading by setting the fait-accompli baseline for any future regime, and coexists with the commons_conservation reading as a competing interpretation held by different parties. Each member carries its own epsilon, stakeholders, and classification; they are linked here rather than merged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
