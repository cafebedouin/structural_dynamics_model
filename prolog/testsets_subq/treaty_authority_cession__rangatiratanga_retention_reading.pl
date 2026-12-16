% ============================================================================
% CONSTRAINT STORY: treaty_authority_cession__rangatiratanga_retention_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_treaty_authority_cession__rangatiratanga_retention_reading, []).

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
 *   constraint_id: treaty_authority_cession__rangatiratanga_retention_reading
 *   human_readable: Treaty Authority Arrangement under the Rangatiratanga-Retention Reading
 *   domain: constitutional/indigenous_rights
 *
 * SUMMARY:
 *   Te Tiriti o Waitangi / the Treaty of Waitangi (1840) is a single
 *   instrument in two texts, and the authority it establishes is contested.
 *   This constraint is the rangatiratanga-retention reading: the MÄori text
 *   governs, and because it is the text the chiefs signed, contra proferentem
 *   resolves ambiguities against the drafter, the Crown. On this reading
 *   kÄwanatanga is a limited governance authority, tino rangatiratanga is
 *   retained chiefly authority over lands and taonga, and the relationship is
 *   a partnership requiring ongoing hapÅ« consent for the exercise of
 *   authority. The reading does not deny that the arrangement coordinates
 *   anything; it denies that the coordination has been on consensual terms.
 *   It is one reading of the treaty_authority_cession kernel, linked to its
 *   siblings through network.affects_constraints; the sibling readings are
 *   other constraints, not parts of this one.
 *
 * KEY AGENTS:
 *   - the_crown: agenda setter (institutional/arbitrage) â administers the relationship, interprets the instrument, and holds the authority at issue
 *   - hapu_and_iwi: bearer of costs (organized/identity_locked) â hold rangatiratanga and absorb the transfer of land and authority
 *   - pakeha_settler_polity: inheritor (powerful/mobile) â holds the material results of the arrangement without administering it
 *   - waitangi_tribunal: analytical seat (institutional/analytical) â a Crown body that can find but not grant
 *   - crown_courts: interpreter (institutional/constrained) â define meaning under parliamentary supremacy
 *   - hapu_rejecting_settlement_framework: excluded voice (organized/identity_locked) â refuse the process that proceeds without them
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(treaty_authority_cession__rangatiratanga_retention_reading, 0.76).
domain_priors:suppression_score(treaty_authority_cession__rangatiratanga_retention_reading, 0.68).
domain_priors:theater_ratio(treaty_authority_cession__rangatiratanga_retention_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(treaty_authority_cession__rangatiratanga_retention_reading, extractiveness, 0.76).
narrative_ontology:constraint_metric(treaty_authority_cession__rangatiratanga_retention_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(treaty_authority_cession__rangatiratanga_retention_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(treaty_authority_cession__rangatiratanga_retention_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(treaty_authority_cession__rangatiratanga_retention_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(treaty_authority_cession__rangatiratanga_retention_reading, tangled_rope).
narrative_ontology:human_readable(treaty_authority_cession__rangatiratanga_retention_reading, "Treaty Authority Arrangement under the Rangatiratanga-Retention Reading").
narrative_ontology:topic_domain(treaty_authority_cession__rangatiratanga_retention_reading, "constitutional/indigenous_rights").

domain_priors:requires_active_enforcement(treaty_authority_cession__rangatiratanga_retention_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(treaty_authority_cession__rangatiratanga_retention_reading, '6ab625de-96eb-4bdc-a123-fd3c3ff76ea9').
narrative_ontology:cs_kernel_codification('6ab625de-96eb-4bdc-a123-fd3c3ff76ea9', fixed_text).
narrative_ontology:cs_authority_grounding('6ab625de-96eb-4bdc-a123-fd3c3ff76ea9', extraction).
narrative_ontology:cs_interpretation_layer_present('6ab625de-96eb-4bdc-a123-fd3c3ff76ea9').
narrative_ontology:cs_reading_relation('6ab625de-96eb-4bdc-a123-fd3c3ff76ea9', treaty_authority_cession__crown_cession_reading, forecloses).
narrative_ontology:cs_reading_relation('6ab625de-96eb-4bdc-a123-fd3c3ff76ea9', treaty_authority_cession__biculturalism_reading, influences).
narrative_ontology:cs_reading_relation('6ab625de-96eb-4bdc-a123-fd3c3ff76ea9', treaty_authority_cession__retrospective_snare_exposure, influences).
narrative_ontology:cs_axiom('6ab625de-96eb-4bdc-a123-fd3c3ff76ea9', foundational, maori_text_authoritative_under_contra_proferentem).
narrative_ontology:cs_axiom_status(maori_text_authoritative_under_contra_proferentem, holdable).
narrative_ontology:cs_axiom_grounding('6ab625de-96eb-4bdc-a123-fd3c3ff76ea9', maori_text_authoritative_under_contra_proferentem, conventional).
narrative_ontology:cs_axiom('6ab625de-96eb-4bdc-a123-fd3c3ff76ea9', foundational, authority_exercise_requires_hapu_consent).
narrative_ontology:cs_axiom_status(authority_exercise_requires_hapu_consent, holdable).
narrative_ontology:cs_axiom_grounding('6ab625de-96eb-4bdc-a123-fd3c3ff76ea9', authority_exercise_requires_hapu_consent, deontological).
narrative_ontology:cs_axiom('6ab625de-96eb-4bdc-a123-fd3c3ff76ea9', secondary, kawanatanga_limited_to_governance_not_sovereignty).
narrative_ontology:cs_axiom_status(kawanatanga_limited_to_governance_not_sovereignty, holdable).
narrative_ontology:cs_axiom_grounding('6ab625de-96eb-4bdc-a123-fd3c3ff76ea9', kawanatanga_limited_to_governance_not_sovereignty, conventional).
narrative_ontology:cs_reference_frame('6ab625de-96eb-4bdc-a123-fd3c3ff76ea9', rangatiratanga_retained_partnership).
narrative_ontology:cs_drift_state('6ab625de-96eb-4bdc-a123-fd3c3ff76ea9', contemporary_settlement_era, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('6ab625de-96eb-4bdc-a123-fd3c3ff76ea9', '').
narrative_ontology:cs_kernel_id(treaty_authority_cession__rangatiratanga_retention_reading, treaty_authority_cession).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(treaty_authority_cession__rangatiratanga_retention_reading, the_crown).
narrative_ontology:constraint_beneficiary(treaty_authority_cession__rangatiratanga_retention_reading, pakeha_settler_polity).
narrative_ontology:constraint_victim(treaty_authority_cession__rangatiratanga_retention_reading, hapu_and_iwi).
narrative_ontology:constraint_vindicates(treaty_authority_cession__rangatiratanga_retention_reading, treaty_partnership_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the Treaty relationship: it negotiates and signs settlements, drafts and passes the statutes that determine how the Treaty is recognised, funds the Tribunal, and chooses which text and which forum to argue in. Its claim to legitimate authority over Aotearoa rests on the same instrument it interprets. It can move an issue between the courts, the Tribunal, and Parliament, and a matter that is actionable in one forum can be closed in another.
narrative_ontology:constraint_stakeholder(treaty_authority_cession__rangatiratanga_retention_reading, the_crown, agenda_setter,
    institutional, generational, arbitrage, national).

% Hold rangatiratanga over land, waterways, language, and people, and meet Crown authority in every domain from resource consents to language policy to the legal status of customary title. Engaging the Crown runs through claims, mandates, and settlement negotiations that require corporate structures and acceptance of the Crown's process and timetable. There is no position outside the relationship from which to be hapÅ«: leaving would mean abandoning the claims and the identity that carries them.
narrative_ontology:constraint_stakeholder(treaty_authority_cession__rangatiratanga_retention_reading, hapu_and_iwi, payer,
    organized, generational, identity_locked, national).

% Inherits the land base, institutions, and legal order built on Crown sovereignty. Most of its members meet the Treaty through symbolism, school curricula, and occasional referenda rather than through negotiation; those with means can move between regions or countries if the constitutional settlement changes. It is not uniform: many of its members actively support rangatiratanga claims, and individuals can dissent while the collective still holds the advantage.
narrative_ontology:constraint_stakeholder(treaty_authority_cession__rangatiratanga_retention_reading, pakeha_settler_polity, beneficiary,
    powerful, biographical, mobile, national).

% A Crown institution that investigates claims and recommends remedies. Its reports, including the finding that the chiefs did not cede sovereignty in 1840, carry public weight but not binding force; it can recommend but not grant, and its statute limits which claims it may hear and what it may award.
narrative_ontology:constraint_stakeholder(treaty_authority_cession__rangatiratanga_retention_reading, waitangi_tribunal, observer,
    institutional, generational, analytical, national).

% Interpret the Treaty and the statutes that refer to it. They have affirmed partnership and required both texts to be considered, while also refusing to read the MÄori text as leaving sovereignty with hapÅ« and declining to override clear legislation. Bound by precedent and by parliamentary supremacy, they can define the meaning of the arrangement but not reallocate its authority.
narrative_ontology:constraint_stakeholder(treaty_authority_cession__rangatiratanga_retention_reading, crown_courts, agenda_setter,
    institutional, generational, constrained, national).

% Reject the settlement process on the ground that negotiating with the Crown ratifies an authority they never ceded. They are not at the table: settlements proceed with mandated entities, and their objections are handled as matters internal to MÄori rather than as conditions on the Crown. They hold that rangatiratanga is an existing authority, not a claim to be resolved.
narrative_ontology:constraint_stakeholder(treaty_authority_cession__rangatiratanga_retention_reading, hapu_rejecting_settlement_framework, excluded,
    organized, generational, identity_locked, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(treaty_authority_cession__rangatiratanga_retention_reading, the_crown).
narrative_ontology:fixing_cost_class(treaty_authority_cession__rangatiratanga_retention_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single political and legal order across two founding polities: it provides the shared framework within which the Crown and hapÅ« negotiate authority, settle claims, regulate land and resources, and conduct a continuous constitutional relationship that neither party can simply exit.
% TRANSFER_FUNCTION: Moves authority and land: kÄwanatanga is exercised by the Crown while rangatiratanga is asserted by hapÅ«, and the terms of that division together with land and resources are transferred through settlements, legislation, and tenure regimes. Historically it moved land outright from hapÅ« to the Crown and to settler purchasers.
% ABSENT_VOICES: HapÅ« that reject the settlement framework are absent from negotiations; so are future generations bound by 'full and final' settlements, and the chiefs who signed the MÄori text, whose understanding survives only in their recorded words and in later interpretation. The Tribunal hears them in the record but has no power to grant.
% DISAPPEARANCE_RATIONALE: The Treaty anchors New Zealand's constitutional order: Tribunal jurisdiction, settlement processes, resource management provisions, MÄori land tenure, and the language framework all rest on it. If it vanished overnight, the Crown's claim to legitimate authority over MÄori would have to be reconstituted or abandoned, and the property distribution built on land alienation would become an open question.
% FOUNDING_PROBLEM: In 1840 the Crown sought to establish authority over a territory it had only partially acquired, extend British law to growing settlements, and protect MÄori from land speculators and imperial rivals, while chiefs sought alliance, protection from European predation and inter-tribal warfare, and retention of their authority over their lands and people.
% FOUNDING_PROBLEM_CORROBORATION: The Crown attests that the founding problem of an orderly shared polity remains live and that settlements resolve it. The Waitangi Tribunal's Te Paparahi o Te Raki report (2014), independent historians (Orange, Binney, Belich), and hapÅ« claimants attest that the chiefs understood the problem differently and that the arrangement has outlived its original terms. No source outside the Crown attests that the Crown's account of the signing is complete.
narrative_ontology:disappearance_verdict(treaty_authority_cession__rangatiratanga_retention_reading, world_rearranges).
narrative_ontology:founding_problem_status(treaty_authority_cession__rangatiratanga_retention_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(treaty_authority_cession__rangatiratanga_retention_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(treaty_authority_cession__rangatiratanga_retention_reading, 'none', 1).
narrative_ontology:epsilon_provenance(treaty_authority_cession__rangatiratanga_retention_reading, 0.76, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(treaty_authority_cession__rangatiratanga_retention_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(treaty_authority_cession__rangatiratanga_retention_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(treaty_authority_cession__rangatiratanga_retention_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is tangled_rope because the standing arrangement does both things: it sustains a single legal and political order that neither party can exit (genuine coordination), and it has moved land and authority from hapÅ« to the Crown and settler purchasers while the Crown controls the terms on which rangatiratanga is recognised (asymmetric transfer, held in place by active enforcement through legislation, courts, and settlement mandates). Extractiveness is authored at 0.76 because the referent is the standing arrangement, not the partnership the reading would prefer: on the reading's own evidence, near-complete land alienation and unilateral legislative authority are large transfers. Suppression (0.68) is the requirement to keep the arrangement in place against resistance (0.62), not a measure of MÄori consent. Theater (0.42) is substantial but not dominant: settlement negotiation and Tribunal process are real work whose outcome is bounded by the Crown's power to legislate the framework and cap the remedy. The temporal series runs on one shared grid (0, 6, 12, 18, 24, 30), normalized so that t=0 is 1840 and t=30 the present: extractiveness peaks in the land-court and confiscation era, falls with the Tribunal and settlement era, and rises again as settlements are capped and 'full and final' extinguishment is enforced. suppression_requirement is authored because enforcement capacity is exactly what the story tracks: war and land court, statutory relaxation, then renewed legislative pressure.
 *
 * PERSPECTIVAL GAP:
 *   From the Crown's seat the arrangement is a functioning constitutional order: it delivers a single state, a Tribunal, settlements, and a rule-of-law framework, and the Crown's own account has the Treaty completing a cession it then governs. From hapÅ« seats the same structure looks quite different: authority is exercised without consent, the forum that hears objections cannot grant remedies, and the settlement that resolves a claim extinguishes it. The Tribunal can see both, being a Crown body whose findings have repeatedly favoured claimants while its recommendations bind no one. The settler polity mostly experiences the arrangement as background condition rather than as a bargain. The engine computes these per-seat divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   the_crown is the structural beneficiary of the authority in question and holds arbitrage-grade positional advantage (it can choose text and forum), placing it near the beneficiary end of d. pakeha_settler_polity inherits the material results and is mobile, also near the beneficiary end. hapu_and_iwi bear the transfer and are identity-locked: rangatiratanga is constitutive, so exit is not available in the way it is for mobile agents, placing them near the full-target end. The Tribunal and the courts sit nearer the middle by role: they are Crown institutions whose reasoning has often favoured claimants, which is a real but non-authoritative benefit. hapu_rejecting_settlement_framework are excluded from the process and pay the consequences of exclusion without a seat at the table.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (extending law to a frontier and securing a relationship between two polities) is contested as to whether it is live. On the Crown's account it is live and the arrangement is functional. On the claimants' account the original coordination mandate has been replaced by an administrative settlement industry whose output is bounded by the Crown's own statute. The classification prevents the error of reading the settlement process as pure coordination: participation, compensation, and apology are real, and the authority transfer continues in the same operation. It also prevents the error of reading it as pure extraction: the legal order, the language framework, and the Tribunal are genuine goods that MÄori have also fought to build and use.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_divergence,
    'What structural change follows if the sibling crown_cession_reading is adopted instead of this reading?',
    'Compare the readings'' beneficiary/victim sets and directionality: under the crown_cession reading the English text controls and kÄwanatanga equals full sovereignty, so rangatiratanga becomes a delegated grant revocable by statute rather than a retained authority.',
    'If the crown_cession reading is adopted, hapÅ« move from holders of retained authority to holders of delegated and revocable rights; the coordination story stays the same but the victim set''s claim on authority disappears, and the arrangement reads from the Crown''s seat as ordinary governance rather than as unconsented transfer.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_divergence, conceptual, 'This constraint is one reading of kernel treaty_authority_cession; a sibling reading would relocate rangatiratanga from retained authority to delegated grant.').

omega_variable(
    contra_proferentem_scope,
    'Does applying the MÄori text under contra proferentem actually limit Crown authority, or does it produce interpretive generosity that leaves the allocation of authority untouched?',
    'Case-by-case review of appellate decisions applying the MÄori text: track whether the doctrine has ever constrained a substantive Crown power, as opposed to informing consultation or resource-management discretion, and compare outcomes across statutes that do and do not reference the Treaty.',
    'If the doctrine is confined to rhetoric and process, the arrangement is closer to pure transfer dressed in partnership language and the extractiveness series should be read as steeper; if it constrains substantive powers, the coordination component is larger and the extraction reading is lower.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(contra_proferentem_scope, empirical, 'Whether MÄori-text interpretation constrains Crown power substantively or only procedurally.').

omega_variable(
    hapu_consent_standard,
    'What counts as hapÅ« consent for the exercise of authority, and who determines it?',
    'Examine mandate processes in settlements, hapÅ« assemblies, and case law on consultation versus consent; compare with constitutional practice elsewhere for indigenous consent standards.',
    'A weak standard (consultation) leaves the arrangement close to unilateral Crown authority; a strong standard (consent with a hapÅ« veto) would make it genuinely partnership-based and would require the Crown to give up arbitral authority. The reading''s classification is sensitive to which standard is treated as canonical.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(hapu_consent_standard, preference, 'What consent requires and who speaks for hapÅ«.').

omega_variable(
    translation_asymmetry_magnitude,
    'How large is the semantic gap between the two texts: kÄwanatanga against sovereignty, and tino rangatiratanga against ''full exclusive and undisturbed possession''?',
    'Lexical and contextual analysis of the MÄori text by MÄori-language scholars, together with the 1840 records of chiefs'' speeches at signing (Williams, Parkinson, Orange) and the Tribunal''s Te Raki findings.',
    'A large gap supports the reading that the chiefs retained authority and could not have intended cession, making the transfer retrospective and non-consensual; a small gap supports the Crown''s reading.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(translation_asymmetry_magnitude, empirical, 'The magnitude of the semantic divergence between Te Tiriti and the Treaty.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(treaty_authority_cession__rangatiratanga_retention_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(trea_tr_t0, treaty_authority_cession__rangatiratanga_retention_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(trea_tr_t6, treaty_authority_cession__rangatiratanga_retention_reading, theater_ratio, 6, 0.26).
narrative_ontology:measurement(trea_tr_t12, treaty_authority_cession__rangatiratanga_retention_reading, theater_ratio, 12, 0.3).
narrative_ontology:measurement(trea_tr_t18, treaty_authority_cession__rangatiratanga_retention_reading, theater_ratio, 18, 0.36).
narrative_ontology:measurement(trea_tr_t24, treaty_authority_cession__rangatiratanga_retention_reading, theater_ratio, 24, 0.4).
narrative_ontology:measurement(trea_tr_t30, treaty_authority_cession__rangatiratanga_retention_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(trea_be_t0, treaty_authority_cession__rangatiratanga_retention_reading, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(trea_be_t6, treaty_authority_cession__rangatiratanga_retention_reading, base_extractiveness, 6, 0.52).
narrative_ontology:measurement(trea_be_t12, treaty_authority_cession__rangatiratanga_retention_reading, base_extractiveness, 12, 0.72).
narrative_ontology:measurement(trea_be_t18, treaty_authority_cession__rangatiratanga_retention_reading, base_extractiveness, 18, 0.8).
narrative_ontology:measurement(trea_be_t24, treaty_authority_cession__rangatiratanga_retention_reading, base_extractiveness, 24, 0.68).
narrative_ontology:measurement(trea_be_t30, treaty_authority_cession__rangatiratanga_retention_reading, base_extractiveness, 30, 0.76).

% Suppression requirement over time
narrative_ontology:measurement(trea_su_t0, treaty_authority_cession__rangatiratanga_retention_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(trea_su_t6, treaty_authority_cession__rangatiratanga_retention_reading, suppression_requirement, 6, 0.48).
narrative_ontology:measurement(trea_su_t12, treaty_authority_cession__rangatiratanga_retention_reading, suppression_requirement, 12, 0.68).
narrative_ontology:measurement(trea_su_t18, treaty_authority_cession__rangatiratanga_retention_reading, suppression_requirement, 18, 0.74).
narrative_ontology:measurement(trea_su_t24, treaty_authority_cession__rangatiratanga_retention_reading, suppression_requirement, 24, 0.58).
narrative_ontology:measurement(trea_su_t30, treaty_authority_cession__rangatiratanga_retention_reading, suppression_requirement, 30, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(treaty_authority_cession__rangatiratanga_retention_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(treaty_authority_cession__rangatiratanga_retention_reading, treaty_authority_cession__crown_cession_reading).
narrative_ontology:affects_constraint(treaty_authority_cession__rangatiratanga_retention_reading, treaty_authority_cession__biculturalism_reading).
narrative_ontology:affects_constraint(treaty_authority_cession__rangatiratanga_retention_reading, treaty_authority_cession__retrospective_snare_exposure).

% DUAL FORMULATION NOTE:
% The treaty_authority_cession kernel decomposes into readings that share one instrument but differ in which text governs, what kÄwanatanga means, and whether rangatiratanga is retained or delegated. Their Îµ values diverge because the same 1840 events produce different beneficiary/victim structures under each reading: a cession reading locates authority in the Crown and treats hapÅ« rights as delegated; this reading locates retained authority in hapÅ« and treats unconsented Crown exercise as transfer; the retrospective-snare reading treats the textual divergence itself as the mechanism. These are separate constraints, not one constraint viewed from several angles.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
