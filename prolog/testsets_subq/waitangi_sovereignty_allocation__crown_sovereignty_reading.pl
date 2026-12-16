% ============================================================================
% CONSTRAINT STORY: waitangi_sovereignty_allocation__crown_sovereignty_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_waitangi_sovereignty_allocation__crown_sovereignty_reading, []).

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
 *   constraint_id: waitangi_sovereignty_allocation__crown_sovereignty_reading
 *   human_readable: Article I Cession and Westminster Parliamentary Supremacy in Aotearoa New Zealand
 *   domain: constitutional_law/indigenous_rights/post_colonial_governance
 *
 * SUMMARY:
 *   The English text of Article I records that the signatories ceded
 *   sovereignty to the Crown absolutely and without reservation, and the
 *   constitutional order of Aotearoa New Zealand has been built on that
 *   reading: the Crown in Parliament holds plenary legislative authority, the
 *   courts cannot invalidate statutes for breaching the Treaty, and MÄori
 *   interests are legally protected only as statutes provide. The constraint
 *   is a working legal order: it coordinates all residents under one law
 *   while transferring authority and land away from MÄori collectives.
 *   Across the 185-year interval its extractiveness peaked with the land wars
 *   and native-land legislation, eased as Treaty jurisprudence and
 *   settlements developed, and remains contested at the end of the interval.
 *
 * KEY AGENTS:
 *   - crown_in_parliament: primary agenda-setter and beneficiary (institutional/arbitrage) â holds plenary sovereignty and controls allocation
 *   - maori_hapu_iwi_claimants: primary target (organized/identity_locked) â bears the subordination of authority and the loss of land
 *   - settler_electoral_majority: beneficiary (organized/mobile) â receives the property order and democratic control
 *   - iwi_post_settlement_entities: dual-positioned agent (organized/constrained) â collects redress and extinguishes claims
 *   - waitangi_tribunal: institutional insider (institutional/constrained) â inquires and recommends without binding power
 *   - nz_judiciary: institutional administrator (institutional/analytical) â applies parliamentary supremacy and interprets statutory Treaty clauses
 *   - urban_maori_absent_from_settlement: excluded seat (moderate/constrained) â affected without a mandate in the settlement framework
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(waitangi_sovereignty_allocation__crown_sovereignty_reading, 0.62).
domain_priors:suppression_score(waitangi_sovereignty_allocation__crown_sovereignty_reading, 0.5).
domain_priors:theater_ratio(waitangi_sovereignty_allocation__crown_sovereignty_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(waitangi_sovereignty_allocation__crown_sovereignty_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(waitangi_sovereignty_allocation__crown_sovereignty_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(waitangi_sovereignty_allocation__crown_sovereignty_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(waitangi_sovereignty_allocation__crown_sovereignty_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(waitangi_sovereignty_allocation__crown_sovereignty_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(waitangi_sovereignty_allocation__crown_sovereignty_reading, tangled_rope).
narrative_ontology:human_readable(waitangi_sovereignty_allocation__crown_sovereignty_reading, "Article I Cession and Westminster Parliamentary Supremacy in Aotearoa New Zealand").
narrative_ontology:topic_domain(waitangi_sovereignty_allocation__crown_sovereignty_reading, "constitutional_law/indigenous_rights/post_colonial_governance").

domain_priors:requires_active_enforcement(waitangi_sovereignty_allocation__crown_sovereignty_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(waitangi_sovereignty_allocation__crown_sovereignty_reading, 'f07ce41b-be7a-4237-b3c3-24a055223ebd').
narrative_ontology:cs_kernel_codification('f07ce41b-be7a-4237-b3c3-24a055223ebd', fixed_text).
narrative_ontology:cs_authority_grounding('f07ce41b-be7a-4237-b3c3-24a055223ebd', lineage).
narrative_ontology:cs_interpretation_layer_present('f07ce41b-be7a-4237-b3c3-24a055223ebd').
narrative_ontology:cs_reading_relation('f07ce41b-be7a-4237-b3c3-24a055223ebd', waitangi_sovereignty_allocation__partnership_reading, coexists_with).
narrative_ontology:cs_reading_relation('f07ce41b-be7a-4237-b3c3-24a055223ebd', waitangi_sovereignty_allocation__rangatiratanga_reading, forecloses).
narrative_ontology:cs_axiom('f07ce41b-be7a-4237-b3c3-24a055223ebd', foundational, article_one_unreserved_cession).
narrative_ontology:cs_axiom_status(article_one_unreserved_cession, holdable).
narrative_ontology:cs_axiom_grounding('f07ce41b-be7a-4237-b3c3-24a055223ebd', article_one_unreserved_cession, conventional).
narrative_ontology:cs_axiom('f07ce41b-be7a-4237-b3c3-24a055223ebd', foundational, parliament_adjudicates_treaty_rights).
narrative_ontology:cs_axiom_status(parliament_adjudicates_treaty_rights, holdable).
narrative_ontology:cs_axiom_grounding('f07ce41b-be7a-4237-b3c3-24a055223ebd', parliament_adjudicates_treaty_rights, conventional).
narrative_ontology:cs_axiom('f07ce41b-be7a-4237-b3c3-24a055223ebd', secondary, english_text_governs_where_texts_conflict).
narrative_ontology:cs_axiom_status(english_text_governs_where_texts_conflict, holdable).
narrative_ontology:cs_axiom_grounding('f07ce41b-be7a-4237-b3c3-24a055223ebd', english_text_governs_where_texts_conflict, conventional).
narrative_ontology:cs_reference_frame('f07ce41b-be7a-4237-b3c3-24a055223ebd', absolute_cession_article_i).
narrative_ontology:cs_drift_state('f07ce41b-be7a-4237-b3c3-24a055223ebd', post_treaty_principles_debate, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('f07ce41b-be7a-4237-b3c3-24a055223ebd', '').
narrative_ontology:cs_kernel_id(waitangi_sovereignty_allocation__crown_sovereignty_reading, waitangi_sovereignty_allocation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(waitangi_sovereignty_allocation__crown_sovereignty_reading, crown_in_parliament).
narrative_ontology:constraint_beneficiary(waitangi_sovereignty_allocation__crown_sovereignty_reading, settler_electoral_majority).
narrative_ontology:constraint_victim(waitangi_sovereignty_allocation__crown_sovereignty_reading, maori_hapu_iwi_claimants).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(waitangi_sovereignty_allocation__crown_sovereignty_reading, iwi_post_settlement_entities).
narrative_ontology:constraint_victim(waitangi_sovereignty_allocation__crown_sovereignty_reading, iwi_post_settlement_entities).
narrative_ontology:constraint_vindicates(waitangi_sovereignty_allocation__crown_sovereignty_reading, parliamentary_supremacy_doctrine).
narrative_ontology:constraint_vindicates(waitangi_sovereignty_allocation__crown_sovereignty_reading, treaty_rights_are_statutory_only).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds and exercises plenary legislative authority. It defines the Treaty's legal meaning in statute, funds and settles claims, directs litigation, and can legislate over any asserted MÄori right without MÄori consent. It inherited the sovereignty arrangement and can adjust its terms at low cost to itself, so its exposure is mostly administrative.
narrative_ontology:constraint_stakeholder(waitangi_sovereignty_allocation__crown_sovereignty_reading, crown_in_parliament, agenda_setter,
    institutional, generational, arbitrage, national).

% Descent-based communities whose authority claims rest on the MÄori text and on unbroken occupation. They bear the subordination of their authority to parliamentary will, pursue claims through the Tribunal and settlement process, and are bound to particular lands and waterways, so abandoning the claim would mean abandoning identity and place. Redress reaches them only on terms the Crown determines.
narrative_ontology:constraint_stakeholder(waitangi_sovereignty_allocation__crown_sovereignty_reading, maori_hapu_iwi_claimants, payer,
    organized, generational, identity_locked, national).

% The democratic majority whose votes constitute the government. It inherits the property order and legal certainty the arrangement produces, can change governments but not the constitutional structure, and is only lightly exposed to the costs imposed on others. It need not consent to, or even notice, the arrangement for the arrangement to keep operating.
narrative_ontology:constraint_stakeholder(waitangi_sovereignty_allocation__crown_sovereignty_reading, settler_electoral_majority, beneficiary,
    organized, biographical, mobile, national).

% Governance entities created through settlements. They receive redress payments and assets and, in exchange, must extinguish their iwi's historical claims. Their institutional standing now depends on the framework they negotiated, which gives them an interest in its stability even where hapÅ« dispute that the entities speak for them.
narrative_ontology:constraint_stakeholder(waitangi_sovereignty_allocation__crown_sovereignty_reading, iwi_post_settlement_entities, beneficiary,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(waitangi_sovereignty_allocation__crown_sovereignty_reading, iwi_post_settlement_entities, payer).

% A Crown-established body that hears claims, produces historical findings, and recommends redress. It sets the agenda for what counts as a Treaty breach and administers the evidentiary process, but its recommendations do not bind Parliament and its jurisdiction is defined by statute. Its reports are cited by claimants and frequently set aside by the Crown.
narrative_ontology:constraint_stakeholder(waitangi_sovereignty_allocation__crown_sovereignty_reading, waitangi_tribunal, agenda_setter,
    institutional, generational, constrained, national).

% Applies the constitutional order. It cannot invalidate a statute for breaching the Treaty, but it interprets statutes and can recognize Treaty principles where Parliament's wording allows. Its capacity to protect MÄori interests therefore depends on language the Crown in Parliament controls; it has both upheld Crown authority and, at narrow moments, constrained its exercise.
narrative_ontology:constraint_stakeholder(waitangi_sovereignty_allocation__crown_sovereignty_reading, nz_judiciary, agenda_setter,
    institutional, generational, analytical, national).

% MÄori whose interests are not captured by descent-based iwi mandates, including many urban MÄori. They are affected by settlements and constitutional decisions but hold no negotiating seat under the iwi-centric framework, which assumes iwi entities speak for all MÄori. They would object to the distribution being settled without them, but they are not in the room.
narrative_ontology:constraint_stakeholder(waitangi_sovereignty_allocation__crown_sovereignty_reading, urban_maori_absent_from_settlement, excluded,
    moderate, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(waitangi_sovereignty_allocation__crown_sovereignty_reading, crown_in_parliament).
narrative_ontology:fixing_cost_class(waitangi_sovereignty_allocation__crown_sovereignty_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single legal and political order across Aotearoa New Zealand: one legislature, one court system, peaceful transfer of power, a common property register, and a statutory process for hearing and settling MÄori claims. It solves the problem of governing a settler state without continuous war and gives all residents a shared legal framework.
% TRANSFER_FUNCTION: Moves authority and land from MÄori collectives to the Crown, and moves money and assets from the Crown back to selected iwi entities as redress, while keeping final decision-making power in Parliament. MÄori interests are converted into claims the Crown's process administers; the settler majority receives the resulting property order and legal certainty.
% ABSENT_VOICES: HapÅ« whose mandate is not captured by iwi settlement entities, urban MÄori without iwi affiliation, and those who assert retained authority rather than claims-based redress. They would argue that a sovereignty dispute has been converted into a property claim and that MÄori consent to the constitutional order has never been sought. They appear only as objectors inside Crown-defined processes.
% DISAPPEARANCE_RATIONALE: If the arrangement vanished overnight, the source of final legal authority, the basis of land title, and the distribution of settlement assets would all have to be re-founded. The treaty settlement framework, the MÄori seats, statutory Treaty clauses, and the assumption that Parliament is the last word in law would lose their basis at once. The rearrangement would be contested and uneven, but no part of the current legal order would be untouched.
% FOUNDING_PROBLEM: How to establish a settler state with a single legal order on land already governed by MÄori, at tolerable military and political cost, and with a claimed consensual basis.
% FOUNDING_PROBLEM_CORROBORATION: The Crown attests that the problem was solved by cession in 1840 and that remaining grievances are handled through settlements. From outside the benefiting parties, Waitangi Tribunal historical findings, descendants of the MÄori text signatories, independent constitutional scholars, and international human-rights bodies have attested that the basis of the arrangement remains disputed. No seat outside the Crown asserts that the problem is closed.
narrative_ontology:disappearance_verdict(waitangi_sovereignty_allocation__crown_sovereignty_reading, world_rearranges).
narrative_ontology:founding_problem_status(waitangi_sovereignty_allocation__crown_sovereignty_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(waitangi_sovereignty_allocation__crown_sovereignty_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(waitangi_sovereignty_allocation__crown_sovereignty_reading, 'none', 1).
narrative_ontology:epsilon_provenance(waitangi_sovereignty_allocation__crown_sovereignty_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(waitangi_sovereignty_allocation__crown_sovereignty_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(waitangi_sovereignty_allocation__crown_sovereignty_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(waitangi_sovereignty_allocation__crown_sovereignty_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently: claimed_type is the authoring seat's structural judgment, while the metrics describe how the arrangement actually operates. Extractiveness ends the interval at 0.62: the order transfers authority and resources away from MÄori collectives, but open coercion has receded and some redress flows back through settlements. Suppression ends at 0.50: it peaked in the 1860s at 0.90 with war, confiscation, and martial law, and now works legally, through statutory limits on claims, restricted court remedies, and Crown control of settlement terms. Theater ends at 0.45: Treaty-principles discourse, Tribunal reports, and settlement ceremonies are partly functional and partly performative, since Crown authority over the outcome is never at stake. Accessibility collapse (0.60) records that alternatives to parliamentary supremacy are still conceivable but legally foreclosed; resistance (0.55) records sustained MÄori opposition from the 1840s to the present. Every temporal series is authored on one shared grid (t = 0, 25, 37, 67, 135, 164, 185) so no metric is sampled on a different set of time points.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge by structure, not by opinion. From the crown_in_parliament seat, the arrangement is a functioning constitutional order it maintains at real cost (courts, settlements, administration), and any change is a legislative question it can manage. From the maori_hapu_iwi_claimants seat, the same machinery is the mechanism by which authority is denied: the Tribunal hears but cannot bind, settlements require extinguishment, and the Crown sets the terms. The settler_electoral_majority seat rarely experiences the constraint at all, since it receives legal certainty and the property order as background conditions. iwi_post_settlement_entities sit between: they collect redress yet depend on the framework that extinguishes claims. waitangi_tribunal is an insider whose findings are advisory, so its agenda power is real but bounded. urban_maori_absent_from_settlement has no seat at all.
 *
 * DIRECTIONALITY LOGIC:
 *   crown_in_parliament is the structural beneficiary and administrator: it holds plenary authority and controls allocation, so its directionality sits near the beneficiary end even though it carries administrative costs. settler_electoral_majority is a beneficiary in a looser sense: it collects the property order and legal certainty without running it. maori_hapu_iwi_claimants are the declared victims: they bear the transfer, are locked to specific places and descent lines, and have constrained exit, so their directionality sits near the full-target end. iwi_post_settlement_entities are mixed, holding both a collection role and a relinquishment role, so the derivation should place them nearer the middle. waitangi_tribunal and nz_judiciary are institutional insiders, neither declared beneficiaries nor victims. No directionality_overrides are declared because the beneficiary and victim declarations already distinguish the seats, and the two organized seats are separated by their exit options rather than by an override.
 *
 * MANDATROPHY ANALYSIS:
 *   Read only from the Crown's self-description, the story would look like pure coordination: a functioning democracy with Treaty settlements. Read only from the claimants' critique, it would look like pure extraction: unconsented sovereignty with a consultative theater. Neither alone is adequate. The tangled_rope classification keeps both facts: the coordination is real (single legal order, courts, peaceful transfer of power, statutory remedies) and the extraction is real (unilateral allocation, extinguishment of claims, subordination of asserted MÄori authority to parliamentary will). The R5 interview shows why the mandate question stays live: the founding problem, establishing a settler legal order on MÄori-governed land with a claimed consensual basis, is disputed by the parties themselves, so the arrangement can be dismissed neither as inertia nor as fully consensual.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    article_i_translation_asymmetry,
    'Does the English text''s ''sovereignty'' correspond to the MÄori text''s ''kÄwanatanga'', and does that correspondence narrow the authority actually ceded?',
    'Comparative textual and historical scholarship, Waitangi Tribunal findings, and judicial interpretation of the two texts.',
    'If kÄwanatanga means governorship rather than full sovereignty, this reading''s cession premise weakens and the arrangement shifts toward non-consensual extraction; if the texts are reconciled as complete cession, the reading''s authority stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(article_i_translation_asymmetry, conceptual, 'Whether the authority ceded in Article I is full sovereignty or settler governorship.').

omega_variable(
    reading_relative_extractiveness,
    'Is the measured extractiveness stable across the kernel''s readings, or does each reading instantiate a different constraint?',
    'Compare extractiveness across the sibling readings generated from the same kernel; if the values diverge widely, treat the kernel as a constraint family.',
    'Wide divergence confirms the Îµ-invariance decomposition: the kernel is a family of constraints, not one constraint with a measurement parameter.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(reading_relative_extractiveness, conceptual, 'Whether Îµ is reading-relative for this kernel.').

omega_variable(
    settlement_value_adequacy,
    'Do Treaty settlements compensate the value actually transferred, or do they extinguish claims at a fraction of their worth?',
    'Independent valuation of transferred land and resources against settlement quanta, adjusted for the Crown''s fiscal-capacity cap and the requirement to extinguish claims.',
    'If settlements are systematically below value, the arrangement''s extractiveness is higher than the current measurement and its coordination component weaker.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(settlement_value_adequacy, empirical, 'Whether redress flow offsets the transfer.').

omega_variable(
    urban_maori_mandate,
    'Who speaks for MÄori without iwi affiliation in settlement and constitutional negotiations?',
    'Comparison of settlement distributions against urban MÄori populations and institutions, plus litigation over mandate.',
    'If urban MÄori interests are unrepresented, the beneficiary and victim map is incomplete and the excluded seat should carry more weight in the classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(urban_maori_mandate, conceptual, 'Whether the iwi-centric mandate structure represents MÄori interests adequately.').

omega_variable(
    entrenchment_of_maori_interests,
    'Should MÄori interests be protected by entrenched consent requirements rather than by Parliament''s self-restraint?',
    'Constitutional design analysis and political agreement on entrenchment; comparison with other plural legal orders.',
    'If entrenchment is the only durable protection, the arrangement''s dependence on active enforcement rises and its claim to be a coordination solution weakens.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(entrenchment_of_maori_interests, preference, 'Whether consent requirements should be entrenched.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(waitangi_sovereignty_allocation__crown_sovereignty_reading, 0, 185).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(wait_tr_t0, waitangi_sovereignty_allocation__crown_sovereignty_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(wait_tr_t25, waitangi_sovereignty_allocation__crown_sovereignty_reading, theater_ratio, 25, 0.25).
narrative_ontology:measurement(wait_tr_t37, waitangi_sovereignty_allocation__crown_sovereignty_reading, theater_ratio, 37, 0.35).
narrative_ontology:measurement(wait_tr_t67, waitangi_sovereignty_allocation__crown_sovereignty_reading, theater_ratio, 67, 0.4).
narrative_ontology:measurement(wait_tr_t135, waitangi_sovereignty_allocation__crown_sovereignty_reading, theater_ratio, 135, 0.3).
narrative_ontology:measurement(wait_tr_t164, waitangi_sovereignty_allocation__crown_sovereignty_reading, theater_ratio, 164, 0.4).
narrative_ontology:measurement(wait_tr_t185, waitangi_sovereignty_allocation__crown_sovereignty_reading, theater_ratio, 185, 0.45).

% Extraction over time
narrative_ontology:measurement(wait_be_t0, waitangi_sovereignty_allocation__crown_sovereignty_reading, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(wait_be_t25, waitangi_sovereignty_allocation__crown_sovereignty_reading, base_extractiveness, 25, 0.85).
narrative_ontology:measurement(wait_be_t37, waitangi_sovereignty_allocation__crown_sovereignty_reading, base_extractiveness, 37, 0.88).
narrative_ontology:measurement(wait_be_t67, waitangi_sovereignty_allocation__crown_sovereignty_reading, base_extractiveness, 67, 0.8).
narrative_ontology:measurement(wait_be_t135, waitangi_sovereignty_allocation__crown_sovereignty_reading, base_extractiveness, 135, 0.7).
narrative_ontology:measurement(wait_be_t164, waitangi_sovereignty_allocation__crown_sovereignty_reading, base_extractiveness, 164, 0.68).
narrative_ontology:measurement(wait_be_t185, waitangi_sovereignty_allocation__crown_sovereignty_reading, base_extractiveness, 185, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(wait_su_t0, waitangi_sovereignty_allocation__crown_sovereignty_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(wait_su_t25, waitangi_sovereignty_allocation__crown_sovereignty_reading, suppression_requirement, 25, 0.9).
narrative_ontology:measurement(wait_su_t37, waitangi_sovereignty_allocation__crown_sovereignty_reading, suppression_requirement, 37, 0.85).
narrative_ontology:measurement(wait_su_t67, waitangi_sovereignty_allocation__crown_sovereignty_reading, suppression_requirement, 67, 0.7).
narrative_ontology:measurement(wait_su_t135, waitangi_sovereignty_allocation__crown_sovereignty_reading, suppression_requirement, 135, 0.45).
narrative_ontology:measurement(wait_su_t164, waitangi_sovereignty_allocation__crown_sovereignty_reading, suppression_requirement, 164, 0.55).
narrative_ontology:measurement(wait_su_t185, waitangi_sovereignty_allocation__crown_sovereignty_reading, suppression_requirement, 185, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(waitangi_sovereignty_allocation__crown_sovereignty_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(waitangi_sovereignty_allocation__crown_sovereignty_reading, waitangi_sovereignty_allocation__partnership_reading).
narrative_ontology:affects_constraint(waitangi_sovereignty_allocation__crown_sovereignty_reading, waitangi_sovereignty_allocation__rangatiratanga_reading).

% DUAL FORMULATION NOTE:
% Sibling readings of the same kernel; edges are declared for family linkage and contamination propagation, not because the readings share a classification.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
