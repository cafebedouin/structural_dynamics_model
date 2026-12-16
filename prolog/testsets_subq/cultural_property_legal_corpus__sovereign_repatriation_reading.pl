% ============================================================================
% CONSTRAINT STORY: cultural_property_legal_corpus__sovereign_repatriation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_cultural_property_legal_corpus__sovereign_repatriation_reading, []).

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
 *   constraint_id: cultural_property_legal_corpus__sovereign_repatriation_reading
 *   human_readable: Cultural Property Legal Corpus (Sovereign Repatriation Reading)
 *   domain: international law/cultural property/post-colonial studies
 *
 * SUMMARY:
 *   The cultural property legal corpus is the transnational patchwork of
 *   treaties (notably the 1970 UNESCO Convention and the 1995 UNIDROIT
 *   Convention), national statutes, export controls, museum acquisition
 *   policies and customary norms that governs who may hold, trade and reclaim
 *   cultural objects. This story instantiates the
 *   sovereign_repatriation_reading of that kernel: artifacts are the
 *   sovereign property of successor states, colonial acquisition was
 *   illegitimate extraction rather than lawful transfer, and legitimate
 *   authority rests with states claiming historical continuity with the
 *   expropriated peoples. The kernel is contested: universal_heritage_reading
 *   locates authority in institutions maximizing preservation and access
 *   regardless of origin, and indigenous_stewardship_reading locates it in
 *   communities maintaining cultural continuity rather than in either states
 *   or museums. Under the Îµ-invariance discipline, this story authors Îµ
 *   over the standing arrangement under contest, read by this reading's own
 *   lights, and not over the repatriation regime the reading endorses; the
 *   reading's normative claim is recorded as claimed_type and its open
 *   questions in omegas. Assumption: interval 0â50 models the treaty era,
 *   with six shared time points.
 *
 * KEY AGENTS:
 *   - successor_state_claimants: primary claimant seat (moderate/constrained) â bears retention extraction, holds the reading's claimed legitimate title
 *   - encyclopedic_holding_institutions: administrative seat and primary beneficiary (institutional/arbitrage) â interprets the corpus, holds disputed title
 *   - source_communities: sub-national claimant seat (powerless/identity_locked) â bears extraction without standing in state-to-state channels
 *   - international_art_market: beneficiary (organized/mobile) â trades on the title stability the corpus supplies
 *   - former_imperial_governments: beneficiary and treaty party (powerful/mobile) â funds holders, legislates on return
 *   - intergovernmental_heritage_bodies: convening seat (organized/constrained) â names problems, holds no title power
 *   - communities_without_successor_state: excluded seat (powerless/identity_locked) â would object to state-routed authority
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(cultural_property_legal_corpus__sovereign_repatriation_reading, 0.55).
domain_priors:suppression_score(cultural_property_legal_corpus__sovereign_repatriation_reading, 0.45).
domain_priors:theater_ratio(cultural_property_legal_corpus__sovereign_repatriation_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(cultural_property_legal_corpus__sovereign_repatriation_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(cultural_property_legal_corpus__sovereign_repatriation_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(cultural_property_legal_corpus__sovereign_repatriation_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(cultural_property_legal_corpus__sovereign_repatriation_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(cultural_property_legal_corpus__sovereign_repatriation_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(cultural_property_legal_corpus__sovereign_repatriation_reading, tangled_rope).
narrative_ontology:human_readable(cultural_property_legal_corpus__sovereign_repatriation_reading, "Cultural Property Legal Corpus (Sovereign Repatriation Reading)").
narrative_ontology:topic_domain(cultural_property_legal_corpus__sovereign_repatriation_reading, "international law/cultural property/post-colonial studies").

domain_priors:requires_active_enforcement(cultural_property_legal_corpus__sovereign_repatriation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(cultural_property_legal_corpus__sovereign_repatriation_reading, '6c1cde89-02d9-4954-baf5-68a92de42645').
narrative_ontology:cs_kernel_codification('6c1cde89-02d9-4954-baf5-68a92de42645', distributed).
narrative_ontology:cs_authority_grounding('6c1cde89-02d9-4954-baf5-68a92de42645', distributed).
narrative_ontology:cs_reading_relation('6c1cde89-02d9-4954-baf5-68a92de42645', cultural_property_legal_corpus__universal_heritage_reading, coexists_with).
narrative_ontology:cs_reading_relation('6c1cde89-02d9-4954-baf5-68a92de42645', cultural_property_legal_corpus__indigenous_stewardship_reading, influences).
narrative_ontology:cs_axiom('6c1cde89-02d9-4954-baf5-68a92de42645', foundational, sovereign_continuity_confers_cultural_title).
narrative_ontology:cs_axiom_status(sovereign_continuity_confers_cultural_title, holdable).
narrative_ontology:cs_axiom_grounding('6c1cde89-02d9-4954-baf5-68a92de42645', sovereign_continuity_confers_cultural_title, deontological).
narrative_ontology:cs_axiom('6c1cde89-02d9-4954-baf5-68a92de42645', secondary, colonial_acquisition_presumed_without_consent).
narrative_ontology:cs_axiom_status(colonial_acquisition_presumed_without_consent, holdable).
narrative_ontology:cs_axiom_grounding('6c1cde89-02d9-4954-baf5-68a92de42645', colonial_acquisition_presumed_without_consent, empirically_contingent).
narrative_ontology:cs_reference_frame('6c1cde89-02d9-4954-baf5-68a92de42645', sovereign_title_by_historical_continuity).
narrative_ontology:cs_drift_state('6c1cde89-02d9-4954-baf5-68a92de42645', contemporary_retention_and_market_regime, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('6c1cde89-02d9-4954-baf5-68a92de42645', '').
narrative_ontology:cs_kernel_id(cultural_property_legal_corpus__sovereign_repatriation_reading, cultural_property_legal_corpus).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(cultural_property_legal_corpus__sovereign_repatriation_reading, encyclopedic_holding_institutions).
narrative_ontology:constraint_beneficiary(cultural_property_legal_corpus__sovereign_repatriation_reading, international_art_market).
narrative_ontology:constraint_beneficiary(cultural_property_legal_corpus__sovereign_repatriation_reading, former_imperial_governments).
narrative_ontology:constraint_victim(cultural_property_legal_corpus__sovereign_repatriation_reading, successor_state_claimants).
narrative_ontology:constraint_victim(cultural_property_legal_corpus__sovereign_repatriation_reading, source_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(cultural_property_legal_corpus__sovereign_repatriation_reading, successor_state_claimants).
narrative_ontology:constraint_vindicates(cultural_property_legal_corpus__sovereign_repatriation_reading, non_retroactivity_principle).
narrative_ontology:constraint_vindicates(cultural_property_legal_corpus__sovereign_repatriation_reading, bona_fide_purchase_protection).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer large encyclopedic collections assembled across the nineteenth and twentieth centuries, including objects removed during colonial administration. They set loan, deaccession and provenance-research policy, sit on the committees that interpret treaty obligations, and hold title protected by limitation periods and good-faith-purchase rules. Their standing is defended as custodianship for a global public; the objects, the scholarship and the visitor revenue stay with them for as long as title does.
narrative_ontology:constraint_stakeholder(cultural_property_legal_corpus__sovereign_repatriation_reading, encyclopedic_holding_institutions, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(cultural_property_legal_corpus__sovereign_repatriation_reading, encyclopedic_holding_institutions, beneficiary).

% States asserting continuity with polities and peoples whose objects left during colonial rule. They file claims, negotiate bilateral agreements, and often fund the return, care and museum infrastructure that receiving objects requires. Their leverage varies with diplomatic weight and with a holding institution's market access, and under most statutes they carry the burden of proving illicit provenance. When objects return, they return to state institutions these governments control.
narrative_ontology:constraint_stakeholder(cultural_property_legal_corpus__sovereign_repatriation_reading, successor_state_claimants, payer,
    moderate, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(cultural_property_legal_corpus__sovereign_repatriation_reading, successor_state_claimants, beneficiary).

% Communities for whom particular objects are ancestral, sacred, or constitutive of collective identity. They have little standing in the state-to-state channels through which returns are negotiated, and their claims are mediated by national governments or by the same museum ethics processes they contest. Their relation to the objects is not optional or exchangeable, so exit from the claim is not available to them.
narrative_ontology:constraint_stakeholder(cultural_property_legal_corpus__sovereign_repatriation_reading, source_communities, payer,
    powerless, generational, identity_locked, local).

% Auction houses, dealers and collectors who rely on the corpus's title rules, due-diligence standards and limitation periods to trade objects with imperfect provenance chains. Predictable title makes the market function; the same rules make recovery by source states difficult once an object has circulated. The market has legal resources and jurisdictional mobility that most claimants lack.
narrative_ontology:constraint_stakeholder(cultural_property_legal_corpus__sovereign_repatriation_reading, international_art_market, beneficiary,
    organized, biographical, mobile, global).

% States that governed the territories from which objects were removed and whose national collections hold many of them. They are treaty parties, they fund the holding institutions, they legislate on return, and they can choose to repatriate, to lend, or to refuse. Their position rests on the legal continuity of the original acquisition and on their diplomatic weight.
narrative_ontology:constraint_stakeholder(cultural_property_legal_corpus__sovereign_repatriation_reading, former_imperial_governments, beneficiary,
    powerful, generational, mobile, global).

% Convene the treaty framework, maintain ethical codes and red lists, and host the committees where states and institutions negotiate. They can name problems and issue recommendations but hold no power over title, and they depend on member-state consensus and on the participation of the holding institutions.
narrative_ontology:constraint_stakeholder(cultural_property_legal_corpus__sovereign_repatriation_reading, intergovernmental_heritage_bodies, agenda_setter,
    organized, generational, constrained, global).

% Peoples whose continuity claims are not routed through a recognized successor state: stateless nations, indigenous groups inside states that claim their heritage, and displaced communities. They would object that the sovereign framework hands authority to administrative structures that were themselves the expropriating power. They are present in the wider debate but not seated in the negotiations the corpus establishes.
narrative_ontology:constraint_stakeholder(cultural_property_legal_corpus__sovereign_repatriation_reading, communities_without_successor_state, excluded,
    powerless, generational, identity_locked, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(cultural_property_legal_corpus__sovereign_repatriation_reading, encyclopedic_holding_institutions).
narrative_ontology:fixing_cost_class(cultural_property_legal_corpus__sovereign_repatriation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a common framework for identifying stolen cultural objects, standardizing export controls, setting due-diligence norms for acquisition, and offering orderly cross-border channels for claims and dispute resolution.
% TRANSFER_FUNCTION: Moves cultural objects and the symbolic and identity capital attached to them from source states and communities toward holding institutions and market intermediaries; the corpus's defaults on title, limitation periods and due diligence decide who bears the burden of proving illegality.
% ABSENT_VOICES: Source communities and peoples without a recognized successor state would argue that state-to-state repatriation substitutes one non-consensual custodian for another. They appear as payer and excluded seats rather than as parties to the negotiations the corpus establishes.
% DISAPPEARANCE_RATIONALE: Title, trade and museum practice are organized by this corpus: export controls, acquisition policy, loan immunity and claim channels would all have to be rebuilt. Without it, objects would circulate on whatever national law applied and claims would depend entirely on forum, but the collections themselves would not vanish, so the rearrangement is institutional rather than material.
% FOUNDING_PROBLEM: Looted and irregularly removed artifacts circulated across jurisdictions with no standing rules for restitution, no effective export controls, and unenforceable claims in foreign courts.
% FOUNDING_PROBLEM_CORROBORATION: Holding institutions and market-state governments attest the problem is largely solved for post-1970 conduct by treaty prospectivity and due diligence. Successor states, source communities, UN Special Rapporteur reports on cultural rights, ICOM's revised ethics code and independent legal scholarship attest that it persists for colonial-era acquisitions because non-retroactivity, limitation periods and title protection leave the original removal unaddressed. No corroboration of the persistence claim comes from the reading's own beneficiary set.
narrative_ontology:disappearance_verdict(cultural_property_legal_corpus__sovereign_repatriation_reading, world_rearranges).
narrative_ontology:founding_problem_status(cultural_property_legal_corpus__sovereign_repatriation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(cultural_property_legal_corpus__sovereign_repatriation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(cultural_property_legal_corpus__sovereign_repatriation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(cultural_property_legal_corpus__sovereign_repatriation_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(cultural_property_legal_corpus__sovereign_repatriation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(cultural_property_legal_corpus__sovereign_repatriation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(cultural_property_legal_corpus__sovereign_repatriation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.55 (moderate): the corpus does deliver real coordination, including trafficking interdiction, provenance standards and cross-border claim channels, but for source states it also secures retention, channels objects through a title-protecting market, and places the evidentiary burden on the claimant. Suppression is 0.45 because the coercion is legal-administrative rather than physical: limitation periods, non-retroactivity, immunity from seizure for loans, and asymmetric funding. Theater is 0.40 and rises across the interval because restitution rhetoric, 'partnership' announcements, long-term loans styled as returns and non-deaccessioning provenance research have grown faster than title transfers. Accessibility collapse is 0.40: bilateral deals, purchase and domestic litigation remain open; resistance is 0.60, reflecting sustained pressure from claimant states, communities and parts of the scholarly and political class. The claimed type is tangled_rope rather than snare because the coordination function is not merely cover: anti-trafficking and dispute channels are real and partly separable, while extraction rides on the same structure. It is not mountain because the arrangement is revisable by treaty and statute and identifiable parties collect from its operation. All three metric series run on one shared six-point grid so the temporal record is comparable across metrics; the series are authored judgments, not measurements, and no point claims an observed basis.
 *
 * PERSPECTIVAL GAP:
 *   From the holding institutions' seat the corpus is a trusteeship: objects are preserved, published and lent, and their title is lawful. From the successor-state seat the same rules are extraction: title acquired under colonial administration is presumed lawful while the claimant must prove theft, and objects return only when the holder consents. From source communities' seat both are non-consensual custodians, since the state that receives an object is often the administrative structure that expropriated it. The engine computes these per-seat classifications from the declared power and exit structure rather than from this prose.
 *
 * DIRECTIONALITY LOGIC:
 *   Holding institutions (institutional power, arbitrage exit, named beneficiaries) sit near the beneficiary end: the constraint subsidizes their custody. Market intermediaries (organized, mobile) are beneficiaries with low d. Former imperial governments (powerful, mobile) are beneficiaries but less directly, since they do not administer daily. Successor states (moderate, constrained, payers) sit toward the target end: the constraint costs them evidentiary burden, diplomatic expense and identity capital. Source communities (powerless, identity_locked, payers) sit nearest the full-target end because exit is unavailable: the claim is constitutive of identity. Communities without a successor state are declared excluded rather than payer, but if seated they would sit at the extreme target end.
 *
 * MANDATROPHY ANALYSIS:
 *   Reading the corpus as pure coordination would miss that its most effective rules (limitation periods, non-retroactivity, title protection) transfer value to holders. Reading it as pure extraction would miss that it actually suppresses trafficking and provides the only claim channels that exist. Tangled rope holds both: a genuine coordination function and asymmetric extraction through the same structure, requiring active enforcement. The mandate question is whether the founding problem is dead for colonial-era acquisitions and the structure persists on inertia; if so, theater and drift toward a degraded state would dominate. The measurements show rising theater and slowly declining extraction, which is the drift signature the engine can test; the classification is left to the engine rather than asserted here.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is the sovereign_repatriation_reading of kernel cultural_property_legal_corpus. Where is the disagreement between readings located? The universal_heritage_reading locates authority in holding institutions'' preservation and access mandate; the indigenous_stewardship_reading locates it in community continuity. Which reading the corpus''s actual operation instantiates is unresolved.',
    'Cross-reading comparison of computed classifications over the same kernel, plus case outcomes: who actually receives returned objects (state museums, communities, or holders via loans) in documented repatriations.',
    'If returns route predominantly to state institutions, this reading''s Îµ is lower than authored because the arrangement delivers on its principle; if returns route to communities or stall, the reading''s authority claim describes less of the corpus than the siblings do, and the beneficiary seat shifts.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-axis: one reading of a contested kernel; location of the disagreement across sibling readings.').

omega_variable(
    successor_state_vs_community_authority,
    'Does continuity with an expropriated people vest in the successor state, or in the community that maintains cultural continuity?',
    'Comparative study of repatriation outcomes where both claimants exist: objects returned to national museums versus to source communities, documented across multiple cases.',
    'If community custody dominates where it is offered, the beneficiary seat of this reading moves from the state to communities and the directionality of institutional agents changes; if state custody dominates, the reading stands as authored.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(successor_state_vs_community_authority, preference, 'Whether sovereign continuity or community continuity is the legitimate bearer of title.').

omega_variable(
    identity_capital_measure,
    'Is the extracted value primarily retained identity and symbolic capital, or the transaction costs of pursuing claims (legal fees, burden of proof, diplomatic friction)?',
    'Estimate claimant-state expenditures on claims relative to the symbolic and economic value of returned objects; interview source-state negotiators and museum registrars.',
    'If costs dominate, repatriation would not reduce Îµ much and the reading''s claim that return restores symbolic capital is weak; if identity capital dominates, return is high-yield and the extraction metric is well-founded.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(identity_capital_measure, empirical, 'What the authored extraction actually consists of.').

omega_variable(
    market_title_taint,
    'How much of the market''s present title chain depends on colonial-era defects protected by limitation periods and good-faith-purchase rules?',
    'Provenance-chain audit of auction records against source-state export records for a sample of object classes.',
    'If taint is high, the market seat''s benefit is extraction of colonial origin and the constraint leans toward the snare side; if low, the market function is ordinary coordination and the tangled-rope claim is supported.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(market_title_taint, empirical, 'Whether market benefit rests on colonial-era title defects.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(cultural_property_legal_corpus__sovereign_repatriation_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cult_tr_t0, cultural_property_legal_corpus__sovereign_repatriation_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(cult_tr_t10, cultural_property_legal_corpus__sovereign_repatriation_reading, theater_ratio, 10, 0.24).
narrative_ontology:measurement(cult_tr_t20, cultural_property_legal_corpus__sovereign_repatriation_reading, theater_ratio, 20, 0.3).
narrative_ontology:measurement(cult_tr_t30, cultural_property_legal_corpus__sovereign_repatriation_reading, theater_ratio, 30, 0.34).
narrative_ontology:measurement(cult_tr_t40, cultural_property_legal_corpus__sovereign_repatriation_reading, theater_ratio, 40, 0.37).
narrative_ontology:measurement(cult_tr_t50, cultural_property_legal_corpus__sovereign_repatriation_reading, theater_ratio, 50, 0.4).

% Extraction over time
narrative_ontology:measurement(cult_be_t0, cultural_property_legal_corpus__sovereign_repatriation_reading, base_extractiveness, 0, 0.64).
narrative_ontology:measurement(cult_be_t10, cultural_property_legal_corpus__sovereign_repatriation_reading, base_extractiveness, 10, 0.62).
narrative_ontology:measurement(cult_be_t20, cultural_property_legal_corpus__sovereign_repatriation_reading, base_extractiveness, 20, 0.6).
narrative_ontology:measurement(cult_be_t30, cultural_property_legal_corpus__sovereign_repatriation_reading, base_extractiveness, 30, 0.58).
narrative_ontology:measurement(cult_be_t40, cultural_property_legal_corpus__sovereign_repatriation_reading, base_extractiveness, 40, 0.56).
narrative_ontology:measurement(cult_be_t50, cultural_property_legal_corpus__sovereign_repatriation_reading, base_extractiveness, 50, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(cult_su_t0, cultural_property_legal_corpus__sovereign_repatriation_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(cult_su_t10, cultural_property_legal_corpus__sovereign_repatriation_reading, suppression_requirement, 10, 0.4).
narrative_ontology:measurement(cult_su_t20, cultural_property_legal_corpus__sovereign_repatriation_reading, suppression_requirement, 20, 0.44).
narrative_ontology:measurement(cult_su_t30, cultural_property_legal_corpus__sovereign_repatriation_reading, suppression_requirement, 30, 0.47).
narrative_ontology:measurement(cult_su_t40, cultural_property_legal_corpus__sovereign_repatriation_reading, suppression_requirement, 40, 0.47).
narrative_ontology:measurement(cult_su_t50, cultural_property_legal_corpus__sovereign_repatriation_reading, suppression_requirement, 50, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(cultural_property_legal_corpus__sovereign_repatriation_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(cultural_property_legal_corpus__sovereign_repatriation_reading, cultural_property_legal_corpus__universal_heritage_reading).
narrative_ontology:affects_constraint(cultural_property_legal_corpus__sovereign_repatriation_reading, cultural_property_legal_corpus__indigenous_stewardship_reading).

% DUAL FORMULATION NOTE:
% This story is one member of the cultural_property_legal_corpus constraint family. The three readings share a referent (the same legal corpus and the same standing arrangement) but author different Îµ because each assesses that arrangement by its own lights: the sovereign repatriation reading sees state-routed title as the legitimate norm and retention as extraction; the universal heritage reading sees open custodianship as the legitimate norm and origin-based claims as a threat to access; the indigenous stewardship reading sees both state and museum authority as derivative of community continuity. Link edges record that shifts in the legitimacy of one reading change the operating conditions of the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
