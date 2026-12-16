% ============================================================================
% CONSTRAINT STORY: cultural_property_legal_corpus__universal_heritage_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_cultural_property_legal_corpus__universal_heritage_reading, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: cultural_property_legal_corpus__universal_heritage_reading
 *   human_readable: Universal Heritage Reading of the Cultural Property Legal Corpus
 *   domain: international_law/cultural_property
 *
 * SUMMARY:
 *   The universal heritage reading holds that cultural artifacts are
 *   humanity's shared inheritance and that legitimate custody authority is
 *   earned by institutions that maximize preservation and universal access,
 *   regardless of where the objects originated. Under this reading the
 *   encyclopedic museum is a trustee for humanity: its collection is
 *   justified by conservation capacity, comparative scholarship, and public
 *   display, and claimant states' demands are particularist claims that would
 *   fragment a global public good. The reading is instantiated here as a
 *   constraint over the standing legal arrangement (the 1970 UNESCO
 *   framework, national anti-seizure statutes, museum ethics codes, and the
 *   antiquities market). Assessed by the reading's own lights, the
 *   arrangement delivers real coordination while distributing its costs
 *   asymmetrically: claimant states and source communities bear litigation
 *   expense, diplomatic friction, blocked cultural continuity, and identity
 *   harm, while holding institutions, the market, and (unevenly) visitors
 *   collect the benefits. T=0 is the entry into force of the 1970 Convention;
 *   T=60 is the contemporary restitution era.
 *
 * KEY AGENTS:
 *   - encyclopedic_museum_holders: institutional custodian and primary beneficiary, with arbitrage-grade exit across jurisdictions
 *   - claimant_successor_states: powerful target, constrained exit, bearing legal and identity costs
 *   - source_communities_of_origin: powerless target, identity-locked, least standing in the legal process
 *   - art_market_dealers_and_auction_houses: organized beneficiary with mobile exit
 *   - global_museum_visitors: diffuse beneficiary with modest power
 *   - international_heritage_framework_bodies: institutional administrator of a non-retroactive framework
 *   - origin_state_heritage_practitioners: excluded professional and ritual voice
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(cultural_property_legal_corpus__universal_heritage_reading, 0.66).
domain_priors:suppression_score(cultural_property_legal_corpus__universal_heritage_reading, 0.68).
domain_priors:theater_ratio(cultural_property_legal_corpus__universal_heritage_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(cultural_property_legal_corpus__universal_heritage_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(cultural_property_legal_corpus__universal_heritage_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(cultural_property_legal_corpus__universal_heritage_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(cultural_property_legal_corpus__universal_heritage_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(cultural_property_legal_corpus__universal_heritage_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(cultural_property_legal_corpus__universal_heritage_reading, tangled_rope).
narrative_ontology:human_readable(cultural_property_legal_corpus__universal_heritage_reading, "Universal Heritage Reading of the Cultural Property Legal Corpus").
narrative_ontology:topic_domain(cultural_property_legal_corpus__universal_heritage_reading, "international_law/cultural_property").

domain_priors:requires_active_enforcement(cultural_property_legal_corpus__universal_heritage_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(cultural_property_legal_corpus__universal_heritage_reading, '6514badd-f528-431a-9e2b-dae54eab557c').
narrative_ontology:cs_kernel_codification('6514badd-f528-431a-9e2b-dae54eab557c', fixed_text).
narrative_ontology:cs_authority_grounding('6514badd-f528-431a-9e2b-dae54eab557c', lineage).
narrative_ontology:cs_interpretation_layer_present('6514badd-f528-431a-9e2b-dae54eab557c').
narrative_ontology:cs_reading_relation('6514badd-f528-431a-9e2b-dae54eab557c', cultural_property_legal_corpus__sovereign_repatriation_reading, coexists_with).
narrative_ontology:cs_reading_relation('6514badd-f528-431a-9e2b-dae54eab557c', cultural_property_legal_corpus__indigenous_stewardship_reading, influences).
narrative_ontology:cs_axiom('6514badd-f528-431a-9e2b-dae54eab557c', foundational, common_heritage_trusteeship).
narrative_ontology:cs_axiom_status(common_heritage_trusteeship, holdable).
narrative_ontology:cs_axiom_grounding('6514badd-f528-431a-9e2b-dae54eab557c', common_heritage_trusteeship, deontological).
narrative_ontology:cs_axiom('6514badd-f528-431a-9e2b-dae54eab557c', foundational, access_maximization_over_origin).
narrative_ontology:cs_axiom_status(access_maximization_over_origin, holdable).
narrative_ontology:cs_axiom_grounding('6514badd-f528-431a-9e2b-dae54eab557c', access_maximization_over_origin, instrumental).
narrative_ontology:cs_axiom('6514badd-f528-431a-9e2b-dae54eab557c', secondary, particularist_claims_threaten_public_good).
narrative_ontology:cs_axiom_status(particularist_claims_threaten_public_good, holdable).
narrative_ontology:cs_axiom_grounding('6514badd-f528-431a-9e2b-dae54eab557c', particularist_claims_threaten_public_good, conventional).
narrative_ontology:cs_created_at('6514badd-f528-431a-9e2b-dae54eab557c', '').
narrative_ontology:cs_kernel_id(cultural_property_legal_corpus__universal_heritage_reading, cultural_property_legal_corpus).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(cultural_property_legal_corpus__universal_heritage_reading, encyclopedic_museum_holders).
narrative_ontology:constraint_beneficiary(cultural_property_legal_corpus__universal_heritage_reading, art_market_dealers_and_auction_houses).
narrative_ontology:constraint_beneficiary(cultural_property_legal_corpus__universal_heritage_reading, global_museum_visitors).
narrative_ontology:constraint_victim(cultural_property_legal_corpus__universal_heritage_reading, claimant_successor_states).
narrative_ontology:constraint_victim(cultural_property_legal_corpus__universal_heritage_reading, source_communities_of_origin).
narrative_ontology:constraint_vindicates(cultural_property_legal_corpus__universal_heritage_reading, common_heritage_of_humanity_doctrine).
narrative_ontology:constraint_vindicates(cultural_property_legal_corpus__universal_heritage_reading, universal_museum_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer the retention and display regime: they set loan conditions, control scholarly access, and hold title to collections assembled across the colonial era. Tourism revenue, donor support, insurance value, and scholarly prestige flow to them from custody. Anti-seizure statutes and the non-retroactivity of the 1970 Convention shield them from title challenges in most jurisdictions; their real exposure is reputational and diplomatic pressure rather than legal loss.
narrative_ontology:constraint_stakeholder(cultural_property_legal_corpus__universal_heritage_reading, encyclopedic_museum_holders, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(cultural_property_legal_corpus__universal_heritage_reading, encyclopedic_museum_holders, beneficiary).

% Seek return of objects removed during colonial administration. They bear litigation costs across multiple jurisdictions, diplomatic friction, and the identity harm of having national heritage held elsewhere, and are characterized in the universal heritage framing as particularist opponents of a global public good. Their options are negotiation, bilateral agreement, purchase, or long litigation under unfavorable non-retroactivity rules; abandoning the claim would be politically and culturally costly.
narrative_ontology:constraint_stakeholder(cultural_property_legal_corpus__universal_heritage_reading, claimant_successor_states, payer,
    powerful, generational, constrained, global).

% Communities living at the sites from which objects were removed: they lose ceremonial objects, ancestors' remains, and interpretive authority. Their claims are usually mediated, and often absorbed, by successor states; they have the least standing in international litigation and the most at stake in cultural continuity. Exit from the relationship would mean giving up the practices the objects sustain.
narrative_ontology:constraint_stakeholder(cultural_property_legal_corpus__universal_heritage_reading, source_communities_of_origin, payer,
    powerless, generational, identity_locked, local).

% Trade in antiquities and art. Non-retroactivity and good-faith acquisition norms sustain legal title and prices for objects with colonial-era provenance; dealers can relocate or restructure when one jurisdiction tightens. They do not run the arrangement but collect from the legal stability it provides.
narrative_ontology:constraint_stakeholder(cultural_property_legal_corpus__universal_heritage_reading, art_market_dealers_and_auction_houses, beneficiary,
    organized, biographical, mobile, global).

% Public audiences who view collections in major holding cities. They receive comparative, curated access without traveling to many origin countries, though access is concentrated by wealth and geography and most collections are in storage. They have little organized voice in custody decisions and can shift their attention to other museums or digital collections.
narrative_ontology:constraint_stakeholder(cultural_property_legal_corpus__universal_heritage_reading, global_museum_visitors, beneficiary,
    moderate, biographical, mobile, global).

% Secretariats and expert committees administering the 1970 Convention, the 1995 UNIDROIT Convention, and professional ethics codes. They issue recommendations, maintain red lists, and convene states parties. Their mandate is non-retroactive and consensus-based, so they mainly stabilize the existing title structure; they are the interface where the universal-access ideal is translated into non-binding policy.
narrative_ontology:constraint_stakeholder(cultural_property_legal_corpus__universal_heritage_reading, international_heritage_framework_bodies, agenda_setter,
    institutional, generational, constrained, global).

% Curators, conservators, archaeologists, and ritual practitioners in origin countries who would contribute interpretation, conservation knowledge, and ceremonial use. They have no standing in custody decisions and face visa, funding, and loan-barrier obstacles to studying objects held abroad. The access offered by the arrangement reaches a global audience, but professional access stays concentrated in the holding institutions.
narrative_ontology:constraint_stakeholder(cultural_property_legal_corpus__universal_heritage_reading, origin_state_heritage_practitioners, excluded,
    moderate, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(cultural_property_legal_corpus__universal_heritage_reading, encyclopedic_museum_holders).
narrative_ontology:fixing_cost_class(cultural_property_legal_corpus__universal_heritage_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains stable title and cross-border loan conditions so that objects can be conserved, studied, and exhibited internationally without seizure risk; supports the comparative collections on which art history, archaeology, and conservation science depend.
% TRANSFER_FUNCTION: Moves custody, interpretive authority, insurance value, tourism revenue, donor support, and scholarly prestige from source states and communities to holding institutions, the art market, and (unevenly) the visiting public; moves the legal and diplomatic costs of contestation in the opposite direction.
% ABSENT_VOICES: Source-community members who lack a state champion, origin-country curators and ritual practitioners, and would-be visitors in origin regions. They would object that institutional custody is not the same as universal access, and that the 'particularist' label is applied to claimant states but never to the holding institutions' own interests.
% DISAPPEARANCE_RATIONALE: If the corpus vanished overnight, anti-seizure immunity would lapse, every international loan would risk seizure, several encyclopedic collections would face simultaneous title claims, and the market would reprice colonial-era objects. The arrangements of museums, source states, and the market all depend on it.
% FOUNDING_PROBLEM: Colonial-era removals and wartime looting left cultural objects dispersed with unstable title; states needed a framework to prevent illicit transfer and protect objects from destruction while permitting international study and display.
% FOUNDING_PROBLEM_CORROBORATION: UNESCO market reports, red lists, ICOM, and independent archaeologists attest that the trafficking problem is live; claimant governments and post-colonial scholarship attest that the colonial-removal problem remains open. Holding institutions attest that it is legally settled and that preservation and access justify retention. No source outside the benefiting parties resolves the disagreement in favor of either account.
narrative_ontology:disappearance_verdict(cultural_property_legal_corpus__universal_heritage_reading, world_rearranges).
narrative_ontology:founding_problem_status(cultural_property_legal_corpus__universal_heritage_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(cultural_property_legal_corpus__universal_heritage_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(cultural_property_legal_corpus__universal_heritage_reading, 'none', 1).
narrative_ontology:epsilon_provenance(cultural_property_legal_corpus__universal_heritage_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(cultural_property_legal_corpus__universal_heritage_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(cultural_property_legal_corpus__universal_heritage_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(cultural_property_legal_corpus__universal_heritage_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored independently of the claim. Extractiveness is high (0.66) because the retention regime imposes real costs on claimants that are not compensated by any transfer to them; suppression is higher (0.68) because anti-seizure immunity, non-retroactivity, export controls, and deaccession restrictions leave claimants without an exit from the arrangement; theater is moderate (0.42) because preservation and access are genuine but most collections sit in storage and universal access is performed by a minority of displayed objects. Accessibility collapse is moderate (0.55): alternatives such as loans, shared custody, digital access, and bilateral agreement remain visible but are structurally gated. Resistance is substantial (0.62) from claimant states and source communities. All three series share one seven-point grid so no metric is sampled at a time point where another is absent.
 *
 * PERSPECTIVAL GAP:
 *   From the holding-institution seat the constraint is coordination: it protects objects, enables loans, and serves a global public. From the claimant-state seat the same rules are enforced retention: title is decided by non-retroactivity and immunity rather than by the merits of acquisition. From the source-community seat the gap is wider because even successful state claims may not return interpretive authority. The engine computes these seats from the declared structure rather than from the authored claim.
 *
 * DIRECTIONALITY LOGIC:
 *   Holding institutions appear as beneficiaries with arbitrage-grade exit (multiple jurisdictions shield them, they can lend and transfer) so their d sits near the beneficiary end. Claimant states bear costs with constrained exit, so d is high; source communities are identity-locked payers, so d is near the full-target end. The market is a mobile beneficiary. Visitors are beneficiaries with mobile exit and modest power. The framework bodies administer but do not capture, so they sit near the middle. No overrides are declared because the beneficiary and victim declarations plus exit already generate these differences.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the universal-access justification has outlived the conditions that made retention functionally necessary. The tangled_rope claim keeps both parts visible: there is a genuine coordination function (conservation, loan stability, comparative scholarship) and an asymmetric transfer (claimants pay, holders collect). It prevents two errors: reading the arrangement as pure extraction would erase the real preservation and access work; reading it as pure coordination would erase the immunity-protected distribution of costs. The mandate is contested rather than resolved: restitution commitments have grown, but deaccession law and non-retroactivity remain. Fixing the arrangement is classed prohibitive for the corpus as a whole: amendment would require coordinated change across several national immunity statutes, treaty non-retroactivity rules, deaccession law, and funded returns, against concentrated institutional and market benefits; individual returns are cheaper and do occur.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Which element of the cultural property kernel does this reading instantiate, and what would a sibling reading change structurally?',
    'Compare this reading with the sovereign repatriation and indigenous stewardship readings on the authority-legitimation axis: access maximization by institutions, successor-state sovereignty, or community cultural continuity.',
    'If the disagreement is located at acquisition legality rather than authority, the reading set would need decomposition along a different axis and this story''s beneficiary structure would change.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-frame location of this reading within the cultural property kernel.').

omega_variable(
    preservation_access_tradeoff,
    'Does retention in encyclopedic institutions actually maximize preservation and universal access compared with repatriation supported by loans, shared custody, and digital access?',
    'Compare conservation outcomes, visitor numbers, scholarly access, and storage ratios across returned and retained collections, treating digital and loan-based access as potential substitutes.',
    'If repatriation matches preservation and access, the coordination function of retention collapses and the arrangement sits nearer pure extraction; if retention is superior, part of the measured extractiveness is the genuine cost of a public good.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(preservation_access_tradeoff, empirical, 'Whether retention is functionally necessary for the good it claims.').

omega_variable(
    identity_harm_measurement,
    'How much of the cost borne by claimant states and source communities is measurable legal expense versus identity harm and blocked cultural continuity?',
    'Longitudinal studies of community well-being and cultural transmission alongside documented litigation costs and restitution outcomes.',
    'If identity harm dominates, the cost is invisible to market-price accounting and the claimants'' directionality toward the constraint sits nearer the full-target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(identity_harm_measurement, empirical, 'Composition of the cost borne by claimants.').

omega_variable(
    gain_capture_location,
    'Do holding institutions capture the gains from retention, or does the art market capture them?',
    'Trace insurance, loan fees, auction prices, tourism revenue, and donor flows attributable to retained collections versus public access.',
    'If the market captures most of the gains, gain_flow should shift from museum holders toward dealers and the beneficiary structure of this reading would be misattributed; if museums capture, the receipt surface as authored holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gain_capture_location, empirical, 'Where the gains from the arrangement actually accrue.').

omega_variable(
    indigenous_claim_absorption,
    'Does the universal heritage framing absorb or exclude claims by communities that no successor state champions?',
    'Compare outcomes for claims advanced by states with those advanced only by subnational or indigenous communities.',
    'If community claims fare worse than state claims under universal heritage framing, the characterization of claims as particularist threats applies asymmetrically and the cost distribution shifts toward the least powerful claimants.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(indigenous_claim_absorption, empirical, 'Distributional effect of the reading across claimant classes.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(cultural_property_legal_corpus__universal_heritage_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cult_tr_t0, cultural_property_legal_corpus__universal_heritage_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(cult_tr_t10, cultural_property_legal_corpus__universal_heritage_reading, theater_ratio, 10, 0.24).
narrative_ontology:measurement(cult_tr_t20, cultural_property_legal_corpus__universal_heritage_reading, theater_ratio, 20, 0.3).
narrative_ontology:measurement(cult_tr_t30, cultural_property_legal_corpus__universal_heritage_reading, theater_ratio, 30, 0.36).
narrative_ontology:measurement(cult_tr_t40, cultural_property_legal_corpus__universal_heritage_reading, theater_ratio, 40, 0.39).
narrative_ontology:measurement(cult_tr_t50, cultural_property_legal_corpus__universal_heritage_reading, theater_ratio, 50, 0.41).
narrative_ontology:measurement(cult_tr_t60, cultural_property_legal_corpus__universal_heritage_reading, theater_ratio, 60, 0.42).

% Extraction over time
narrative_ontology:measurement(cult_be_t0, cultural_property_legal_corpus__universal_heritage_reading, base_extractiveness, 0, 0.5).
narrative_ontology:measurement(cult_be_t10, cultural_property_legal_corpus__universal_heritage_reading, base_extractiveness, 10, 0.57).
narrative_ontology:measurement(cult_be_t20, cultural_property_legal_corpus__universal_heritage_reading, base_extractiveness, 20, 0.63).
narrative_ontology:measurement(cult_be_t30, cultural_property_legal_corpus__universal_heritage_reading, base_extractiveness, 30, 0.68).
narrative_ontology:measurement(cult_be_t40, cultural_property_legal_corpus__universal_heritage_reading, base_extractiveness, 40, 0.7).
narrative_ontology:measurement(cult_be_t50, cultural_property_legal_corpus__universal_heritage_reading, base_extractiveness, 50, 0.68).
narrative_ontology:measurement(cult_be_t60, cultural_property_legal_corpus__universal_heritage_reading, base_extractiveness, 60, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(cult_su_t0, cultural_property_legal_corpus__universal_heritage_reading, suppression_requirement, 0, 0.52).
narrative_ontology:measurement(cult_su_t10, cultural_property_legal_corpus__universal_heritage_reading, suppression_requirement, 10, 0.58).
narrative_ontology:measurement(cult_su_t20, cultural_property_legal_corpus__universal_heritage_reading, suppression_requirement, 20, 0.63).
narrative_ontology:measurement(cult_su_t30, cultural_property_legal_corpus__universal_heritage_reading, suppression_requirement, 30, 0.66).
narrative_ontology:measurement(cult_su_t40, cultural_property_legal_corpus__universal_heritage_reading, suppression_requirement, 40, 0.68).
narrative_ontology:measurement(cult_su_t50, cultural_property_legal_corpus__universal_heritage_reading, suppression_requirement, 50, 0.68).
narrative_ontology:measurement(cult_su_t60, cultural_property_legal_corpus__universal_heritage_reading, suppression_requirement, 60, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(cultural_property_legal_corpus__universal_heritage_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(cultural_property_legal_corpus__universal_heritage_reading, cultural_property_legal_corpus__sovereign_repatriation_reading).
narrative_ontology:affects_constraint(cultural_property_legal_corpus__universal_heritage_reading, cultural_property_legal_corpus__indigenous_stewardship_reading).

% DUAL FORMULATION NOTE:
% One of three readings of the cultural_property_legal_corpus kernel. The universal heritage reading and the sovereign repatriation reading share the same legal instruments but authorize opposite custody conclusions; the indigenous stewardship reading shifts the authority-holder from both states and museums to communities. Each reading authors its own extractiveness over the same standing arrangement.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
