% ============================================================================
% CONSTRAINT STORY: cultural_property_legal_corpus__indigenous_stewardship_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_cultural_property_legal_corpus__indigenous_stewardship_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: cultural_property_legal_corpus__indigenous_stewardship_reading
 *   human_readable: Cultural Property Legal Corpus — Indigenous Stewardship Reading
 *   domain: international_law/cultural_property/postcolonial_studies
 *
 * SUMMARY:
 *   The cultural property legal corpus — the 1970 UNESCO Convention, UNIDROIT
 *   1995, national patrimony statutes, museum acquisition and deaccession
 *   policies, and the repatriation instruments layered above them — allocates
 *   custody of moveable artifacts across source communities, holding
 *   institutions, and states. This story is ONE reading of that kernel: the
 *   indigenous stewardship reading, which holds that artifacts are sacred or
 *   communal property of indigenous communities and that legitimate authority
 *   rests with communities maintaining cultural continuity, not with colonial
 *   successor states or museums. Sibling readings (universal heritage,
 *   sovereign repatriation) are separate constraints over the same referent,
 *   not alternatives inside this one. The reading does not deny that objects
 *   are conserved; it denies that conservation legitimates the custodial
 *   allocation, and it locates the beneficiary seat with the communities
 *   rather than with the public or the successor state.
 *
 * KEY AGENTS:
 *   - indigenous_source_communities: primary target and nominal beneficiary (moderate/constrained) — bear custody extraction while receiving protective benefits; identity fused with the objects
 *   - holding_museums: primary beneficiary and administrator (institutional/arbitrage) — hold custody, set policy, capture prestige and revenue
 *   - colonial_successor_states: agenda setter and beneficiary (institutional/mobile) — hold title, control forums and evidentiary standards
 *   - postcolonial_source_state_governments: secondary agenda setter and beneficiary (institutional/mobile) — claim patrimony over the same objects, compete with communities for custody
 *   - antiquities_market_participants: beneficiary (organized/arbitrage) — exploit the gaps between the three claim types
 *   - global_museum_public: beneficiary (organized/constrained) — receives access, invoked as the universal justification
 *   - intergovernmental_heritage_bodies: analytical observer (institutional/analytical) — administer conventions, cannot compel
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(cultural_property_legal_corpus__indigenous_stewardship_reading, 0.82).
domain_priors:suppression_score(cultural_property_legal_corpus__indigenous_stewardship_reading, 0.75).
domain_priors:theater_ratio(cultural_property_legal_corpus__indigenous_stewardship_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(cultural_property_legal_corpus__indigenous_stewardship_reading, extractiveness, 0.82).
narrative_ontology:constraint_metric(cultural_property_legal_corpus__indigenous_stewardship_reading, suppression_requirement, 0.75).
narrative_ontology:constraint_metric(cultural_property_legal_corpus__indigenous_stewardship_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(cultural_property_legal_corpus__indigenous_stewardship_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(cultural_property_legal_corpus__indigenous_stewardship_reading, resistance, 0.7).

% --- Constraint claim ---
narrative_ontology:constraint_claim(cultural_property_legal_corpus__indigenous_stewardship_reading, tangled_rope).
narrative_ontology:human_readable(cultural_property_legal_corpus__indigenous_stewardship_reading, "Cultural Property Legal Corpus — Indigenous Stewardship Reading").
narrative_ontology:topic_domain(cultural_property_legal_corpus__indigenous_stewardship_reading, "international_law/cultural_property/postcolonial_studies").

domain_priors:requires_active_enforcement(cultural_property_legal_corpus__indigenous_stewardship_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(cultural_property_legal_corpus__indigenous_stewardship_reading, '091447b4-223e-46d6-ba4d-ee6e14c682bf').
narrative_ontology:cs_kernel_codification('091447b4-223e-46d6-ba4d-ee6e14c682bf', distributed).
narrative_ontology:cs_authority_grounding('091447b4-223e-46d6-ba4d-ee6e14c682bf', practice).
narrative_ontology:cs_reading_relation('091447b4-223e-46d6-ba4d-ee6e14c682bf', cultural_property_legal_corpus__universal_heritage_reading, forecloses).
narrative_ontology:cs_reading_relation('091447b4-223e-46d6-ba4d-ee6e14c682bf', cultural_property_legal_corpus__sovereign_repatriation_reading, influences).
narrative_ontology:cs_axiom('091447b4-223e-46d6-ba4d-ee6e14c682bf', foundational, communal_custodial_authority).
narrative_ontology:cs_axiom_status(communal_custodial_authority, holdable).
narrative_ontology:cs_axiom_grounding('091447b4-223e-46d6-ba4d-ee6e14c682bf', communal_custodial_authority, deontological).
narrative_ontology:cs_axiom('091447b4-223e-46d6-ba4d-ee6e14c682bf', secondary, state_succession_confers_no_custodial_authority).
narrative_ontology:cs_axiom_status(state_succession_confers_no_custodial_authority, holdable).
narrative_ontology:cs_axiom_grounding('091447b4-223e-46d6-ba4d-ee6e14c682bf', state_succession_confers_no_custodial_authority, conventional).
narrative_ontology:cs_reference_frame('091447b4-223e-46d6-ba4d-ee6e14c682bf', communal_custodianship_norm).
narrative_ontology:cs_drift_state('091447b4-223e-46d6-ba4d-ee6e14c682bf', contemporary_museum_custody, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('091447b4-223e-46d6-ba4d-ee6e14c682bf', '').
narrative_ontology:cs_kernel_id(cultural_property_legal_corpus__indigenous_stewardship_reading, cultural_property_legal_corpus).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(cultural_property_legal_corpus__indigenous_stewardship_reading, indigenous_source_communities).
narrative_ontology:constraint_beneficiary(cultural_property_legal_corpus__indigenous_stewardship_reading, holding_museums).
narrative_ontology:constraint_beneficiary(cultural_property_legal_corpus__indigenous_stewardship_reading, colonial_successor_states).
narrative_ontology:constraint_victim(cultural_property_legal_corpus__indigenous_stewardship_reading, indigenous_source_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(cultural_property_legal_corpus__indigenous_stewardship_reading, postcolonial_source_state_governments).
narrative_ontology:constraint_beneficiary(cultural_property_legal_corpus__indigenous_stewardship_reading, antiquities_market_participants).
narrative_ontology:constraint_beneficiary(cultural_property_legal_corpus__indigenous_stewardship_reading, global_museum_public).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the sacred and communal relationship to the objects: ceremony, kinship obligation, and identity continuity depend on them. They receive the corpus's protective benefits (objects cannot be openly destroyed or trafficked) but not custody: to recover an object they must prove cultural affiliation, continuity, and standing in forums whose evidentiary standards were written by the holders, often over decades and across borders. They cannot exit the arrangement, because the relationship to the object is not a transaction they can abandon; their own law holds the objects theirs regardless of title elsewhere.
narrative_ontology:constraint_stakeholder(cultural_property_legal_corpus__indigenous_stewardship_reading, indigenous_source_communities, payer,
    moderate, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(cultural_property_legal_corpus__indigenous_stewardship_reading, indigenous_source_communities, beneficiary).

% Hold, conserve, display, and interpret the objects; write acquisition, loan, and deaccession policies; supply the experts who adjudicate claims. They receive custody, prestige, attendance revenue, and philanthropic support tied to the collection. They can choose counterparties and jurisdictions, return objects to states rather than communities, or offer renewable loans in place of title transfer, and can redirect acquisitions toward unclaimed material when a claim succeeds.
narrative_ontology:constraint_stakeholder(cultural_property_legal_corpus__indigenous_stewardship_reading, holding_museums, beneficiary,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(cultural_property_legal_corpus__indigenous_stewardship_reading, holding_museums, agenda_setter).

% Hold legal title through national patrimony and property law, issue export and import permits, fund the national museums, and decide whether a claim is heard, in which forum, and under what evidentiary standard. They gain a national collection that serves heritage and tourism claims. They administer the rules they are subject to and can change them without leaving the arrangement.
narrative_ontology:constraint_stakeholder(cultural_property_legal_corpus__indigenous_stewardship_reading, colonial_successor_states, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(cultural_property_legal_corpus__indigenous_stewardship_reading, colonial_successor_states, beneficiary).

% Claim national patrimony over objects originating in their territory, sometimes in preference to the communities for whom they are sacred; administer export controls and bilateral return agreements. They receive objects on repatriation and the authority to decide where those objects go afterward, so a community's claim can be satisfied by a transfer to a national museum inside its own country. They can negotiate, legislate, and reinterpret their own patrimony law.
narrative_ontology:constraint_stakeholder(cultural_property_legal_corpus__indigenous_stewardship_reading, postcolonial_source_state_governments, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(cultural_property_legal_corpus__indigenous_stewardship_reading, postcolonial_source_state_governments, beneficiary).

% Dealers, auction houses, and collectors who buy, sell, and donate objects, and who benefit from the legal gaps between source, holding, and community claims. They can move an object to a jurisdiction with weak controls, keep it in a private collection beyond public view, or donate it to a museum for tax advantage. Due-diligence rules raise their costs but do not close the arbitrage.
narrative_ontology:constraint_stakeholder(cultural_property_legal_corpus__indigenous_stewardship_reading, antiquities_market_participants, beneficiary,
    organized, biographical, arbitrage, global).

% Visitors, students, and researchers who receive access, scholarship, and aesthetic experience from the collections. They have no custody and no claim, and their access to particular objects would end if those objects returned. Their interest is the one holding institutions invoke as the universal justification, and what they are shown shapes what they take that interest to be.
narrative_ontology:constraint_stakeholder(cultural_property_legal_corpus__indigenous_stewardship_reading, global_museum_public, beneficiary,
    organized, biographical, constrained, global).

% Administer the conventions, maintain registers of illicitly transferred objects, issue ethical guidance, and convene the states that draft and revise the instruments. They can recommend and mediate but not compel, and their authority depends on state consent. They observe the whole structure and record the disputes without being able to settle them.
narrative_ontology:constraint_stakeholder(cultural_property_legal_corpus__indigenous_stewardship_reading, intergovernmental_heritage_bodies, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(cultural_property_legal_corpus__indigenous_stewardship_reading, holding_museums).
narrative_ontology:fixing_cost_class(cultural_property_legal_corpus__indigenous_stewardship_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains physical custody, conservation, documentation, and public access for moveable cultural artifacts, and provides a legal mechanism for deciding who holds them; a portion of the corpus also channels return claims.
% TRANSFER_FUNCTION: Moves custody, interpretive authority, and the prestige and economic value of artifacts from indigenous source communities to holding institutions and successor states, and moves the burden of proving cultural affiliation onto the communities; repatriation instruments move a small counter-flow, frequently to states rather than to communities.
% ABSENT_VOICES: Living source communities — especially those without legal counsel or without recognition by the state holding the objects — are absent from museum boards, national delegations, and the intergovernmental committees that draft the conventions. They would object that possession and title, not stewardship, are doing the operative work; where they are present, they are outnumbered and must argue in the vocabulary of cultural affiliation and continuity that the holders defined.
% DISAPPEARANCE_RATIONALE: If the corpus vanished overnight (title rules, export controls, museum acquisition ethics), the antiquities market would reorganize around open possession within weeks, museums would lose the basis for both acquisition and retention, states would lose patrimony claims, and source communities would gain immediate standing to demand objects while also losing the anti-trafficking shield. Communities, museums, dealers, and states would all have to re-coordinate custody from scratch.
% FOUNDING_PROBLEM: In the nineteenth and twentieth centuries, artifacts were taken in colonial and military expeditions, sold into an unregulated market, damaged in wars, and dispersed without record; the problem was to preserve objects, prevent their destruction and illicit transfer, and assign custody.
% FOUNDING_PROBLEM_CORROBORATION: Holding museums and states attest that the preservation problem remains live, citing conflict-zone looting and trafficking. Source communities and indigenous legal scholars attest that preservation is now achievable under community stewardship and that the corpus's operative function has become custody retention; repatriation backlogs, market data, and the volume of unreturned objects corroborate that reading from outside the beneficiary set.
narrative_ontology:disappearance_verdict(cultural_property_legal_corpus__indigenous_stewardship_reading, world_rearranges).
narrative_ontology:founding_problem_status(cultural_property_legal_corpus__indigenous_stewardship_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(cultural_property_legal_corpus__indigenous_stewardship_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(cultural_property_legal_corpus__indigenous_stewardship_reading, 'none', 1).
narrative_ontology:epsilon_provenance(cultural_property_legal_corpus__indigenous_stewardship_reading, 0.82, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(cultural_property_legal_corpus__indigenous_stewardship_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(cultural_property_legal_corpus__indigenous_stewardship_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(cultural_property_legal_corpus__indigenous_stewardship_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.82 — the highest of the family — because under this reading every object held by a party without legitimate claim is a unit of extraction, and the burden of proof runs against the community: even a successful claim returns an object after decades, often to a state rather than the community. Suppression is 0.75: the arrangement persists through title doctrines, deaccession limits, export controls, and forum control rather than through participant preference. Theater ratio is 0.42 and rising: the preservation and universal-access functions are real, but an increasing share of institutional activity is justification work — ethics statements, committees, and loan offers — that does not transfer custody. Accessibility collapse is 0.62 because alternatives (community repositories, co-management, loans) exist but are gated by the holders. Resistance is 0.70, mounted by communities and by source states. The measurement series run on one shared grid (0, 10, 20, 30, 40, 50) so every metric is authored at every examined point; extraction rises with market valuation and claim volume while returns remain small, theater rises with the growth of ethics discourse, and suppression requirement rises as the enforcement machinery matures. The claimed type is tangled rope because there is a genuine coordination function (conservation, anti-trafficking, access) fused with asymmetric extraction; a seat-level computation may well find snare for the community seat, and that divergence is the measurement.
 *
 * PERSPECTIVAL GAP:
 *   From the museum seat the corpus is a coordination achievement — objects survive, scholarship accumulates, the public is served — and the claim process looks like a fair mechanism it administers. From the community seat the same structure is a slow denial: the object is present but inaccessible, the ceremony cannot be performed, and the community must translate its relationship into the holders' evidentiary categories. From the successor-state seat the corpus is national heritage and sovereign competence. From the postcolonial state seat it is a claim on the former metropole that also consolidates authority over communities inside its own borders. The engine computes these divergences from power, exit, and role; they are not asserted here.
 *
 * DIRECTIONALITY LOGIC:
 *   Holding museums and successor states appear as beneficiaries because they collect custody, prestige, and authority from the arrangement; they have institutional power and mobile or arbitrage-grade exit, so the derivation places them near the beneficiary end. Source communities appear in both arrays: they are beneficiaries of the protective function (anti-trafficking, conservation, return mechanisms) and victims of the custodial function (separation, authority denial, burden of proof). The structural derivation would damp their d toward the beneficiary end on account of the protective membership; the override for the moderate atom (d = 0.85) corrects this, because their exit is constrained, their relationship to the objects is identity-constitutive, and the net flow under this reading runs against them. The override is a correction of the mixed membership, not a substitute for declaring it.
 *
 * MANDATROPHY ANALYSIS:
 *   The preservation mandate is not obviously dead — objects still need care and trafficking still occurs — but the reading holds that the custodial mandate has outlived its justification: the parties who administer the corpus are the parties who benefit from retaining custody, and the cost of fixing exceeds what they bear. That is the structural case for a piton-like residue at the institutional seat, while the community seat experiences active extraction. The classification question the engine settles is therefore not 'is preservation real' but 'is the extraction separable from it' — tracked as an omega rather than resolved here.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    beneficiary_seat_assignment,
    'Is the indigenous source community structurally a beneficiary (protected and served by the corpus) or a target (extracted from by custody and authority denial)?',
    'Measure net flow over matched cases: value of protections received (anti-trafficking, conservation, returns) against value of custody and authority denied.',
    'If protective benefit dominates, this reading''s ε falls and the community seat computes nearer the beneficiary end; if custody denial dominates, the arrangement is a snare for that seat.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_seat_assignment, conceptual, 'Whether source communities are net beneficiaries or net targets of the corpus.').

omega_variable(
    coordination_extraction_separability,
    'Can preservation and access be performed under community custodianship, or is institutional custody structurally necessary for conservation?',
    'Compare conservation outcomes in community-run repositories, tribal museums, and co-managed facilities against encyclopedic museum baselines.',
    'If separable, the preservation function does not justify the custodial allocation and the extraction is pure; if inseparable, part of the measured extraction is the price of coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_separability, empirical, 'Whether preservation requires the current custodial allocation.').

omega_variable(
    sibling_reading_allocation,
    'How does this reading''s allocation of the beneficiary seat differ from the sibling readings of the cultural_property_legal_corpus kernel?',
    'Compare the three readings'' beneficiary and victim declarations over the same object set: universal heritage assigns the beneficiary seat to the public and holding institutions, sovereign repatriation to successor states, indigenous stewardship to source communities.',
    'The readings share a referent but disagree on the authority criterion, so ε differs by reading; resolving which criterion the corpus actually encodes changes the classification of every seat.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sibling_reading_allocation, conceptual, 'Committer structure: one reading of the cultural_property_legal_corpus kernel, with siblings allocating authority differently.').

omega_variable(
    title_legitimacy,
    'Do title doctrines (good-faith purchase, national patrimony, deaccession limits) constitute a legitimate allocation of custody or purely extractive retention?',
    'Trace each title claim to its acquisition event; where acquisition was non-consensual, test whether title does any independent legitimating work.',
    'If title is derivative of possession, suppression rises and the arrangement is snare rather than tangled rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(title_legitimacy, conceptual, 'Whether legal title legitimates custody independently of provenance.').

omega_variable(
    sacred_harm_commensurability,
    'Is the harm of separation from sacred objects commensurable with public-access benefits?',
    'Compare community-defined indicators (ceremonial continuity, language transmission, youth engagement) with access and attendance metrics.',
    'If incommensurable, the utilitarian access justification fails and the extraction cannot be offset by access.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sacred_harm_commensurability, preference, 'Whether sacred harm and access benefit can be weighed on one scale.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(cultural_property_legal_corpus__indigenous_stewardship_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cult_tr_t0, cultural_property_legal_corpus__indigenous_stewardship_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(cult_tr_t10, cultural_property_legal_corpus__indigenous_stewardship_reading, theater_ratio, 10, 0.21).
narrative_ontology:measurement(cult_tr_t20, cultural_property_legal_corpus__indigenous_stewardship_reading, theater_ratio, 20, 0.25).
narrative_ontology:measurement(cult_tr_t30, cultural_property_legal_corpus__indigenous_stewardship_reading, theater_ratio, 30, 0.3).
narrative_ontology:measurement(cult_tr_t40, cultural_property_legal_corpus__indigenous_stewardship_reading, theater_ratio, 40, 0.36).
narrative_ontology:measurement(cult_tr_t50, cultural_property_legal_corpus__indigenous_stewardship_reading, theater_ratio, 50, 0.42).

% Extraction over time
narrative_ontology:measurement(cult_be_t0, cultural_property_legal_corpus__indigenous_stewardship_reading, base_extractiveness, 0, 0.65).
narrative_ontology:measurement(cult_be_t10, cultural_property_legal_corpus__indigenous_stewardship_reading, base_extractiveness, 10, 0.68).
narrative_ontology:measurement(cult_be_t20, cultural_property_legal_corpus__indigenous_stewardship_reading, base_extractiveness, 20, 0.7).
narrative_ontology:measurement(cult_be_t30, cultural_property_legal_corpus__indigenous_stewardship_reading, base_extractiveness, 30, 0.73).
narrative_ontology:measurement(cult_be_t40, cultural_property_legal_corpus__indigenous_stewardship_reading, base_extractiveness, 40, 0.78).
narrative_ontology:measurement(cult_be_t50, cultural_property_legal_corpus__indigenous_stewardship_reading, base_extractiveness, 50, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(cult_su_t0, cultural_property_legal_corpus__indigenous_stewardship_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(cult_su_t10, cultural_property_legal_corpus__indigenous_stewardship_reading, suppression_requirement, 10, 0.58).
narrative_ontology:measurement(cult_su_t20, cultural_property_legal_corpus__indigenous_stewardship_reading, suppression_requirement, 20, 0.62).
narrative_ontology:measurement(cult_su_t30, cultural_property_legal_corpus__indigenous_stewardship_reading, suppression_requirement, 30, 0.66).
narrative_ontology:measurement(cult_su_t40, cultural_property_legal_corpus__indigenous_stewardship_reading, suppression_requirement, 40, 0.7).
narrative_ontology:measurement(cult_su_t50, cultural_property_legal_corpus__indigenous_stewardship_reading, suppression_requirement, 50, 0.75).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(cultural_property_legal_corpus__indigenous_stewardship_reading, resource_allocation).
narrative_ontology:affects_constraint(cultural_property_legal_corpus__indigenous_stewardship_reading, cultural_property_legal_corpus__universal_heritage_reading).
narrative_ontology:affects_constraint(cultural_property_legal_corpus__indigenous_stewardship_reading, cultural_property_legal_corpus__sovereign_repatriation_reading).

% DUAL FORMULATION NOTE:
% The cultural_property_legal_corpus kernel decomposes into three readings over one referent: the standing custody arrangement. They share the object set but allocate the beneficiary seat differently — universal heritage to the public and holding institutions, sovereign repatriation to successor states claiming continuity with expropriated peoples, indigenous stewardship to communities maintaining cultural continuity. Because the readings disagree on the authority criterion, they author different ε for the same referent; each is a separate constraint, not a measurement parameter of one.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(cultural_property_legal_corpus__indigenous_stewardship_reading, moderate, 0.85).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
