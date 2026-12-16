% ============================================================================
% CONSTRAINT STORY: hagia_sophia_substrate__universal_heritage_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hagia_sophia_substrate__universal_heritage_reading, []).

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
 *   constraint_id: hagia_sophia_substrate__universal_heritage_reading
 *   human_readable: Hagia Sophia Universal Heritage Stewardship Claim
 *   domain: cultural_heritage/religious_authority/sovereignty
 *
 * SUMMARY:
 *   The universal-heritage reading holds that Hagia Sophia's legitimacy
 *   derives from its status as shared human cultural heritage, a claim that
 *   transcends any single religious or national claimant. As a constraint,
 *   the reading is the curatorial-governance arrangement that administers a
 *   contested monument under a neutrality formula: it organizes conservation
 *   labor, scholarly documentation, visitor access, and the scheduling of
 *   incompatible uses, and in doing so converts a symbol of conquest or of
 *   revelation into a managed cultural object. This story is one reading of
 *   the hagia_sophia_substrate kernel. Its structural claim is that the
 *   arrangement is hybrid rather than pure: the conservation and
 *   conflict-mediation work is real, and the extraction of revenue,
 *   curatorial authority over liturgy, and ideological legitimacy is equally
 *   real. Beneficiaries are the sovereign administrator, the tourism economy,
 *   secularist elites, and the international heritage bodies; payers are the
 *   worshipping communities whose liturgical claims are subordinated to
 *   curatorial discretion, whichever confession the sovereign currently
 *   favors.
 *
 * KEY AGENTS:
 *   - turkish_state_sovereign_authority: agenda setter and revenue capturer (institutional/arbitrage) - sets status, worship rules, and admission regime
 *   - heritage_museum_administration: delegated curator (institutional/constrained) - runs conservation, visitor flow, and scheduling of uses
 *   - global_tourism_sector: commercial beneficiary (organized/mobile) - collects the visitor economy the heritage brand stabilizes
 *   - secularist_turkish_elites: ideological beneficiary (powerful/constrained) - draws symbolic capital from the museum formula
 *   - international_heritage_bodies: epistemic beneficiary and observer (institutional/constrained) - attests universal value without enforcement power
 *   - muslim_worshippers: payer (organized/identity_locked) - liturgical claim subordinated to curatorial scheduling
 *   - orthodox_liturgical_claimants: payer (organized/identity_locked) - no worship access; relies on documentation and diplomacy
 *   - local_resident_community: excluded (powerless/trapped) - absorbs traffic and price pressure with no seat
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hagia_sophia_substrate__universal_heritage_reading, 0.62).
domain_priors:suppression_score(hagia_sophia_substrate__universal_heritage_reading, 0.66).
domain_priors:theater_ratio(hagia_sophia_substrate__universal_heritage_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hagia_sophia_substrate__universal_heritage_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(hagia_sophia_substrate__universal_heritage_reading, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(hagia_sophia_substrate__universal_heritage_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hagia_sophia_substrate__universal_heritage_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(hagia_sophia_substrate__universal_heritage_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hagia_sophia_substrate__universal_heritage_reading, tangled_rope).
narrative_ontology:human_readable(hagia_sophia_substrate__universal_heritage_reading, "Hagia Sophia Universal Heritage Stewardship Claim").
narrative_ontology:topic_domain(hagia_sophia_substrate__universal_heritage_reading, "cultural_heritage/religious_authority/sovereignty").

domain_priors:requires_active_enforcement(hagia_sophia_substrate__universal_heritage_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hagia_sophia_substrate__universal_heritage_reading, 'a71528e2-da86-41e0-bf72-ea6591d7bd16').
narrative_ontology:cs_kernel_codification('a71528e2-da86-41e0-bf72-ea6591d7bd16', formalized).
narrative_ontology:cs_authority_grounding('a71528e2-da86-41e0-bf72-ea6591d7bd16', expertise).
narrative_ontology:cs_interpretation_layer_present('a71528e2-da86-41e0-bf72-ea6591d7bd16').
narrative_ontology:cs_reading_relation('a71528e2-da86-41e0-bf72-ea6591d7bd16', hagia_sophia_substrate__islamic_sovereignty_reading, coexists_with).
narrative_ontology:cs_reading_relation('a71528e2-da86-41e0-bf72-ea6591d7bd16', hagia_sophia_substrate__orthodox_restitution_reading, influences).
narrative_ontology:cs_axiom('a71528e2-da86-41e0-bf72-ea6591d7bd16', foundational, legitimacy_transcends_confessional_claims).
narrative_ontology:cs_axiom_status(legitimacy_transcends_confessional_claims, holdable).
narrative_ontology:cs_axiom_grounding('a71528e2-da86-41e0-bf72-ea6591d7bd16', legitimacy_transcends_confessional_claims, deontological).
narrative_ontology:cs_axiom('a71528e2-da86-41e0-bf72-ea6591d7bd16', foundational, curatorial_stewardship_grounds_access).
narrative_ontology:cs_axiom_status(curatorial_stewardship_grounds_access, holdable).
narrative_ontology:cs_axiom_grounding('a71528e2-da86-41e0-bf72-ea6591d7bd16', curatorial_stewardship_grounds_access, conventional).
narrative_ontology:cs_axiom('a71528e2-da86-41e0-bf72-ea6591d7bd16', secondary, worship_exclusion_required_for_preservation).
narrative_ontology:cs_axiom_status(worship_exclusion_required_for_preservation, overridden).
narrative_ontology:cs_axiom_grounding('a71528e2-da86-41e0-bf72-ea6591d7bd16', worship_exclusion_required_for_preservation, instrumental).
narrative_ontology:cs_reference_frame('a71528e2-da86-41e0-bf72-ea6591d7bd16', secular_museum_neutrality_framework).
narrative_ontology:cs_drift_state('a71528e2-da86-41e0-bf72-ea6591d7bd16', post_reconversion_contemporary, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('a71528e2-da86-41e0-bf72-ea6591d7bd16', '').
narrative_ontology:cs_kernel_id(hagia_sophia_substrate__universal_heritage_reading, hagia_sophia_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hagia_sophia_substrate__universal_heritage_reading, turkish_state_sovereign_authority).
narrative_ontology:constraint_beneficiary(hagia_sophia_substrate__universal_heritage_reading, global_tourism_sector).
narrative_ontology:constraint_beneficiary(hagia_sophia_substrate__universal_heritage_reading, secularist_turkish_elites).
narrative_ontology:constraint_beneficiary(hagia_sophia_substrate__universal_heritage_reading, international_heritage_bodies).
narrative_ontology:constraint_victim(hagia_sophia_substrate__universal_heritage_reading, muslim_worshippers).
narrative_ontology:constraint_victim(hagia_sophia_substrate__universal_heritage_reading, orthodox_liturgical_claimants).
narrative_ontology:constraint_vindicates(hagia_sophia_substrate__universal_heritage_reading, world_heritage_universalism_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds sovereignty over the site and sets its legal status, worship rules, admission regime, and administrative appointments; it has changed the status by decree more than once within the interval. It collects admission revenue and the prestige of administering both a world monument and a working house of worship. Leaving any particular governance formula is cheap for it: it can reconfigure the regime without departing.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__universal_heritage_reading, turkish_state_sovereign_authority, agenda_setter,
    institutional, generational, arbitrage, national).

% Runs the curatorial operation: conservation and restoration decisions, visitor routing and ticketing, and the scheduling that decides when figural mosaics are visible and when they are covered. Its mandate is delegated and revocable by the sovereign, so it administers a neutrality protocol it cannot defend once worship scheduling overrides it.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__universal_heritage_reading, heritage_museum_administration, agenda_setter,
    institutional, generational, constrained, national).

% Collects the visitor economy around the site: tour operators, city itineraries, hospitality, and guide services. The depoliticized heritage framing makes the site a legible destination and stabilizes demand; the sector captures the surrounding economy while bearing little of the political risk of the site's contested status, and it can redirect itineraries elsewhere.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__universal_heritage_reading, global_tourism_sector, beneficiary,
    organized, biographical, mobile, global).

% Draws ideological capital from the site's museum-era status as a symbol that the republic supersedes confessional claims. Their benefit is symbolic rather than material, and their ability to defend the arrangement has shrunk as the constitutional framework that supported it has been reworked; they remain inside Turkish public life with limited exit from the country's political contest.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__universal_heritage_reading, secularist_turkish_elites, beneficiary,
    powerful, generational, constrained, national).

% Attests the site's outstanding universal value, administers listing and monitoring, sends reactive-mission experts, and publishes conservation assessments. They receive access, authority, and the standing of being the recognized epistemic voice for the monument, but command no enforcement: their strongest instrument is naming a state's practice as a heritage concern.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__universal_heritage_reading, international_heritage_bodies, beneficiary,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(hagia_sophia_substrate__universal_heritage_reading, international_heritage_bodies, observer).

% Carry a liturgical claim to the site that was legally barred during the museum era and is now permitted under state religious administration, though still scheduled around curatorial hours and constrained by mosaic-covering rules. Their relation to the site is constitutive of practice rather than chosen, and their standing depends on which authority administers the arrangement.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__universal_heritage_reading, muslim_worshippers, payer,
    organized, civilizational, identity_locked, national).

% Hold a liturgical claim grounded in the site's Byzantine founding, with a small local presence and a large diaspora constituency. They have no worship access, pursue diplomatic and ecclesiastical appeals, and rely on heritage documentation and international attention for their claims; their relation to the site is constitutive of identity rather than chosen.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__universal_heritage_reading, orthodox_liturgical_claimants, payer,
    organized, civilizational, identity_locked, global).

% Lives in the surrounding district and absorbs the traffic, price pressure, and tourist-economy dependency generated by the site. Residents have no seat in any of the legitimacy frameworks that decide its status and no standing to object in the forums where those decisions are made.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__universal_heritage_reading, local_resident_community, excluded,
    powerless, biographical, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(hagia_sophia_substrate__universal_heritage_reading, turkish_state_sovereign_authority).
narrative_ontology:fixing_cost_class(hagia_sophia_substrate__universal_heritage_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains one contested monument as a conserved, publicly accessible object: it organizes conservation labor, scholarly documentation, visitor flow, and a scheduling protocol for incompatible uses across a site that several religious and national communities claim, avoiding the zero-sum outcome of exclusive liturgical control.
% TRANSFER_FUNCTION: Moves admission revenue, international prestige, and curatorial authority toward the state and the heritage-tourism economy, and moves liturgical standing away from religious communities (worship barred in the museum era; Orthodox and other non-Sunni liturgical claims subordinated today) in exchange for conservation services.
% ABSENT_VOICES: Local residents, non-registered religious communities, and endowment (waqf) claimants have no seat in the heritage framework that decides the site's status; worshippers appear as managed users rather than as parties whose claims are adjudicated.
% DISAPPEARANCE_RATIONALE: If the heritage-governance arrangement vanished overnight, the site's status would be settled by sovereign religious authority or by restitution claims; international monitoring, tourism revenue, scholarly access, and the neutral-access protocol would reorganize, and while the fabric would still be conserved by whoever took custody, access and beneficiary structure would change completely.
% FOUNDING_PROBLEM: After the empire that held the site dissolved and the republic that inherited it chose secular constitutional government, a monument claimed by competing religious and national communities needed a governance formula that prevented any claimant from turning it into a symbol of conquest while keeping it conserved and accessible.
% FOUNDING_PROBLEM_CORROBORATION: The secular state and international heritage bodies attest the founding problem is live; state religious authorities and Islamic sovereignty advocates attest it is dead because custodial worship preserves the monument; Orthodox claimants attest it is unresolved in the opposite direction. No party outside the heritage-beneficiary set attests that the heritage-governance formula remains the operative solution, and the heritage bodies themselves sit inside that beneficiary set, so their attestation is not independent.
narrative_ontology:disappearance_verdict(hagia_sophia_substrate__universal_heritage_reading, world_rearranges).
narrative_ontology:founding_problem_status(hagia_sophia_substrate__universal_heritage_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hagia_sophia_substrate__universal_heritage_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(hagia_sophia_substrate__universal_heritage_reading, 'none', 1).
narrative_ontology:epsilon_provenance(hagia_sophia_substrate__universal_heritage_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hagia_sophia_substrate__universal_heritage_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(hagia_sophia_substrate__universal_heritage_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(hagia_sophia_substrate__universal_heritage_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The constraint is claimed as a hybrid because both components are structurally real: the curatorial operation performs genuine conservation, documentation, and conflict-avoidance across a monument several communities claim, and the same operation captures admission revenue, controls liturgical access, and converts a contested symbol into a depoliticized visitor product. Extractiveness (0.62 at the end of the interval) is measured at the standing arrangement, not at the reading's preferred alternative: even a maximally neutral custodian would extract authority over liturgy from the communities whose worship it schedules. Suppression (0.66) is high because compliance with the access regime rests on legal authority and policing rather than on the claimants' consent: the museum era barred worship outright, and the worship era bars non-Sunni liturgy and curtails visitor access during prayer. Theater (0.42) is moderate and rising: conservation is real, but the neutrality language that justifies the arrangement has drifted away from its operation, and the monitoring apparatus produces assessments the sovereign can acknowledge and ignore. Accessibility collapse (0.5) is middling because exclusive liturgical governance remains a live and actively pressed alternative; resistance (0.6) reflects sustained claim-making by worshippers of both traditions. The measurement series runs on one shared time grid: extractiveness rises monotonically as tourism volume and curatorial authority grow; suppression dips mid-interval as enforcement of the museum ban becomes politically costly, then rises after the status change as the state polices the dual arrangement; theater rises as the neutrality justification is increasingly performed rather than operative.
 *
 * PERSPECTIVAL GAP:
 *   From the sovereign's seat the arrangement is stewardship of a world monument plus legitimate worship custody; from the worshippers' seats the same arrangement is curatorial dispossession, whichever status regime is in force; from the tourism sector it is a brand that stabilizes demand; from the heritage bodies it is a trust they can assess but not enforce. The seats diverge because their exit options differ: the sovereign can reconfigure the regime, the tourism sector can redirect itineraries, while worshippers of both traditions are identity-locked and cannot leave the claim.
 *
 * DIRECTIONALITY LOGIC:
 *   The state sits nearest the beneficiary pole: it captures admission revenue, holds administrative authority, and can reconfigure the regime at will. The tourism sector and secularist elites are beneficiaries with different exit capacity - the sector is mobile, the elites are constrained by domestic politics. International heritage bodies are beneficiaries in the epistemic sense but constrained in power, so they sit closer to symmetric than to the beneficiary pole. Worshippers of both traditions are the targets: they bear the subordination of their liturgical claims, they are identity-locked, and their exit options are nil, which places them nearest the full-target end. The suppression they experience rotates with the sovereign's confession while the curatorial subordination is constant.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate was symbolic neutralization: in a secular republic inheriting an imperial monument, the museum formula prevented any claimant from converting the site into a symbol of conquest. Whether that mandate is dead or live is the pivot of this story's classification. If dead, the arrangement persists because it generates revenue and institutional inertia, and the heritage reading is a legitimating cover for a settled extraction. If live, the arrangement does real coordination work that no available alternative does better, and its extraction is the price of that work. The evidence is split: the constitutional framework that supported the museum formula has been reworked and the status changed by decree, which suggests the original political basis is gone, yet the international claim structure and conservation obligations persist largely unchanged, which suggests the coordination problem is real and independent of the secularist project. Claim and metrics are authored independently: the claimed hybrid type records my judgment that both functions are real, while the metrics record that the extractive component has grown relative to the coordinating one over the interval.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement between the universal-heritage reading and its sibling readings actually sit: in the legitimacy source, or in the empirical facts about access, revenue, and conservation?',
    'Compare the three readings'' beneficiary sets, authority groundings, and epsilon values side by side. If the readings agree on the facts of access and revenue but disagree on what grounds legitimacy, the kernel is a legitimacy-source contest that no empirical evidence can settle.',
    'If the disagreement is located in the legitimacy source, the epsilon differences between readings reflect beneficiary differences rather than measurement differences, and the family should be read as three distinct constraints over one physical site rather than one constraint with a measurement parameter.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates this reading''s disagreement with its siblings in the legitimacy source rather than in the facts.').

omega_variable(
    neutrality_vs_ideological_signal,
    'Is the universal-heritage framing a genuine neutral mediation between claimants, or an ideological instrument that transfers legitimacy to a particular constituency?',
    'Compare access policies and revenue flows across status regimes: if worshipper access and curatorial access both remain at state discretion in the museum regime and in the worship regime, neutrality is dispositional rather than structural.',
    'If ideological, the extractiveness measure should rise and the claimed coordination function shrinks toward cover; if genuine, the suppression measure reflects unavoidable conflict management rather than extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(neutrality_vs_ideological_signal, empirical, 'Whether the heritage claim is neutral mediation or an ideological signal.').

omega_variable(
    conservation_liturgy_separability,
    'Can the conservation function be separated from curatorial control over liturgical use?',
    'Examine shared-use monuments where worship and conservation coexist under negotiated schedules (cathedral-museums, mosques with visitor programs) and compare conservation outcomes with those of exclusive curatorial control.',
    'If separable, the suppression component is extraction riding on a real conservation function; if inseparable, part of the measured extraction is the cost of coordinating genuinely incompatible uses.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(conservation_liturgy_separability, conceptual, 'Whether conservation and control of liturgy are structurally separable.').

omega_variable(
    suppression_target_rotation,
    'Is the suppression of worship intrinsic to curatorial governance, or does its target rotate with sovereign preference?',
    'Track access rules across status changes: if the same curatorial apparatus suppresses different communities in different periods, suppression is a property of curatorial control rather than of any one religious policy.',
    'If it rotates, the victim set is defined by the curatorial seat rather than by religion, which leaves the type computation unchanged but shifts each community''s directionality with the regime.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_target_rotation, empirical, 'Whether suppression belongs to curatorial control or to the sovereign''s confession.').

omega_variable(
    tourism_revenue_capture,
    'Which seat actually captures the surplus generated by heritage tourism: the state treasury, the private tourism sector, or local businesses?',
    'Obtain admission-revenue disposition data and regional tourism-economy accounting for the surrounding district.',
    'If the private sector captures most of it, gain_flow should be revised from the state to the tourism sector, changing the capture verdict while leaving the type computation unchanged.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(tourism_revenue_capture, empirical, 'Which seat captures the heritage-tourism surplus.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hagia_sophia_substrate__universal_heritage_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hagi_tr_t0, hagia_sophia_substrate__universal_heritage_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(hagi_tr_t5, hagia_sophia_substrate__universal_heritage_reading, theater_ratio, 5, 0.24).
narrative_ontology:measurement(hagi_tr_t10, hagia_sophia_substrate__universal_heritage_reading, theater_ratio, 10, 0.26).
narrative_ontology:measurement(hagi_tr_t15, hagia_sophia_substrate__universal_heritage_reading, theater_ratio, 15, 0.3).
narrative_ontology:measurement(hagi_tr_t20, hagia_sophia_substrate__universal_heritage_reading, theater_ratio, 20, 0.32).
narrative_ontology:measurement(hagi_tr_t25, hagia_sophia_substrate__universal_heritage_reading, theater_ratio, 25, 0.38).
narrative_ontology:measurement(hagi_tr_t30, hagia_sophia_substrate__universal_heritage_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(hagi_be_t0, hagia_sophia_substrate__universal_heritage_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(hagi_be_t5, hagia_sophia_substrate__universal_heritage_reading, base_extractiveness, 5, 0.46).
narrative_ontology:measurement(hagi_be_t10, hagia_sophia_substrate__universal_heritage_reading, base_extractiveness, 10, 0.5).
narrative_ontology:measurement(hagi_be_t15, hagia_sophia_substrate__universal_heritage_reading, base_extractiveness, 15, 0.53).
narrative_ontology:measurement(hagi_be_t20, hagia_sophia_substrate__universal_heritage_reading, base_extractiveness, 20, 0.55).
narrative_ontology:measurement(hagi_be_t25, hagia_sophia_substrate__universal_heritage_reading, base_extractiveness, 25, 0.58).
narrative_ontology:measurement(hagi_be_t30, hagia_sophia_substrate__universal_heritage_reading, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(hagi_su_t0, hagia_sophia_substrate__universal_heritage_reading, suppression_requirement, 0, 0.62).
narrative_ontology:measurement(hagi_su_t5, hagia_sophia_substrate__universal_heritage_reading, suppression_requirement, 5, 0.6).
narrative_ontology:measurement(hagi_su_t10, hagia_sophia_substrate__universal_heritage_reading, suppression_requirement, 10, 0.58).
narrative_ontology:measurement(hagi_su_t15, hagia_sophia_substrate__universal_heritage_reading, suppression_requirement, 15, 0.55).
narrative_ontology:measurement(hagi_su_t20, hagia_sophia_substrate__universal_heritage_reading, suppression_requirement, 20, 0.6).
narrative_ontology:measurement(hagi_su_t25, hagia_sophia_substrate__universal_heritage_reading, suppression_requirement, 25, 0.64).
narrative_ontology:measurement(hagi_su_t30, hagia_sophia_substrate__universal_heritage_reading, suppression_requirement, 30, 0.66).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(hagia_sophia_substrate__universal_heritage_reading, identity_coordination).
narrative_ontology:affects_constraint(hagia_sophia_substrate__universal_heritage_reading, hagia_sophia_substrate__islamic_sovereignty_reading).
narrative_ontology:affects_constraint(hagia_sophia_substrate__universal_heritage_reading, hagia_sophia_substrate__orthodox_restitution_reading).

% DUAL FORMULATION NOTE:
% The kernel hagia_sophia_substrate decomposes into three readings of one contested commitment. Each is a separate constraint with its own beneficiary set, authority grounding, and epsilon: the heritage reading's extraction runs through tourism revenue and curatorial authority, the Islamic sovereignty reading's through religious-state administration and waqf custody, and the Orthodox restitution reading's through a diaspora claim with no material base at the site. They are linked rather than merged because changing the observable (conservation outcome, liturgical access, revenue disposition) changes each reading's epsilon differently.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
