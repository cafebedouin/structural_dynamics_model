% ============================================================================
% CONSTRAINT STORY: historical_treaty_substrate__stewardship_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_historical_treaty_substrate__stewardship_reading, []).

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
    narrative_ontology:stakeholder_non_agent/2,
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
 *   constraint_id: historical_treaty_substrate__stewardship_reading
 *   human_readable: Historical Treaty Substrate (Stewardship Reading): Treaties as Relational Pacts for Shared Territorial Stewardship
 *   domain: legal/political/constitutional
 *
 * SUMMARY:
 *   The historical treaty substrate is the body of agreements between
 *   Indigenous nations and the Crown governing land, water, resources, and
 *   coexistence. This story instantiates the stewardship reading: the
 *   treaties are relational pacts for shared territorial stewardship, they
 *   did not cede sovereignty, and they bind both parties to mutual
 *   obligations. Read that way, the standing arrangement departs from the
 *   relationship the treaties describe. The state administers treaty
 *   territories as though title had passed, authorizes extraction, and treats
 *   its obligations as procedural consultation, while Indigenous nations
 *   continue to assert jurisdiction, harvesting rights, and consent
 *   requirements. The authored claim is tangled_rope: a real coordination
 *   function (the treaties are the constitutional basis of coexistence for
 *   both parties) runs through the same structure as asymmetric extraction
 *   (land base, resources, regulatory authority). The metrics describe that
 *   operation independently of the claim.
 *
 * KEY AGENTS:
 *   - indigenous_treaty_nations: jurisdictional beneficiary and primary cost-bearer (organized/identity_locked) â holds treaty jurisdiction, bears the administration
 *   - crown_state_governments: agenda setter and beneficiary (institutional/mobile) â administers, interprets, and collects
 *   - extractive_resource_industries: beneficiary (powerful/mobile) â captures resource rents under unilateral administration
 *   - treaty_harvesting_households: payer (powerless/constrained) â bears the direct costs of regulation and habitat loss
 *   - settler_domestic_courts: observer (institutional/analytical) â interprets the treaties and sets legitimacy conditions
 *   - non_indigenous_treaty_area_residents: beneficiary (moderate/mobile) â occupies and benefits without carrying treaty obligations
 *   - treaty_territories_and_waters: excluded non-agent entity (powerless/trapped) â the central relation with no seat
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(historical_treaty_substrate__stewardship_reading, 0.78).
domain_priors:suppression_score(historical_treaty_substrate__stewardship_reading, 0.72).
domain_priors:theater_ratio(historical_treaty_substrate__stewardship_reading, 0.58).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(historical_treaty_substrate__stewardship_reading, extractiveness, 0.78).
narrative_ontology:constraint_metric(historical_treaty_substrate__stewardship_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(historical_treaty_substrate__stewardship_reading, theater_ratio, 0.58).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(historical_treaty_substrate__stewardship_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(historical_treaty_substrate__stewardship_reading, resistance, 0.8).

% --- Constraint claim ---
narrative_ontology:constraint_claim(historical_treaty_substrate__stewardship_reading, tangled_rope).
narrative_ontology:human_readable(historical_treaty_substrate__stewardship_reading, "Historical Treaty Substrate (Stewardship Reading): Treaties as Relational Pacts for Shared Territorial Stewardship").
narrative_ontology:topic_domain(historical_treaty_substrate__stewardship_reading, "legal/political/constitutional").

domain_priors:requires_active_enforcement(historical_treaty_substrate__stewardship_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(historical_treaty_substrate__stewardship_reading, 'bc054bf7-e747-4784-99a0-4b39cd6d0538').
narrative_ontology:cs_kernel_codification('bc054bf7-e747-4784-99a0-4b39cd6d0538', fixed_text).
narrative_ontology:cs_authority_grounding('bc054bf7-e747-4784-99a0-4b39cd6d0538', extraction).
narrative_ontology:cs_interpretation_layer_present('bc054bf7-e747-4784-99a0-4b39cd6d0538').
narrative_ontology:cs_reading_relation('bc054bf7-e747-4784-99a0-4b39cd6d0538', historical_treaty_substrate__extinguishment_reading, forecloses).
narrative_ontology:cs_reading_relation('bc054bf7-e747-4784-99a0-4b39cd6d0538', historical_treaty_substrate__nation_to_nation_reading, coexists_with).
narrative_ontology:cs_axiom('bc054bf7-e747-4784-99a0-4b39cd6d0538', foundational, indigenous_sovereignty_is_not_alienable_by_treaty).
narrative_ontology:cs_axiom_status(indigenous_sovereignty_is_not_alienable_by_treaty, holdable).
narrative_ontology:cs_axiom_grounding('bc054bf7-e747-4784-99a0-4b39cd6d0538', indigenous_sovereignty_is_not_alienable_by_treaty, deontological).
narrative_ontology:cs_axiom('bc054bf7-e747-4784-99a0-4b39cd6d0538', foundational, stewardship_obligations_are_mutual_and_ongoing).
narrative_ontology:cs_axiom_status(stewardship_obligations_are_mutual_and_ongoing, holdable).
narrative_ontology:cs_axiom_grounding('bc054bf7-e747-4784-99a0-4b39cd6d0538', stewardship_obligations_are_mutual_and_ongoing, conventional).
narrative_ontology:cs_reference_frame('bc054bf7-e747-4784-99a0-4b39cd6d0538', relational_stewardship_covenant).
narrative_ontology:cs_drift_state('bc054bf7-e747-4784-99a0-4b39cd6d0538', contemporary_unilateral_administration, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('bc054bf7-e747-4784-99a0-4b39cd6d0538', '').
narrative_ontology:cs_kernel_id(historical_treaty_substrate__stewardship_reading, historical_treaty_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(historical_treaty_substrate__stewardship_reading, indigenous_treaty_nations).
narrative_ontology:constraint_beneficiary(historical_treaty_substrate__stewardship_reading, crown_state_governments).
narrative_ontology:constraint_beneficiary(historical_treaty_substrate__stewardship_reading, extractive_resource_industries).
narrative_ontology:constraint_victim(historical_treaty_substrate__stewardship_reading, indigenous_treaty_nations).
narrative_ontology:constraint_victim(historical_treaty_substrate__stewardship_reading, treaty_harvesting_households).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(historical_treaty_substrate__stewardship_reading, non_indigenous_treaty_area_residents).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the treaty relationship as constitutive of their political identity and of their jurisdiction over territory, and carry the heaviest structural costs of how it is administered. They receive annuities, defined reserve lands, and recognized harvesting rights, and they assert consent requirements, shared governance, and unceded jurisdiction. Exit is not realistically available: leaving the treaty relationship would mean ceasing to be who they are in relation to the land, so they contest from inside it through negotiation, litigation, and land defense.
narrative_ontology:constraint_stakeholder(historical_treaty_substrate__stewardship_reading, indigenous_treaty_nations, payer,
    organized, generational, identity_locked, regional).
narrative_ontology:stakeholder_secondary_role(historical_treaty_substrate__stewardship_reading, indigenous_treaty_nations, beneficiary).

% Administers the treaty relationship: interprets the texts, manages the land base, authorizes resource tenures, operates the consultation and accommodation machinery, and litigates when the nations object. It collects jurisdiction, land, and resource rents while owing annuities, reserve allocations, and continuing obligations. Its policy can change at comparatively low cost, and its cession interpretation is what converts treaty territory into administrable Crown title.
narrative_ontology:constraint_stakeholder(historical_treaty_substrate__stewardship_reading, crown_state_governments, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(historical_treaty_substrate__stewardship_reading, crown_state_governments, beneficiary).

% Hold tenures, licenses, and infrastructure across treaty territories in forestry, mining, energy, and fisheries. They are not parties to the treaties and bear none of their mutual obligations, but they capture the resource rents that unilateral administration makes available. When consultation duties tighten they can move capital elsewhere; the nations and the land base cannot.
narrative_ontology:constraint_stakeholder(historical_treaty_substrate__stewardship_reading, extractive_resource_industries, beneficiary,
    powerful, biographical, mobile, regional).

% Depend on treaty hunting, fishing, and gathering for food, ceremony, and cultural continuity, and face licensing regimes, prosecution, and habitat loss from the same development the treaty administration authorizes. They carry the most direct costs: proving rights in court, complying with regulations that undercut them, and absorbing the erosion of the land base across generations. Exit is not available because the practices are constitutive of who they are.
narrative_ontology:constraint_stakeholder(historical_treaty_substrate__stewardship_reading, treaty_harvesting_households, payer,
    powerless, generational, constrained, local).

% Interpret the treaties through doctrines of Crown honour, fiduciary duty, and a sui generis treaty status, applying an infringement test that can both constrain the state and justify it. They neither collect the rents nor bear the costs, but their reasoning sets the legitimacy conditions under which every other seat operates. They have recognized that treaties are not ordinary land sales while continuing to permit unilateral resource decisions.
narrative_ontology:constraint_stakeholder(historical_treaty_substrate__stewardship_reading, settler_domestic_courts, observer,
    institutional, generational, analytical, national).

% Live, work, and hold property inside treaty territories, benefiting from the settled land base, municipal services, and the resource economy without administering the treaties or carrying their obligations. Most have no direct relation to the treaty relationship at all. They can leave; the nations and the land base cannot.
narrative_ontology:constraint_stakeholder(historical_treaty_substrate__stewardship_reading, non_indigenous_treaty_area_residents, beneficiary,
    moderate, biographical, mobile, local).

% The rivers, fish, forests, and land bases that the treaties bind the parties to care for. In the stewardship reading they are kin and relations with standing; in the state's legal frame they are property, resources, or Crown land with no seat at the table. They are listed as excluded, and as a non-agent entity, to mark that the arrangement's central relation has no voice in its own governance.
narrative_ontology:constraint_stakeholder(historical_treaty_substrate__stewardship_reading, treaty_territories_and_waters, excluded,
    powerless, generational, trapped, local).
narrative_ontology:stakeholder_non_agent(historical_treaty_substrate__stewardship_reading, treaty_territories_and_waters).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(historical_treaty_substrate__stewardship_reading, crown_state_governments).
narrative_ontology:fixing_cost_class(historical_treaty_substrate__stewardship_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes standing terms of coexistence across shared territory: peace between polities, mutual access, a framework for resolving disputes, and a basis for governing land, water, and resources together rather than by force.
% TRANSFER_FUNCTION: In the direction the state administers: territorial jurisdiction, land base, resource rents, and regulatory authority flow from Indigenous treaty nations to the Crown and to authorized industries. Annuities, defined reserve lands, recognized harvesting rights, and consultation processes flow back. Under the stewardship reading the obligation runs both ways, and the state's failure to seek consent is a breach rather than a completion of the agreement.
% ABSENT_VOICES: The territories and waters have no seat in the state's forum; Indigenous women, youth, and off-reserve citizens are underrepresented at treaty tables; nations that reject the state's recognition framework are excluded from processes that condition benefits on accepting it; and future generations of both parties, who inherit the obligations, are absent from every room where they are traded away.
% DISAPPEARANCE_RATIONALE: Land title across much of the continent rests on these instruments. If they vanished overnight, Crown and private title would lose their documentary basis, resource tenures would be unsettled, and Indigenous claims to jurisdiction would lose their strongest recognized ground. Both parties would have to reconstitute their relationship from scratch.
% FOUNDING_PROBLEM: How settler and Indigenous political orders could share the same territory without perpetual war: securing peaceful access, settlement, and trade while governing land, water, and resources across incompatible jurisdictional claims.
% FOUNDING_PROBLEM_CORROBORATION: The Crown attests that the founding problem was solved by cession plus reserve allotment, leaving only consultative duties. Outside the Crown's seat, Indigenous nations, treaty historians working from the original records and oral accounts, and international human rights monitoring bodies attest that the problem is still live: consent was never obtained for the dispossession, and the treaty records describe sharing rather than sale. No source outside the benefiting state attests that the problem is dead.
narrative_ontology:disappearance_verdict(historical_treaty_substrate__stewardship_reading, world_rearranges).
narrative_ontology:founding_problem_status(historical_treaty_substrate__stewardship_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(historical_treaty_substrate__stewardship_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(historical_treaty_substrate__stewardship_reading, 'none', 1).
narrative_ontology:epsilon_provenance(historical_treaty_substrate__stewardship_reading, 0.78, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(historical_treaty_substrate__stewardship_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(historical_treaty_substrate__stewardship_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(historical_treaty_substrate__stewardship_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.78 at the interval end) is high because the treaty administration transfers land base, resource rents, and regulatory authority while returning annuities, bounded reserve allocations, and procedural consultation. Suppression (0.72) is high because persistence depends on enforcement: prosecution of harvesting, injunctions against land defense, the cost and delay of litigation, and the conditioning of benefits on accepting the state's recognition framework. Theater (0.58) is moderate-high: Crown-honour doctrine, annuity payments, and commemoration ceremony are real but increasingly decoupled from the allocation decisions they purport to govern. Accessibility collapse (0.6) is partial: litigation, international mechanisms, direct action, and negotiation remain available but costly. Resistance (0.8) is high and continuous. All three series run on one shared seven-point grid (1871, 1900, 1930, 1969, 1982, 2005, 2021): extraction climbs through the prohibition and resource-development era, plateaus after constitutional recognition, and does not fall; suppression peaks in the land-claims-ban era, relaxes after 1982, and hardens again as enforcement against land defense rises; theater climbs monotonically as the obligation layer thickens. The claim is tangled_rope rather than rope or snare because both halves are structurally present: the treaties do coordinate (peace, harvesting rights, consultative duties, a shared constitutional language) and they do extract (land, resources, jurisdiction) through the same instrument.
 *
 * PERSPECTIVAL GAP:
 *   Seats should compute differently. From the Crown's seat the arrangement is coordination it built and maintains: peace, settlement, resource management, and an honour-bound fiduciary relationship. From the nations' seat the same structure is enforced dispossession dressed in obligation language. From industry's seat it is an input nobody made it negotiate for. From the harvesting households' seat it is a subsistence and cultural trap administered by regulators and courts. From the courts' seat it is an interpretive problem that they both constrain and legitimate. The engine computes this divergence from the structural data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations: the Crown and extractive industries collect from the arrangement's operation, and the nations are declared beneficiaries too because the stewardship reading holds that territorial jurisdiction remains theirs by treaty right. Victim declarations: the nations bear the costs of the administration, and the harvesting households bear them most directly. The overlap is deliberate: tangled rope means the same agent is coordinated and made to pay. Exit options do the modulating: the nations are identity-locked (the treaty relationship is constitutive and cannot be left), so their directionality sits on the target side despite the jurisdictional benefit; the Crown and industry are mobile, so theirs sit near the beneficiary end; the households are constrained and local, which keeps them near full-target. One override is authored: the organized atom (the nations) is set to 0.65 because they appear in both beneficiary and victim declarations, so the raw derivation averages them to the midpoint, while their identity-locked exit puts the experienced relationship on the target side of that midpoint.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (how two political orders share one territory without perpetual war) is contested, not dead. The Crown's genealogy says the problem was solved by cession and that remaining duties are consultative; the nations' genealogy says the problem is live because consent was never obtained. Classifying this as tangled_rope rather than rope prevents laundering the extraction: a rope reading would take the coordination function at face value and miss that the same structure transfers land and jurisdiction. Classifying it as tangled_rope rather than snare prevents the opposite error: the treaties are not a dead cover story, since the nations themselves invoke them and the relationship does coordinate behavior. Piton is rejected because the extraction is active and concentrated, not atrophied performance maintained by inertia.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment_stewardship,
    'This constraint is one reading of the historical_treaty_substrate kernel: the stewardship reading, which holds that the treaties are relational pacts for shared territorial stewardship and that no sovereignty was ceded. Which reading correctly construes the treaty documents and the relationship as the parties understood it?',
    'Treaty-text and record scholarship, oral history evidence, and adjudication before bodies that admit the Indigenous record; comparison against the sibling readings (extinguishment_reading, nation_to_nation_reading).',
    'Under the extinguishment reading the Indigenous nations leave the beneficiary set for territorial jurisdiction and the settler state holds exclusive title, which would make most of the measured extraction legitimate coordination cost rather than asymmetric extraction. Under the nation-to-nation reading sovereignty stays with the nations but the dispute relocates to international treaty law rather than stewardship obligation. Under this reading the state''s administration is extractive precisely because it converts shared jurisdiction into unilateral title.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment_stewardship, conceptual, 'Which reading of the treaty kernel governs; this story instantiates the stewardship reading').

omega_variable(
    consent_versus_consultation_standard,
    'Does the treaty relationship require the Indigenous parties'' consent for decisions affecting their territories, or is consultation with accommodation sufficient?',
    'Adjudication and political agreement; comparative evidence from jurisdictions adopting free, prior, and informed consent standards.',
    'If consent is required, many resource authorizations are unlawful on the arrangement''s own terms and the profile moves toward snare. If consultation suffices, a larger share of the extraction is legally coordinated and the profile moves toward rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consent_versus_consultation_standard, conceptual, 'The standard of consent governing shared territorial decisions').

omega_variable(
    beneficiary_or_cost_bearing_seat,
    'Do the Indigenous nations actually hold the beneficiary seat (territorial jurisdiction) or only the cost-bearing seat in the standing arrangement?',
    'Structural analysis of who makes land-use decisions, who receives resource revenues, and who must be consulted: de facto jurisdiction versus de jure entitlement.',
    'Determines the directionality of the organized seat and whether the arrangement computes as tangled rope or snare. If the nations hold no de facto jurisdiction, the coordination half of the tangled-rope claim is weak.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_or_cost_bearing_seat, empirical, 'Whether the nations hold the beneficiary seat or only pay').

omega_variable(
    territorial_relation_standing,
    'Are the territories and waters parties with standing, or objects of the arrangement?',
    'Legal development of nature-personhood and the adoption (or not) of Indigenous kinship frameworks in the governing law.',
    'If they have standing, the excluded non-agent seat becomes an agent and the extraction measure must include harms to the land base as harms to a party; if not, stewardship remains a metaphor in law.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(territorial_relation_standing, conceptual, 'Whether the land and waters hold standing in the arrangement').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(historical_treaty_substrate__stewardship_reading, 1871, 2021).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(treaty_stewardship_tr_t1871, historical_treaty_substrate__stewardship_reading, theater_ratio, 1871, 0.15).
narrative_ontology:measurement(treaty_stewardship_tr_t1900, historical_treaty_substrate__stewardship_reading, theater_ratio, 1900, 0.25).
narrative_ontology:measurement(treaty_stewardship_tr_t1930, historical_treaty_substrate__stewardship_reading, theater_ratio, 1930, 0.35).
narrative_ontology:measurement(treaty_stewardship_tr_t1969, historical_treaty_substrate__stewardship_reading, theater_ratio, 1969, 0.45).
narrative_ontology:measurement(treaty_stewardship_tr_t1982, historical_treaty_substrate__stewardship_reading, theater_ratio, 1982, 0.5).
narrative_ontology:measurement(treaty_stewardship_tr_t2005, historical_treaty_substrate__stewardship_reading, theater_ratio, 2005, 0.55).
narrative_ontology:measurement(treaty_stewardship_tr_t2021, historical_treaty_substrate__stewardship_reading, theater_ratio, 2021, 0.58).

% Extraction over time
narrative_ontology:measurement(treaty_stewardship_be_t1871, historical_treaty_substrate__stewardship_reading, base_extractiveness, 1871, 0.45).
narrative_ontology:measurement(treaty_stewardship_be_t1900, historical_treaty_substrate__stewardship_reading, base_extractiveness, 1900, 0.6).
narrative_ontology:measurement(treaty_stewardship_be_t1930, historical_treaty_substrate__stewardship_reading, base_extractiveness, 1930, 0.7).
narrative_ontology:measurement(treaty_stewardship_be_t1969, historical_treaty_substrate__stewardship_reading, base_extractiveness, 1969, 0.85).
narrative_ontology:measurement(treaty_stewardship_be_t1982, historical_treaty_substrate__stewardship_reading, base_extractiveness, 1982, 0.83).
narrative_ontology:measurement(treaty_stewardship_be_t2005, historical_treaty_substrate__stewardship_reading, base_extractiveness, 2005, 0.8).
narrative_ontology:measurement(treaty_stewardship_be_t2021, historical_treaty_substrate__stewardship_reading, base_extractiveness, 2021, 0.78).

% Suppression requirement over time
narrative_ontology:measurement(treaty_stewardship_su_t1871, historical_treaty_substrate__stewardship_reading, suppression_requirement, 1871, 0.25).
narrative_ontology:measurement(treaty_stewardship_su_t1900, historical_treaty_substrate__stewardship_reading, suppression_requirement, 1900, 0.5).
narrative_ontology:measurement(treaty_stewardship_su_t1930, historical_treaty_substrate__stewardship_reading, suppression_requirement, 1930, 0.7).
narrative_ontology:measurement(treaty_stewardship_su_t1969, historical_treaty_substrate__stewardship_reading, suppression_requirement, 1969, 0.82).
narrative_ontology:measurement(treaty_stewardship_su_t1982, historical_treaty_substrate__stewardship_reading, suppression_requirement, 1982, 0.6).
narrative_ontology:measurement(treaty_stewardship_su_t2005, historical_treaty_substrate__stewardship_reading, suppression_requirement, 2005, 0.65).
narrative_ontology:measurement(treaty_stewardship_su_t2021, historical_treaty_substrate__stewardship_reading, suppression_requirement, 2021, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(historical_treaty_substrate__stewardship_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(historical_treaty_substrate__stewardship_reading, historical_treaty_substrate__extinguishment_reading).
narrative_ontology:affects_constraint(historical_treaty_substrate__stewardship_reading, historical_treaty_substrate__nation_to_nation_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of the historical_treaty_substrate kernel: this story is the stewardship reading, and the extinguishment and nation-to-nation readings are separate constraints with their own Îµ, linked here for contamination-propagation analysis. The readings share a referent but not a metric: Îµ is reading-indexed.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(historical_treaty_substrate__stewardship_reading, organized, 0.65).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
