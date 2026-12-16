% ============================================================================
% CONSTRAINT STORY: aneyoshi_stone_directive__commemorative_husk_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_aneyoshi_stone_directive__commemorative_husk_reading, []).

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
 *   constraint_id: aneyoshi_stone_directive__commemorative_husk_reading
 *   human_readable: Aneyoshi Tsunami Stone Directive (Commemorative Husk Reading)
 *   domain: disaster_anthropology/institutional_memory/land_use_governance
 *
 * SUMMARY:
 *   Aneyoshi is a small hamlet on a ria coast in Iwate, its houses on a slope
 *   above a narrow flatland where the road, the port, and the working ground
 *   sit. After the 1933 Showa tsunami a stone was raised with an inscription
 *   directing that houses be built on high ground and not below a marked
 *   point. For 78 years between catastrophes the inscription was cleaned,
 *   recited at observances, and cited as a warning; in 2011 the inundation
 *   reached the stone's base while the houses above it survived. This story
 *   is the commemorative-husk reading of that directive: across the
 *   inter-catastrophe interval the stone's regulatory content thinned into
 *   memorial content, while the land-use expectations it anchored continued
 *   to be administered through hazard designations, heritage rules, and
 *   social expectation. What is measured is the standing arrangement as this
 *   reading sees it: a memorial whose directive no longer governs behavior,
 *   but whose authority still allocates costs and access along the coastline.
 *
 * KEY AGENTS:
 *   - - aneyoshi_households: primary target (powerless/constrained) â keeps the stone, bears its obligations, benefits from the high ground
 *   - - below_stone_residents_and_workers: primary target (powerless/trapped) â occupies the marked-unsafe band, carries the real wave risk
 *   - - municipal_planning_authority: agenda setter (institutional/constrained) â administers permits and designations without deriving conditions from the inscription
 *   - - heritage_tourism_administration: beneficiary (institutional/mobile) â gains standing and funding from the stone's legibility as heritage
 *   - - land_and_tourism_investors: beneficiary (powerful/mobile) â gains land access as force decays and attention as heritage peaks
 *   - - coastal_developers: target (organized/constrained) â meets permit friction and sanction when proposing below-stone building
 *   - - former_residents_departed: excluded (powerless/mobile) â left the hamlet, argues the memorial has emptied it, is not consulted
 *   - - disaster_anthropology_researcher: analytical observer (analytical/analytical) â articulates and tests the competing readings
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(aneyoshi_stone_directive__commemorative_husk_reading, 0.66).
domain_priors:suppression_score(aneyoshi_stone_directive__commemorative_husk_reading, 0.52).
domain_priors:theater_ratio(aneyoshi_stone_directive__commemorative_husk_reading, 0.7).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(aneyoshi_stone_directive__commemorative_husk_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(aneyoshi_stone_directive__commemorative_husk_reading, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(aneyoshi_stone_directive__commemorative_husk_reading, theater_ratio, 0.7).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(aneyoshi_stone_directive__commemorative_husk_reading, accessibility_collapse, 0.34).
narrative_ontology:constraint_metric(aneyoshi_stone_directive__commemorative_husk_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(aneyoshi_stone_directive__commemorative_husk_reading, tangled_rope).
narrative_ontology:human_readable(aneyoshi_stone_directive__commemorative_husk_reading, "Aneyoshi Tsunami Stone Directive (Commemorative Husk Reading)").
narrative_ontology:topic_domain(aneyoshi_stone_directive__commemorative_husk_reading, "disaster_anthropology/institutional_memory/land_use_governance").

domain_priors:requires_active_enforcement(aneyoshi_stone_directive__commemorative_husk_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(aneyoshi_stone_directive__commemorative_husk_reading, 'c30a094a-c607-4c26-8f10-73dbae59c503').
narrative_ontology:cs_kernel_codification('c30a094a-c607-4c26-8f10-73dbae59c503', fixed_text).
narrative_ontology:cs_authority_grounding('c30a094a-c607-4c26-8f10-73dbae59c503', lineage).
narrative_ontology:cs_interpretation_layer_present('c30a094a-c607-4c26-8f10-73dbae59c503').
narrative_ontology:cs_reading_relation('c30a094a-c607-4c26-8f10-73dbae59c503', aneyoshi_stone_directive__behavioral_competence_reading, coexists_with).
narrative_ontology:cs_axiom('c30a094a-c607-4c26-8f10-73dbae59c503', foundational, directive_force_is_an_empirical_not_inscriptional_fact).
narrative_ontology:cs_axiom_status(directive_force_is_an_empirical_not_inscriptional_fact, holdable).
narrative_ontology:cs_axiom_grounding('c30a094a-c607-4c26-8f10-73dbae59c503', directive_force_is_an_empirical_not_inscriptional_fact, empirically_contingent).
narrative_ontology:cs_axiom('c30a094a-c607-4c26-8f10-73dbae59c503', secondary, commemorative_custody_persists_without_regulatory_function).
narrative_ontology:cs_axiom_status(commemorative_custody_persists_without_regulatory_function, holdable).
narrative_ontology:cs_axiom_grounding('c30a094a-c607-4c26-8f10-73dbae59c503', commemorative_custody_persists_without_regulatory_function, conventional).
narrative_ontology:cs_reference_frame('c30a094a-c607-4c26-8f10-73dbae59c503', validated_directive_authority).
narrative_ontology:cs_drift_state('c30a094a-c607-4c26-8f10-73dbae59c503', post_2011_tsunami, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('c30a094a-c607-4c26-8f10-73dbae59c503', '').
narrative_ontology:cs_kernel_id(aneyoshi_stone_directive__commemorative_husk_reading, aneyoshi_stone_directive).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(aneyoshi_stone_directive__commemorative_husk_reading, heritage_tourism_administration).
narrative_ontology:constraint_beneficiary(aneyoshi_stone_directive__commemorative_husk_reading, land_and_tourism_investors).
narrative_ontology:constraint_victim(aneyoshi_stone_directive__commemorative_husk_reading, below_stone_residents_and_workers).
narrative_ontology:constraint_victim(aneyoshi_stone_directive__commemorative_husk_reading, aneyoshi_households).
narrative_ontology:constraint_victim(aneyoshi_stone_directive__commemorative_husk_reading, coastal_developers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(aneyoshi_stone_directive__commemorative_husk_reading, aneyoshi_households).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The remaining households of the hamlet, whose houses sit above the stone line. They clean the stone, hold the annual observances, and are expected to speak for it in public meetings. Their usable flat ground lies below the line, so work, parking, and housing for their children are hard to obtain, and moving away means leaving kin graves and a community that expects them to stay. They both keep the memorial and live under the limits it anchors.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_directive__commemorative_husk_reading, aneyoshi_households, payer,
    powerless, generational, constrained, local).
narrative_ontology:stakeholder_secondary_role(aneyoshi_stone_directive__commemorative_husk_reading, aneyoshi_households, beneficiary).

% People whose homes, shops, or port work sit in the lower band the inscription marks as unsafe. They are there because the directive is not administered as a rule; they carry the actual wave risk while the stone's presence tends to reassure outsiders that the hamlet is protected. Their livelihoods are tied to the flat ground and the road, uphill land is scarce and held by long-established families, and relocation is not a realistic option for them.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_directive__commemorative_husk_reading, below_stone_residents_and_workers, payer,
    powerless, biographical, trapped, local).

% Administers building permits, hazard-area designations, and cultural-property rules for the coastal zone. It cites the stone in planning documents and treats it as a safety symbol, but derives no permit condition from the inscription; it balances housing need, fishery access, road safety, and exposure against prefectural and national policy. It can change the rules it administers, and it answers to a shrinking local constituency.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_directive__commemorative_husk_reading, municipal_planning_authority, agenda_setter,
    institutional, generational, constrained, regional).

% The cultural-property and promotion agencies that designate, interpret, and fund the stone. Designation brings preservation obligations, grant money, signage, and visitors, and it fixes the preferred story of ancestral wisdom. Their standing grows with the object's legibility as heritage whether or not anyone is governed by it, and they can move attention to other sites if this one loses salience.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_directive__commemorative_husk_reading, heritage_tourism_administration, beneficiary,
    institutional, generational, mobile, national).

% Outside capital that buys parcels, operates guesthouses, and packages the hamlet's story for visitors. They gain as the directive's force decays and land becomes alienable, and they gain again when heritage attention peaks and the place becomes legible as a destination. They are mobile: if the hamlet turns unprofitable they shift to another site, carrying the narrative template with them.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_directive__commemorative_husk_reading, land_and_tourism_investors, beneficiary,
    powerful, biographical, mobile, national).

% Local builders and small development firms that want to use the flat ground for housing, storage, or commercial space. They meet permit friction, heritage review, and social sanction when they propose anything below the line, and they argue that the hamlet cannot survive without usable ground. Their exit is constrained: they are local, they know the owners, and there is no nearby market with the same demand.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_directive__commemorative_husk_reading, coastal_developers, payer,
    organized, biographical, constrained, local).

% People raised in the hamlet who moved to cities for work and schooling. Many still own parcels or hold grave obligations, and several would argue that preserving the stone while prohibiting usable housing is what emptied the community. They are not consulted in heritage or planning decisions; their objection surfaces at festivals, funerals, and occasional public comment.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_directive__commemorative_husk_reading, former_residents_departed, excluded,
    powerless, biographical, mobile, regional).

% Scholar of how hazard memory is transmitted across catastrophe-free generations. Works from archives, oral histories, and comparison with other coastal settlements; can say who bears costs and who collects benefits only from structural evidence, and is the seat from which the kernel's competing readings are articulated and tested.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_directive__commemorative_husk_reading, disaster_anthropology_researcher, observer,
    analytical, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(aneyoshi_stone_directive__commemorative_husk_reading, diffuse).
narrative_ontology:fixing_cost_class(aneyoshi_stone_directive__commemorative_husk_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains collective memory of the 1933 tsunami across generations that never saw the wave, communicates a settlement-elevation norm, and gives a small hamlet a shared reference point for identity and risk reasoning.
% TRANSFER_FUNCTION: The directive transfers foregone development options (flat coastal ground, port-adjacent building, housing for the young) from residents and would-be users to the preservation of a memorial norm; symbolic capital flows from the community to heritage administration and tourism framing, and as the directive decays, land access flows to outside investors.
% ABSENT_VOICES: Former residents who left for urban employment, and the people who now live and work below the stone line, are absent from the preservation conversation. The former would say the memorial is starving the village; the latter would say it is not protecting them. The planning dialogue is dominated by the city, the heritage administration, and the remaining households.
% DISAPPEARANCE_RATIONALE: If the stone vanished overnight, heritage designation, annual observance, visitor narratives, and the planning documents that cite it would all reorganize within a season, and land below the line would become unambiguously developable. The settlement pattern itself would barely change, because this reading holds the directive was already not governing behavior; what would rearrange is the memorial economy and the allocation of blame after the next wave.
% FOUNDING_PROBLEM: Settlement on the shoreline flat was lethal in the 1933 Showa tsunami; the hamlet needed a durable rule that would keep houses above the wave line across generations that would never see the wave themselves.
% FOUNDING_PROBLEM_CORROBORATION: The hazard is attested from outside the benefiting parties by seismological and historical records of repeated Sanriku tsunamis (1896, 1933, 2011) and by the 2011 inundation reaching the stone's base while houses above survived. No independent source corroborates that the inscription itself governed building decisions during the interval; that is precisely the kernel dispute, and this reading's corroboration for the husk comes from building records, not from the community's own narrative.
narrative_ontology:disappearance_verdict(aneyoshi_stone_directive__commemorative_husk_reading, world_rearranges).
narrative_ontology:founding_problem_status(aneyoshi_stone_directive__commemorative_husk_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(aneyoshi_stone_directive__commemorative_husk_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(aneyoshi_stone_directive__commemorative_husk_reading, 'none', 1).
narrative_ontology:epsilon_provenance(aneyoshi_stone_directive__commemorative_husk_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(aneyoshi_stone_directive__commemorative_husk_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(aneyoshi_stone_directive__commemorative_husk_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(aneyoshi_stone_directive__commemorative_husk_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored from what this reading holds descriptively true, not from the claimed type. Base extractiveness (0.66) is high because the arrangement keeps allocating land-use costs through memorial authority: the below-stone band is administratively discouraged while remaining the only flat, road-accessible ground, and households above carry maintenance and social obligations. Suppression (0.52) is moderate: nothing physically prevents building or leaving, but hazard designations, heritage expectations, and kin obligation narrow the practical choice set. Theater ratio (0.70) is deliberately high: the stone's ongoing activity is almost entirely commemorative when measured against the regulatory function it is cited as performing. Accessibility collapse is low (0.34) because exits exist and are taken (depopulation). Resistance (0.55) is moderate, with housing demand pushing against heritage and memory defenders. The temporal series uses one shared seven-point grid over the 78-year interval: suppression_requirement is non-monotonic (strong while survivors remembered, decaying mid-century, rising again as heritage designation formalized enforcement), while extractiveness and theater rise monotonically as the directive's function thinned. Early time points are archival reconstructions and carry an omega.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge sharply. From the heritage administration's seat the stone is a legible good: a preserved object with stable meaning and grant-funded maintenance, costing it nothing. From the below-stone residents' seat the same object is false assurance: presented as protection while providing none, with their risk invisible in the memorial's narrative. From the households' seat it is duty, anchor, and cap on housing at once. From the developer's seat it is residual friction: an authority that will not decide but will not step aside. The planning authority sits between all of them, treating the stone as a cultural property in one document and a safety symbol in another without deriving permit conditions from it. Each seat's situation is authored in plain terms; the engine computes the divergence from power, exit, and scope.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are those who collect from the arrangement's persistence without running it: the heritage and tourism administration (symbolic capital, designation standing, visitor attention) and land and tourism investors (access and prices that improve as the directive's force decays and attention that rises when heritage salience peaks). Targets are those who bear the costs: below-stone residents and workers (real wave exposure with no compensatory protection), aneyoshi households (maintenance obligations, constrained housing, kin-bound exit), and coastal developers (permit friction and social sanction in the only usable band). The planning authority sets the agenda without collecting or paying in the same sense; departed former residents are excluded rather than seated. No directionality override is authored: the beneficiary/victim declarations plus exit options already place each seat, and the one shared power atom (institutional) covers an administrator and a collector whose difference is carried by declared role rather than by a correction.
 *
 * MANDATROPHY ANALYSIS:
 *   The stone's mandate was to keep settlement above the wave line. This reading holds that the mandate's regulatory means died while the problem it addressed stayed live, so what persists is a symbol, not a solved mandate. Calling it pure extraction would be wrong: the memorial genuinely coordinates shared memory and risk attention, is voluntarily maintained by residents, and delivers real safety to those above the line. Calling it pure coordination would also be wrong: the costs land asymmetrically on households and below-stone occupants who did not choose them, while heritage and investment seats collect the gains. The tangled-rope claim keeps both halves. The receipt surface, authored independently, reads diffuse gains with a prohibitive fixing cost, which is the atrophied-inertia cell; that divergence is recorded as an omega rather than smoothed away, because evidence for a concentrated capturer is exactly what the story lacks.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_behavioral_force,
    'This constraint is one reading (commemorative_husk_reading) of kernel aneyoshi_stone_directive. Did the inscription actually govern building decisions during the 78-year inter-catastrophe interval, or did it function as a memorial while topography, fishery access, and land availability governed? The sibling behavioral_competence_reading holds the former.',
    'Building-permit archives, land-registry transfers, village assembly minutes, and oral histories from households that built above or below the line between 1933 and 2011; comparison with coastal hamlets that have no comparable stone.',
    'If behavioral force is documented, the sibling reading holds and this reading''s extractiveness falls toward the coordination floor; if not, this reading holds and the high extractiveness (suppression of economically rational coastal development) stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_behavioral_force, empirical, 'Where the kernel readings disagree: whether the inscription governed behavior or commemorated it.').

omega_variable(
    beneficiary_structure_of_decay,
    'As the directive''s behavioral force decayed, who actually gained? A beneficiary structure of development interests is expected, but a decay with no capturer is equally consistent with the evidence.',
    'Parcel-level ownership and price records for below-stone land across the interval; identify whether specific investors acquired land at the moments heritage authority peaked or faded.',
    'If a concentrated set of investors is identified, the constraint is captured and gain_flow should name them; if not, the decay is diffuse neglect and the diffuse receipt stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(beneficiary_structure_of_decay, empirical, 'Whether the decay of the directive enriched a specific set of development interests.').

omega_variable(
    atrophied_inertia_or_tangled_extraction,
    'Is the arrangement an atrophied function kept by inertia and theatrical maintenance, or a genuine coordination (memory, risk communication) fused with asymmetric extraction?',
    'Assess whether the memorial''s coordination output (shared risk memory, community boundary) is produced by the same structure that imposes the land-use costs, or by separate institutions; if separable, the extraction is not fused with the coordination.',
    'Changes the classification of the whole arrangement and every seat''s effective extraction; the receipt surface already reads atrophied-inertia while the structural data reads tangled.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(atrophied_inertia_or_tangled_extraction, conceptual, 'Whether the remaining arrangement is inertia or fused coordination and extraction.').

omega_variable(
    suppression_mechanism,
    'Is the suppression of below-stone development structural (planning rules, hazard designations) or normative (internalized ancestral obligation, community sanction)?',
    'Compare hamlets where the memorial is heritage-designated against those where only community custom operates; observe whether building resumed where sanctions were formalized or where custom lapsed.',
    'If internalized, effective suppression persists after administrative deregulation and the constraint''s force is higher than the structural measures suggest.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism, empirical, 'Whether the pressure is administrative or internalized.').

omega_variable(
    efficacy_of_the_2011_validation,
    'Did the 2011 survival of houses above the stone validate the directive, or was it over-determined by site topography and local wave run-up?',
    'Inundation modeling and comparison with neighboring hamlets at similar elevation with and without stones.',
    'If over-determined, the memorial''s epistemic authority rests on a false inference, raising the extraction from those constrained by it; if validating, the coordination function is real and extractiveness falls.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(efficacy_of_the_2011_validation, empirical, 'Whether the 2011 outcome is evidence for the directive or for topography.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(aneyoshi_stone_directive__commemorative_husk_reading, 0, 78).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(aney_tr_t0, aneyoshi_stone_directive__commemorative_husk_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(aney_tr_t13, aneyoshi_stone_directive__commemorative_husk_reading, theater_ratio, 13, 0.16).
narrative_ontology:measurement(aney_tr_t26, aneyoshi_stone_directive__commemorative_husk_reading, theater_ratio, 26, 0.25).
narrative_ontology:measurement(aney_tr_t39, aneyoshi_stone_directive__commemorative_husk_reading, theater_ratio, 39, 0.36).
narrative_ontology:measurement(aney_tr_t52, aneyoshi_stone_directive__commemorative_husk_reading, theater_ratio, 52, 0.47).
narrative_ontology:measurement(aney_tr_t65, aneyoshi_stone_directive__commemorative_husk_reading, theater_ratio, 65, 0.59).
narrative_ontology:measurement(aney_tr_t78, aneyoshi_stone_directive__commemorative_husk_reading, theater_ratio, 78, 0.7).

% Extraction over time
narrative_ontology:measurement(aney_be_t0, aneyoshi_stone_directive__commemorative_husk_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(aney_be_t13, aneyoshi_stone_directive__commemorative_husk_reading, base_extractiveness, 13, 0.35).
narrative_ontology:measurement(aney_be_t26, aneyoshi_stone_directive__commemorative_husk_reading, base_extractiveness, 26, 0.43).
narrative_ontology:measurement(aney_be_t39, aneyoshi_stone_directive__commemorative_husk_reading, base_extractiveness, 39, 0.51).
narrative_ontology:measurement(aney_be_t52, aneyoshi_stone_directive__commemorative_husk_reading, base_extractiveness, 52, 0.57).
narrative_ontology:measurement(aney_be_t65, aneyoshi_stone_directive__commemorative_husk_reading, base_extractiveness, 65, 0.62).
narrative_ontology:measurement(aney_be_t78, aneyoshi_stone_directive__commemorative_husk_reading, base_extractiveness, 78, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(aney_su_t0, aneyoshi_stone_directive__commemorative_husk_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(aney_su_t13, aneyoshi_stone_directive__commemorative_husk_reading, suppression_requirement, 13, 0.47).
narrative_ontology:measurement(aney_su_t26, aneyoshi_stone_directive__commemorative_husk_reading, suppression_requirement, 26, 0.38).
narrative_ontology:measurement(aney_su_t39, aneyoshi_stone_directive__commemorative_husk_reading, suppression_requirement, 39, 0.32).
narrative_ontology:measurement(aney_su_t52, aneyoshi_stone_directive__commemorative_husk_reading, suppression_requirement, 52, 0.35).
narrative_ontology:measurement(aney_su_t65, aneyoshi_stone_directive__commemorative_husk_reading, suppression_requirement, 65, 0.43).
narrative_ontology:measurement(aney_su_t78, aneyoshi_stone_directive__commemorative_husk_reading, suppression_requirement, 78, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(aneyoshi_stone_directive__commemorative_husk_reading, identity_coordination).
narrative_ontology:affects_constraint(aneyoshi_stone_directive__commemorative_husk_reading, aneyoshi_stone_directive__behavioral_competence_reading).

% DUAL FORMULATION NOTE:
% Constraint family aneyoshi_stone_directive: the commemorative-husk reading and the behavioral-competence reading share the kernel (the stone's inscription) but differ in extractiveness because they locate the directive's force differently. They are linked so that contamination in one propagates to the other's assessment.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
