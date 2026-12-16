% ============================================================================
% CONSTRAINT STORY: tsunami_stone_commitment__commemorative_husk_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_tsunami_stone_commitment__commemorative_husk_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: tsunami_stone_commitment__commemorative_husk_reading
 *   human_readable: Tsunami Stone Inscription as Commemorative Husk
 *   domain: disaster_anthropology/institutional_memory
 *
 * SUMMARY:
 *   Along Japanese coasts, stone markers record the high-water lines of
 *   historical tsunamis and carry inscriptions warning later generations not
 *   to build below them. This constraint is the commemorative_husk_reading of
 *   the tsunami_stone_commitment kernel: it holds that the inscription's
 *   behavioral force decayed into commemoration, that compliance where it
 *   occurred is attributable to village scale, elder authority, and
 *   topography rather than to the stone, and that the stones now function
 *   primarily as heritage objects. Under this reading the arrangement's
 *   structural result is non-protection: present land users capture the value
 *   of lowland settlement while the hazard is carried by future coastal
 *   residents. The sibling behavioral_competence_reading reads the same
 *   stones as retaining live normative force; the two readings are not
 *   reconciled here.
 *
 * KEY AGENTS:
 *   - municipal_heritage_custodians: agenda-setter (organized/constrained) â administer the stones as cultural property
 *   - local_memory_keepers: agenda-setter (moderate/identity_locked) â carry the oral accounts and rites
 *   - economic_development_actors: beneficiary (powerful/mobile) â capture lowland land value while the hazard is deferred
 *   - current_coastal_residents: dual seat (moderate/constrained) â hold property and community, bear residual risk
 *   - future_coastal_residents: primary target (powerless/trapped) â inherit the exposure with no seat
 *   - coastal_defense_agencies: agenda-setter (institutional/constrained) â engineer the coast, answering hazard with defense rather than retreat
 *   - disaster_risk_scholars: analytical observer (analytical/analytical) â reconstruct what the stones meant and whether they governed
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(tsunami_stone_commitment__commemorative_husk_reading, 0.7).
domain_priors:suppression_score(tsunami_stone_commitment__commemorative_husk_reading, 0.5).
domain_priors:theater_ratio(tsunami_stone_commitment__commemorative_husk_reading, 0.72).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(tsunami_stone_commitment__commemorative_husk_reading, extractiveness, 0.7).
narrative_ontology:constraint_metric(tsunami_stone_commitment__commemorative_husk_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(tsunami_stone_commitment__commemorative_husk_reading, theater_ratio, 0.72).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(tsunami_stone_commitment__commemorative_husk_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(tsunami_stone_commitment__commemorative_husk_reading, resistance, 0.38).

% --- Constraint claim ---
narrative_ontology:constraint_claim(tsunami_stone_commitment__commemorative_husk_reading, snare).
narrative_ontology:human_readable(tsunami_stone_commitment__commemorative_husk_reading, "Tsunami Stone Inscription as Commemorative Husk").
narrative_ontology:topic_domain(tsunami_stone_commitment__commemorative_husk_reading, "disaster_anthropology/institutional_memory").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(tsunami_stone_commitment__commemorative_husk_reading, '8f3f9535-58aa-406d-b286-7dee7ea0cda9').
narrative_ontology:cs_kernel_codification('8f3f9535-58aa-406d-b286-7dee7ea0cda9', fixed_text).
narrative_ontology:cs_authority_grounding('8f3f9535-58aa-406d-b286-7dee7ea0cda9', lineage).
narrative_ontology:cs_interpretation_layer_present('8f3f9535-58aa-406d-b286-7dee7ea0cda9').
narrative_ontology:cs_reading_relation('8f3f9535-58aa-406d-b286-7dee7ea0cda9', tsunami_stone_commitment__behavioral_competence_reading, coexists_with).
narrative_ontology:cs_axiom('8f3f9535-58aa-406d-b286-7dee7ea0cda9', foundational, inscription_without_enforcement_lacks_behavioral_force).
narrative_ontology:cs_axiom_status(inscription_without_enforcement_lacks_behavioral_force, holdable).
narrative_ontology:cs_axiom_grounding('8f3f9535-58aa-406d-b286-7dee7ea0cda9', inscription_without_enforcement_lacks_behavioral_force, empirically_contingent).
narrative_ontology:cs_axiom('8f3f9535-58aa-406d-b286-7dee7ea0cda9', secondary, observed_compliance_attributable_to_local_social_structure).
narrative_ontology:cs_axiom_status(observed_compliance_attributable_to_local_social_structure, holdable).
narrative_ontology:cs_axiom_grounding('8f3f9535-58aa-406d-b286-7dee7ea0cda9', observed_compliance_attributable_to_local_social_structure, empirically_contingent).
narrative_ontology:cs_reference_frame('8f3f9535-58aa-406d-b286-7dee7ea0cda9', inundation_line_as_settlement_prohibition).
narrative_ontology:cs_drift_state('8f3f9535-58aa-406d-b286-7dee7ea0cda9', post_2011_reconstruction, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('8f3f9535-58aa-406d-b286-7dee7ea0cda9', '').
narrative_ontology:cs_kernel_id(tsunami_stone_commitment__commemorative_husk_reading, tsunami_stone_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(tsunami_stone_commitment__commemorative_husk_reading, economic_development_actors).
narrative_ontology:constraint_victim(tsunami_stone_commitment__commemorative_husk_reading, future_coastal_residents).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(tsunami_stone_commitment__commemorative_husk_reading, current_coastal_residents).
narrative_ontology:constraint_victim(tsunami_stone_commitment__commemorative_husk_reading, current_coastal_residents).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer the stones as cultural property: they maintain the inscriptions, install explanatory plaques, run annual memorial ceremonies, and produce the school materials that interpret the stones for visitors. Their budget, standing, and mandate derive from the memorial's continued public life. They do not set land-use policy and they do not enforce any settlement line.
narrative_ontology:constraint_stakeholder(tsunami_stone_commitment__commemorative_husk_reading, municipal_heritage_custodians, agenda_setter,
    organized, generational, constrained, regional).

% Elders and family lineages who hold the oral accounts attached to the stones and perform the rites. Their authority in the community rests on carrying the memory; the commemorative role is constitutive of who they are, so leaving it means leaving a social identity, not just a post. They transmit the warning as memory, and they are not consulted on zoning.
narrative_ontology:constraint_stakeholder(tsunami_stone_commitment__commemorative_husk_reading, local_memory_keepers, agenda_setter,
    moderate, generational, identity_locked, local).

% Landholders, developers, construction firms, and the municipal tax base that profits from coastal land use. Lowland parcels are valuable precisely because the harbor, roads, and employment are there. They do not maintain the stones and are not constrained by them; the memorial's existence is convenient because development can proceed while the memory obligation appears satisfied. They can move capital to other sites; this coast is one option among many.
narrative_ontology:constraint_stakeholder(tsunami_stone_commitment__commemorative_husk_reading, economic_development_actors, beneficiary,
    powerful, biographical, mobile, national).

% Households living below the marked lines. They hold property, jobs, schools, and kin networks there, and they also carry the residual risk. Moving uphill means losing value, community, and often employment; staying means accepting exposure. They experience the stones as a familiar landmark, sometimes as a warning, sometimes as a memorial.
narrative_ontology:constraint_stakeholder(tsunami_stone_commitment__commemorative_husk_reading, current_coastal_residents, payer,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(tsunami_stone_commitment__commemorative_husk_reading, current_coastal_residents, beneficiary).

% People not yet born who will live in the zones being built now. They have no seat at zoning hearings, no vote, and no standing in the ceremonies; the exposure is transferred to them by decisions they cannot contest. From where they will stand, the commemorative apparatus will look like a promise that was not kept, and relocation will be as expensive for them as it is now.
narrative_ontology:constraint_stakeholder(tsunami_stone_commitment__commemorative_husk_reading, future_coastal_residents, payer,
    powerless, generational, trapped, local).

% Engineers and agencies who build seawalls, breakwaters, and evacuation infrastructure. Their mandate is to answer the hazard with construction and warning systems, a different answer than keeping settlement out of the zone. They are constrained by budget, by political demand to protect existing settlement, and by an engineering paradigm in which protection means defense rather than retreat.
narrative_ontology:constraint_stakeholder(tsunami_stone_commitment__commemorative_husk_reading, coastal_defense_agencies, agenda_setter,
    institutional, generational, constrained, national).

% Historians, ethnographers, and hazard analysts who reconstruct what the stones meant, whether settlement respected them, and what happened in 2011. They have no operational authority over the coast; their work is to compare the inscriptions against inundation and land-use records. Their conclusions are contested by the custodial institutions and by the communities whose identity the stones anchor.
narrative_ontology:constraint_stakeholder(tsunami_stone_commitment__commemorative_husk_reading, disaster_risk_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(tsunami_stone_commitment__commemorative_husk_reading, economic_development_actors).
narrative_ontology:fixing_cost_class(tsunami_stone_commitment__commemorative_husk_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Transmits the memory of past inundation to generations without direct experience of it and marks a shared boundary between habitable and hazardous ground, giving a community a common reference for commemoration and identity.
% TRANSFER_FUNCTION: Moves risk downward in time: present land users capture the value of lowland settlement while the hazard is carried by future inhabitants; the commemorative apparatus transfers moral credit to the present (the warning is honored) while transferring physical exposure to the future.
% ABSENT_VOICES: Future coastal residents, who have no seat in zoning decisions, no vote, and no standing at the ceremonies; and the dead of 2011 in zones below stone lines. They would object that commemoration has been accepted as a substitute for restriction.
% DISAPPEARANCE_RATIONALE: The memorial economy, ceremony calendar, school curricula, and local identity would reorganize if the stones vanished; the physical exposure of the coast would not change, because the stones were not the operative constraint on settlement. That asymmetry is the reading's central claim: what depends on the stones is commemoration, not protection.
% FOUNDING_PROBLEM: Intergenerational transmission of inundation memory: direct experience of a tsunami dies within one or two generations, and newcomers rebuild in the hazard zone.
% FOUNDING_PROBLEM_CORROBORATION: Custodial institutions attest the memory problem is live and the stones serve it. Outside the beneficiary set, disaster-memory historians and hazard-mapping analysts attest that settlement below stone lines was the norm after the mid-twentieth century and that post-2011 inundation records show damage in areas the stones marked as unsafe. Local elders attest the Aneyoshi compliance case, but outside researchers attribute it to village scale, elder authority, and topography rather than to the inscription's force.
narrative_ontology:disappearance_verdict(tsunami_stone_commitment__commemorative_husk_reading, world_rearranges).
narrative_ontology:founding_problem_status(tsunami_stone_commitment__commemorative_husk_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(tsunami_stone_commitment__commemorative_husk_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(tsunami_stone_commitment__commemorative_husk_reading, 'none', 1).
narrative_ontology:epsilon_provenance(tsunami_stone_commitment__commemorative_husk_reading, 0.7, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(tsunami_stone_commitment__commemorative_husk_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(tsunami_stone_commitment__commemorative_husk_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(tsunami_stone_commitment__commemorative_husk_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored high (0.70 at the interval end) because the constraint's operative output in this reading is non-protection: settlement below the marked lines continued through the twentieth century and resumed after 2011, and the cost of that exposure falls on people who were not parties to the decision. Suppression is moderate (0.50) rather than high: no one is coerced by the stones, but the alternatives to staying (relocation, losing property and harbor employment) are economically constrained, and the commemorative frame lowers demand for restrictive land use by appearing to discharge the memory obligation. Theater ratio is high (0.72): plaques, ceremonies, and school visits are real activity whose protective content is nil. Accessibility collapse is low (0.30): once the husk is understood, relocation and regulation remain available, merely expensive. Resistance is moderate (0.38): some residents and scholars argue for restrictive lines, and some communities did move uphill after 2011. The claimed type and these metrics are authored independently; the high theater ratio alone would also fit an inert vestige, and it is the beneficiary/target structure that distinguishes this reading.
 *
 * PERSPECTIVAL GAP:
 *   From the custodial seat the arrangement is a living memory practice that honors the dead and educates children. From the development seat it is nearly invisible, because it constrains nothing. From the future-resident seat it is a substituted obligation, where commemoration was accepted in place of protection. The same stones carry all three readings, and the engine computes the seats separately from the same structural data.
 *
 * DIRECTIONALITY LOGIC:
 *   Economic development actors are declared beneficiaries: the husk's failure to constrain settlement lets them capture lowland land value now while the hazard is deferred. Future coastal residents are declared victims: they inherit the exposure with no voice in the decision. Current residents are a dual seat, holding property and community while carrying residual risk. Custodians and memory keepers administer the commemorative apparatus and collect standing rather than rents. Scholars observe.
 *
 * MANDATROPHY ANALYSIS:
 *   The stones' mandate, to keep settlement out of the inundation zone, has outlived its function as a behavioral norm. In this reading the arrangement persists not because it coordinates protection but because the cost of removing it falls on a memorial community that values it, while the cost of restoring its protective function (relocation, development restrictions) is prohibitive. The classification prevents mislabeling in both directions: the stones' commemorative coordination is real, so this is not extraction with no remainder; but the extraction on future generations is real too, so it is not a benign vestige.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_structure,
    'This constraint is one reading (commemorative_husk_reading) of the tsunami_stone_commitment kernel; the sibling behavioral_competence_reading reads the same stones as retaining live behavioral force. Which reading the evidence supports is not settled by the stones themselves. Is the inscription''s behavioral force live or decayed?',
    'Comparative reading against the post-2011 record: the distribution of settlement below stone lines across the twentieth century, the Aneyoshi compliance case, and whether the stones themselves survived or were destroyed in 2011.',
    'If the behavioral reading holds, extractiveness is low and the stones coordinate genuine protective behavior; if the husk reading holds, extractiveness is high and the stones are a commemorative substitute for protection.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_committer_structure, conceptual, 'Committer structure: this is one reading of the tsunami_stone_commitment kernel, not a neutral measurement of it.').

omega_variable(
    compliance_attribution,
    'Where settlement respected a stone line, was that caused by the inscription, or by village scale, elder authority, and topography?',
    'Village-level comparison across cases where a stone existed and was ignored versus respected, controlling for size, leadership structure, and elevation.',
    'Attribution to the stone would support the sibling reading; attribution to local social structure would support this reading and leave the inscription with no independent behavioral force.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(compliance_attribution, empirical, 'Whether observed compliance is attributable to the inscription or to surrounding social structure.').

omega_variable(
    commemoration_protection_substitution,
    'Does maintaining the commemorative apparatus reduce pressure for protective restriction, or is commemoration independent of land-use policy?',
    'Land-use decision records in municipalities with active stone heritage programs compared against municipalities without them, controlling for coastal economy and defense investment.',
    'If substitutive, the husk actively legitimizes non-protection and the extractive reading is warranted; if independent, the stones are an inert vestige and the extraction belongs to a different constraint entirely.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(commemoration_protection_substitution, empirical, 'Whether commemoration substitutes for protection or is merely adjacent to it.').

omega_variable(
    beneficiary_attribution,
    'Do economic development actors benefit from the husk specifically, or from the surrounding development regime regardless of the stones?',
    'Counterfactual: would coastal development proceed at the same rate if the stones and their custodial apparatus were removed overnight? Disappearance analysis plus developer testimony.',
    'If development is independent of the stones, the extraction is not attributable to this constraint and the beneficiary declaration overstates the stones'' structural role; if dependent, the commemorative frame is doing real legitimizing work.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(beneficiary_attribution, conceptual, 'Whether the declared beneficiaries collect from this constraint or from an adjacent one.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(tsunami_stone_commitment__commemorative_husk_reading, 1896, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tsunami_stone_husk_tr_t1896, tsunami_stone_commitment__commemorative_husk_reading, theater_ratio, 1896, 0.15).
narrative_ontology:measurement(tsunami_stone_husk_tr_t1933, tsunami_stone_commitment__commemorative_husk_reading, theater_ratio, 1933, 0.18).
narrative_ontology:measurement(tsunami_stone_husk_tr_t1960, tsunami_stone_commitment__commemorative_husk_reading, theater_ratio, 1960, 0.3).
narrative_ontology:measurement(tsunami_stone_husk_tr_t1990, tsunami_stone_commitment__commemorative_husk_reading, theater_ratio, 1990, 0.5).
narrative_ontology:measurement(tsunami_stone_husk_tr_t2011, tsunami_stone_commitment__commemorative_husk_reading, theater_ratio, 2011, 0.6).
narrative_ontology:measurement(tsunami_stone_husk_tr_t2026, tsunami_stone_commitment__commemorative_husk_reading, theater_ratio, 2026, 0.72).

% Extraction over time
narrative_ontology:measurement(tsunami_stone_husk_be_t1896, tsunami_stone_commitment__commemorative_husk_reading, base_extractiveness, 1896, 0.25).
narrative_ontology:measurement(tsunami_stone_husk_be_t1933, tsunami_stone_commitment__commemorative_husk_reading, base_extractiveness, 1933, 0.3).
narrative_ontology:measurement(tsunami_stone_husk_be_t1960, tsunami_stone_commitment__commemorative_husk_reading, base_extractiveness, 1960, 0.42).
narrative_ontology:measurement(tsunami_stone_husk_be_t1990, tsunami_stone_commitment__commemorative_husk_reading, base_extractiveness, 1990, 0.55).
narrative_ontology:measurement(tsunami_stone_husk_be_t2011, tsunami_stone_commitment__commemorative_husk_reading, base_extractiveness, 2011, 0.65).
narrative_ontology:measurement(tsunami_stone_husk_be_t2026, tsunami_stone_commitment__commemorative_husk_reading, base_extractiveness, 2026, 0.7).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(tsunami_stone_commitment__commemorative_husk_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(tsunami_stone_commitment__commemorative_husk_reading, identity_coordination).
narrative_ontology:affects_constraint(tsunami_stone_commitment__commemorative_husk_reading, tsunami_stone_commitment__behavioral_competence_reading).

% DUAL FORMULATION NOTE:
% The tsunami_stone_commitment kernel is decomposed into competing readings rather than one story with a measurement parameter. This reading (commemorative_husk_reading) authors high extractiveness from non-protection; the sibling behavioral_competence_reading authors low extractiveness from live norm transmission. Same stones, different structural claims about what they do.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
