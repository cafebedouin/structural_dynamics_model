% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_function__mourning_practice_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_function__mourning_practice_reading, []).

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
 *   constraint_id: catastrophe_memory_function__mourning_practice_reading
 *   human_readable: Tisha B'Av Mourning Obligation and Boundary Maintenance
 *   domain: religious/ritual/collective_memory
 *
 * SUMMARY:
 *   Tisha B'Av (the Ninth of Av) is the Jewish fast commemorating the
 *   destruction of the First and Second Temples and, by accretion, later
 *   catastrophes (the Crusades, the expulsion from Spain, the Holocaust in
 *   modern kinot). This constraint is ONE READING of the
 *   catastrophe_memory_function kernel: the mourning_practice_reading, which
 *   holds that the ritual preserves mourning-practice and boundary-norms
 *   (D1/D4) and maintains group identity through memorial obligation, without
 *   survival-competence transmission (D5). Sibling readings attribute D5 or
 *   D1/D4 + D5 to the same ritual complex; they are separate constraints with
 *   their own epsilon and beneficiary structures, not alternative
 *   measurements of this one. The claimed type is tangled_rope: the practice
 *   genuinely coordinates a shared calendar, memory, and identity, and
 *   through the same structure it imposes asymmetric costs on mourning
 *   households and boundary costs on marginal members while requiring active
 *   enforcement (calendar adjudication, halakhic rulings, liturgical
 *   transmission). The metrics are authored independently of the claim; the
 *   engine computes per-seat types.
 *
 * KEY AGENTS:
 *   - rabbinic_halakhic_authorities: agenda setter (institutional/constrained) - adjudicates the calendar, the scope of abstentions, and the kinot corpus
 *   - observant_jewish_community: beneficiary and cost bearer (organized/identity_locked) - keeps the fast, gains memorial continuity, bears the grief-work
 *   - kinot_liturgical_transmitters: beneficiary (moderate/mobile) - compose, publish, and chant the liturgy
 *   - secular_and_lapsed_jews: excluded (moderate/mobile) - outside the mourning boundary while inside the ethnic group
 *   - israeli_civic_commemoration_institutions: agenda setter of a competing commemorative field (institutional/constrained)
 *   - converts_and_marginal_members: excluded cost bearers (powerless/constrained) - their standing is adjudicated by the same boundary
 *   - historians_of_liturgy_and_ritual: analytical observer (analytical/analytical) - reconstruct the layers and contest the function attribution
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_function__mourning_practice_reading, 0.35).
domain_priors:suppression_score(catastrophe_memory_function__mourning_practice_reading, 0.3).
domain_priors:theater_ratio(catastrophe_memory_function__mourning_practice_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_function__mourning_practice_reading, extractiveness, 0.35).
narrative_ontology:constraint_metric(catastrophe_memory_function__mourning_practice_reading, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(catastrophe_memory_function__mourning_practice_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_function__mourning_practice_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(catastrophe_memory_function__mourning_practice_reading, resistance, 0.18).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_function__mourning_practice_reading, tangled_rope).
narrative_ontology:human_readable(catastrophe_memory_function__mourning_practice_reading, "Tisha B'Av Mourning Obligation and Boundary Maintenance").
narrative_ontology:topic_domain(catastrophe_memory_function__mourning_practice_reading, "religious/ritual/collective_memory").

domain_priors:requires_active_enforcement(catastrophe_memory_function__mourning_practice_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_function__mourning_practice_reading, '8d286542-6d4b-4ebe-9da6-e1b376eeb108').
narrative_ontology:cs_kernel_codification('8d286542-6d4b-4ebe-9da6-e1b376eeb108', fixed_text).
narrative_ontology:cs_authority_grounding('8d286542-6d4b-4ebe-9da6-e1b376eeb108', lineage).
narrative_ontology:cs_interpretation_layer_present('8d286542-6d4b-4ebe-9da6-e1b376eeb108').
narrative_ontology:cs_reading_relation('8d286542-6d4b-4ebe-9da6-e1b376eeb108', catastrophe_memory_function__survival_competence_reading, influences).
narrative_ontology:cs_reading_relation('8d286542-6d4b-4ebe-9da6-e1b376eeb108', catastrophe_memory_function__hybrid_transformation_reading, coexists_with).
narrative_ontology:cs_axiom('8d286542-6d4b-4ebe-9da6-e1b376eeb108', foundational, memorial_obligation_constitutes_group_boundary).
narrative_ontology:cs_axiom_status(memorial_obligation_constitutes_group_boundary, holdable).
narrative_ontology:cs_axiom_grounding('8d286542-6d4b-4ebe-9da6-e1b376eeb108', memorial_obligation_constitutes_group_boundary, deontological).
narrative_ontology:cs_axiom('8d286542-6d4b-4ebe-9da6-e1b376eeb108', secondary, mourning_and_boundary_maintenance_exhaust_ritual_function).
narrative_ontology:cs_axiom_status(mourning_and_boundary_maintenance_exhaust_ritual_function, holdable).
narrative_ontology:cs_axiom_grounding('8d286542-6d4b-4ebe-9da6-e1b376eeb108', mourning_and_boundary_maintenance_exhaust_ritual_function, empirically_contingent).
narrative_ontology:cs_reference_frame('8d286542-6d4b-4ebe-9da6-e1b376eeb108', temple_mourning_obligation).
narrative_ontology:cs_drift_state('8d286542-6d4b-4ebe-9da6-e1b376eeb108', contemporary_commemorative_pluralism, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('8d286542-6d4b-4ebe-9da6-e1b376eeb108', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_function__mourning_practice_reading, catastrophe_memory_function).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_function__mourning_practice_reading, observant_jewish_community).
narrative_ontology:constraint_beneficiary(catastrophe_memory_function__mourning_practice_reading, rabbinic_halakhic_authorities).
narrative_ontology:constraint_beneficiary(catastrophe_memory_function__mourning_practice_reading, kinot_liturgical_transmitters).
narrative_ontology:constraint_victim(catastrophe_memory_function__mourning_practice_reading, observant_jewish_community).
narrative_ontology:constraint_victim(catastrophe_memory_function__mourning_practice_reading, converts_and_marginal_members).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Adjudicate the mourning calendar, fix the scope of abstentions (eating, washing, leather, study, greetings), authorize additions to the kinot corpus, and transmit the practice through schools and courts. Their standing rests in part on custody of catastrophe memory, and they carry the upkeep cost of answering the theological questions that memory raises.
narrative_ontology:constraint_stakeholder(catastrophe_memory_function__mourning_practice_reading, rabbinic_halakhic_authorities, agenda_setter,
    institutional, generational, constrained, global).

% Fasts for twenty-five hours, sits low, refrains from washing, leather, and ordinary study, and recites Eicha and kinot in communal gatherings. Receives a shared calendar, memorial continuity, and an identity anchored in catastrophe and return; bears the observance cost and the grief-work. Leaving the practice means leaving the identity it maintains, which is why exit is experienced as loss rather than as an option.
narrative_ontology:constraint_stakeholder(catastrophe_memory_function__mourning_practice_reading, observant_jewish_community, beneficiary,
    organized, biographical, identity_locked, global).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_function__mourning_practice_reading, observant_jewish_community, payer).

% Compose, edit, publish, and chant the kinot. Their cultural capital and standing grow with the liturgy's elaboration, and they can serve other liturgical niches, but their reputation is bound to this corpus and to the communities that commission it.
narrative_ontology:constraint_stakeholder(catastrophe_memory_function__mourning_practice_reading, kinot_liturgical_transmitters, beneficiary,
    moderate, biographical, mobile, global).

% Do not fast, or mark the day culturally at most. The boundary norms define them as outside the mourning community even while the ethnic boundary still includes them. They would argue that the mourning frame preserves a victimhood identity and the authority that administers it; they are largely absent from the liturgy and its institutions, and their commemoration happens elsewhere or not at all.
narrative_ontology:constraint_stakeholder(catastrophe_memory_function__mourning_practice_reading, secular_and_lapsed_jews, excluded,
    moderate, biographical, mobile, global).

% Administer state commemoration (Yom HaShoah, Yom HaZikaron) and heritage programming that competes with Tisha B'Av for the memory-work, sometimes folding the day into official ceremony. Their agenda is civic continuity and national narrative rather than halakhic mourning, and they draw legitimacy from the same catastrophe memory the liturgy preserves.
narrative_ontology:constraint_stakeholder(catastrophe_memory_function__mourning_practice_reading, israeli_civic_commemoration_institutions, agenda_setter,
    institutional, generational, constrained, national).

% Their standing in the community is adjudicated by the same authorities who define mourning practice, and they join an identity partly constituted by catastrophes their own ancestries may not share. The boundary norms the ritual maintains decide whether they count as mourners, and they bear that judgment without controlling the liturgy.
narrative_ontology:constraint_stakeholder(catastrophe_memory_function__mourning_practice_reading, converts_and_marginal_members, excluded,
    powerless, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_function__mourning_practice_reading, converts_and_marginal_members, payer).

% Reconstruct the layers of the kinot corpus, compare Tisha B'Av with other catastrophe commemorations, and dispute whether the ritual transmits mourning, survival competence, or both. They hold no share in the practice's goods or its costs.
narrative_ontology:constraint_stakeholder(catastrophe_memory_function__mourning_practice_reading, historians_of_liturgy_and_ritual, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_memory_function__mourning_practice_reading, diffuse).
narrative_ontology:fixing_cost_class(catastrophe_memory_function__mourning_practice_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a synchronized annual occasion on which dispersed communities mourn the destroyed Temple and later catastrophes, transmit a shared narrative of loss and return, coordinate a common calendar of abstention, and mark the boundary between those inside the memorial community and those outside it.
% TRANSFER_FUNCTION: Moves attention, grief-labor, and observance cost from individual households into the communal identity-maintenance project; moves interpretive authority and legitimacy to the halakhic establishment and cultural capital to liturgical specialists; moves the memory of catastrophe from raw event into authorized liturgy.
% ABSENT_VOICES: Those outside the mourning boundary: secular and lapsed Jews who reject the mourning frame, converts and marginal members whose ancestries may not include the mourned catastrophes, and the communities the liturgy casts as adversaries rather than mourners. They are not seated in the liturgy's institutions; some speak through alternative commemorations, academic critique, and alternative kinot.
% DISAPPEARANCE_RATIONALE: If Tisha B'Av and its obligations vanished, the liturgical calendar would lose a principal anchor, the kinot corpus and the cadre of cantors and scholars who maintain it would lose their occasion, and diaspora identity would lose a central vehicle; mourning would migrate to other days (Yom HaShoah, Yom HaZikaron) and to informal memorial practice. The community would not be unchanged, though it would mourn differently.
% FOUNDING_PROBLEM: After the Temple's destruction the community had no central cultic site for mourning or atonement and faced dispersion; a consolidated annual day of mourning allowed catastrophe to be commemorated, confessed, and folded into a narrative of exile and return, maintaining identity without a center.
% FOUNDING_PROBLEM_CORROBORATION: Classical sources attest the problem (Talmud Ta'anit, Eicha Rabbah). Outside the beneficiary set: historians of Second Temple and rabbinic Judaism reconstruct the consolidation; secular Zionist thinkers and modern Jewish critics attest that the problem is dead or transformed for them (sovereignty restored, affiliation voluntary); liturgical historians attest that the ritual's functions have pluralized. No party outside the beneficiaries attests that the original problem remains exactly as stated.
narrative_ontology:disappearance_verdict(catastrophe_memory_function__mourning_practice_reading, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_function__mourning_practice_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_function__mourning_practice_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(catastrophe_memory_function__mourning_practice_reading, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_function__mourning_practice_reading, 0.35, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_function__mourning_practice_reading_tests).
:- end_tests(catastrophe_memory_function__mourning_practice_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.35): the observance cost (a twenty-five-hour fast, abstentions, grief-work) is real and borne by households, but it is largely voluntary and returns identity benefit. Suppression is lower still (0.30) because the boundary is maintained by norm, calendar, and identity-lock rather than coercion. Theater is moderate (0.30) and rising: the liturgy is functional for participants, but civic commemoration and heritage programming increasingly stage the memory. Accessibility collapse (0.45) is partial: alternatives (other memorial days, secular commemoration, exit) remain available, though identity-lock raises their cost. Resistance (0.18) is low but nonzero: alternative liturgies, feminist and Holocaust kinot, and secular critique. The temporal series run on one shared grid (70, 300, 1000, 1492, 1948, 2025): extraction and suppression peak in the pre-modern communal-discipline period and decline with emancipation and voluntary affiliation, while theater rises as commemoration pluralizes. The final values match the base_properties scalars. The claim (tangled_rope) and the metrics are independent authored facts.
 *
 * PERSPECTIVAL GAP:
 *   From the halakhic seat the practice is custody of memory and a duty of mourning: coordination, not extraction. From the household seat it is a costly obligation that also constitutes the self. From the excluded seats (secular, converts) the same boundary appears as exclusion. The engine computes this divergence from power, exit, and the beneficiary/victim declarations; this commentary does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   The observant community and the authorities are declared beneficiaries: they receive identity continuity and legitimacy. The same community and marginal members are declared cost bearers: the observance burden and the boundary's exclusions fall on them. Directionality therefore differs by seat rather than by group: identity-locked households sit nearer the target end despite their beneficiary role, while the authorities sit nearer the beneficiary end. Secular and lapsed Jews are excluded rather than targeted: outside the observance, marked by the boundary but not bound by it. The liturgical transmitters sit near the beneficiary end: mobile, moderate, and earning cultural capital.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (mourning a destroyed center and maintaining identity in dispersion) is contested, not obviously dead: for some parties it is live (exile, antisemitism, catastrophe memory), for others superseded (sovereignty restored, voluntary affiliation). Declaring it contested rather than dead avoids the two mislabelings the classification exists to prevent: treating a still-load-bearing mourning practice as pure extraction because it has costs, or treating an authority-maintained institution as pure coordination because participants describe it as meaningful. The R5 mismatch consumer reads founding_problem_status x disappearance_verdict: 'contested' with 'world_rearranges' does not trigger the dead-mandate flag, which matches the observation that the practice remains functional for a large community even as its mandate is disputed. The receipt surface records gain_flow as diffuse (the maintained identity is a non-rival collective good; the authorities' legitimacy is derivative and no seat captures the extraction) and fixing_cost as prohibitive (removal would require reconstituting communal identity, and no seat holds both the power and the incentive to do it).
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_mourning_practice,
    'This constraint is one reading of the catastrophe_memory_function kernel: does Tisha B''Av preserve only mourning-practice and boundary-norms (D1/D4), or does it also transmit survival-competence (D5)?',
    'Generate and compare the sibling readings (survival_competence_reading, hybrid_transformation_reading) as separate constraints on the same kernel, plus empirical work on whether communities keeping the ritual show adaptive-capacity differences not explained by identity maintenance.',
    'If D5 transmission is established, this reading understates the ritual''s function and the hybrid reading should carry the classification; this constraint would then be the D1/D4 component of a larger family rather than the whole story.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_mourning_practice, conceptual, 'Kernel-reading uncertainty: mourning/boundary function vs. survival-competence function.').

omega_variable(
    beneficiary_incidence_authority_vs_community,
    'Do the gains of the mourning practice accrue to the participating community''s identity continuity or to the administering authorities'' legitimacy?',
    'Compare observance rates and communal attachment where rabbinic authority is weak vs. strong; examine whether the liturgy''s content serves authority legitimation or communal grief-work.',
    'If the gains concentrate with the authorities, the constraint is closer to a snare and gain_flow should name the authority seat; if they diffuse to participants, the tangled-rope reading holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(beneficiary_incidence_authority_vs_community, empirical, 'Who receives the practice''s gains: community identity or institutional legitimacy.').

omega_variable(
    suppression_mechanism_structural_vs_internalized,
    'Is the boundary''s suppression structural (calendar, communal sanction, authority) or internalized (identity fusion, guilt, grief)?',
    'Track post-exit trajectories: whether people who leave observance carry the mourning frame with them (internalized) or shed it quickly (structural).',
    'If internalized, effective suppression is higher than the structural measure and the identity_locked exit is doing most of the work; if structural, suppression is more sensitive to communal institutions.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_vs_internalized, empirical, 'Structural vs internalized suppression in the mourning boundary.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_function__mourning_practice_reading, 70, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t70, catastrophe_memory_function__mourning_practice_reading, theater_ratio, 70, 0.06).
narrative_ontology:measurement(cata_tr_t300, catastrophe_memory_function__mourning_practice_reading, theater_ratio, 300, 0.1).
narrative_ontology:measurement(cata_tr_t1000, catastrophe_memory_function__mourning_practice_reading, theater_ratio, 1000, 0.16).
narrative_ontology:measurement(cata_tr_t1492, catastrophe_memory_function__mourning_practice_reading, theater_ratio, 1492, 0.2).
narrative_ontology:measurement(cata_tr_t1948, catastrophe_memory_function__mourning_practice_reading, theater_ratio, 1948, 0.24).
narrative_ontology:measurement(cata_tr_t2025, catastrophe_memory_function__mourning_practice_reading, theater_ratio, 2025, 0.3).

% Extraction over time
narrative_ontology:measurement(cata_be_t70, catastrophe_memory_function__mourning_practice_reading, base_extractiveness, 70, 0.26).
narrative_ontology:measurement(cata_be_t300, catastrophe_memory_function__mourning_practice_reading, base_extractiveness, 300, 0.31).
narrative_ontology:measurement(cata_be_t1000, catastrophe_memory_function__mourning_practice_reading, base_extractiveness, 1000, 0.36).
narrative_ontology:measurement(cata_be_t1492, catastrophe_memory_function__mourning_practice_reading, base_extractiveness, 1492, 0.44).
narrative_ontology:measurement(cata_be_t1948, catastrophe_memory_function__mourning_practice_reading, base_extractiveness, 1948, 0.39).
narrative_ontology:measurement(cata_be_t2025, catastrophe_memory_function__mourning_practice_reading, base_extractiveness, 2025, 0.35).

% Suppression requirement over time
narrative_ontology:measurement(cata_su_t70, catastrophe_memory_function__mourning_practice_reading, suppression_requirement, 70, 0.16).
narrative_ontology:measurement(cata_su_t300, catastrophe_memory_function__mourning_practice_reading, suppression_requirement, 300, 0.2).
narrative_ontology:measurement(cata_su_t1000, catastrophe_memory_function__mourning_practice_reading, suppression_requirement, 1000, 0.28).
narrative_ontology:measurement(cata_su_t1492, catastrophe_memory_function__mourning_practice_reading, suppression_requirement, 1492, 0.38).
narrative_ontology:measurement(cata_su_t1948, catastrophe_memory_function__mourning_practice_reading, suppression_requirement, 1948, 0.32).
narrative_ontology:measurement(cata_su_t2025, catastrophe_memory_function__mourning_practice_reading, suppression_requirement, 2025, 0.3).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(catastrophe_memory_function__mourning_practice_reading, identity_coordination).
narrative_ontology:affects_constraint(catastrophe_memory_function__mourning_practice_reading, catastrophe_memory_function__survival_competence_reading).
narrative_ontology:affects_constraint(catastrophe_memory_function__mourning_practice_reading, catastrophe_memory_function__hybrid_transformation_reading).

% DUAL FORMULATION NOTE:
% The catastrophe_memory_function kernel is decomposed into three readings of the same ritual complex: mourning_practice (D1/D4), survival_competence (D5), and hybrid_transformation (D1/D4 + D5). Each carries its own epsilon, beneficiary structure, and claimed type; they should not be averaged into one constraint. This reading is the D1/D4 member and is upstream of the survival-competence reading in the sense that it establishes the ritual's memorial function before any adaptive-capacity claim is added.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
