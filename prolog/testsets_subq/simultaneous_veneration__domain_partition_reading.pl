% ============================================================================
% CONSTRAINT STORY: simultaneous_veneration__domain_partition_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_simultaneous_veneration__domain_partition_reading, []).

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
 *   constraint_id: simultaneous_veneration__domain_partition_reading
 *   human_readable: Domain-Partitioned Simultaneous Veneration of Kami and Buddhas
 *   domain: religious_studies/comparative_religion/japanese_history
 *
 * SUMMARY:
 *   The arrangement under study is the Japanese division of ritual labor in
 *   which kami at shrines are approached for this-worldly matters (harvest,
 *   protection, prosperity, health, communal luck) and buddhas at temples for
 *   post-mortem matters (funerals, memorial services, ancestor care,
 *   salvation). This story instantiates the domain-partition reading of the
 *   simultaneous_veneration kernel: the two domains are functionally distinct
 *   jurisdictions, and a household that uses both is specializing rather than
 *   contradicting itself. The reading does not deny that the institutions
 *   were historically fused (honji-suijaku) or that the state once enforced
 *   their separation; it holds that the operative logic, from the household's
 *   seat, is jurisdictional specialization. The story keeps both domains
 *   inside one constraint because the object of classification is the
 *   partition itself, the allocation rule between them; a decomposition into
 *   a life-domain constraint and a death-domain constraint with independent
 *   epsilon values is the natural parallel formulation and is noted in
 *   network.dual_formulation_note.
 *
 * KEY AGENTS:
 *   - lay_households: primary consumer and fee-payer (moderate/constrained) - receives both ritual services, pays both institutions
 *   - buddhist_temple_clergy: administrator and collector of the death domain (organized/constrained) - controls the funeral and grave channel
 *   - shrine_priesthood: holder of the life domain (organized/constrained) - draws festival, talisman, and wedding revenue
 *   - low_income_bereaved_households: primary cost bearer (powerless/trapped) - funeral and memorial fees consume a large share of their resources
 *   - hereditary_parishioner_families: grave-bound payers (moderate/identity_locked) - obligations pass with the family grave
 *   - secularizing_urban_residents: excluded consumers (moderate/mobile) - prefer non-religious rites but rarely control funeral arrangements
 *   - new_religious_movements: excluded competitor providers (organized/mobile) - bundle both domains in one organization
 *   - state_religious_administration: legal frame-setter (institutional/constrained) - enforced separation historically, now registers without adjudicating
 *   - comparative_religion_scholars: analytical observer (analytical/analytical) - produce the competing readings of the kernel
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(simultaneous_veneration__domain_partition_reading, 0.38).
domain_priors:suppression_score(simultaneous_veneration__domain_partition_reading, 0.15).
domain_priors:theater_ratio(simultaneous_veneration__domain_partition_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(simultaneous_veneration__domain_partition_reading, extractiveness, 0.38).
narrative_ontology:constraint_metric(simultaneous_veneration__domain_partition_reading, suppression_requirement, 0.15).
narrative_ontology:constraint_metric(simultaneous_veneration__domain_partition_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(simultaneous_veneration__domain_partition_reading, accessibility_collapse, 0.22).
narrative_ontology:constraint_metric(simultaneous_veneration__domain_partition_reading, resistance, 0.28).

% --- Constraint claim ---
narrative_ontology:constraint_claim(simultaneous_veneration__domain_partition_reading, rope).
narrative_ontology:human_readable(simultaneous_veneration__domain_partition_reading, "Domain-Partitioned Simultaneous Veneration of Kami and Buddhas").
narrative_ontology:topic_domain(simultaneous_veneration__domain_partition_reading, "religious_studies/comparative_religion/japanese_history").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(simultaneous_veneration__domain_partition_reading, '90e592be-90b8-4800-926b-60741457f07b').
narrative_ontology:cs_kernel_codification('90e592be-90b8-4800-926b-60741457f07b', implicit).
narrative_ontology:cs_authority_grounding('90e592be-90b8-4800-926b-60741457f07b', practice).
narrative_ontology:cs_interpretation_layer_present('90e592be-90b8-4800-926b-60741457f07b').
narrative_ontology:cs_reading_relation('90e592be-90b8-4800-926b-60741457f07b', simultaneous_veneration__ontological_fusion_reading, coexists_with).
narrative_ontology:cs_reading_relation('90e592be-90b8-4800-926b-60741457f07b', simultaneous_veneration__pragmatic_incoherence_reading, influences).
narrative_ontology:cs_axiom('90e592be-90b8-4800-926b-60741457f07b', foundational, domain_partition_functional_distinction).
narrative_ontology:cs_axiom_status(domain_partition_functional_distinction, holdable).
narrative_ontology:cs_axiom_grounding('90e592be-90b8-4800-926b-60741457f07b', domain_partition_functional_distinction, conventional).
narrative_ontology:cs_axiom('90e592be-90b8-4800-926b-60741457f07b', secondary, household_ritual_needs_are_domain_specific).
narrative_ontology:cs_axiom_status(household_ritual_needs_are_domain_specific, holdable).
narrative_ontology:cs_axiom_grounding('90e592be-90b8-4800-926b-60741457f07b', household_ritual_needs_are_domain_specific, instrumental).
narrative_ontology:cs_reference_frame('90e592be-90b8-4800-926b-60741457f07b', functional_differentiation_of_ritual_domains).
narrative_ontology:cs_drift_state('90e592be-90b8-4800-926b-60741457f07b', contemporary_post_secularization, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('90e592be-90b8-4800-926b-60741457f07b', '').
narrative_ontology:cs_kernel_id(simultaneous_veneration__domain_partition_reading, simultaneous_veneration).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(simultaneous_veneration__domain_partition_reading, lay_households).
narrative_ontology:constraint_beneficiary(simultaneous_veneration__domain_partition_reading, shrine_priesthood).
narrative_ontology:constraint_beneficiary(simultaneous_veneration__domain_partition_reading, buddhist_temple_clergy).
narrative_ontology:constraint_victim(simultaneous_veneration__domain_partition_reading, low_income_bereaved_households).
narrative_ontology:constraint_victim(simultaneous_veneration__domain_partition_reading, hereditary_parishioner_families).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(simultaneous_veneration__domain_partition_reading, lay_households).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Uses both institutions across a lifetime: shrine visits at New Year and festivals, a Shinto wedding that many self-described non-religious people still take, and a Buddhist funeral, memorial cycle, and grave for the dead. Receives calendrical structure, grief processing, and ancestor continuity; pays offerings, parish dues, and donations. Exit is possible in principle, but a funeral must be arranged within days of a death, and relatives rather than the deceased's stated preference usually decide.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__domain_partition_reading, lay_households, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(simultaneous_veneration__domain_partition_reading, lay_households, payer).

% Holds and administers the death domain: performs funerals, memorial services, and grave maintenance, and draws income from donations, memorial fees, grave plots, and posthumous names. Historically administered parish registration, which gave temples an administrative hold on households; now the hold runs through the grave and the short timeline of death. Many temples depend on this income with shrinking parishioner bases, and their own continuity is bound to the structure they administer.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__domain_partition_reading, buddhist_temple_clergy, agenda_setter,
    organized, generational, constrained, national).

% Holds the life domain: performs festivals, purification, New Year rites, talisman sales, and weddings, drawing income from offerings and attention rather than from an administrative hold on households. Participation is voluntary and attention-based, so revenue concentrates in urban shrines and New Year crowds while rural shrines struggle. Shrines have no equivalent of the grave-tenure hook that binds households to temples.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__domain_partition_reading, shrine_priesthood, beneficiary,
    organized, generational, constrained, national).

% Faces the death-domain fees at the moment of a death, with a short negotiating window, opaque suggested donation levels, and social expectation that a proper funeral be performed. The shrine side is cheap and skippable; the temple side is expensive and hard to refuse. They bear the cost without the leverage that wealthier families use to comparison-shop or to keep a family grave elsewhere.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__domain_partition_reading, low_income_bereaved_households, payer,
    powerless, immediate, trapped, local).

% Have belonged to the same temple for generations and hold a family grave there. Obligations pass with the grave: memorial services at fixed intervals, maintenance fees, and the expectation of continued care. Leaving means abandoning the grave of ancestors, which is experienced as a break in family continuity rather than a service choice, which is why the exit is identity-bound rather than merely costly.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__domain_partition_reading, hereditary_parishioner_families, payer,
    moderate, generational, identity_locked, regional).

% Report no religious affiliation and often prefer a non-religious or direct-cremation rite, but rarely control the decision: arrangements fall to relatives, and the default path is the temple. They are the clearest voice for contractual, priced ritual services, and they hold no seat in the denominations that set the terms.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__domain_partition_reading, secularizing_urban_residents, excluded,
    moderate, biographical, mobile, national).

% Offer this-worldly benefits and post-mortem salvation inside a single organization, which makes the partition's premise avoidable for their members. They recruit precisely the households for whom two-domain specialization feels like a burden rather than a division of labor. They sit outside the denominational councils that administer the two-domain system.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__domain_partition_reading, new_religious_movements, excluded,
    organized, generational, mobile, national).

% Enforced the shrine-Buddhist separation in 1868, patronized Shinto through the war, then was disestablished under the Occupation and now registers religious juridical persons without adjudicating doctrine. It sets the legal frame in which both domains operate and inherited the cemeteries and civil-funeral alternatives that households can actually choose.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__domain_partition_reading, state_religious_administration, agenda_setter,
    institutional, civilizational, constrained, national).

% Read the texts, the ritual calendars, and the ethnographic record, and produce the competing readings of the kernel: fusion, incoherence, and domain partition. They neither collect from nor pay the arrangement, and their classification changes with the reading adopted.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__domain_partition_reading, comparative_religion_scholars, observer,
    analytical, generational, analytical, global).

narrative_ontology:fixing_cost_class(simultaneous_veneration__domain_partition_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a division of ritual labor between two institutions so that a household can address two structurally different classes of need, this-worldly protection and prosperity on one side and the handling of death, ancestors, and post-mortem welfare on the other, without either institution having to adjudicate the other's domain or the household having to adopt a single metaphysics.
% TRANSFER_FUNCTION: Moves money and ritual obligation from households to the two institutional domains (offerings, parish dues, talisman purchases, wedding fees, funeral and memorial donations, grave tenure and maintenance fees, posthumous-name fees) and moves ritual services and calendrical structure back: festival participation, life-cycle blessings, funerals, memorials, and ancestor maintenance.
% ABSENT_VOICES: Secularizing urban residents, the religiously non-affiliated, and low-income bereaved households would object most directly, and they are absent from the governance of both domains: denominations are governed by clergy, fee schedules are set by temples, and the household's complaint is usually voiced only after the funeral is paid for. New religious movements, which offer both domains under one roof, are also outside the conversation the partition administers.
% DISAPPEARANCE_RATIONALE: If the partition vanished overnight, the funeral and grave system would have to reorganize immediately: temples would lose their principal revenue, the cemetery and posthumous-name industry would need civil or state replacement, festival calendars would lose their institutional carrier, and households would face both needs at a single institution or none. New religious movements and civil funeral providers already show what the rearrangement would look like.
% FOUNDING_PROBLEM: How a household gets ritual access to both mundane protection and prosperity and the handling of death and ancestors, in a society with no single institution able or willing to arbitrate between different ritual specialists.
% FOUNDING_PROBLEM_CORROBORATION: Independent of the benefiting institutions: official demographic and household registration data, national survey research showing high ritual participation alongside low religious self-identification, funeral-industry trade data, and the internal critics' funeral-Buddhism literature. The denominations themselves attest the problem is live, but that attestation comes from inside the beneficiary set and is not counted as corroboration.
narrative_ontology:disappearance_verdict(simultaneous_veneration__domain_partition_reading, world_rearranges).
narrative_ontology:founding_problem_status(simultaneous_veneration__domain_partition_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(simultaneous_veneration__domain_partition_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(simultaneous_veneration__domain_partition_reading, 'none', 1).
narrative_ontology:epsilon_provenance(simultaneous_veneration__domain_partition_reading, 0.38, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(simultaneous_veneration__domain_partition_reading_tests).
:- end_tests(simultaneous_veneration__domain_partition_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.38) is authored at the moderate level the evidence supports: the partition itself charges no rent, but the institutions holding each domain do, and the death-domain side carries the larger fee structure (funeral, memorial, grave tenure, posthumous names). Suppression (0.15) is low in the contemporary period because participation is legally voluntary; the historical series records the opposite (0.62 at 1868), when parish registration and state control of affiliation made participation compulsory, which is why the temporal record is authored rather than a flat line. Theater (0.42) reflects the documented share of funerary ritual performed with little doctrinal engagement. Accessibility collapse (0.22) is low because alternatives exist and are used: civil funerals, direct cremation, secular memorials, new religions, and plain non-participation. Resistance (0.28) is modest but real, from secularizing households, reform currents inside the Buddhist denominations, and the funeral-Buddhism critique. Claim and metrics are authored independently: the claim records what the partition structurally is (a coordination rule that persists without coercion), the metrics record how it operates, including the extraction riding on it. All three series share one time grid (1868, 1900, 1930, 1950, 1975, 2000, 2015, 2025) so the drift detector compares values at the same moments.
 *
 * PERSPECTIVAL GAP:
 *   Seats compute differently. From the household seat the partition is a service menu: two institutions, two kinds of need, one calendrical round. From the temple seat the same structure is an administrative relation: households are parishioners, graves are the tenure hook, and the funeral is the moment the relation is billed. From the shrine seat it looks more like a voluntary-attention relation: people come at New Year and festivals, and can simply not come, which gives shrines a different exposure than temples. From the bereaved low-income seat the partition is a two-door obligation: one door is cheap and skippable, the other is expensive and socially compulsory exactly when a family is least able to negotiate. The engine should separate these seats on power and exit rather than doctrine.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: lay households receive both ritual services, and both institutional seats receive revenue and standing. Victims: low-income bereaved households and hereditary parishioner families bear the costs of the death-domain side, where the grave and the funeral are not easily substituted and donation schedules are opaque. Household seats are dual-positioned (beneficiary and payer), so their derived d should land near the middle rather than at the beneficiary extreme; temple and shrine seats sit nearer the beneficiary end, with the temple seat less purely beneficiary than its role suggests because its livelihood is bound to the continuity of the structure it administers. No directionality_overrides are authored: the beneficiary/victim declarations plus each seat's exit options carry the distinctions the derivation needs, and an override keyed to a shared power atom would blur the temple and shrine seats together rather than separate them.
 *
 * MANDATROPHY ANALYSIS:
 *   The R5 interview separates two mandates that are often conflated. The founding problem, how a household gets both this-worldly protection and a workable handling of death and ancestors without a unified metaphysics, is live: funerals remain overwhelmingly Buddhist and New Year shrine visits remain mass practice. The honji-suijaku doctrinal mandate, that the two are one being, is dead as a public framework, abolished administratively in 1868 and not restored. So the partition's mandate is not atrophy: the function persists while one of its historical justifications has lapsed. The mismatch consumer reads founding_problem_status (live) against disappearance_verdict (world_rearranges) as agreement rather than a capture flag. The capture question sits elsewhere, on the death-domain fee structure, and is named as an omega rather than settled here.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'Which reading of the simultaneous_veneration kernel correctly characterizes the standing arrangement?',
    'Comparison of honji-suijaku doctrinal sources (fusion), Meiji-era petitions and records of clerical conflict (incoherence), and ritual calendars plus fee records (partition), read against one another.',
    'Adopting the fusion reading would collapse the two domains into a single constraint with one epsilon; adopting the incoherence reading would raise epsilon and suppression for the same arrangement, because unresolved contradiction would itself be part of what practitioners bear.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Kernel under-determination across sibling readings.').

omega_variable(
    domain_partition_precedes_or_follows_separation,
    'Is the domain partition an organic functional differentiation or the residue of Tokugawa parish registration and the Meiji separation edicts?',
    'Pre-1868 records of shrine-temple co-location and honji-suijaku mandalas, parish registers, and comparison with regions where the separation was weakly enforced.',
    'If the partition is administrative residue, the arrangement''s extractiveness is higher (obligatory affiliation) and the reading describes a state order rather than a specialization; if organic, the coordination reading is supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(domain_partition_precedes_or_follows_separation, empirical, 'Whether the two-domain division predates its administrative enforcement.').

omega_variable(
    funerary_monopoly_rent_share,
    'What share of death-domain income is rent over an indispensable rite rather than the cost of service?',
    'Comparison with civil funeral providers and direct cremation, disclosure of temple donation schedules, and analysis of grave tenure pricing.',
    'A high rent share would push the temple seat toward purely extractive operation and raise epsilon for the arrangement; a low share would support the coordination account.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(funerary_monopoly_rent_share, empirical, 'Rent versus service cost in the death domain.').

omega_variable(
    household_net_benefit_sign,
    'Do households on net gain from the partition or pay more than they receive?',
    'Depends on whether ritual services (grief processing, ancestor continuity, calendrical structure) are valued as benefits or treated as costs avoidable by opting out; survey and interview evidence can inform but not settle it.',
    'Determines whether household seats sit at the beneficiary end or the target end of directionality.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(household_net_benefit_sign, preference, 'Sign of the household''s net position.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(simultaneous_veneration__domain_partition_reading, 1868, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(simu_tr_t1868, simultaneous_veneration__domain_partition_reading, theater_ratio, 1868, 0.28).
narrative_ontology:measurement(simu_tr_t1900, simultaneous_veneration__domain_partition_reading, theater_ratio, 1900, 0.32).
narrative_ontology:measurement(simu_tr_t1930, simultaneous_veneration__domain_partition_reading, theater_ratio, 1930, 0.34).
narrative_ontology:measurement(simu_tr_t1950, simultaneous_veneration__domain_partition_reading, theater_ratio, 1950, 0.36).
narrative_ontology:measurement(simu_tr_t1975, simultaneous_veneration__domain_partition_reading, theater_ratio, 1975, 0.38).
narrative_ontology:measurement(simu_tr_t2000, simultaneous_veneration__domain_partition_reading, theater_ratio, 2000, 0.4).
narrative_ontology:measurement(simu_tr_t2015, simultaneous_veneration__domain_partition_reading, theater_ratio, 2015, 0.41).
narrative_ontology:measurement(simu_tr_t2025, simultaneous_veneration__domain_partition_reading, theater_ratio, 2025, 0.42).

% Extraction over time
narrative_ontology:measurement(simu_be_t1868, simultaneous_veneration__domain_partition_reading, base_extractiveness, 1868, 0.34).
narrative_ontology:measurement(simu_be_t1900, simultaneous_veneration__domain_partition_reading, base_extractiveness, 1900, 0.31).
narrative_ontology:measurement(simu_be_t1930, simultaneous_veneration__domain_partition_reading, base_extractiveness, 1930, 0.29).
narrative_ontology:measurement(simu_be_t1950, simultaneous_veneration__domain_partition_reading, base_extractiveness, 1950, 0.32).
narrative_ontology:measurement(simu_be_t1975, simultaneous_veneration__domain_partition_reading, base_extractiveness, 1975, 0.35).
narrative_ontology:measurement(simu_be_t2000, simultaneous_veneration__domain_partition_reading, base_extractiveness, 2000, 0.37).
narrative_ontology:measurement(simu_be_t2015, simultaneous_veneration__domain_partition_reading, base_extractiveness, 2015, 0.38).
narrative_ontology:measurement(simu_be_t2025, simultaneous_veneration__domain_partition_reading, base_extractiveness, 2025, 0.38).

% Suppression requirement over time
narrative_ontology:measurement(simu_su_t1868, simultaneous_veneration__domain_partition_reading, suppression_requirement, 1868, 0.62).
narrative_ontology:measurement(simu_su_t1900, simultaneous_veneration__domain_partition_reading, suppression_requirement, 1900, 0.52).
narrative_ontology:measurement(simu_su_t1930, simultaneous_veneration__domain_partition_reading, suppression_requirement, 1930, 0.58).
narrative_ontology:measurement(simu_su_t1950, simultaneous_veneration__domain_partition_reading, suppression_requirement, 1950, 0.3).
narrative_ontology:measurement(simu_su_t1975, simultaneous_veneration__domain_partition_reading, suppression_requirement, 1975, 0.22).
narrative_ontology:measurement(simu_su_t2000, simultaneous_veneration__domain_partition_reading, suppression_requirement, 2000, 0.18).
narrative_ontology:measurement(simu_su_t2015, simultaneous_veneration__domain_partition_reading, suppression_requirement, 2015, 0.16).
narrative_ontology:measurement(simu_su_t2025, simultaneous_veneration__domain_partition_reading, suppression_requirement, 2025, 0.15).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(simultaneous_veneration__domain_partition_reading, identity_coordination).
narrative_ontology:affects_constraint(simultaneous_veneration__domain_partition_reading, simultaneous_veneration__ontological_fusion_reading).
narrative_ontology:affects_constraint(simultaneous_veneration__domain_partition_reading, simultaneous_veneration__pragmatic_incoherence_reading).

% DUAL FORMULATION NOTE:
% This constraint is one member of the simultaneous_veneration kernel family and links to its sibling readings. The partition reading also has a natural two-constraint formulation, a life-domain kami arrangement and a death-domain buddha arrangement with independent epsilon values (the death-domain side carries the funeral and grave extraction, the life-domain side mostly attention and festival revenue); they are kept as one partition story here because the reading's claim is about their joint allocation, and splitting them is the appropriate next step if either side's epsilon is measured on its own.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
