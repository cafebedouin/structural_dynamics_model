% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_transmission__hybrid_embedded_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_transmission__hybrid_embedded_reading, []).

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
 *   constraint_id: catastrophe_memory_transmission__hybrid_embedded_reading
 *   human_readable: Ritual Transmission of Catastrophe Survival Competence (hybrid embedded reading)
 *   domain: religious_studies/collective_memory/ritual_studies
 *
 * SUMMARY:
 *   This constraint is the hybrid_embedded_reading of the
 *   catastrophe_memory_transmission kernel: the claim, held and enacted by
 *   communities who carry catastrophe memory in liturgy and embodied
 *   practice, that survival competence is inseparable from its symbolic form.
 *   On this reading the rite is not a container for a detachable lesson; the
 *   lesson exists only as the rite is enacted. The story seats the
 *   practitioners, the community that inherits the competence, the
 *   institutions that administer calendar and endowments, the initiates who
 *   pay the heaviest price for continuity, diaspora communities whose
 *   practice is truncated, the archivists who preserve form without function,
 *   and the disaster-risk agencies kept outside the evaluative conversation.
 *   Metrics are authored independently of the claim: the reading is CLAIMED
 *   as rope (coordination through shared practice) while the measurements
 *   record a modest and rising margin (0.24 to 0.34) and a rising theater
 *   ratio (0.12 to 0.29) as the catastrophe referent recedes and the form is
 *   maintained for its own sake.
 *
 * KEY AGENTS:
 *   - ritual_officiants_and_elders: primary custodians (organized/constrained) - administer initiation and calendar, receive offerings and deference
 *   - liturgical_authority_institutions: institutional administrators (institutional/arbitrage) - hold endowments, ordain, reinterpret
 *   - catastrophe_descent_community: inheritors of the competence (organized/constrained) - keep the calendar, receive the know-how
 *   - youth_initiates: obligated next generation (powerless/identity_locked) - bear restriction, receive transmission
 *   - diaspora_truncated_practice_communities: partial practitioners (moderate/constrained) - read as failed practice under the strict doctrine
 *   - heritage_archivists_and_ethnographers: recorders (organized/mobile) - preserve legible form without enactment
 *   - secular_disaster_risk_reduction_agencies: excluded evaluators (institutional/mobile) - want transferable, testable competence
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_transmission__hybrid_embedded_reading, 0.34).
domain_priors:suppression_score(catastrophe_memory_transmission__hybrid_embedded_reading, 0.31).
domain_priors:theater_ratio(catastrophe_memory_transmission__hybrid_embedded_reading, 0.29).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_transmission__hybrid_embedded_reading, extractiveness, 0.34).
narrative_ontology:constraint_metric(catastrophe_memory_transmission__hybrid_embedded_reading, suppression_requirement, 0.31).
narrative_ontology:constraint_metric(catastrophe_memory_transmission__hybrid_embedded_reading, theater_ratio, 0.29).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_transmission__hybrid_embedded_reading, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(catastrophe_memory_transmission__hybrid_embedded_reading, resistance, 0.24).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_transmission__hybrid_embedded_reading, rope).
narrative_ontology:human_readable(catastrophe_memory_transmission__hybrid_embedded_reading, "Ritual Transmission of Catastrophe Survival Competence (hybrid embedded reading)").
narrative_ontology:topic_domain(catastrophe_memory_transmission__hybrid_embedded_reading, "religious_studies/collective_memory/ritual_studies").

domain_priors:requires_active_enforcement(catastrophe_memory_transmission__hybrid_embedded_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_transmission__hybrid_embedded_reading, 'a94ef92d-a376-48a0-9627-9c08b5ce407c').
narrative_ontology:cs_kernel_codification('a94ef92d-a376-48a0-9627-9c08b5ce407c', implicit).
narrative_ontology:cs_authority_grounding('a94ef92d-a376-48a0-9627-9c08b5ce407c', practice).
narrative_ontology:cs_interpretation_layer_present('a94ef92d-a376-48a0-9627-9c08b5ce407c').
narrative_ontology:cs_reading_relation('a94ef92d-a376-48a0-9627-9c08b5ce407c', catastrophe_memory_transmission__operational_competence_reading, influences).
narrative_ontology:cs_reading_relation('a94ef92d-a376-48a0-9627-9c08b5ce407c', catastrophe_memory_transmission__symbol_continuity_reading, coexists_with).
narrative_ontology:cs_axiom('a94ef92d-a376-48a0-9627-9c08b5ce407c', foundational, co_constitutive_form_and_function).
narrative_ontology:cs_axiom_status(co_constitutive_form_and_function, holdable).
narrative_ontology:cs_axiom_grounding('a94ef92d-a376-48a0-9627-9c08b5ce407c', co_constitutive_form_and_function, empirically_contingent).
narrative_ontology:cs_axiom('a94ef92d-a376-48a0-9627-9c08b5ce407c', secondary, fidelity_is_a_survival_variable).
narrative_ontology:cs_axiom_status(fidelity_is_a_survival_variable, holdable).
narrative_ontology:cs_axiom_grounding('a94ef92d-a376-48a0-9627-9c08b5ce407c', fidelity_is_a_survival_variable, instrumental).
narrative_ontology:cs_reference_frame('a94ef92d-a376-48a0-9627-9c08b5ce407c', enacted_practice_as_carrier).
narrative_ontology:cs_drift_state('a94ef92d-a376-48a0-9627-9c08b5ce407c', contemporary_diaspora_and_archive_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('a94ef92d-a376-48a0-9627-9c08b5ce407c', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_transmission__hybrid_embedded_reading, catastrophe_memory_transmission).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_transmission__hybrid_embedded_reading, catastrophe_descent_community).
narrative_ontology:constraint_beneficiary(catastrophe_memory_transmission__hybrid_embedded_reading, ritual_officiants_and_elders).
narrative_ontology:constraint_victim(catastrophe_memory_transmission__hybrid_embedded_reading, diaspora_truncated_practice_communities).
narrative_ontology:constraint_victim(catastrophe_memory_transmission__hybrid_embedded_reading, youth_initiates).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(catastrophe_memory_transmission__hybrid_embedded_reading, youth_initiates).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Have performed the rite for decades and know it in the body: they decide who may be taught, in what order, and when. Offerings, deference, and the authority to speak for the ancestors come to them. They could move to a city, but the office does not travel with them, and leaving would mean giving up the standing that constitutes their place in the community.
narrative_ontology:constraint_stakeholder(catastrophe_memory_transmission__hybrid_embedded_reading, ritual_officiants_and_elders, agenda_setter,
    organized, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_transmission__hybrid_embedded_reading, ritual_officiants_and_elders, beneficiary).

% Diocesan and monastic bodies that control ordination, the calendar, and canonical approval, and that hold the endowments and buildings that sustain the practice. They can shift money and personnel among communities and can reinterpret the tradition when it suits them. Their standing depends on the practice not being judgeable from outside.
narrative_ontology:constraint_stakeholder(catastrophe_memory_transmission__hybrid_embedded_reading, liturgical_authority_institutions, agenda_setter,
    institutional, generational, arbitrage, national).

% Descendants of the catastrophe who receive the competence: which slopes flood, when to move the stores, whom to call, how to hold the dead. They keep the calendar and the restrictions that keep the rite going. Their realistic alternative is a community without the rite, which they would live as a community without memory.
narrative_ontology:constraint_stakeholder(catastrophe_memory_transmission__hybrid_embedded_reading, catastrophe_descent_community, beneficiary,
    organized, generational, constrained, regional).

% Undergo seclusion, restriction, and instruction, and inherit obligations they did not choose. What they receive is real: language, standing, the elders' knowledge. What they give up is also real: schooling, mobility, personal autonomy during formation. Leaving is not a move but a repudiation, and it costs them kin, language, and the ancestors' standing.
narrative_ontology:constraint_stakeholder(catastrophe_memory_transmission__hybrid_embedded_reading, youth_initiates, payer,
    powerless, biographical, identity_locked, local).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_transmission__hybrid_embedded_reading, youth_initiates, beneficiary).

% Cannot perform the full rite for lack of land, animals, or fluent speakers, and are told by the strict form of the doctrine that they have therefore lost the competence. Their partial practice is read as failed practice. They can adapt the rite (which the custodians may not recognize), keep an archive instead, or stop.
narrative_ontology:constraint_stakeholder(catastrophe_memory_transmission__hybrid_embedded_reading, diaspora_truncated_practice_communities, payer,
    moderate, biographical, constrained, global).

% Record the songs, texts, and sequences, and produce the transcriptions and films that make the rite legible to outsiders. Their holdings outlast the practitioners. If form and function are inseparable, what they hold is not the competence, so the doctrine is at once their justification and a limit on their product.
narrative_ontology:constraint_stakeholder(catastrophe_memory_transmission__hybrid_embedded_reading, heritage_archivists_and_ethnographers, observer,
    organized, generational, mobile, global).

% Fund drills, early-warning systems, and written protocols, and want to know whether ritual transmission works. They are not admitted to the evaluative conversation, because the custodians do not accept outsider metrics. They would argue that competence must be demonstrable in transferable form and that exclusivity is what makes the claim untestable. Where they do partner with congregations, the partnership is about logistics, not about how competence is defined.
narrative_ontology:constraint_stakeholder(catastrophe_memory_transmission__hybrid_embedded_reading, secular_disaster_risk_reduction_agencies, excluded,
    institutional, generational, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_memory_transmission__hybrid_embedded_reading, ritual_officiants_and_elders).
narrative_ontology:fixing_cost_class(catastrophe_memory_transmission__hybrid_embedded_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Keeps a community's post-catastrophe know-how available across generations when written records and individual memory would not survive the next event: whom to call, where to go, how to schedule scarce stores, how to bury and mourn. The rite schedules this knowledge, rehearses it, and binds it to shared identity so that it is reproduced without anyone having to state it.
% TRANSFER_FUNCTION: Moves non-propositional survival competence from elders to the rising generation, and moves labor, offerings, and deference from the community and the initiates to custodial seats. The community gives upkeep and obedience in exchange for the continuity of memory and know-how; the competence itself is not alienable from the practice that carries it.
% ABSENT_VOICES: Secular disaster-risk agencies are the excluded seat: they would argue that competence must be demonstrable in transferable form and that the inseparability claim protects the practice from evaluation. Also absent from the decisive conversation are initiates, whose consent is structural rather than asked, and diaspora communities, who are present as practitioners but not as authorized interpreters of the form.
% DISAPPEARANCE_RATIONALE: If ritual transmission vanished overnight, the know-how would not simply persist. The community's embodied competence and its authority structure would both be disrupted, the agencies would move in with drills and manuals, and the diaspora would be free to adapt. Part of the competence might survive propositionally, but the arrangement around it would reorganize around the archive, the school, and the state.
% FOUNDING_PROBLEM: After catastrophic loss, a community needed to carry hard-won survival knowledge forward in a form that would outlast written records, individual memory, and the generation that suffered the event.
% FOUNDING_PROBLEM_CORROBORATION: Ethnographic records of catastrophe-memory liturgies, comparative ritual studies, and the testimony of non-custodial community members attest the catastrophe-memory founding; disaster researchers attest that the operational problem (intergenerational transmission of hazard know-how) is still live. That the RITUAL FORM is necessary for the competence is attested mainly by custodians and practitioners, and is contested by cognitive scientists of skill acquisition who document non-ritual embodied transmission (apprenticeship, craft, sport).
narrative_ontology:disappearance_verdict(catastrophe_memory_transmission__hybrid_embedded_reading, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_transmission__hybrid_embedded_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_transmission__hybrid_embedded_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(catastrophe_memory_transmission__hybrid_embedded_reading, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_transmission__hybrid_embedded_reading, 0.34, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_transmission__hybrid_embedded_reading_tests).
:- end_tests(catastrophe_memory_transmission__hybrid_embedded_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness ends at 0.34 rather than near zero because participation is not free: offerings, calendrical labor, restrictions, and obedience flow from community and initiates to custodial seats, and that transfer has grown as institutions became the primary custodians of endangered practice. Suppression is 0.31: orthopraxy is enforced through access to initiation, marriage, burial, and kin standing rather than through state coercion, but the exclusion is real. Theatre is 0.29 and rising: as the generation that survived the catastrophe dies, a larger share of activity is maintenance of a form whose operational referent is no longer exercised. Accessibility collapse is 0.58: once the inseparability doctrine is understood from inside, alternatives (drills, manuals, archival instruction) look like they transmit the shadow and not the thing; from outside the doctrine, alternatives are plainly available. Resistance is 0.24: mostly generational disengagement, the pull of formal education and wage labor, and the diaspora's demand for adaptable rites. Every temporal series is authored on one shared grid (0, 6, 12, 18, 24) so no metric is sampled at a point another lacks.
 *
 * PERSPECTIVAL GAP:
 *   From the custodial seat the arrangement is coordination it maintains at cost, and the offerings are its upkeep. From the diaspora seat the same doctrine operates as dispossession: partial practice is defined as failed practice. From the initiate seat the arrangement is identity itself, so exit is not a choice but a repudiation. From the disaster-risk seat there is no coordination visible at all, only an untestable claim. The engine computes these divergences from power and exit; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The catastrophe_descent_community and the ritual_officiants_and_elders are declared beneficiaries: both receive something from the arrangement (competence; status and material support). The diaspora_truncated_practice_communities and youth_initiates are declared victims: both bear costs that are not repaid within the arrangement, one through exclusion from full enactment, the other through identity-locked obligation. Exit options then modulate the same-power comparison: the elders are constrained because the office does not travel, while the institutional custodians hold arbitrage because they can move resources and reinterpret. No directionality overrides are declared, because the beneficiary/victim declarations plus the exit atoms already separate the seats the derivation would otherwise conflate.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is judged live: catastrophes recur and communities still need to carry competence across generations. That verdict keeps the story from being read as a zombie rite. But live does not certify that the ritual form is the needed answer, and the mismatch consumer is right to watch the pair (status=live) x (verdict=world_rearranges) without a capture flag. The classification also separates two errors: calling the arrangement pure extraction would erase the real transmission the community receives; calling it pure coordination would erase the initiate's cost and the diaspora's dispossession. The rope claim with an authored extractive margin is the honest middle, and the omega variables name what would move it in either direction.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_hybrid_embedded,
    'Where is the disagreement among the readings of the catastrophe_memory_transmission kernel actually located?',
    'Compare this hybrid_embedded reading against operational_competence_reading and symbol_continuity_reading: if function survives deliberate alteration of ritual form, the operational reading is favored; if the form''s continuity is valued independently of any operational yield, the symbol-continuity reading is favored; if altering the form degrades the function while the function is only accessible through the form, this hybrid reading is favored.',
    'Moves the constraint between a transmission-efficient rope (operational), a low-extraction identity good (symbol continuity), and a rope with a mountain substrate (this reading).',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_hybrid_embedded, conceptual, 'This constraint is one reading of the catastrophe_memory_transmission kernel; siblings are symbol_continuity_reading and operational_competence_reading.').

omega_variable(
    form_function_separability,
    'Can the operational competence be transmitted without the ritual form (by drill, manual, apprenticeship, or archive), or does altering the form degrade the function?',
    'Natural experiments in diaspora and reform: communities that deliberately altered or truncated the rite, and communities that substituted propositional training, measured on competence outcomes after an actual hazard.',
    'If separable, the inseparability doctrine is a custodial legitimacy claim and the constraint moves toward a snare-like structure; if inseparable, the rope claim holds and part of the measured extraction is the price of the coordination itself.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(form_function_separability, empirical, 'Whether form and function are actually co-constitutive or only claimed to be.').

omega_variable(
    embodied_substrate_decomposition,
    'Is the embodied-knowledge limit (non-propositional knowledge is only acquired through practice) a separate mountain constraint from the ritual coordination that rides on it?',
    'Apply the epsilon-invariance test: if the cognitive limit has the same extraction profile regardless of which ritual tradition is observed, it is one constraint; if the profile changes with the tradition''s institutional structure, they are two.',
    'If two, this reading should be decomposed into a mountain (embodied acquisition) plus a rope (ritual coordination), and the rope''s extraction assessed without the mountain''s immunity.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(embodied_substrate_decomposition, conceptual, 'Whether the reading bundles a mountain substrate with a rope superstructure.').

omega_variable(
    custodial_margin_capture,
    'Is the material and status flow to custodial seats (offerings, endowments, deference) the upkeep cost of maintaining the practice, or rent captured from the inseparability doctrine?',
    'Compare compensation and authority of custodians across communities of similar practice size and across traditions with and without a strong inseparability doctrine; audit endowment and property holdings against the actual cost of maintaining the rite.',
    'If rent, the claimed rope carries a tangled-rope or snare margin and the gain_flow to the custodial seat is a capture; if upkeep, the flow is coordination cost and the extraction measure overstates the capture.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(custodial_margin_capture, empirical, 'Whether the custodial seat captures or merely maintains.').

omega_variable(
    diaspora_truncation_verdict,
    'When a community cannot enact the full form, is its competence actually lost, or does an adapted form preserve it?',
    'Follow diaspora communities that adopted truncated or hybrid rites and measure whether the operational know-how (hazard recognition, mutual aid, place-knowledge) survives; compare with communities that stopped entirely.',
    'If competence survives adaptation, the inseparability claim is too strong and the diaspora''s cost is a boundary artifact of the doctrine; if it does not, the diaspora''s dispossession is intrinsic and the doctrine is vindicated at their expense.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(diaspora_truncation_verdict, empirical, 'Whether truncated practice is failed practice.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_transmission__hybrid_embedded_reading, 0, 24).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_transmission__hybrid_embedded_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(cata_tr_t6, catastrophe_memory_transmission__hybrid_embedded_reading, theater_ratio, 6, 0.17).
narrative_ontology:measurement(cata_tr_t12, catastrophe_memory_transmission__hybrid_embedded_reading, theater_ratio, 12, 0.22).
narrative_ontology:measurement(cata_tr_t18, catastrophe_memory_transmission__hybrid_embedded_reading, theater_ratio, 18, 0.26).
narrative_ontology:measurement(cata_tr_t24, catastrophe_memory_transmission__hybrid_embedded_reading, theater_ratio, 24, 0.29).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_transmission__hybrid_embedded_reading, base_extractiveness, 0, 0.24).
narrative_ontology:measurement(cata_be_t6, catastrophe_memory_transmission__hybrid_embedded_reading, base_extractiveness, 6, 0.26).
narrative_ontology:measurement(cata_be_t12, catastrophe_memory_transmission__hybrid_embedded_reading, base_extractiveness, 12, 0.28).
narrative_ontology:measurement(cata_be_t18, catastrophe_memory_transmission__hybrid_embedded_reading, base_extractiveness, 18, 0.31).
narrative_ontology:measurement(cata_be_t24, catastrophe_memory_transmission__hybrid_embedded_reading, base_extractiveness, 24, 0.34).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(catastrophe_memory_transmission__hybrid_embedded_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(catastrophe_memory_transmission__hybrid_embedded_reading, identity_coordination).
narrative_ontology:affects_constraint(catastrophe_memory_transmission__hybrid_embedded_reading, catastrophe_memory_transmission__operational_competence_reading).
narrative_ontology:affects_constraint(catastrophe_memory_transmission__hybrid_embedded_reading, catastrophe_memory_transmission__symbol_continuity_reading).

% DUAL FORMULATION NOTE:
% The catastrophe_memory_transmission kernel decomposes into three readings rather than one constraint: this hybrid_embedded reading (form and function co-constitutive), operational_competence_reading (competence specifiable as pattern recognition, resource coordination, threat rehearsal), and symbol_continuity_reading (continuity of symbolic form as the survival mechanism). They share a referent (the standing ritual arrangement) but author different epsilon because they assess different claims about it: the hybrid reading sees inseparability, the operational reading sees a separable competence encoded in ritual, the symbol-continuity reading sees an intrinsic communal good. Per the epsilon-invariance principle these are structurally distinct constraints and are linked, not merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
