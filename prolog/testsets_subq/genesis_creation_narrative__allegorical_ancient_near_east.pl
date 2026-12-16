% ============================================================================
% CONSTRAINT STORY: genesis_creation_narrative__allegorical_ancient_near_east
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_genesis_creation_narrative__allegorical_ancient_near_east, []).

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
    narrative_ontology:measurement_basis/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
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
 *   constraint_id: genesis_creation_narrative__allegorical_ancient_near_east
 *   human_readable: ANE Mythopoetic Reading of Genesis 1-2 as Governed Interpretation
 *   domain: religious studies / biblical hermeneutics / science-religion interface
 *
 * SUMMARY:
 *   Genesis 1-2 is a kernel: one persisting text that three readings
 *   instantiate as three different constraints. This story is the
 *   ANE-mythopoetic reading only. On this reading, Genesis 1-2 is ancient
 *   Near Eastern mythopoetic and temple-liturgy composition, and it makes no
 *   historical or scientific claims. The constraint governed here is the
 *   interpretive authority structure that administers that judgment in
 *   seminaries, divinity schools, and mainline denominational bodies. The
 *   reading genuinely coordinates: it makes an ancient text intelligible in
 *   its own idiom and dissolves a class of scripture-science conflicts. The
 *   same structure concentrates interpretive authority in a credentialed
 *   guild, and seminary students, mainline pews, and excluded readers bear
 *   costs through it. The claim (tangled_rope) and the metrics are authored
 *   independently: the claim states what the constraint structurally is, the
 *   metrics state what its operation descriptively looks like, and the engine
 *   decides whether they agree.
 *
 * KEY AGENTS:
 *   - academic_biblical_guild: administers the reading; institutional power, constrained exit, collects interpretive authority
 *   - mainline_denominational_bodies: adopts the reading for legitimacy; institutional power, constrained exit
 *   - seminary_students_and_clergy: must attain the reading to be credentialed; moderate power, constrained exit, bears tuition and vocational cost
 *   - lay_congregants_in_mainline_pews: receives and funds the reading; powerless, constrained exit
 *   - young_earth_creationist_communities: objects from outside; organized, mobile exit
 *   - global_south_lay_readers: outside the credentialing pipeline; powerless, constrained exit
 *   - comparative_assyriologists: supplies the comparative corpus; analytical seat, no stake in the theological outcome
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(genesis_creation_narrative__allegorical_ancient_near_east, 0.42).
domain_priors:suppression_score(genesis_creation_narrative__allegorical_ancient_near_east, 0.38).
domain_priors:theater_ratio(genesis_creation_narrative__allegorical_ancient_near_east, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(genesis_creation_narrative__allegorical_ancient_near_east, extractiveness, 0.42).
narrative_ontology:constraint_metric(genesis_creation_narrative__allegorical_ancient_near_east, suppression_requirement, 0.38).
narrative_ontology:constraint_metric(genesis_creation_narrative__allegorical_ancient_near_east, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(genesis_creation_narrative__allegorical_ancient_near_east, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(genesis_creation_narrative__allegorical_ancient_near_east, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(genesis_creation_narrative__allegorical_ancient_near_east, tangled_rope).
narrative_ontology:human_readable(genesis_creation_narrative__allegorical_ancient_near_east, "ANE Mythopoetic Reading of Genesis 1-2 as Governed Interpretation").
narrative_ontology:topic_domain(genesis_creation_narrative__allegorical_ancient_near_east, "religious studies / biblical hermeneutics / science-religion interface").

domain_priors:requires_active_enforcement(genesis_creation_narrative__allegorical_ancient_near_east).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(genesis_creation_narrative__allegorical_ancient_near_east, '5a17889e-90f5-423c-8257-45bc477ed33c').
narrative_ontology:cs_kernel_codification('5a17889e-90f5-423c-8257-45bc477ed33c', fixed_text).
narrative_ontology:cs_authority_grounding('5a17889e-90f5-423c-8257-45bc477ed33c', expertise).
narrative_ontology:cs_interpretation_layer_present('5a17889e-90f5-423c-8257-45bc477ed33c').
narrative_ontology:cs_reading_relation('5a17889e-90f5-423c-8257-45bc477ed33c', genesis_creation_narrative__literal_young_earth, forecloses).
narrative_ontology:cs_reading_relation('5a17889e-90f5-423c-8257-45bc477ed33c', genesis_creation_narrative__theistic_evolutionary, influences).
narrative_ontology:cs_axiom('5a17889e-90f5-423c-8257-45bc477ed33c', foundational, genesis_makes_no_historical_scientific_claims).
narrative_ontology:cs_axiom_status(genesis_makes_no_historical_scientific_claims, holdable).
narrative_ontology:cs_axiom_grounding('5a17889e-90f5-423c-8257-45bc477ed33c', genesis_makes_no_historical_scientific_claims, empirically_contingent).
narrative_ontology:cs_axiom('5a17889e-90f5-423c-8257-45bc477ed33c', secondary, dominion_charge_is_royal_metaphor_without_normative_mandate).
narrative_ontology:cs_axiom_status(dominion_charge_is_royal_metaphor_without_normative_mandate, holdable).
narrative_ontology:cs_axiom_grounding('5a17889e-90f5-423c-8257-45bc477ed33c', dominion_charge_is_royal_metaphor_without_normative_mandate, conventional).
narrative_ontology:cs_reference_frame('5a17889e-90f5-423c-8257-45bc477ed33c', genesis_as_ane_mythopoetic_composition).
narrative_ontology:cs_drift_state('5a17889e-90f5-423c-8257-45bc477ed33c', contemporary, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('5a17889e-90f5-423c-8257-45bc477ed33c', '').
narrative_ontology:cs_kernel_id(genesis_creation_narrative__allegorical_ancient_near_east, genesis_creation_narrative).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(genesis_creation_narrative__allegorical_ancient_near_east, academic_biblical_guild).
narrative_ontology:constraint_beneficiary(genesis_creation_narrative__allegorical_ancient_near_east, mainline_denominational_bodies).
narrative_ontology:constraint_victim(genesis_creation_narrative__allegorical_ancient_near_east, seminary_students_and_clergy).
narrative_ontology:constraint_victim(genesis_creation_narrative__allegorical_ancient_near_east, lay_congregants_in_mainline_pews).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds and administers the reading: doctoral programs, journals, and peer review determine what counts as a competent account of Genesis 1-2. Its standing rests on demonstrated mastery of Hebrew, Akkadian, Ugaritic, and comparative ancient Near Eastern literature. Careers, tenure, and prestige flow from the reading's acceptance, and its conclusions are enforced by hiring and publication decisions. Exit is constrained rather than trapped: a scholar may leave the field, but not the field's standards while remaining in it.
narrative_ontology:constraint_stakeholder(genesis_creation_narrative__allegorical_ancient_near_east, academic_biblical_guild, agenda_setter,
    institutional, generational, constrained, global).

% Adopt the reading in official teaching and seminary curricula because it lets them hold scripture and modern science together without discarding either. They gain credibility with educated members and lose it with others. Their seminaries are the reading's institutional home, which makes repudiating the reading equivalent to repudiating their own clergy pipeline.
narrative_ontology:constraint_stakeholder(genesis_creation_narrative__allegorical_ancient_near_east, mainline_denominational_bodies, beneficiary,
    institutional, generational, constrained, national).

% Must attain the reading to be credentialed and placed, whatever their own formation. They pay tuition, carry debt, and absorb the pastoral cost of preaching a reading that many congregants do not hold. Alternative institutions exist, but they are not alternatives to a career already in motion.
narrative_ontology:constraint_stakeholder(genesis_creation_narrative__allegorical_ancient_near_east, seminary_students_and_clergy, payer,
    moderate, biographical, constrained, national).

% Receive the reading from the pulpit and fund it through giving, without having chosen it. Their tradition's interpretive resources are routed into institutions whose scholarly output they cannot audit. Leaving is possible but costly: it means leaving the congregation, not just the reading.
narrative_ontology:constraint_stakeholder(genesis_creation_narrative__allegorical_ancient_near_east, lay_congregants_in_mainline_pews, payer,
    powerless, biographical, constrained, local).

% Would object and do object: they hold that Genesis reports real history and real science, and that the ANE reading evacuates the text. They are not in the guild's conversation, but they are organized, well funded, and institutionally independent, with their own seminaries and museums, which is why their exit is mobile rather than trapped.
narrative_ontology:constraint_stakeholder(genesis_creation_narrative__allegorical_ancient_near_east, young_earth_creationist_communities, excluded,
    organized, biographical, mobile, national).

% Read scripture in Pentecostal, Catholic, and independent African, Asian, and Latin American churches where the ANE-mythopoetic reading is rarely taught and its credentialing pipeline is largely inaccessible. They would object to being ranked as pre-critical; they are not in the room. Their exclusion is structural rather than chosen.
narrative_ontology:constraint_stakeholder(genesis_creation_narrative__allegorical_ancient_near_east, global_south_lay_readers, excluded,
    powerless, biographical, constrained, global).

% Supply the comparative corpus (Enuma Elish, Atrahasis, Egyptian cosmology) on which the reading rests. They take no position on Genesis's theological use. Their interest is in the texts, and their seat is analytical: they can enter or leave the debate without bearing its costs or collecting its gains.
narrative_ontology:constraint_stakeholder(genesis_creation_narrative__allegorical_ancient_near_east, comparative_assyriologists, observer,
    moderate, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(genesis_creation_narrative__allegorical_ancient_near_east, academic_biblical_guild).
narrative_ontology:fixing_cost_class(genesis_creation_narrative__allegorical_ancient_near_east, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Makes a very old text intelligible in its own literary idiom: it supplies shared genre categories, a comparative corpus, and a standard vocabulary so that Jewish, Catholic, Protestant, and secular readers can discuss the same text without each first having to settle a cosmology.
% TRANSFER_FUNCTION: Moves interpretive authority (the right to say what Genesis means) from congregations and lay readers to a credentialed guild, and moves the text's apparent claims about nature and history out of the scientific register into the theological-literary one. Materially it moves tuition, tithes, and academic labor into the institutions that administer the reading.
% ABSENT_VOICES: Young-earth communities and Global South lay readers would object, and the former do object loudly, but from outside the guild's credentialing conversation: they are organized elsewhere rather than seated here. Also absent are the ancient Israelite tradents themselves, whose intentions no reading can fully recover.
% DISAPPEARANCE_RATIONALE: If the reading vanished overnight, seminary curricula, ordination examinations, and a large share of academic biblical publishing would need rebuilding within a decade, and mainline denominations would lose their principal bridge between scripture and science. The rearrangement is institutional and ecclesial rather than cosmological, which is precisely what the reading claims about the text.
% FOUNDING_PROBLEM: An ancient creation account that reads like cosmology collided with post-Enlightenment natural science, and the churches needed a way to keep the text authoritative without turning it into a failed physics. A second and related problem: how to read Genesis honestly as an ancient Near Eastern document rather than as a modern one in archaic dress.
% FOUNDING_PROBLEM_CORROBORATION: Assyriologists and historians of science outside the benefiting parties corroborate both the problem and its persistence: cuneiform parallels are documented in independent philological literature, and the nineteenth-century geological controversy is public record. What is contested is whether the problem is solved. The guild attests that it is; young-earth communities attest that it is not, arguing that the ANE reading's resolution is purchased by evacuating the text's factual claims. No party outside the benefiting set attests that the reading's own authority is uncontested.
narrative_ontology:disappearance_verdict(genesis_creation_narrative__allegorical_ancient_near_east, world_rearranges).
narrative_ontology:founding_problem_status(genesis_creation_narrative__allegorical_ancient_near_east, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(genesis_creation_narrative__allegorical_ancient_near_east, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(genesis_creation_narrative__allegorical_ancient_near_east, 'none', 1).
narrative_ontology:epsilon_provenance(genesis_creation_narrative__allegorical_ancient_near_east, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(genesis_creation_narrative__allegorical_ancient_near_east_tests).
:- end_tests(genesis_creation_narrative__allegorical_ancient_near_east_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.42) is moderate because the reading's genuine service and its gatekeeping run through the same structure: the linguistic and comparative skills it transmits are real, and the authority they confer is also real and concentrated. Suppression (0.38) is institutional rather than coercive: no one is compelled to accept the reading, but employment, ordination, and publication in the institutions that matter depend on it. Theater (0.22) is low to moderate: the comparative scholarship is substantive, but a share of guild activity defends the framework's institutional position rather than advancing the reading of the text. Accessibility collapse (0.35) is low, since alternative readings remain massively available, which is why resistance (0.55) is substantial. All three measurement series share one time grid: extractiveness climbs as the reading consolidated its academic position while its ecclesiastical base narrowed; suppression requirement peaks mid-interval, when mainline institutions carried maximal gatekeeping capacity, then declines with membership. The final point of each series equals the corresponding base property.
 *
 * PERSPECTIVAL GAP:
 *   From the guild's seat the constraint is a hard-won methodological achievement: it is what allows an ancient text to be read as ancient. From the pew and from the Global South the same structure reads as a distant credentialing system that decides what their scripture means and is paid for by their giving. The engine computes these per-seat classifications from the power and exit data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The guild and the denominational bodies are declared beneficiaries: they collect interpretive authority and institutional legitimacy. In stakeholder terms the guild holds constrained exit rather than arbitrage, because its authority is bound to institutional norms, so its directionality should sit near but not at the beneficiary pole. Seminary students and pews are declared payers: they staff and fund the structure and cannot audit it. Young-earth communities and Global South readers are seated as excluded rather than as victims, because their distance from the structure means they bear its costs indirectly and can leave it; the victims declared are the agents inside the transfer. The Assyriologists are observers with analytical exit, neither collecting nor paying.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is contested, not dead, so the mandatrophy read is not the piton read: the guild's function has not obviously atrophied, and there is a concentrated capturer of its authority. The R5 mismatch test (dead origin plus world_rearranges) should not fire here. What a reader should watch instead is the divergence between the reading's stated aim, understanding the text, and the institutional functions it also performs, namely credentialing and denominational legitimation.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where exactly does the disagreement between this reading and its siblings sit, given that all three hold the same text to be authoritative?',
    'Structural comparison across the three readings: does the text adjudicate cosmology (literal_young_earth), sit in compatibility with cosmology (theistic_evolutionary), or make no cosmological claims at all (this reading)?',
    'If the disagreement is really about genre rather than authority, this reading and theistic_evolutionary differ only in emphasis and the kernel''s contested surface is narrower than a three-way split suggests; if it is about authority, the readings are structurally distinct constraints.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This is one reading of kernel genesis_creation_narrative; where the readings structurally differ').

omega_variable(
    coordination_versus_credentialing,
    'Is the guild''s authority a genuine coordination service (competence in dead languages and ancient genres is real and cannot be self-certified) or a credentialing rent?',
    'Compare lay-led and guild-led interpretive communities on accuracy of ANE genre judgments, or examine whether the guild''s conclusions change when its institutional base changes.',
    'If the authority is a genuine service, extraction is low and the constraint sits closer to rope; if it is rent, the coordination story is cover and it sits closer to snare.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_versus_credentialing, empirical, 'Whether the guild''s interpretive authority is competence or rent').

omega_variable(
    dominion_normative_loss,
    'Does removing the normative force of the dominion charge (Genesis 1:26-28) do net good or net harm?',
    'Trace downstream use: whether the deflation removes a license for exploitation or removes a resource for stewardship claims that ecology-minded communities rely on.',
    'Determines whether the reading''s decoupling counts as a coordination benefit offsetting its extraction, or as an additional cost borne by communities that used the text as a stewardship warrant.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(dominion_normative_loss, preference, 'Normative consequence of deflating the dominion metaphor').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(genesis_creation_narrative__allegorical_ancient_near_east, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gene_tr_t0, genesis_creation_narrative__allegorical_ancient_near_east, theater_ratio, 0, 0.1).
narrative_ontology:measurement_basis(gene_tr_t0, projected).
narrative_ontology:measurement(gene_tr_t6, genesis_creation_narrative__allegorical_ancient_near_east, theater_ratio, 6, 0.13).
narrative_ontology:measurement_basis(gene_tr_t6, projected).
narrative_ontology:measurement(gene_tr_t12, genesis_creation_narrative__allegorical_ancient_near_east, theater_ratio, 12, 0.16).
narrative_ontology:measurement_basis(gene_tr_t12, observed).
narrative_ontology:measurement(gene_tr_t18, genesis_creation_narrative__allegorical_ancient_near_east, theater_ratio, 18, 0.19).
narrative_ontology:measurement_basis(gene_tr_t18, observed).
narrative_ontology:measurement(gene_tr_t24, genesis_creation_narrative__allegorical_ancient_near_east, theater_ratio, 24, 0.21).
narrative_ontology:measurement_basis(gene_tr_t24, observed).
narrative_ontology:measurement(gene_tr_t30, genesis_creation_narrative__allegorical_ancient_near_east, theater_ratio, 30, 0.22).
narrative_ontology:measurement_basis(gene_tr_t30, observed).

% Extraction over time
narrative_ontology:measurement(gene_be_t0, genesis_creation_narrative__allegorical_ancient_near_east, base_extractiveness, 0, 0.3).
narrative_ontology:measurement_basis(gene_be_t0, projected).
narrative_ontology:measurement(gene_be_t6, genesis_creation_narrative__allegorical_ancient_near_east, base_extractiveness, 6, 0.33).
narrative_ontology:measurement_basis(gene_be_t6, projected).
narrative_ontology:measurement(gene_be_t12, genesis_creation_narrative__allegorical_ancient_near_east, base_extractiveness, 12, 0.37).
narrative_ontology:measurement_basis(gene_be_t12, observed).
narrative_ontology:measurement(gene_be_t18, genesis_creation_narrative__allegorical_ancient_near_east, base_extractiveness, 18, 0.4).
narrative_ontology:measurement_basis(gene_be_t18, observed).
narrative_ontology:measurement(gene_be_t24, genesis_creation_narrative__allegorical_ancient_near_east, base_extractiveness, 24, 0.41).
narrative_ontology:measurement_basis(gene_be_t24, observed).
narrative_ontology:measurement(gene_be_t30, genesis_creation_narrative__allegorical_ancient_near_east, base_extractiveness, 30, 0.42).
narrative_ontology:measurement_basis(gene_be_t30, observed).

% Suppression requirement over time
narrative_ontology:measurement(gene_su_t0, genesis_creation_narrative__allegorical_ancient_near_east, suppression_requirement, 0, 0.3).
narrative_ontology:measurement_basis(gene_su_t0, projected).
narrative_ontology:measurement(gene_su_t6, genesis_creation_narrative__allegorical_ancient_near_east, suppression_requirement, 6, 0.4).
narrative_ontology:measurement_basis(gene_su_t6, projected).
narrative_ontology:measurement(gene_su_t12, genesis_creation_narrative__allegorical_ancient_near_east, suppression_requirement, 12, 0.45).
narrative_ontology:measurement_basis(gene_su_t12, observed).
narrative_ontology:measurement(gene_su_t18, genesis_creation_narrative__allegorical_ancient_near_east, suppression_requirement, 18, 0.42).
narrative_ontology:measurement_basis(gene_su_t18, observed).
narrative_ontology:measurement(gene_su_t24, genesis_creation_narrative__allegorical_ancient_near_east, suppression_requirement, 24, 0.39).
narrative_ontology:measurement_basis(gene_su_t24, observed).
narrative_ontology:measurement(gene_su_t30, genesis_creation_narrative__allegorical_ancient_near_east, suppression_requirement, 30, 0.38).
narrative_ontology:measurement_basis(gene_su_t30, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(genesis_creation_narrative__allegorical_ancient_near_east, identity_coordination).
narrative_ontology:affects_constraint(genesis_creation_narrative__allegorical_ancient_near_east, genesis_creation_narrative__literal_young_earth).
narrative_ontology:affects_constraint(genesis_creation_narrative__allegorical_ancient_near_east, genesis_creation_narrative__theistic_evolutionary).

% DUAL FORMULATION NOTE:
% Constraint family over kernel genesis_creation_narrative. Three readings of one text: allegorical_ancient_near_east (no scientific claims; complete decoupling), literal_young_earth (adjudicative scientific authority), theistic_evolutionary (theological framework compatible with cosmology). They differ in what authority the text carries over nature, not in whether it is authoritative, so they are separate constraints with separate epsilon values linked here rather than one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
