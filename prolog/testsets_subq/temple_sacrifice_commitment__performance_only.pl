% ============================================================================
% CONSTRAINT STORY: temple_sacrifice_commitment__performance_only
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_temple_sacrifice_commitment__performance_only, []).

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
 *   constraint_id: temple_sacrifice_commitment__performance_only
 *   human_readable: Material-Instantiation Requirement of the Temple Sacrifice Commitment (performance-only reading)
 *   domain: religious_law/halakhic_tradition/commitment_system
 *
 * SUMMARY:
 *   The Temple sacrifice commitment is a kernel: one persisting
 *   covenant-command that different parties read differently. This story
 *   instantiates the performance_only reading: the command is a material act,
 *   and the study of its laws without an altar preserves the record of a
 *   defunct practice rather than occupying the commitment. The standing
 *   arrangement under contest is the study-and-commemoration system that has
 *   administered the commitment since the Temple's destruction in 70 CE:
 *   rabbinic courts, yeshivot that study the sacrificial order, synagogues
 *   that recite the additional offerings, hereditary priestly lineages,
 *   restoration societies that prepare for performance, and the custodians
 *   who control the site. Assessed by this reading's own lights, that
 *   arrangement is a dormant husk with a genuine but low-epsilon coordination
 *   function (calendar, legal transmission, communal identity) rather than a
 *   performing cult. Sibling readings of the same kernel instantiate
 *   different constraints with different extractiveness over the same
 *   referent: study_as_exercise would make the arrangement a
 *   near-zero-extractiveness rope, symbolic_transformation would make it a
 *   successful authorized replacement, and hybrid_preparatory would place it
 *   between preservation and preparation. The values differ because the
 *   readings differ, not because the topic does.
 *
 * KEY AGENTS:
 *   - rabbinic_interpretive_establishment: agenda setter (institutional/constrained) - administers the abeyance and rules on what counts as engaging the command
 *   - kohanim_lineages: hereditary payer (moderate/identity_locked) - bears a status whose service cannot be performed
 *   - diaspora_observant_communities: payer and incidental beneficiary (moderate/constrained) - carries the liturgy and the cost
 *   - temple_restoration_advocacy_institutions: organized beneficiary (organized/constrained) - prepares performance and gathers support from the wait
 *   - temple_mount_waqf_custodians: agenda setter (institutional/constrained) - holds the sanctuary and access to the site
 *   - israeli_state_and_political_authorities: agenda setter (institutional/mobile) - enforces the status quo and the ban
 *   - sacrificial_animals: excluded (powerless/trapped) - would bear the material cost of any performance
 *   - comparative_religion_scholars: analytical observer (analytical/analytical) - can attest what the benefiting parties cannot
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(temple_sacrifice_commitment__performance_only, 0.35).
domain_priors:suppression_score(temple_sacrifice_commitment__performance_only, 0.55).
domain_priors:theater_ratio(temple_sacrifice_commitment__performance_only, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(temple_sacrifice_commitment__performance_only, extractiveness, 0.35).
narrative_ontology:constraint_metric(temple_sacrifice_commitment__performance_only, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(temple_sacrifice_commitment__performance_only, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(temple_sacrifice_commitment__performance_only, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(temple_sacrifice_commitment__performance_only, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(temple_sacrifice_commitment__performance_only, piton).
narrative_ontology:human_readable(temple_sacrifice_commitment__performance_only, "Material-Instantiation Requirement of the Temple Sacrifice Commitment (performance-only reading)").
narrative_ontology:topic_domain(temple_sacrifice_commitment__performance_only, "religious_law/halakhic_tradition/commitment_system").

domain_priors:requires_active_enforcement(temple_sacrifice_commitment__performance_only).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(temple_sacrifice_commitment__performance_only, '37159c5a-7324-4f28-8627-71fefcca1c83').
narrative_ontology:cs_kernel_codification('37159c5a-7324-4f28-8627-71fefcca1c83', fixed_text).
narrative_ontology:cs_authority_grounding('37159c5a-7324-4f28-8627-71fefcca1c83', lineage).
narrative_ontology:cs_interpretation_layer_present('37159c5a-7324-4f28-8627-71fefcca1c83').
narrative_ontology:cs_reading_relation('37159c5a-7324-4f28-8627-71fefcca1c83', temple_sacrifice_commitment__study_as_exercise, forecloses).
narrative_ontology:cs_reading_relation('37159c5a-7324-4f28-8627-71fefcca1c83', temple_sacrifice_commitment__hybrid_preparatory, influences).
narrative_ontology:cs_reading_relation('37159c5a-7324-4f28-8627-71fefcca1c83', temple_sacrifice_commitment__symbolic_transformation, forecloses).
narrative_ontology:cs_axiom('37159c5a-7324-4f28-8627-71fefcca1c83', foundational, material_performance_is_the_command).
narrative_ontology:cs_axiom_status(material_performance_is_the_command, holdable).
narrative_ontology:cs_axiom_grounding('37159c5a-7324-4f28-8627-71fefcca1c83', material_performance_is_the_command, deontological).
narrative_ontology:cs_axiom('37159c5a-7324-4f28-8627-71fefcca1c83', foundational, study_is_preservation_not_occupation).
narrative_ontology:cs_axiom_status(study_is_preservation_not_occupation, holdable).
narrative_ontology:cs_axiom_grounding('37159c5a-7324-4f28-8627-71fefcca1c83', study_is_preservation_not_occupation, instrumental).
narrative_ontology:cs_reference_frame('37159c5a-7324-4f28-8627-71fefcca1c83', temple_centered_material_service).
narrative_ontology:cs_drift_state('37159c5a-7324-4f28-8627-71fefcca1c83', contemporary_post_destruction_diaspora, gap(practice_drift, severe, true)).
narrative_ontology:cs_created_at('37159c5a-7324-4f28-8627-71fefcca1c83', '').
narrative_ontology:cs_kernel_id(temple_sacrifice_commitment__performance_only, temple_sacrifice_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(temple_sacrifice_commitment__performance_only, rabbinic_interpretive_establishment).
narrative_ontology:constraint_beneficiary(temple_sacrifice_commitment__performance_only, temple_restoration_advocacy_institutions).
narrative_ontology:constraint_victim(temple_sacrifice_commitment__performance_only, kohanim_lineages).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(temple_sacrifice_commitment__performance_only, diaspora_observant_communities).
narrative_ontology:constraint_victim(temple_sacrifice_commitment__performance_only, diaspora_observant_communities).
narrative_ontology:constraint_vindicates(temple_sacrifice_commitment__performance_only, torah_study_preserves_covenant).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the legal apparatus that decides what counts as engaging the sacrifice command: it rules on the status of studying the sacrificial order, on ascent to the Temple Mount, on priestly status and marriage, and on the liturgy that commemorates the offerings. It inherits a tradition it did not design and cannot resolve: it can neither restore the cult nor declare it superseded without breaking the chain from which its authority comes. Its standing rests on many pillars beyond this commitment, so it has little concentrated stake in the abeyance continuing or ending.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__performance_only, rabbinic_interpretive_establishment, agenda_setter,
    institutional, generational, constrained, global).

% Born into hereditary priestly status, they carry extra restrictions (purity, contact with the dead, marriage rules) and receive synagogue honors, but they cannot perform the service their status exists for. The identity is not chosen and cannot be exited. They wait for a restoration they cannot bring about, and they receive deference rather than function. Some join preparation efforts; most live ordinary lives under rules that point at a service nobody can offer.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__performance_only, kohanim_lineages, payer,
    moderate, generational, identity_locked, global).

% Households that fast, mourn, recite the additional offerings, and study the sacrificial portions, funding synagogues, yeshivot, and the calendar of remembrance. They receive community, identity, and a shared rhythm, and they bear the weight of a command they cannot fulfill and of liturgies that keep the loss present. Leaving is possible but expensive: it costs the network and the identity, not only a belief.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__performance_only, diaspora_observant_communities, payer,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(temple_sacrifice_commitment__performance_only, diaspora_observant_communities, beneficiary).

% Organizations that prepare for restoration - breeding red heifers, making vessels, training priests, publishing plans of the Temple, raising funds. Their work depends on the commitment remaining unfulfilled; they gather support and purpose from its persistence and would carry the political and legal risk of any real attempt. Their voice presses the wait toward performance.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__performance_only, temple_restoration_advocacy_institutions, beneficiary,
    organized, generational, constrained, national).

% Administer the sanctuary that stands on the site and control access to the plateau. They do not take part in the sacrifice commitment's interpretation, but they hold the physical precondition of its performance. From their seat the commitment is a political threat, and concession is not theirs to make.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__performance_only, temple_mount_waqf_custodians, agenda_setter,
    institutional, generational, constrained, local).

% Enforce the status quo at the site, including restrictions on Jewish prayer and the rabbinate's ban on ascent, while balancing domestic religious constituencies and international consequences. They could change access rules more easily than any other seat, and they would bear the cost of any change. They draw legitimacy from both maintaining and restraining the commitment.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__performance_only, israeli_state_and_political_authorities, agenda_setter,
    institutional, generational, mobile, national).

% Would be the material of any fulfilled sacrifice: their lives are what performance consumes. They have no voice in the deliberation and no exit from a restored cult, and their fate is the sharpest test of what material instantiation means.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__performance_only, sacrificial_animals, excluded,
    powerless, immediate, trapped, local).

% Study the commitment from outside, comparing it with the Samaritan cult that continues on Mount Gerizim, with Christian supersessionism, and with Muslim custodianship. They have no stake in the commitment's continuation and can attest facts that the benefiting parties cannot attest about themselves.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__performance_only, comparative_religion_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(temple_sacrifice_commitment__performance_only, diffuse).
narrative_ontology:fixing_cost_class(temple_sacrifice_commitment__performance_only, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared liturgical calendar, a chain of legal transmission, priestly lineage and purity records, and a common identity across communities that cannot perform the cult; it coordinates mourning, study, mutual recognition, and the distribution of charitable and institutional resources around a remembered service.
% TRANSFER_FUNCTION: Moves time, money, deference, and identity from households and hereditary priests to the institutions that administer the memory (rabbinic courts, yeshivot, synagogues, restoration societies); it also transfers an unfulfillable obligation onto households and, in any restoration, would transfer the lives of animals and the political risk of the site onto others.
% ABSENT_VOICES: The animals that would be killed by any performance; the Muslim worshippers whose sanctuary occupies the site; the transformationist and secular Jewish voices excluded from the halakhic conversation; women defined by priestly status rules they do not set. They are absent by structure, not by accident.
% DISAPPEARANCE_RATIONALE: If the material-instantiation requirement vanished overnight and study were accepted as full occupation, the yeshivot of the sacrificial order, the hereditary privileges of the priests, the restoration societies, the mourning liturgy, and a substantial part of the rabbinic authority structure would lose their distinct rationale. The calendar of obligation would shift, and the site's custodians would face a changed political claim.
% FOUNDING_PROBLEM: How can a community remain faithful to a place-bound, material cultic covenant when the cult cannot be performed and the site is not under its control? The arrangement was built to hold the covenant through an impossible interval.
% FOUNDING_PROBLEM_CORROBORATION: Outside the benefiting institutions: historians of rabbinic Judaism document the development of study-and-prayer substitution; the priestly lineages themselves attest that their service is unperformable; the site's custodians attest that sacrifice cannot occur there. Whether the problem remains live is contested - restoration advocates attest it is live and unsolved, while those who hold study sufficient (partly the rabbinic establishment, which benefits) attest it is solved. The claim that study occupies the commitment is attested chiefly by the tradition that administers it, notably the Talmudic dictum that one who studies the offerings is as if he offered them (Menachot 110a).
narrative_ontology:disappearance_verdict(temple_sacrifice_commitment__performance_only, world_rearranges).
narrative_ontology:founding_problem_status(temple_sacrifice_commitment__performance_only, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(temple_sacrifice_commitment__performance_only, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(temple_sacrifice_commitment__performance_only, 'none', 1).
narrative_ontology:epsilon_provenance(temple_sacrifice_commitment__performance_only, 0.35, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(temple_sacrifice_commitment__performance_only_tests).
:- end_tests(temple_sacrifice_commitment__performance_only_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.35: the costs are diffuse (time, money, mourning, hereditary restriction, identity burden) and no concentrated rent is collected; the most sacred-seeming practices are maintained cheaply. The series runs on one shared time grid and shows the arc: peak raw extraction at the destruction (0.70 at 70 CE, when a command became abruptly unperformable), decline as the substitute system consolidated (0.45 by 1000), a 1967 inflection (0.45) when the site became accessible and non-performance became a live choice rather than a necessity, and 0.35 now. Suppression is 0.55: non-performance is enforced twice, externally by site custody and historically by persecution (0.90 at 70, 0.85 at 200), and internally by halakhic prohibition, which persisted after 1967 (0.65). Theater is 0.55: the commemorative liturgy (additional offerings, the Yom Kippur avodah, study of the sacrificial order) is avowedly proxy activity - its sincerity does not change that it performs a memory rather than the function; it rose from 0.05 at 70, when the cult was real, to 0.55 now. Accessibility collapse is 0.45 because reinterpretation, abandonment, secularization, and restoration all remain available; resistance is 0.35 from restoration advocates and priestly claimants. The claim is authored independently of these metrics: I claim piton (atrophied function, inertial maintenance) while the operational metrics could well compute a hybrid at the institutional seat; that divergence is the measurement, not an error.
 *
 * PERSPECTIVAL GAP:
 *   The same arrangement computes differently by seat. From the rabbinic seat it reads as custodial coordination: a tradition held faithfully through an impossible interval. From the priestly lineages it is identity-locked exclusion: restrictions without function, honor without service. From households it is a costly inheritance that also gives meaning and community. From restoration societies it is a scaffold waiting to be completed. From the sanctuary custodians it is a political threat. From the animals it is a future death sentence. The engine derives these from power and exit options; I do not adjudicate them here.
 *
 * DIRECTIONALITY LOGIC:
 *   The rabbinic establishment and restoration institutions sit nearer the beneficiary end: they collect deference, support, and meaning, and the arrangement's stability is subsidized to them. The priestly lineages sit nearest the full-target end: hereditary restrictions, no performance, identity-locked exit. Households sit near symmetric: they pay heavily and receive identity in return, so their d should land mid-range. The Waqf and Israeli authorities are institutional but not participants in the commitment - they hold the material precondition and bear political risk without collecting from the cult, so their d should not be pulled toward the target end merely because they exercise power. No directionality overrides are declared because the role and exit declarations already differentiate these seats; an override keyed only to a power atom would blur the very seats it was meant to separate.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate to offer sacrifice has outlived its performability, and the arrangement persists in a classic mandatrophic posture: the founding problem (no Temple, no cult) remains, while the institution's solution (study as occupation) is contested. Claiming piton guards against two mislabelings. Calling the whole thing a snare would treat the community's genuine identity coordination as pure extraction and would convict the custodians of the memory rather than the structure. Calling it a mountain would naturalize a historical loss as a permanent feature of the command. The reading also refuses the plain rope label: the coordination study provides is real, but on this reading it does not occupy the command. If the engine computes a more extractive type at the institutional seat because active enforcement and asymmetric burden dominate, that is a finding about the arrangement's hybrid character, not a correction of the claim.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of the sacrifice commitment is structurally correct: performance_only (study is archival), study_as_exercise (study occupies), hybrid_preparatory (study maintains suspension), or symbolic_transformation (prayer and study are authorized new instantiations)?',
    'Normative halakhic argument joined with historical evidence on what the tradition''s authorities have actually held and how the community''s practice has actually functioned; comparison with traditions that kept a material cult (Samaritans) or replaced one (Christianity, Islam).',
    'Under study_as_exercise the standing arrangement''s extractiveness would be near zero (study fully occupies it); under symbolic_transformation the material requirement would not bind and the arrangement would be a successful replacement; under performance_only it is a dormant husk with moderate extractiveness. The reading decides whether this constraint is a rope, a piton, or another type.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Sibling readings of the same kernel assign different extractiveness to the same standing arrangement.').

omega_variable(
    material_instantiation_necessity,
    'Is material instantiation a necessary condition of the sacrifice commitment, or a contingent feature of the Temple arrangement that an authorized transformation could replace?',
    'Analysis of the command''s legal form (whether the obligation attaches to the act or to the covenantal relation the act expresses), plus comparative evidence from traditions that moved from sacrifice to liturgy.',
    'If contingent, the performance_only reading is a construct rather than a limit, and the study-based arrangement is a legitimate scaffold; if necessary, the commitment stays dormant until material conditions return and the arrangement is a husk.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(material_instantiation_necessity, conceptual, 'Whether the material requirement is essential to the commitment or contingent.').

omega_variable(
    preparatory_efficacy_of_study,
    'Does the study of sacrificial law actually preserve capacity for future performance (trained priests, transmitted rules, prepared vessels) or merely commemorate?',
    'Assess the concrete output of the sacrificial-order curriculum and of restoration institutions against feasibility criteria, and compare with communities that maintain an actual cult.',
    'If preparatory, the commitment has a real coordination function and the arrangement is closer to a scaffold with lower extractiveness; if merely commemorative, the piton reading of a dormant husk is strengthened.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(preparatory_efficacy_of_study, empirical, 'Whether study prepares or commemorates.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is non-performance maintained by external coercion (site control, historical persecution, state restrictions) or by internalized halakhic norms that would persist even if the site were open?',
    'The post-1967 situation is a natural experiment: the site became accessible while the rabbinate''s prohibition persisted; survey authorities and communities, and observe behavior if permission were granted.',
    'If internalized, the suppression is carried by the community itself and the effective suppression is higher than the structural measure suggests; if external, the constraint''s persistence depends on the custodians'' enforcement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'External versus internalized suppression of performance.').

omega_variable(
    restoration_harm_valuation,
    'If the material requirement were fulfilled, who would bear the costs (animals, Muslim worshippers, priests, regional stability), and how should those costs be weighed?',
    'Empirical assessment of consequences plus ethical deliberation about animal sacrifice and about the site; comparison with existing sacrificial practice elsewhere.',
    'If restoration would be seriously harmful, the prohibition may be protective rather than extractive and the arrangement''s maintenance may be victimless; if not, the clearest cost-bearers are the identity-locked priestly lineages.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(restoration_harm_valuation, preference, 'Valuation of the costs of hypothetical restoration.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(temple_sacrifice_commitment__performance_only, 70, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(temp_tr_t70, temple_sacrifice_commitment__performance_only, theater_ratio, 70, 0.05).
narrative_ontology:measurement(temp_tr_t200, temple_sacrifice_commitment__performance_only, theater_ratio, 200, 0.2).
narrative_ontology:measurement(temp_tr_t500, temple_sacrifice_commitment__performance_only, theater_ratio, 500, 0.35).
narrative_ontology:measurement(temp_tr_t1000, temple_sacrifice_commitment__performance_only, theater_ratio, 1000, 0.45).
narrative_ontology:measurement(temp_tr_t1500, temple_sacrifice_commitment__performance_only, theater_ratio, 1500, 0.5).
narrative_ontology:measurement(temp_tr_t1800, temple_sacrifice_commitment__performance_only, theater_ratio, 1800, 0.5).
narrative_ontology:measurement(temp_tr_t1948, temple_sacrifice_commitment__performance_only, theater_ratio, 1948, 0.52).
narrative_ontology:measurement(temp_tr_t1967, temple_sacrifice_commitment__performance_only, theater_ratio, 1967, 0.58).
narrative_ontology:measurement(temp_tr_t2026, temple_sacrifice_commitment__performance_only, theater_ratio, 2026, 0.55).

% Extraction over time
narrative_ontology:measurement(temp_be_t70, temple_sacrifice_commitment__performance_only, base_extractiveness, 70, 0.7).
narrative_ontology:measurement(temp_be_t200, temple_sacrifice_commitment__performance_only, base_extractiveness, 200, 0.6).
narrative_ontology:measurement(temp_be_t500, temple_sacrifice_commitment__performance_only, base_extractiveness, 500, 0.5).
narrative_ontology:measurement(temp_be_t1000, temple_sacrifice_commitment__performance_only, base_extractiveness, 1000, 0.45).
narrative_ontology:measurement(temp_be_t1500, temple_sacrifice_commitment__performance_only, base_extractiveness, 1500, 0.48).
narrative_ontology:measurement(temp_be_t1800, temple_sacrifice_commitment__performance_only, base_extractiveness, 1800, 0.42).
narrative_ontology:measurement(temp_be_t1948, temple_sacrifice_commitment__performance_only, base_extractiveness, 1948, 0.38).
narrative_ontology:measurement(temp_be_t1967, temple_sacrifice_commitment__performance_only, base_extractiveness, 1967, 0.45).
narrative_ontology:measurement(temp_be_t2026, temple_sacrifice_commitment__performance_only, base_extractiveness, 2026, 0.35).

% Suppression requirement over time
narrative_ontology:measurement(temp_su_t70, temple_sacrifice_commitment__performance_only, suppression_requirement, 70, 0.9).
narrative_ontology:measurement(temp_su_t200, temple_sacrifice_commitment__performance_only, suppression_requirement, 200, 0.85).
narrative_ontology:measurement(temp_su_t500, temple_sacrifice_commitment__performance_only, suppression_requirement, 500, 0.75).
narrative_ontology:measurement(temp_su_t1000, temple_sacrifice_commitment__performance_only, suppression_requirement, 1000, 0.65).
narrative_ontology:measurement(temp_su_t1500, temple_sacrifice_commitment__performance_only, suppression_requirement, 1500, 0.7).
narrative_ontology:measurement(temp_su_t1800, temple_sacrifice_commitment__performance_only, suppression_requirement, 1800, 0.6).
narrative_ontology:measurement(temp_su_t1948, temple_sacrifice_commitment__performance_only, suppression_requirement, 1948, 0.6).
narrative_ontology:measurement(temp_su_t1967, temple_sacrifice_commitment__performance_only, suppression_requirement, 1967, 0.65).
narrative_ontology:measurement(temp_su_t2026, temple_sacrifice_commitment__performance_only, suppression_requirement, 2026, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(temple_sacrifice_commitment__performance_only, identity_coordination).
narrative_ontology:affects_constraint(temple_sacrifice_commitment__performance_only, temple_sacrifice_commitment__study_as_exercise).
narrative_ontology:affects_constraint(temple_sacrifice_commitment__performance_only, temple_sacrifice_commitment__hybrid_preparatory).
narrative_ontology:affects_constraint(temple_sacrifice_commitment__performance_only, temple_sacrifice_commitment__symbolic_transformation).

% DUAL FORMULATION NOTE:
% This constraint is one member of the temple_sacrifice_commitment family. All four readings share one kernel and one standing arrangement as the extractiveness referent, but they instantiate structurally distinct constraints: study_as_exercise treats study as performance (near-zero extractiveness), symbolic_transformation treats prayer and study as an authorized replacement (low extractiveness, material requirement not binding), hybrid_preparatory treats study as maintenance in suspension (intermediate), and performance_only treats study as archival (moderate extractiveness, dormant husk). They are linked rather than merged because collapsing them into one story would make extractiveness depend on which reading is used as the observable, violating epsilon-invariance.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
