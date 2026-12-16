% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_function__hybrid_transformation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_function__hybrid_transformation_reading, []).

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
    narrative_ontology:stakeholder_non_agent/2,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: catastrophe_memory_function__hybrid_transformation_reading
 *   human_readable: Passover Seder as Hybrid Catastrophe-Memory Ritual (Mourning Practice + Survival Rehearsal)
 *   domain: religious_studies/ritual_theory/collective_memory
 *
 * SUMMARY:
 *   The Passover seder is a single ritual structure carrying two
 *   distinguishable functions at once. Its commemorative elements (bitter
 *   herbs, the recitation of enslavement and flight, the obligation to see
 *   oneself as having gone out of Egypt) preserve the memory of catastrophic
 *   loss. Its performative elements (the question-and-answer form, improvised
 *   pedagogy, reclining and enacted departure) rehearse a repertoire for
 *   surviving catastrophe and for reorganizing a community around
 *   decentralized continuity. This story is one reading of the
 *   catastrophe_memory_function kernel: the hybrid_transformation_reading. It
 *   holds that the same elements do both jobs and that the ritual's
 *   persistence is explained by their coupling rather than by either alone.
 *   The sibling readings hold one mechanism to be load-bearing: the
 *   mourning_practice_reading (memory and boundary maintenance) and the
 *   survival_competence_reading (adaptive repertoire for institutional
 *   transformation). The readings share a referent and disagree about where
 *   the ritual's causal work is done; each is authored as its own constraint
 *   with its own extractiveness.
 *
 * KEY AGENTS:
 *   - rabbinic_liturgical_authority: Primary agenda-setter (institutional/constrained) - codifies the haggadah, adjudicates proper commemoration, and reproduces its standing through the ritual
 *   - diaspora_continuity_community: Primary beneficiary (organized/mobile) - receives memory continuity and the adaptive repertoire across generations
 *   - seder_participants: Primary cost-bearer and secondary beneficiary (moderate/constrained) - absorbs material and affective costs, receives memory and solidarity
 *   - descendants_of_survivors: Concentrated cost-bearer (moderate/identity_locked) - inherits a memory burden not chosen and can exit only at identity cost
 *   - secularized_members: Excluded voice (moderate/mobile) - would contest the inherited obligation but is not in the conversation
 *   - commemorated_dead: Non-agent presence (powerless/trapped) - cannot consent to how they are remembered
 *   - ritual_studies_scholars: Analytical observer (analytical/analytical) - reads the structure comparatively from outside
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_function__hybrid_transformation_reading, 0.34).
domain_priors:suppression_score(catastrophe_memory_function__hybrid_transformation_reading, 0.38).
domain_priors:theater_ratio(catastrophe_memory_function__hybrid_transformation_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_function__hybrid_transformation_reading, extractiveness, 0.34).
narrative_ontology:constraint_metric(catastrophe_memory_function__hybrid_transformation_reading, suppression_requirement, 0.38).
narrative_ontology:constraint_metric(catastrophe_memory_function__hybrid_transformation_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_function__hybrid_transformation_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(catastrophe_memory_function__hybrid_transformation_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_function__hybrid_transformation_reading, tangled_rope).
narrative_ontology:human_readable(catastrophe_memory_function__hybrid_transformation_reading, "Passover Seder as Hybrid Catastrophe-Memory Ritual (Mourning Practice + Survival Rehearsal)").
narrative_ontology:topic_domain(catastrophe_memory_function__hybrid_transformation_reading, "religious_studies/ritual_theory/collective_memory").

domain_priors:requires_active_enforcement(catastrophe_memory_function__hybrid_transformation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_function__hybrid_transformation_reading, 'ba990837-016a-4a44-a54a-15249ef1fb8a').
narrative_ontology:cs_kernel_codification('ba990837-016a-4a44-a54a-15249ef1fb8a', fixed_text).
narrative_ontology:cs_authority_grounding('ba990837-016a-4a44-a54a-15249ef1fb8a', practice).
narrative_ontology:cs_interpretation_layer_present('ba990837-016a-4a44-a54a-15249ef1fb8a').
narrative_ontology:cs_reading_relation('ba990837-016a-4a44-a54a-15249ef1fb8a', catastrophe_memory_function__mourning_practice_reading, influences).
narrative_ontology:cs_reading_relation('ba990837-016a-4a44-a54a-15249ef1fb8a', catastrophe_memory_function__survival_competence_reading, influences).
narrative_ontology:cs_axiom('ba990837-016a-4a44-a54a-15249ef1fb8a', foundational, dual_encoding_single_ritual_structure).
narrative_ontology:cs_axiom_status(dual_encoding_single_ritual_structure, holdable).
narrative_ontology:cs_axiom_grounding('ba990837-016a-4a44-a54a-15249ef1fb8a', dual_encoding_single_ritual_structure, empirically_contingent).
narrative_ontology:cs_axiom('ba990837-016a-4a44-a54a-15249ef1fb8a', secondary, enacted_rehearsal_transmits_adaptive_repertoire).
narrative_ontology:cs_axiom_status(enacted_rehearsal_transmits_adaptive_repertoire, holdable).
narrative_ontology:cs_axiom_grounding('ba990837-016a-4a44-a54a-15249ef1fb8a', enacted_rehearsal_transmits_adaptive_repertoire, instrumental).
narrative_ontology:cs_created_at('ba990837-016a-4a44-a54a-15249ef1fb8a', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_function__hybrid_transformation_reading, catastrophe_memory_function).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_function__hybrid_transformation_reading, diaspora_continuity_community).
narrative_ontology:constraint_beneficiary(catastrophe_memory_function__hybrid_transformation_reading, rabbinic_liturgical_authority).
narrative_ontology:constraint_victim(catastrophe_memory_function__hybrid_transformation_reading, seder_participants).
narrative_ontology:constraint_victim(catastrophe_memory_function__hybrid_transformation_reading, descendants_of_survivors).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(catastrophe_memory_function__hybrid_transformation_reading, seder_participants).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Codifies the haggadah, fixes the order of the seder, and adjudicates what counts as proper commemoration. Its standing is reproduced every year by the ritual's performance, so it has an interest in the script's persistence independent of any household's experience of it. It does not bear the household costs itself, though individual rabbis do as participants.
narrative_ontology:constraint_stakeholder(catastrophe_memory_function__hybrid_transformation_reading, rabbinic_liturgical_authority, agenda_setter,
    institutional, generational, constrained, global).

% The trans-generational network of families, schools, and communal institutions that receives the ritual's outputs: memory continuity, a shared calendar, and a transferable repertoire for reorganizing under pressure. It carries little of the immediate cost, which households absorb, but it would lose the most if transmission stopped, and its institutions can move between practices.
narrative_ontology:constraint_stakeholder(catastrophe_memory_function__hybrid_transformation_reading, diaspora_continuity_community, beneficiary,
    organized, generational, mobile, global).

% Households who prepare, host, and recite the seder. They bear the material costs (food, wine, time) and the affective cost of rehearsing loss, and they receive memory, solidarity, and the pedagogy of the questions. Exit is available but constrained by family expectation, and leaving means leaving a table rather than only a text.
narrative_ontology:constraint_stakeholder(catastrophe_memory_function__hybrid_transformation_reading, seder_participants, payer,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_function__hybrid_transformation_reading, seder_participants, beneficiary).

% Inherit a memory they did not choose, transmitted through family practice and the annual ritual. They carry the affective weight of commemoration, often more heavily than other households, and can leave only by accepting a break with family and communal identity. Many participate from obligation as much as from belief.
narrative_ontology:constraint_stakeholder(catastrophe_memory_function__hybrid_transformation_reading, descendants_of_survivors, payer,
    moderate, biographical, identity_locked, national).

% Have left or partly left observance. They would argue that the obligation is inherited rather than chosen and that the survival framing no longer matches their circumstances. They are not seated at the table the liturgy stages, and their objection registers mainly as absence.
narrative_ontology:constraint_stakeholder(catastrophe_memory_function__hybrid_transformation_reading, secularized_members, excluded,
    moderate, biographical, mobile, local).

% The dead whose catastrophe the ritual remembers. They cannot consent to or contest how they are represented, and they have no exit because they have no position. The liturgy speaks in their direction; the structure is built around their silence.
narrative_ontology:constraint_stakeholder(catastrophe_memory_function__hybrid_transformation_reading, commemorated_dead, excluded,
    powerless, civilizational, trapped, universal).
narrative_ontology:stakeholder_non_agent(catastrophe_memory_function__hybrid_transformation_reading, commemorated_dead).

% Compare the seder with other catastrophe commemorations and ask whether mourning and competence transmission are separable functions or one structure. They neither receive the ritual's benefits nor bear its costs; they read the arrangement from outside and their accounts are one of the few corroborating sources available to it.
narrative_ontology:constraint_stakeholder(catastrophe_memory_function__hybrid_transformation_reading, ritual_studies_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_memory_function__hybrid_transformation_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Synchronizes a dispersed community around an annual scripted retelling that reproduces shared memory, kinship obligation, and a transferable repertoire for responding to catastrophe. It addresses a trans-generational problem: carrying a founding loss and its adaptive lessons forward once the original witnesses are gone and the central institution that organized the community no longer exists.
% TRANSFER_FUNCTION: Moves memory, identity, and practical repertoire from older generations to newer ones through enactment rather than doctrine; moves legitimacy and institutional reproduction to the liturgical specialists who administer the script; moves material and affective cost onto households and, disproportionately, onto descendants of survivors.
% ABSENT_VOICES: The commemorated dead cannot consent to or contest their representation. Secularized members and exiters, who find the obligation inherited rather than chosen or the survival framing obsolete, are outside the conversation the liturgy stages. Neighboring communities with their own catastrophe commemorations are not addressed by the haggadah's frame. The absence is structural: the script's question form invites questions, but only the ones it admits.
% DISAPPEARANCE_RATIONALE: If the seder vanished overnight, the memory work would not vanish with it (historiography, family narrative, and secular commemoration carry part), but the annual, synchronized, intergenerational transmission of the adaptive repertoire would lose its main carrier. The continuity community's calendar, the liturgical authority's seat, and the households' obligations would all reorganize around successor practices. The arrangement is load-bearing, not decorative.
% FOUNDING_PROBLEM: A catastrophic founding event destroyed the institutional center and dispersed the community that carried it. How could loss-memory and the practical repertoire that enabled survival be transmitted across generations without the original witnesses and without a centralized institution?
% FOUNDING_PROBLEM_CORROBORATION: Historians of religion and ethnographic accounts of seder practice attest the post-destruction reconstitution from outside the liturgical authority's seat, and memory-studies scholarship corroborates the loss-memory function directly. Corroboration for the competence-transmission half is thinner and comes from community-continuity research that the tradition's own institutions cite but do not control. No corroboration can come from the commemorated dead, who are structurally absent; the liturgical authority's own attestation is inside the beneficiary set and is weighted accordingly.
narrative_ontology:disappearance_verdict(catastrophe_memory_function__hybrid_transformation_reading, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_function__hybrid_transformation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_function__hybrid_transformation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(catastrophe_memory_function__hybrid_transformation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_function__hybrid_transformation_reading, 0.34, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_function__hybrid_transformation_reading_tests).
:- end_tests(catastrophe_memory_function__hybrid_transformation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored at the interval's end, on the contemporary seder. Extractiveness (0.34) is moderate: the ritual imposes real material and affective costs while returning real goods, so it is neither rent collection nor free. Suppression (0.38) measures communal expectation and identity-lock rather than force - no one is compelled to attend, but exit costs identity for some seats and nothing for others, which is why the scalar sits mid-range. Theater ratio (0.30) reflects a genuine but partial performance: much of the liturgy is recited by rote and some maintenance activity defends the script's authority rather than its function, but the performative core is load-bearing. Accessibility collapse (0.42) reflects that alternatives exist (secular commemoration, other practices, exit) and are only partly foreclosed. Resistance (0.35) is reformist and secularizing pressure plus descendants' ambivalence, real but rarely a refusal to participate. All three series share one grid of six time points indexing the arc from the post-destruction reconstitution to the contemporary seder. Extraction rises monotonically as institutional overhead accumulates and the affective burden grows with the loss of direct witnesses. Suppression peaks in the era of communal coercive power and decays with emancipation and pluralization. The theater ratio peaks with haggadah standardization and declines with modern liturgical diversification.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the liturgical authority's position the structure is a coordination mechanism it administers and preserves. From households' position it is a net benefit with a real cost absorbed largely without complaint. From descendants' position it is an inherited obligation: the memory arrives before consent, and exit is available only at the price of chosen discontinuity. From the commemorated dead's position there is no position, which is the structural fact the ritual is built around. The engine derives these divergences from the declared beneficiary/victim structure and exits; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the diaspora continuity community (receives memory continuity and the adaptive repertoire without bearing the ritual's costs) and the rabbinic liturgical authority (receives legitimacy and institutional reproduction from administering the script). Costs are declared to seder participants (material and affective cost offset by real benefit, hence the secondary beneficiary role) and to descendants of survivors (the concentrated affective burden with an identity-locked exit). The derivation should put the continuity community and the authority near the beneficiary end and the descendants nearest the target end. No override is declared: the structural declarations are sufficient, and an override without a demonstrated derivation error would be a second guess rather than a correction.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is not dead, so this is not a mandatrophy case and the story is not marked resolved. What is genuinely contestable is whether the second half of the mandate has outlived its function: the repertoire transmitted by the seder was shaped for a precarity that diaspora communities no longer face in the same form, and part of the competence rehearsal is now the performance of competence rather than its exercise. The classification keeps this from collapsing either way. It does not read the ritual as pure extraction, because the coordination function is real and the beneficiaries genuine. It does not read it as pure coordination, because the affective burden is asymmetric and the authority is a real seat. The theater ratio carries the residual: 0.30 is high enough to register the rote component and low enough to say performance is not the whole of it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_structure,
    'This constraint is one reading of the catastrophe_memory_function kernel: the hybrid_transformation_reading. Where does the disagreement with the sibling readings (mourning_practice_reading, survival_competence_reading) sit, and what would each sibling change structurally?',
    'Compare the three readings'' structural declarations. The mourning sibling drops the survival-competence beneficiaries and reads the performative elements as identity maintenance; the survival sibling drops the mourning burden and reads the affective cost as incidental. Whichever mechanism is load-bearing in transmission determines which reading survives.',
    'If mourning alone is load-bearing, this constraint should be re-authored as the mourning_practice_reading with a different victim set and lower coordination benefit; if competence alone, as the survival_competence_reading. The hybrid reading survives only if both are carried by the same elements.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_committer_structure, conceptual, 'Committer structure: which mechanism is load-bearing in the single ritual structure.').

omega_variable(
    disagreement_locus_ritual_elements,
    'Is the disagreement located in the ritual''s elements (bitter herbs as mourning, the performative seder as survival rehearsal) or in the effects attributed to them?',
    'Element-by-element analysis. If the same elements serve both functions, the hybrid reading''s coupling claim is structural; if different elements serve different functions, the reading describes two co-present constraints rather than one hybrid.',
    'If the functions are carried by separable elements, this is two constraints linked by network rather than one, and the story would need decomposition under the epsilon-invariance principle.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(disagreement_locus_ritual_elements, conceptual, 'Whether the hybrid encoding is structural coupling or mere co-presence.').

omega_variable(
    competence_transmission_evidence,
    'Does the seder actually transmit adaptive competence (improvisation, decentralized continuity, institutional reorganization) or does it transmit only memory and identity?',
    'Longitudinal comparison of communities that observed the ritual and communities that did not across the same crises, plus comparison with other catastrophe-memory rituals that preserve memory without a rehearsal component.',
    'If no competence transmission is found, the survival half is performance and the reading collapses toward the mourning_practice_reading; the theater ratio would rise and the constraint would move toward a piton profile.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(competence_transmission_evidence, empirical, 'Whether the rehearsal actually transmits a repertoire or only a feeling of one.').

omega_variable(
    mourning_burden_distribution,
    'Is the affective burden of commemorating catastrophe distributed evenly across participants, or concentrated in descendants of survivors?',
    'Psychological studies of second- and third-generation descendants combined with ethnographic accounts of who does the emotional labor at the table.',
    'If the burden is concentrated while the benefits are diffuse, the extraction is asymmetric and the constraint moves toward a snare profile for that seat; if distributed, the tangled profile holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(mourning_burden_distribution, empirical, 'Whether the cost of commemoration is borne by those who inherited it.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the obligation to participate structural (communal expectation, halakhic requirement, family pressure) or internalized (identity fusion, guilt, the sense that absence would be a betrayal)?',
    'Post-exit trajectories: if suppression persists after communal enforcement is removed, the mechanism is at least partly internalized.',
    'If internalized, effective suppression is higher than the scalar measure suggests, since the participant carries the constraint after leaving the table.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression in an inherited obligation.').

omega_variable(
    generalizability_beyond_passover,
    'Is the dual encoding (mourning plus competence) a structural feature of this ritual only, or of catastrophe-memory rituals generally?',
    'Comparative ritual analysis across other catastrophe commemorations that combine memorial elements with enacted rehearsal.',
    'If general, the kernel''s scope is broader than one tradition and this constraint''s extractiveness is typical rather than exceptional; if unique, the reading depends on tradition-specific features and its transfer to siblings is weak.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(generalizability_beyond_passover, empirical, 'Scope of the hybrid encoding claim beyond one tradition.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_function__hybrid_transformation_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_function__hybrid_transformation_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(cata_tr_t20, catastrophe_memory_function__hybrid_transformation_reading, theater_ratio, 20, 0.26).
narrative_ontology:measurement(cata_tr_t40, catastrophe_memory_function__hybrid_transformation_reading, theater_ratio, 40, 0.34).
narrative_ontology:measurement(cata_tr_t60, catastrophe_memory_function__hybrid_transformation_reading, theater_ratio, 60, 0.38).
narrative_ontology:measurement(cata_tr_t80, catastrophe_memory_function__hybrid_transformation_reading, theater_ratio, 80, 0.34).
narrative_ontology:measurement(cata_tr_t100, catastrophe_memory_function__hybrid_transformation_reading, theater_ratio, 100, 0.3).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_function__hybrid_transformation_reading, base_extractiveness, 0, 0.2).
narrative_ontology:measurement(cata_be_t20, catastrophe_memory_function__hybrid_transformation_reading, base_extractiveness, 20, 0.23).
narrative_ontology:measurement(cata_be_t40, catastrophe_memory_function__hybrid_transformation_reading, base_extractiveness, 40, 0.26).
narrative_ontology:measurement(cata_be_t60, catastrophe_memory_function__hybrid_transformation_reading, base_extractiveness, 60, 0.29).
narrative_ontology:measurement(cata_be_t80, catastrophe_memory_function__hybrid_transformation_reading, base_extractiveness, 80, 0.32).
narrative_ontology:measurement(cata_be_t100, catastrophe_memory_function__hybrid_transformation_reading, base_extractiveness, 100, 0.34).

% Suppression requirement over time
narrative_ontology:measurement(cata_su_t0, catastrophe_memory_function__hybrid_transformation_reading, suppression_requirement, 0, 0.42).
narrative_ontology:measurement(cata_su_t20, catastrophe_memory_function__hybrid_transformation_reading, suppression_requirement, 20, 0.55).
narrative_ontology:measurement(cata_su_t40, catastrophe_memory_function__hybrid_transformation_reading, suppression_requirement, 40, 0.6).
narrative_ontology:measurement(cata_su_t60, catastrophe_memory_function__hybrid_transformation_reading, suppression_requirement, 60, 0.52).
narrative_ontology:measurement(cata_su_t80, catastrophe_memory_function__hybrid_transformation_reading, suppression_requirement, 80, 0.42).
narrative_ontology:measurement(cata_su_t100, catastrophe_memory_function__hybrid_transformation_reading, suppression_requirement, 100, 0.38).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(catastrophe_memory_function__hybrid_transformation_reading, identity_coordination).
narrative_ontology:affects_constraint(catastrophe_memory_function__hybrid_transformation_reading, catastrophe_memory_function__mourning_practice_reading).
narrative_ontology:affects_constraint(catastrophe_memory_function__hybrid_transformation_reading, catastrophe_memory_function__survival_competence_reading).

% DUAL FORMULATION NOTE:
% The kernel catastrophe_memory_function decomposes into three readings of one commitment: mourning_practice_reading, survival_competence_reading, and hybrid_transformation_reading. They share a referent (the ritual's memory-transmission function) and differ in which mechanism is load-bearing, so their extractiveness values differ by construction. This story asserts the coupling: the same elements perform both functions.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
