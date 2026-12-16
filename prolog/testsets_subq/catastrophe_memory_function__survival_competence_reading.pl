% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_function__survival_competence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2025-08-23
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_function__survival_competence_reading, []).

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
 *   constraint_id: catastrophe_memory_function__survival_competence_reading
 *   human_readable: Catastrophe Memory Complex as Survival-Competence Transmission
 *   domain: religious_studies/ritual_theory/collective_memory
 *
 * SUMMARY:
 *   The commemorative complex that carries a community's catastrophe memory:
 *   the annual ritual retelling (Passover's seder as the paradigm case, with
 *   the Haggadah as its transmitted script), its embodied acts (matzah,
 *   maror, reclining, questions), and the household network that performs it.
 *   This story instantiates the survival-competence reading of the
 *   catastrophe-memory kernel: the complex's function is to transmit adaptive
 *   capacity, the competence to survive catastrophe through institutional
 *   transformation and decentralized continuity. The historical record the
 *   reading leans on: after the Second Temple's destruction the rite
 *   reorganized from a pilgrimage sacrifice into a home-and-text practice,
 *   portable across dispersion, taught by question, and repeated by every
 *   household without a center. The claim is functional, not merely memorial:
 *   memory is the medium, competence is the product.
 *
 * KEY AGENTS:
 *   - diaspora_continuity_community: primary beneficiary (organized/constrained) - collects continuity across catastrophe
 *   - household_ritual_laborers: primary payer (moderate/constrained) - bears the transmission labor and exclusion from the authority it reproduces
 *   - rabbinic_authorities: agenda setter (institutional/constrained) - administers the fixed text and collects standing from the transmission
 *   - assimilating_dissenters: payer (moderate/mobile) - bears boundary costs while retaining exit
 *   - descendant_generations: beneficiary (powerless/identity_locked) - receives competence without choosing it
 *   - survivor_transmitters: beneficiary/payer (moderate/identity_locked) - receives a form for memory and pays its burden
 *   - memory_scholars: analytical observer (analytical/analytical) - has no stake, supplies the contesting evidence
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_function__survival_competence_reading, 0.42).
domain_priors:suppression_score(catastrophe_memory_function__survival_competence_reading, 0.3).
domain_priors:theater_ratio(catastrophe_memory_function__survival_competence_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_function__survival_competence_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(catastrophe_memory_function__survival_competence_reading, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(catastrophe_memory_function__survival_competence_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_function__survival_competence_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(catastrophe_memory_function__survival_competence_reading, resistance, 0.22).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_function__survival_competence_reading, tangled_rope).
narrative_ontology:human_readable(catastrophe_memory_function__survival_competence_reading, "Catastrophe Memory Complex as Survival-Competence Transmission").
narrative_ontology:topic_domain(catastrophe_memory_function__survival_competence_reading, "religious_studies/ritual_theory/collective_memory").

domain_priors:requires_active_enforcement(catastrophe_memory_function__survival_competence_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_function__survival_competence_reading, '2d550157-fefc-480a-94b0-7d9445ceb0f4').
narrative_ontology:cs_kernel_codification('2d550157-fefc-480a-94b0-7d9445ceb0f4', fixed_text).
narrative_ontology:cs_authority_grounding('2d550157-fefc-480a-94b0-7d9445ceb0f4', lineage).
narrative_ontology:cs_interpretation_layer_present('2d550157-fefc-480a-94b0-7d9445ceb0f4').
narrative_ontology:cs_reading_relation('2d550157-fefc-480a-94b0-7d9445ceb0f4', catastrophe_memory_function__mourning_practice_reading, influences).
narrative_ontology:cs_reading_relation('2d550157-fefc-480a-94b0-7d9445ceb0f4', catastrophe_memory_function__hybrid_transformation_reading, coexists_with).
narrative_ontology:cs_axiom('2d550157-fefc-480a-94b0-7d9445ceb0f4', foundational, embodied_rehearsal_transmits_competence).
narrative_ontology:cs_axiom_status(embodied_rehearsal_transmits_competence, holdable).
narrative_ontology:cs_axiom_grounding('2d550157-fefc-480a-94b0-7d9445ceb0f4', embodied_rehearsal_transmits_competence, empirically_contingent).
narrative_ontology:cs_axiom('2d550157-fefc-480a-94b0-7d9445ceb0f4', secondary, transmission_obligation_is_generational).
narrative_ontology:cs_axiom_status(transmission_obligation_is_generational, holdable).
narrative_ontology:cs_axiom_grounding('2d550157-fefc-480a-94b0-7d9445ceb0f4', transmission_obligation_is_generational, deontological).
narrative_ontology:cs_reference_frame('2d550157-fefc-480a-94b0-7d9445ceb0f4', survival_competence_transmission).
narrative_ontology:cs_drift_state('2d550157-fefc-480a-94b0-7d9445ceb0f4', contemporary_memory_discourse, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('2d550157-fefc-480a-94b0-7d9445ceb0f4', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_function__survival_competence_reading, catastrophe_memory_function).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_function__survival_competence_reading, diaspora_continuity_community).
narrative_ontology:constraint_beneficiary(catastrophe_memory_function__survival_competence_reading, descendant_generations).
narrative_ontology:constraint_beneficiary(catastrophe_memory_function__survival_competence_reading, rabbinic_authorities).
narrative_ontology:constraint_victim(catastrophe_memory_function__survival_competence_reading, household_ritual_laborers).
narrative_ontology:constraint_victim(catastrophe_memory_function__survival_competence_reading, assimilating_dissenters).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(catastrophe_memory_function__survival_competence_reading, survivor_transmitters).
narrative_ontology:constraint_victim(catastrophe_memory_function__survival_competence_reading, survivor_transmitters).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer the ritual text and its law: they fix the order of the rite, decide what counts as proper commemoration, and adjudicate disputes over practice. Their authority is reproduced every time the rite is performed and depends on the kernel staying stable enough to interpret. They collect deference and institutional standing from the transmission, and they are bound by the same fixed text they wield.
narrative_ontology:constraint_stakeholder(catastrophe_memory_function__survival_competence_reading, rabbinic_authorities, agenda_setter,
    institutional, generational, constrained, global).

% The dispersed community that persists across catastrophes. It receives the transmitted competence: the know-how to reconstitute communal life, to remember, and to teach the next generation. It pays with the obligations the ritual imposes and the hostility its distinctiveness attracts. Its exit is assimilation, available but costly: it would trade continuity for relief.
narrative_ontology:constraint_stakeholder(catastrophe_memory_function__survival_competence_reading, diaspora_continuity_community, beneficiary,
    organized, generational, constrained, global).

% Those who do the household work of transmission: cleaning, cooking, hosting, teaching children, preparing the meal and the retelling. They are disproportionately women and elders; in traditional communities they are obligated in the core acts yet excluded from public ritual leadership. Their labor is the infrastructure the memory depends on. Exit means leaving the household practice, which is possible but carries family and membership costs.
narrative_ontology:constraint_stakeholder(catastrophe_memory_function__survival_competence_reading, household_ritual_laborers, payer,
    moderate, biographical, constrained, local).

% Those who leave or question the obligations: secular members, converts, intermarried families, dissenters. They bear the boundary costs of a rite that casts them as the 'wicked son' or as a loss to be mourned. Exit from the rite is available and often taken, but it costs membership, family standing, and the transmission itself; the community gains boundary clarity from their departure.
narrative_ontology:constraint_stakeholder(catastrophe_memory_function__survival_competence_reading, assimilating_dissenters, payer,
    moderate, biographical, mobile, national).

% The not-yet-born recipients of the transmission. They receive adaptive capacity they never chose and cannot renegotiate: the ritual's pedagogy is addressed to them ('you shall tell your children'). At the point of inheritance their exit options are nil; their identity is fused with a memory transmitted before they can consent.
narrative_ontology:constraint_stakeholder(catastrophe_memory_function__survival_competence_reading, descendant_generations, beneficiary,
    powerless, generational, identity_locked, global).

% Those who survived a catastrophe and carry its memory into the rite. They receive a form for the memory and a community to hold it; they pay with the burden of retelling and with the expectation that their loss is usable as instruction. Exit from the memory is not available: the ritual is one of the few places the catastrophe can be spoken.
narrative_ontology:constraint_stakeholder(catastrophe_memory_function__survival_competence_reading, survivor_transmitters, beneficiary,
    moderate, biographical, identity_locked, regional).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_function__survival_competence_reading, survivor_transmitters, payer).

% Historians of religion and ritual theorists. They compare communities whose commemorations persisted with those whose did not, ask whether the rite transmits competence or only identity, and trace how the ritual reorganized after catastrophes. They neither collect from the transmission nor pay its obligations; their evidence is what contests the reading.
narrative_ontology:constraint_stakeholder(catastrophe_memory_function__survival_competence_reading, memory_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_memory_function__survival_competence_reading, rabbinic_authorities).
narrative_ontology:fixing_cost_class(catastrophe_memory_function__survival_competence_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Transmits survival competence across generational discontinuity: the complex packs portable, home-based, text-anchored practices that can be enacted anywhere without a central institution, synchronizes the community annually, and teaches by question and embodied rehearsal rather than by doctrine alone.
% TRANSFER_FUNCTION: Moves adaptive know-how, identity, and memory from elders and survivors to children and descendants; moves household labor, time, and conformity from participants to the ritual complex and to the authorities who administer its text.
% ABSENT_VOICES: Communities whose commemorations did not survive (the destroyed, the assimilated), women excluded from public ritual authority, and dissenting members who appear in the text only as boundary figures. They are outside the room: the 'wicked son' passage is where their objection is answered rather than heard.
% DISAPPEARANCE_RATIONALE: If the complex vanished overnight, the annual synchronization, the home-based pedagogy, and the intergenerational network that carries the competence would all be disrupted: households would lose the grammar of commemoration and the authorities who administer it would lose their seat. Memory institutions, family narrative, and scholarship would reorganize around the gap, but the embodied transmission would attenuate.
% FOUNDING_PROBLEM: How to transmit a formative catastrophe's lessons and identity across generations and dispersions when the central institution that anchored the community is destroyed and the survivors are scattered.
% FOUNDING_PROBLEM_CORROBORATION: Attested outside the benefiting authorities by historians of religion who document the post-70 CE reorganization of Passover from Temple pilgrimage sacrifice into home-and-text ritual (a shift both rabbinic sources and non-rabbinic observers record) and by memory scholars who compare communities whose commemorations survived catastrophes with those whose did not. The community's own liturgy attests it too, but that attestation sits inside the beneficiary set.
narrative_ontology:disappearance_verdict(catastrophe_memory_function__survival_competence_reading, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_function__survival_competence_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_function__survival_competence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(catastrophe_memory_function__survival_competence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_function__survival_competence_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_function__survival_competence_reading_tests).
:- end_tests(catastrophe_memory_function__survival_competence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The interval is read as 0 = 70 CE (the post-destruction reorganization) to 100 = 2025 CE, one unit approximately 19.5 years, with measurement points at 0 (70), 20 (about 460), 40 (about 850), 60 (about 1245), 80 (about 1635), 96 (about 1947) and 100 (2025). Extractiveness is 0.42 at the end: it is the obligation, labor, and conformity the complex imposes on participants. It peaks where the community is enclosed and has no exit (0.60 at the high-medieval point) and declines where participation is voluntary. Suppression is 0.30: it is the enforcement capacity behind the obligations, rising with communal discipline in the enclosed community (0.65) and falling with emancipation and pluralism. Theater ratio rises to 0.40 as the ritual acquires commercial and memorial embellishment, though its pedagogical core remains functional; it is a symptom, not the classification test. Accessibility collapse (0.35) and resistance (0.22) are moderate-low: alternatives (assimilation, other memory carriers, reformed ritual) exist and are used, and the complex meets boundary dissent rather than open revolt. The claim is tangled_rope because I take the structure to be honest to both facts the debate usually splits: the coordination is genuine (competence is transmitted) and the extraction is real (labor, boundary enforcement, gendered authority). The reading's own framing would claim pure coordination; the authored metrics do not adopt that framing. On the receipt surface: the competence itself accrues diffusely across the community and descendants, but the organizational surplus of the transmission demonstrably lands in the authority seat, which collects standing from the labor of others, and the cost of removing the complex is prohibitive for whoever would attempt it, since removal would destroy the coordination it provides.
 *
 * PERSPECTIVAL GAP:
 *   From the authorities' seat the complex is a precious transmission to be preserved and interpreted; from the household laborers' seat the same structure is unpaid labor and exclusion from the authority the labor reproduces; from the descendants' seat it is an inherited identity that cannot be declined; from the dissenters' seat it is a boundary that costs them membership; from the survivor's seat it is both a form for unspeakable memory and an obligation to make it instructive. The engine computes these divergences from power and exit options; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries declared: the diaspora continuity community (collects persistence), descendant generations (collects competence without choosing it), and the rabbinic authorities (collects standing from the text's administration) - these sit toward the beneficiary end. Victims declared: household ritual laborers (bear the transmission labor with constrained exit, toward the target end) and assimilating dissenters (bear boundary costs but retain mobile exit, nearer the middle). Survivor transmitters sit near symmetric: they receive a form for memory and pay its burden. Memory scholars are analytical: neither cost nor benefit from the arrangement.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the memory function has outlived its problem and become theater. Two errors are possible. The apologetic error reads the rite as pure coordination: it would treat the ritual as voluntary pedagogy, miss the enforced boundary and the gendered labor, and miss that authority is collected by those who administer the text. The debunking error reads it as pure extraction: it would treat the memory as a cover story, miss that the transmitted know-how is real and used (communities do reconstitute themselves after catastrophe), and miss that participants are net beneficiaries in several seats. The tangled-rope read keeps both: the coordination function is genuine and the extraction rides on it. The founding-problem test comes out live rather than dead: catastrophe recurs and the problem of transmitting competence across discontinuity has not been solved by other means. That is what separates this from a mandatrophy - the ritual has transformed (post-70, post-Holocaust) rather than fossilized.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_selection_underdetermination,
    'Which reading of the catastrophe-memory kernel is structurally correct: mourning practice (D1/D4), survival competence (D5), or both?',
    'Compare communities whose commemorations persisted without transmitting competence with communities whose competence persisted without ritual commemoration; measure competence diffusion across generations independently of ritual participation.',
    'If the mourning reading is correct, the beneficiary set shifts from adaptive-capacity recipients to identity-maintenance recipients; if the hybrid is correct, this reading''s D5 component is one part of a compound function and the extraction attributed to the survival function alone is overstated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_selection_underdetermination, conceptual, 'Which kernel reading the evidence supports, and where the sibling readings would diverge structurally.').

omega_variable(
    competence_transfer_causality,
    'Does embodied rehearsal actually transmit survival competence, or does the correlation reflect that cohesive communities both survive and ritualize?',
    'Within-community comparison of households with high and low ritual engagement controlling for social capital; longitudinal study of descendants'' capacity to reconstruct institutions after catastrophe.',
    'If the transfer is not causal, the complex is identity maintenance wearing a survival function; the coordination benefit shrinks and the extraction is less justified.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(competence_transfer_causality, empirical, 'Causal status of the reading''s transmission claim.').

omega_variable(
    ritual_labor_distribution,
    'Is the gendered household labor of transmission a coordination cost shared for the community''s benefit, or extraction captured by others?',
    'Account for who performs the transmission labor and who receives the authority and status it produces; compare egalitarian and traditional seder structures.',
    'If it is extraction, the household laborers are stronger victims and the payer seat tilts toward the extraction pole; if it is a shared coordination cost, the tangled read weakens toward pure coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ritual_labor_distribution, preference, 'Whether the gendered labor is coordination cost or extraction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_function__survival_competence_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_function__survival_competence_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(cata_tr_t20, catastrophe_memory_function__survival_competence_reading, theater_ratio, 20, 0.16).
narrative_ontology:measurement(cata_tr_t40, catastrophe_memory_function__survival_competence_reading, theater_ratio, 40, 0.22).
narrative_ontology:measurement(cata_tr_t60, catastrophe_memory_function__survival_competence_reading, theater_ratio, 60, 0.28).
narrative_ontology:measurement(cata_tr_t80, catastrophe_memory_function__survival_competence_reading, theater_ratio, 80, 0.32).
narrative_ontology:measurement(cata_tr_t96, catastrophe_memory_function__survival_competence_reading, theater_ratio, 96, 0.3).
narrative_ontology:measurement(cata_tr_t100, catastrophe_memory_function__survival_competence_reading, theater_ratio, 100, 0.4).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_function__survival_competence_reading, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(cata_be_t20, catastrophe_memory_function__survival_competence_reading, base_extractiveness, 20, 0.5).
narrative_ontology:measurement(cata_be_t40, catastrophe_memory_function__survival_competence_reading, base_extractiveness, 40, 0.52).
narrative_ontology:measurement(cata_be_t60, catastrophe_memory_function__survival_competence_reading, base_extractiveness, 60, 0.6).
narrative_ontology:measurement(cata_be_t80, catastrophe_memory_function__survival_competence_reading, base_extractiveness, 80, 0.58).
narrative_ontology:measurement(cata_be_t96, catastrophe_memory_function__survival_competence_reading, base_extractiveness, 96, 0.55).
narrative_ontology:measurement(cata_be_t100, catastrophe_memory_function__survival_competence_reading, base_extractiveness, 100, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(cata_su_t0, catastrophe_memory_function__survival_competence_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(cata_su_t20, catastrophe_memory_function__survival_competence_reading, suppression_requirement, 20, 0.45).
narrative_ontology:measurement(cata_su_t40, catastrophe_memory_function__survival_competence_reading, suppression_requirement, 40, 0.5).
narrative_ontology:measurement(cata_su_t60, catastrophe_memory_function__survival_competence_reading, suppression_requirement, 60, 0.65).
narrative_ontology:measurement(cata_su_t80, catastrophe_memory_function__survival_competence_reading, suppression_requirement, 80, 0.6).
narrative_ontology:measurement(cata_su_t96, catastrophe_memory_function__survival_competence_reading, suppression_requirement, 96, 0.5).
narrative_ontology:measurement(cata_su_t100, catastrophe_memory_function__survival_competence_reading, suppression_requirement, 100, 0.3).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(catastrophe_memory_function__survival_competence_reading, identity_coordination).
narrative_ontology:affects_constraint(catastrophe_memory_function__survival_competence_reading, catastrophe_memory_function__mourning_practice_reading).
narrative_ontology:affects_constraint(catastrophe_memory_function__survival_competence_reading, catastrophe_memory_function__hybrid_transformation_reading).

% DUAL FORMULATION NOTE:
% The catastrophe_memory_function kernel decomposes into three readings of one standing arrangement: mourning practice (D1/D4), survival competence (D5), and hybrid transformation (D1/D4 + D5). The referent is shared; the readings differ in the function they attribute to it, and therefore in beneficiary set and in how each reading assesses extractiveness. This story is the survival-competence reading. It links to both siblings because the more established memory-maintenance claim is routinely cited as evidence for the downstream competence claim, while the hybrid reading absorbs this reading's D5 component as one half of a compound function.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
