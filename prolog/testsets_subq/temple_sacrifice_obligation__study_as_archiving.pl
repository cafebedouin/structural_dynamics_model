% ============================================================================
% CONSTRAINT STORY: temple_sacrifice_obligation__study_as_archiving
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_temple_sacrifice_obligation__study_as_archiving, []).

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
 *   constraint_id: temple_sacrifice_obligation__study_as_archiving
 *   human_readable: Sacrificial Obligation Kept Binding but Unperformed (Study as Archiving)
 *   domain: religious/halakhic/commitment-system
 *
 * SUMMARY:
 *   The Jerusalem Temple's destruction in 70 CE ended the sacrificial service
 *   that the Torah commands, but not the command. This constraint is the
 *   halakhic arrangement that keeps the obligation binding while making its
 *   performance impossible, and that channels the community's engagement into
 *   the study and transmission of the sacrificial corpus. This story
 *   instantiates one reading of the temple_sacrifice_obligation kernel:
 *   study_as_archiving, on which study preserves knowledge for a future
 *   restoration but does not discharge the obligation, so the entire
 *   post-Temple interval is non-compliance. The sibling readings are not part
 *   of this constraint: study_as_occupation (study is legitimate occupation
 *   and counts as fulfillment) and messianic_suspension (the obligation is
 *   suspended, neither fulfilled nor violated, pending messianic
 *   restoration). The reading is what makes the victim structure legible: the
 *   unfulfilled command stands outstanding and the commanded community
 *   carries an unpayable debt.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(temple_sacrifice_obligation__study_as_archiving, 0.45).
domain_priors:suppression_score(temple_sacrifice_obligation__study_as_archiving, 0.5).
domain_priors:theater_ratio(temple_sacrifice_obligation__study_as_archiving, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__study_as_archiving, extractiveness, 0.45).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__study_as_archiving, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__study_as_archiving, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__study_as_archiving, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__study_as_archiving, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(temple_sacrifice_obligation__study_as_archiving, tangled_rope).
narrative_ontology:human_readable(temple_sacrifice_obligation__study_as_archiving, "Sacrificial Obligation Kept Binding but Unperformed (Study as Archiving)").
narrative_ontology:topic_domain(temple_sacrifice_obligation__study_as_archiving, "religious/halakhic/commitment-system").

domain_priors:requires_active_enforcement(temple_sacrifice_obligation__study_as_archiving).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(temple_sacrifice_obligation__study_as_archiving, 'd9b4301d-fd3d-4077-918b-d48f353ba4f5').
narrative_ontology:cs_kernel_codification('d9b4301d-fd3d-4077-918b-d48f353ba4f5', fixed_text).
narrative_ontology:cs_authority_grounding('d9b4301d-fd3d-4077-918b-d48f353ba4f5', lineage).
narrative_ontology:cs_interpretation_layer_present('d9b4301d-fd3d-4077-918b-d48f353ba4f5').
narrative_ontology:cs_reading_relation('d9b4301d-fd3d-4077-918b-d48f353ba4f5', temple_sacrifice_obligation__study_as_occupation, forecloses).
narrative_ontology:cs_reading_relation('d9b4301d-fd3d-4077-918b-d48f353ba4f5', temple_sacrifice_obligation__messianic_suspension, coexists_with).
narrative_ontology:cs_axiom('d9b4301d-fd3d-4077-918b-d48f353ba4f5', foundational, study_preserves_without_discharging).
narrative_ontology:cs_axiom_status(study_preserves_without_discharging, holdable).
narrative_ontology:cs_axiom_grounding('d9b4301d-fd3d-4077-918b-d48f353ba4f5', study_preserves_without_discharging, deontological).
narrative_ontology:cs_axiom('d9b4301d-fd3d-4077-918b-d48f353ba4f5', foundational, obligation_outlasts_capacity_to_perform).
narrative_ontology:cs_axiom_status(obligation_outlasts_capacity_to_perform, holdable).
narrative_ontology:cs_axiom_grounding('d9b4301d-fd3d-4077-918b-d48f353ba4f5', obligation_outlasts_capacity_to_perform, theological).
narrative_ontology:cs_axiom('d9b4301d-fd3d-4077-918b-d48f353ba4f5', secondary, priestly_prerogative_over_sacrificial_law).
narrative_ontology:cs_axiom_status(priestly_prerogative_over_sacrificial_law, overridden).
narrative_ontology:cs_axiom_grounding('d9b4301d-fd3d-4077-918b-d48f353ba4f5', priestly_prerogative_over_sacrificial_law, conventional).
narrative_ontology:cs_reference_frame('d9b4301d-fd3d-4077-918b-d48f353ba4f5', sacrificial_order_in_force).
narrative_ontology:cs_drift_state('d9b4301d-fd3d-4077-918b-d48f353ba4f5', post_destruction_diaspora, gap(practice_drift, severe, true)).
narrative_ontology:cs_created_at('d9b4301d-fd3d-4077-918b-d48f353ba4f5', '').
narrative_ontology:cs_kernel_id(temple_sacrifice_obligation__study_as_archiving, temple_sacrifice_obligation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(temple_sacrifice_obligation__study_as_archiving, rabbinic_halakhic_authority).
narrative_ontology:constraint_beneficiary(temple_sacrifice_obligation__study_as_archiving, kodashim_study_academies).
narrative_ontology:constraint_victim(temple_sacrifice_obligation__study_as_archiving, unfulfilled_divine_command).
narrative_ontology:constraint_victim(temple_sacrifice_obligation__study_as_archiving, commanded_community_under_obligation).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interprets and administers the sacrificial laws after the Temple's destruction: rules on whether the obligation remains in force, regulates who may study the orders of sacrifice and how, and maintains the liturgy that recites the offerings. Its standing rests on being the authorized link in a chain of transmission that keeps a command alive that no one can perform. It claims the power to suspend practice but not the obligation itself.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__study_as_archiving, rabbinic_halakhic_authority, agenda_setter,
    institutional, generational, constrained, global).

% House the specialists who memorize, debate, and transmit the laws of sacrifice; they receive students, donations, and communal prestige in proportion to how seriously the community takes the unperformed obligation. Their product is preserved expertise and a credentialed class of experts in a service that has not been performed for nearly two millennia.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__study_as_archiving, kodashim_study_academies, beneficiary,
    organized, biographical, constrained, regional).

% Bears the obligation without the means to discharge it. Funds the study houses and the authority, recites the offerings in prayer, observes mourning for the Temple, and lives with the claim that the central act of its law remains undone. Exit is available (secularization, conversion, joining a sect) but costly in family, community, and identity terms.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__study_as_archiving, commanded_community_under_obligation, payer,
    moderate, generational, constrained, global).

% The obligation itself, standing unperformed. It is what the authority declares binding and what study preserves; it has no agency, no exit, and no way to be discharged except by the act that cannot be performed. Every year of non-performance is a year in which it remains outstanding.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__study_as_archiving, unfulfilled_divine_command, payer,
    powerless, civilizational, trapped, universal).
narrative_ontology:stakeholder_non_agent(temple_sacrifice_obligation__study_as_archiving, unfulfilled_divine_command).

% Hereditary priests whose service the obligation commands. They observe purity disciplines, confer the priestly blessing, and preside at redemptions, but are barred from the service itself. The authority to rule on the obligation belongs to the interpreters rather than to them; they would perform tomorrow if the Temple stood.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__study_as_archiving, temple_priesthood_lineages, excluded,
    moderate, generational, constrained, regional).

% Prepare vessels, train priests, and press for ascent to the Temple Mount and the resumption of offerings. They are held back both by the halakhic authority, which forbids ascent and offering, and by the state, which enforces a status quo on the site. They argue that non-performance is now a choice rather than an impossibility.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__study_as_archiving, temple_restoration_activists, excluded,
    moderate, biographical, constrained, national).

% Study the arrangement historically: how the rabbinic class inherited authority from the priests, how the sacrificial corpus was redacted, and how the claim of binding obligation functions socially. They take no position in the halakhic dispute but supply the external evidence by which the founding problem's status can be assessed.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__study_as_archiving, critical_scholars_of_religion, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(temple_sacrifice_obligation__study_as_archiving, rabbinic_halakhic_authority).
narrative_ontology:fixing_cost_class(temple_sacrifice_obligation__study_as_archiving, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Preserves a technical legal corpus, a priesthood's genealogical records, and a shared normative framework across a dispersed community that has no central cult, so that a future restoration would have something to restore to.
% TRANSFER_FUNCTION: Moves labor, donations, deference, and educational resources from the commanded community to the authority structure and the study academies, which return rulings, liturgy, and transmitted expertise.
% ABSENT_VOICES: Priestly lineages whose office is dormant, restorationist activists who argue the service could resume, sectarian and Karaite dissenters who deny that the obligation survives the destruction, and women excluded from the study houses that carry the archival function. Each would contest either the impossibility or the authority's monopoly on interpreting it.
% DISAPPEARANCE_RATIONALE: If the claim that study preserves a binding obligation vanished overnight, the study houses of Kodashim would lose their warrant, the authority would lose a central source of legitimacy, the liturgy would lose the offering recitations, priestly purity observances would lose their rationale, and restorationist movements would lose the object they contest. The community's identity practices would reorganize around something else.
% FOUNDING_PROBLEM: The central act of the law became impossible when the Temple was destroyed, but the law was not repealed: how could the community remain obligated, transmit the knowledge needed for restoration, and live without performing what it believed it owed?
% FOUNDING_PROBLEM_CORROBORATION: The command itself and the record of actual service (biblical legislation, Josephus, archaeological remains) attest the problem's origin from outside the benefiting parties. Whether the problem is still live is attested mainly by the authority and the academies that benefit from it; sectarian opponents, secularized descendants, and critical scholars attest that it is dead or transformed, and restorationist activists attest that it is live but wrongly postponed. No party outside the benefiting structure sees it exactly as the authority does.
narrative_ontology:disappearance_verdict(temple_sacrifice_obligation__study_as_archiving, world_rearranges).
narrative_ontology:founding_problem_status(temple_sacrifice_obligation__study_as_archiving, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(temple_sacrifice_obligation__study_as_archiving, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(temple_sacrifice_obligation__study_as_archiving, 'none', 1).
narrative_ontology:epsilon_provenance(temple_sacrifice_obligation__study_as_archiving, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(temple_sacrifice_obligation__study_as_archiving_tests).
:- end_tests(temple_sacrifice_obligation__study_as_archiving_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.45): the arrangement does genuine preservative work (the corpus, the genealogies, the expertise), but it also directs the community's material and deferential resources toward a class whose product cannot complete the task it is warranted by. Suppression is 0.5: physical coercion is not the mechanism, but the object of the obligation is unavailable and the authority closes interpretive exits (it rules on who may ascend the Mount, whether offerings may be brought, and whether the obligation is suspended). Theater is 0.4: the liturgical recitation of the offerings and the maintenance of priestly purity without a purification apparatus are performative, while the textual study is functional preservation. Accessibility collapse is 0.6: alternatives (prayer as substitute, sectarian observance, secularization, conversion) persisted throughout, so the constraint never fully closed the field. Resistance is 0.4: Karaite and other sectarians, secularizing movements, and internal dissent over the binding status all pressed against it. The measurement series runs on a single shared grid; extraction and theater rise as the diaspora consolidates and fall back with emancipation, while suppression tracks the authority's enforcement capacity.
 *
 * PERSPECTIVAL GAP:
 *   From the authority's seat the arrangement is law-preservation under duress: the obligation is real and the study is the only responsible thing to do with it. From the community's seat it is an unending debt financed by its own labor. From the priests' seat it is a displacement: the service is theirs by descent and the ruling is not. From the restorationists' seat the non-performance is a choice dressed as necessity, since the Temple Mount is under Jewish sovereignty and both the state and the rabbinate forbid the act. From the scholars' seat it is a case study in how a legal class inherits a cult. The engine computes these divergences from the structural data; this commentary does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The authority structure is the beneficiary seat: it sets the rules, holds the interpretive monopoly, and converts the obligation's persistence into institutional authority; its d sits near the beneficiary end despite its being bound by the kernel. The study academies likewise benefit: they receive the donations, the students, and the prestige. The commanded community is the target: it pays the material and identity costs and cannot discharge the debt; its exit is constrained rather than trapped because apostasy, conversion, and secularization are real options, though costly. The unfulfilled divine command is authored as a non-agent: it stands in the victim set as the referent of the non-performance, but because it has no agency it should not feed directionality as if it collected or paid; the omega non_agent_victim_standing records this. The priesthood is excluded from the interpretive seat: it holds the hereditary office but not the authority. The scholars are analytical.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is contested rather than dead: the authority attests it is live (the obligation is owed and restoration is expected), while sectarians, secularized descendants, and critical scholars attest it is dead or transformed. If it were dead and the world would rearrange anyway, the (dead, world_rearranges) mismatch would flag capture or zombie maintenance. The piton risk is real but not established: there are concentrated beneficiaries (the authority and the academies) who profit from the arrangement, which is why it is authored as a tangled rope rather than a piton. What prevents the pure-extraction reading is that the preserved corpus is a genuine coordination good, not only a cover: the community that funds it also uses it for identity, liturgy, and continuity.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_selection,
    'Which reading of the temple_sacrifice_obligation kernel is structurally correct: study as occupation (fulfillment), messianic suspension (no culpability), or study as archiving (binding and unperformed)?',
    'Comparative analysis of the readings'' halakhic sources and of what the community actually does: whether the tradition treats the study as discharging the obligation (Menachot 110a, ''as if he offered''), as suspended (the oaths and the messianic horizon), or as preservation only (the retention of the sacrificial corpus and the mourning for the Temple).',
    'Under study_as_occupation the victim set empties and the study institutions become the primary seat of directionality toward fulfillment; under messianic_suspension the community is not a payer but a beneficiary of relief; under this reading the community and the unfulfilled command are victims for the whole interval.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_selection, conceptual, 'This story instantiates only the study_as_archiving reading; sibling readings would change the victim set and the directionality of the study institutions.').

omega_variable(
    non_agent_victim_standing,
    'Can the unfulfilled divine command count as a victim, or is the commanded community the only cost-bearer?',
    'A stated rule for non-agent entries in beneficiary/victim derivation, applied consistently across stories that name abstract goods or commands as victims.',
    'If non-agent victims are excluded, the victim set collapses to the commanded community, the extractiveness attributed to the authority rises, and the seat classifications shift toward a pure capture reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(non_agent_victim_standing, conceptual, 'Whether a divine command with no agency can bear the payer role.').

omega_variable(
    archival_efficacy,
    'Does the preserved corpus actually enable restoration, or does the archival rationale legitimate a study economy that would function the same either way?',
    'Counterfactual assessment: whether the transmitted law, genealogies, and technical expertise could support functioning service if the Temple were rebuilt, compared with communities that never stopped performing (the Samaritans on Mount Gerizim).',
    'If the archival function is weak, the theater ratio is understated and the constraint moves toward piton (inertial maintenance) or snare (capture by the study institutions).',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(archival_efficacy, empirical, 'Whether study-as-archiving is a real preservative function or a rationalization.').

omega_variable(
    binding_status_vs_suspension,
    'Is the obligation in force during the interval (making every year non-compliance) or suspended (making the interval guiltless)?',
    'Halakhic analysis of the post-destruction status of the offerings: the effect of the oaths, the practice of confessing the unoffered sacrifices, and the authority''s explicit rulings on whether the obligation is owed or merely remembered.',
    'Determines whether the commanded community is a victim of extraction or a beneficiary of relief, and whether the constraint''s extractiveness is borne as debt or as comfort.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(binding_status_vs_suspension, conceptual, 'Whether the interval is non-compliance or suspension.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(temple_sacrifice_obligation__study_as_archiving, 70, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(temp_tr_t70, temple_sacrifice_obligation__study_as_archiving, theater_ratio, 70, 0.15).
narrative_ontology:measurement(temp_tr_t300, temple_sacrifice_obligation__study_as_archiving, theater_ratio, 300, 0.22).
narrative_ontology:measurement(temp_tr_t500, temple_sacrifice_obligation__study_as_archiving, theater_ratio, 500, 0.28).
narrative_ontology:measurement(temp_tr_t1000, temple_sacrifice_obligation__study_as_archiving, theater_ratio, 1000, 0.34).
narrative_ontology:measurement(temp_tr_t1500, temple_sacrifice_obligation__study_as_archiving, theater_ratio, 1500, 0.4).
narrative_ontology:measurement(temp_tr_t1800, temple_sacrifice_obligation__study_as_archiving, theater_ratio, 1800, 0.42).
narrative_ontology:measurement(temp_tr_t1948, temple_sacrifice_obligation__study_as_archiving, theater_ratio, 1948, 0.4).
narrative_ontology:measurement(temp_tr_t2026, temple_sacrifice_obligation__study_as_archiving, theater_ratio, 2026, 0.4).

% Extraction over time
narrative_ontology:measurement(temp_be_t70, temple_sacrifice_obligation__study_as_archiving, base_extractiveness, 70, 0.3).
narrative_ontology:measurement(temp_be_t300, temple_sacrifice_obligation__study_as_archiving, base_extractiveness, 300, 0.38).
narrative_ontology:measurement(temp_be_t500, temple_sacrifice_obligation__study_as_archiving, base_extractiveness, 500, 0.44).
narrative_ontology:measurement(temp_be_t1000, temple_sacrifice_obligation__study_as_archiving, base_extractiveness, 1000, 0.5).
narrative_ontology:measurement(temp_be_t1500, temple_sacrifice_obligation__study_as_archiving, base_extractiveness, 1500, 0.52).
narrative_ontology:measurement(temp_be_t1800, temple_sacrifice_obligation__study_as_archiving, base_extractiveness, 1800, 0.5).
narrative_ontology:measurement(temp_be_t1948, temple_sacrifice_obligation__study_as_archiving, base_extractiveness, 1948, 0.46).
narrative_ontology:measurement(temp_be_t2026, temple_sacrifice_obligation__study_as_archiving, base_extractiveness, 2026, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(temp_su_t70, temple_sacrifice_obligation__study_as_archiving, suppression_requirement, 70, 0.3).
narrative_ontology:measurement(temp_su_t300, temple_sacrifice_obligation__study_as_archiving, suppression_requirement, 300, 0.45).
narrative_ontology:measurement(temp_su_t500, temple_sacrifice_obligation__study_as_archiving, suppression_requirement, 500, 0.55).
narrative_ontology:measurement(temp_su_t1000, temple_sacrifice_obligation__study_as_archiving, suppression_requirement, 1000, 0.6).
narrative_ontology:measurement(temp_su_t1500, temple_sacrifice_obligation__study_as_archiving, suppression_requirement, 1500, 0.6).
narrative_ontology:measurement(temp_su_t1800, temple_sacrifice_obligation__study_as_archiving, suppression_requirement, 1800, 0.55).
narrative_ontology:measurement(temp_su_t1948, temple_sacrifice_obligation__study_as_archiving, suppression_requirement, 1948, 0.45).
narrative_ontology:measurement(temp_su_t2026, temple_sacrifice_obligation__study_as_archiving, suppression_requirement, 2026, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(temple_sacrifice_obligation__study_as_archiving, identity_coordination).
narrative_ontology:affects_constraint(temple_sacrifice_obligation__study_as_archiving, temple_sacrifice_obligation__study_as_occupation).
narrative_ontology:affects_constraint(temple_sacrifice_obligation__study_as_archiving, temple_sacrifice_obligation__messianic_suspension).

% DUAL FORMULATION NOTE:
% Kernel family decomposition of temple_sacrifice_obligation: study_as_occupation reads study as legitimate occupation and fulfillment; messianic_suspension reads the obligation as suspended rather than violated; study_as_archiving (this story) reads study as preservation only, with the obligation binding and unperformed throughout. The readings differ in epsilon because they assign different victim sets and different directionality to the study institutions: under occupation the community is not a victim at all, under suspension the non-performance is not culpable, and under archiving the entire interval is non-compliance.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
