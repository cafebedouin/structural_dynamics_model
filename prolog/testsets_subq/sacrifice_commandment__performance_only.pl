% ============================================================================
% CONSTRAINT STORY: sacrifice_commandment__performance_only
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_sacrifice_commandment__performance_only, []).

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
 *   constraint_id: sacrifice_commandment__performance_only
 *   human_readable: Suspension of the Sacrifice Commandment under the Performance-Only Reading
 *   domain: religious/legal/commitment_system
 *
 * SUMMARY:
 *   This story is one reading of the sacrifice-commandment kernel: the
 *   reading that the commandment requires physical performance at the Temple,
 *   and that without the Temple it is suspended rather than fulfilled by
 *   study, prayer, or preservation. The standing arrangement under contest is
 *   the long study regime built around the sacrificial corpus - yeshivot,
 *   kollels, restoration institutes, priestly genealogies, and a liturgical
 *   calendar that recites what cannot be offered. Under this reading that
 *   regime is both a real coordination achievement and a real extraction: it
 *   preserves an entire legal-technical world and a community's identity,
 *   while directing a large share of scholarly attention and communal
 *   resources toward acts no one can perform. The constraint is claimed as
 *   tangled rope - genuine coordination fused with asymmetric extraction,
 *   held in place by active institutional enforcement - and the metrics are
 *   authored separately from that claim.
 *
 * KEY AGENTS:
 *   - rabbinic_decisors: agenda setter (institutional/constrained) - administers the suspension classification
 *   - kodashim_scholars: primary payer (moderate/identity_locked) - attention consumed, status received
 *   - temple_restoration_institutes: beneficiary (organized/constrained) - warranted by the performance-only premise
 *   - observant_households: beneficiary and payer (organized/constrained) - funds the apparatus, receives identity
 *   - kohanim_priestly_lineages: excluded (powerless/constrained) - the performers with no function
 *   - women_of_obligated_community: excluded (powerless/constrained) - obligated without authority
 *   - temple_mount_custodians: excluded (institutional/constrained) - de facto veto over the only site
 *   - academic_scholars_of_rabbinics: observer (analytical/analytical) - sees the institutional record from outside
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(sacrifice_commandment__performance_only, 0.66).
domain_priors:suppression_score(sacrifice_commandment__performance_only, 0.5).
domain_priors:theater_ratio(sacrifice_commandment__performance_only, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(sacrifice_commandment__performance_only, extractiveness, 0.66).
narrative_ontology:constraint_metric(sacrifice_commandment__performance_only, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(sacrifice_commandment__performance_only, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(sacrifice_commandment__performance_only, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(sacrifice_commandment__performance_only, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(sacrifice_commandment__performance_only, tangled_rope).
narrative_ontology:human_readable(sacrifice_commandment__performance_only, "Suspension of the Sacrifice Commandment under the Performance-Only Reading").
narrative_ontology:topic_domain(sacrifice_commandment__performance_only, "religious/legal/commitment_system").

domain_priors:requires_active_enforcement(sacrifice_commandment__performance_only).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(sacrifice_commandment__performance_only, 'dc982ce7-39bc-492f-894b-f6ef27b5d3b7').
narrative_ontology:cs_kernel_codification('dc982ce7-39bc-492f-894b-f6ef27b5d3b7', fixed_text).
narrative_ontology:cs_authority_grounding('dc982ce7-39bc-492f-894b-f6ef27b5d3b7', lineage).
narrative_ontology:cs_interpretation_layer_present('dc982ce7-39bc-492f-894b-f6ef27b5d3b7').
narrative_ontology:cs_reading_relation('dc982ce7-39bc-492f-894b-f6ef27b5d3b7', sacrifice_commandment__study_as_performance, forecloses).
narrative_ontology:cs_reading_relation('dc982ce7-39bc-492f-894b-f6ef27b5d3b7', sacrifice_commandment__archive_maintenance, influences).
narrative_ontology:cs_axiom('dc982ce7-39bc-492f-894b-f6ef27b5d3b7', foundational, physical_performance_is_the_appointed_fulfillment).
narrative_ontology:cs_axiom_status(physical_performance_is_the_appointed_fulfillment, holdable).
narrative_ontology:cs_axiom_grounding('dc982ce7-39bc-492f-894b-f6ef27b5d3b7', physical_performance_is_the_appointed_fulfillment, theological).
narrative_ontology:cs_axiom('dc982ce7-39bc-492f-894b-f6ef27b5d3b7', secondary, suspension_retains_obligation_without_fulfillment).
narrative_ontology:cs_axiom_status(suspension_retains_obligation_without_fulfillment, holdable).
narrative_ontology:cs_axiom_grounding('dc982ce7-39bc-492f-894b-f6ef27b5d3b7', suspension_retains_obligation_without_fulfillment, conventional).
narrative_ontology:cs_reference_frame('dc982ce7-39bc-492f-894b-f6ef27b5d3b7', temple_performance_as_sole_fulfillment).
narrative_ontology:cs_drift_state('dc982ce7-39bc-492f-894b-f6ef27b5d3b7', contemporary_post_destruction, gap(practice_drift, severe, true)).
narrative_ontology:cs_created_at('dc982ce7-39bc-492f-894b-f6ef27b5d3b7', '').
narrative_ontology:cs_kernel_id(sacrifice_commandment__performance_only, sacrifice_commandment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(sacrifice_commandment__performance_only, temple_restoration_institutes).
narrative_ontology:constraint_beneficiary(sacrifice_commandment__performance_only, observant_households).
narrative_ontology:constraint_victim(sacrifice_commandment__performance_only, kodashim_scholars).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(sacrifice_commandment__performance_only, kodashim_scholars).
narrative_ontology:constraint_victim(sacrifice_commandment__performance_only, observant_households).
narrative_ontology:constraint_vindicates(sacrifice_commandment__performance_only, suspension_retains_obligation_without_fulfillment).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Rule on whether the sacrificial commandments are obligatory, suspended, or void, and administer the boundary between what must be done now and what waits for the Temple. Their authority is constituted by the transmitted tradition they interpret, so leaving the role means ceasing to be who they are. They set the agenda for what the community studies, funds, and recites.
narrative_ontology:constraint_stakeholder(sacrifice_commandment__performance_only, rabbinic_decisors, agenda_setter,
    institutional, generational, constrained, global).

% Spend years mastering the tractates of sacrificial law, the order of the offerings, and the disqualifications of a cult they cannot perform. The community supports them; the study confers stipend, status, and a vocational identity they would have to abandon wholesale to leave. Their labor does not discharge the obligation of the sacrifice commandment itself.
narrative_ontology:constraint_stakeholder(sacrifice_commandment__performance_only, kodashim_scholars, payer,
    moderate, biographical, identity_locked, regional).
narrative_ontology:stakeholder_secondary_role(sacrifice_commandment__performance_only, kodashim_scholars, beneficiary).

% Reconstruct priestly garments, temple vessels, genealogical lists, and training for the day performance becomes possible. The premise that only performance fulfills the commandment is the warrant for their work. Access to the only site is controlled by others, so their mission is blocked while their institutional existence depends on the block remaining a live problem.
narrative_ontology:constraint_stakeholder(sacrifice_commandment__performance_only, temple_restoration_institutes, beneficiary,
    organized, generational, constrained, national).

% Fund the study institutions and the restoration projects through tithes, tuition, and donations, and receive in return a continuous communal identity, a liturgical calendar organized around the suspended offerings, and a shared account of why the world is as it is. They also carry the opportunity cost of the resources directed to unperformable law.
narrative_ontology:constraint_stakeholder(sacrifice_commandment__performance_only, observant_households, beneficiary,
    organized, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(sacrifice_commandment__performance_only, observant_households, payer).

% Hold hereditary status as the only permitted performers of the offerings, with no function, no court to certify them, and no site to serve at. They receive honorifics in the synagogue while their genealogical role is preserved as a dormant claim they can neither exercise nor renounce.
narrative_ontology:constraint_stakeholder(sacrifice_commandment__performance_only, kohanim_priestly_lineages, excluded,
    powerless, generational, constrained, global).

% Are obligated in several of the offerings yet barred from the priestly service and largely from the authoritative study of the laws that govern their own obligations. They bear the classificatory consequences without a seat where the classification is made.
narrative_ontology:constraint_stakeholder(sacrifice_commandment__performance_only, women_of_obligated_community, excluded,
    powerless, biographical, constrained, regional).

% Administer and police the physical site where alone the performance could occur, under arrangements that forbid the offerings. Their authority is not part of the halakhic conversation, yet they hold a de facto veto over the only act the reading treats as fulfillment.
narrative_ontology:constraint_stakeholder(sacrifice_commandment__performance_only, temple_mount_custodians, excluded,
    institutional, generational, constrained, local).

% Reconstruct the historical development of the suspension category, the economics of the study institutions, and the comparative history of cults that ended or resumed. They take no part in the community's obligations but can see the institutional record from outside it.
narrative_ontology:constraint_stakeholder(sacrifice_commandment__performance_only, academic_scholars_of_rabbinics, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(sacrifice_commandment__performance_only, rabbinic_decisors).
narrative_ontology:fixing_cost_class(sacrifice_commandment__performance_only, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Preserves the legal, genealogical, and liturgical structure of the sacrificial cult across a period in which it cannot be performed: it keeps the commandments classified and remembered, maintains the priestly registers and the calendrical recitations, and gives the community a shared account of what is owed and what waits.
% TRANSFER_FUNCTION: Moves scholarly attention, communal funding, deference, and honor from households and scholars toward the rabbinic institutions and the study economy; preserves hereditary status for the priestly lineages; and holds the offerings themselves (animals, produce, wine) in permanent abeyance.
% ABSENT_VOICES: The performers themselves (kohanim without a court or site), the women who are obligated but excluded from the authoritative study of their obligations, the animals the cult would consume, and the non-Jewish custodians of the only place performance is possible. Each is structurally outside the conversation that determines whether the commandment is suspended or fulfilled.
% DISAPPEARANCE_RATIONALE: If the classification vanished, the study economy that depends on the sacrificial corpus would need a new justification, the restoration institutes would lose their warrant or gain an imperative, the priestly genealogies would lose their dormant legal meaning, and the festival recitations of the offerings would lose their framework. Daily practice would shift less than the institutions would, but the institutions are real arrangements that would reorganize.
% FOUNDING_PROBLEM: After the Temple's destruction the sacrificial cult had no site, no altar, no functioning priesthood, and no court competent to adjudicate it, while the commandment could not be declared void. The rabbinic leadership had to preserve the obligation intact, provide workable substitutes for atonement, and prevent unauthorized performance.
% FOUNDING_PROBLEM_CORROBORATION: The liturgical calendar (the Musaf recitation of the offerings, the fasts for the destruction), the historical record of the destruction, the priestly genealogical tradition, the restoration institutes, and the non-Jewish custodianship of the site all attest that the problem the arrangement was built for is still unsolved. The study-as-performance tradition attests the opposite - that study already answers it. No party attests that it was solved by performance.
narrative_ontology:disappearance_verdict(sacrifice_commandment__performance_only, world_rearranges).
narrative_ontology:founding_problem_status(sacrifice_commandment__performance_only, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(sacrifice_commandment__performance_only, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(sacrifice_commandment__performance_only, 'none', 1).
narrative_ontology:epsilon_provenance(sacrifice_commandment__performance_only, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(sacrifice_commandment__performance_only_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(sacrifice_commandment__performance_only, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(sacrifice_commandment__performance_only_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.66 because the arrangement consumes real resources - scholar-years, institutional funding, publishing, restoration preparation - to maintain a legal apparatus for acts that cannot be performed, and because the classification sustains a jurisdiction that would be diminished by either abolition or immediate performance. Suppression is 0.50: there is little physical coercion inside the study regime, but the cost of dissent (leaving the community, forfeiting a vocational identity, defying the decisors) is high, and the site is externally policed. Theater is 0.42: study of the laws is functional as scholarship, but the restoration preparation and the recited offerings are performative activity standing in for an absent function. Accessibility collapse is 0.60: once the reading is understood, every available substitute - study, prayer, charity, preservation - is disqualified as fulfillment of this commandment, leaving only an impossible act. Resistance is 0.42: the Talmudic study-as-performance tradition, Chasidic reinterpretation, Reform rejection, and the political blockage all resist the reading. Identity coordination is declared as the dominant coordination function, but it is not used to excuse the extraction: the metrics are authored high. The measurement series share one time grid (70, 300, 700, 1200, 1700, 1948, 2026) so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the decisor seat the arrangement is faithful preservation of a divine command under impossible conditions; from the scholar seat it is a vocation that consumes a life; from the household seat it is continuity paid for by tithes; from the excluded seats - priests, women, custodians - it is a wall that defines them without consulting them. The engine computes these as different types from the same structural data, and the divergence is the point: the same structure is preservation for one seat and extraction for another.
 *
 * DIRECTIONALITY LOGIC:
 *   The decisors sit nearest the beneficiary end because they administer the classification and hold the jurisdiction it preserves. The restoration institutes are beneficiaries: the reading is their warrant. The households are near symmetric: they receive identity and continuity and pay for them. The scholars are targets: their attention is the resource consumed, and identity lock keeps them near the full-target end. The excluded seats are targets without a channel: they bear the classification without a voice, and the custodians are targets of the halakhic frame even though they are powerful outside it.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem - no Temple, no court, no certified priesthood - is still live, so this is not a simple mandatrophy case. But the institutional expression has acquired interests of its own: a study economy, a restoration industry, and an authority structure that would persist even if the problem were solved. The classification prevents two errors: calling it a snare would erase the genuine coordination, and calling it a rope would erase the extraction and the exclusion. The omega suspension_vs_soft_abolition carries the unresolved question of whether the messianic horizon is an operative sunset or a legitimating story.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest_fulfillment_condition,
    'This constraint is one reading of the sacrifice_commandment kernel (reading: performance_only). Where exactly do the sibling readings disagree: is the fulfillment condition a physical act-token (this reading), an act of study (study_as_performance), or preservation of the corpus for future performance (archive_maintenance)?',
    'Comparative structural analysis of the three readings against the same referent (the standing study-based arrangement): under study_as_performance the scholars move from payer to beneficiary and extractiveness falls sharply; under archive_maintenance the arrangement becomes a scaffold with an operative sunset logic; under this reading the scholars remain payers and extractiveness stays high.',
    'If the fulfillment condition is intellectual rather than physical, this reading''s high extractiveness and its payer/victim assignment are wrong and the constraint reclassifies toward rope. If it is physical, the study apparatus is a non-fulfilling substitute and the extraction is real.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest_fulfillment_condition, conceptual, 'Committer-axis disagreement over the fulfillment condition of the sacrifice kernel.').

omega_variable(
    suspension_vs_soft_abolition,
    'Is the classification ''suspended'' (nish''tat / ein ba la''asot b''zman hazeh) an operative temporary state with a specified reactivation condition, or an abolition in deferential dress?',
    'Check whether the reactivation conditions (Temple, altar, certified priesthood, red heifer, Sanhedrin) are specified, internally consistent, and acted upon, and whether the authorities permit or forbid steps toward them.',
    'If genuine suspension, the arrangement is a scaffold awaiting performance and its extraction is transitional. If soft abolition, the messianic horizon is a legitimating cover for a permanent institutional arrangement and the degraded-institution reading of the rabbinic apparatus becomes stronger.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(suspension_vs_soft_abolition, conceptual, 'Temporary suspension versus de facto abolition.').

omega_variable(
    attention_diversion_measurement,
    'Is the scholarly attention directed at sacrificial law actually diverted from living law, or is it additive - a specialization within a curriculum that also covers civil and family law?',
    'Curriculum allocation data across yeshivot and kollels: faculty hours, tractate coverage, publication volume, and the ratio of Kodashim to Nezikin/Nashim study over the interval.',
    'If attention is diverted, extractiveness is high as authored and the living-law constituencies are additional victims. If additive, extractiveness falls and the victim claim weakens to an opportunity-cost claim.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(attention_diversion_measurement, empirical, 'Whether sacrificial-law study displaces or supplements living-law study.').

omega_variable(
    political_veto_vs_halakhic_suspension,
    'Is non-performance today a halakhic suspension, a political veto enforced at the site, or both?',
    'Counterfactual analysis of the legal and political constraints on ascending and sacrificing at the site, separating the halakhic prohibitions (internal) from the custodial and police restrictions (external).',
    'If the external veto is doing most of the work, the suppression measure is understated and the constraint is partly a coercive exclusion rather than an internal legal classification. If the internal prohibition is primary, the reading is self-administered and the suppression is social rather than physical.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(political_veto_vs_halakhic_suspension, empirical, 'Internal halakhic suspension versus external political veto.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(sacrifice_commandment__performance_only, 70, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sacr_tr_t70, sacrifice_commandment__performance_only, theater_ratio, 70, 0.08).
narrative_ontology:measurement(sacr_tr_t300, sacrifice_commandment__performance_only, theater_ratio, 300, 0.14).
narrative_ontology:measurement(sacr_tr_t700, sacrifice_commandment__performance_only, theater_ratio, 700, 0.2).
narrative_ontology:measurement(sacr_tr_t1200, sacrifice_commandment__performance_only, theater_ratio, 1200, 0.26).
narrative_ontology:measurement(sacr_tr_t1700, sacrifice_commandment__performance_only, theater_ratio, 1700, 0.31).
narrative_ontology:measurement(sacr_tr_t1948, sacrifice_commandment__performance_only, theater_ratio, 1948, 0.37).
narrative_ontology:measurement(sacr_tr_t2026, sacrifice_commandment__performance_only, theater_ratio, 2026, 0.42).

% Extraction over time
narrative_ontology:measurement(sacr_be_t70, sacrifice_commandment__performance_only, base_extractiveness, 70, 0.38).
narrative_ontology:measurement(sacr_be_t300, sacrifice_commandment__performance_only, base_extractiveness, 300, 0.44).
narrative_ontology:measurement(sacr_be_t700, sacrifice_commandment__performance_only, base_extractiveness, 700, 0.5).
narrative_ontology:measurement(sacr_be_t1200, sacrifice_commandment__performance_only, base_extractiveness, 1200, 0.55).
narrative_ontology:measurement(sacr_be_t1700, sacrifice_commandment__performance_only, base_extractiveness, 1700, 0.6).
narrative_ontology:measurement(sacr_be_t1948, sacrifice_commandment__performance_only, base_extractiveness, 1948, 0.63).
narrative_ontology:measurement(sacr_be_t2026, sacrifice_commandment__performance_only, base_extractiveness, 2026, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(sacr_su_t70, sacrifice_commandment__performance_only, suppression_requirement, 70, 0.3).
narrative_ontology:measurement(sacr_su_t300, sacrifice_commandment__performance_only, suppression_requirement, 300, 0.35).
narrative_ontology:measurement(sacr_su_t700, sacrifice_commandment__performance_only, suppression_requirement, 700, 0.4).
narrative_ontology:measurement(sacr_su_t1200, sacrifice_commandment__performance_only, suppression_requirement, 1200, 0.44).
narrative_ontology:measurement(sacr_su_t1700, sacrifice_commandment__performance_only, suppression_requirement, 1700, 0.47).
narrative_ontology:measurement(sacr_su_t1948, sacrifice_commandment__performance_only, suppression_requirement, 1948, 0.49).
narrative_ontology:measurement(sacr_su_t2026, sacrifice_commandment__performance_only, suppression_requirement, 2026, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(sacrifice_commandment__performance_only, identity_coordination).
narrative_ontology:affects_constraint(sacrifice_commandment__performance_only, sacrifice_commandment__study_as_performance).
narrative_ontology:affects_constraint(sacrifice_commandment__performance_only, sacrifice_commandment__archive_maintenance).

% DUAL FORMULATION NOTE:
% The sacrifice_commandment kernel decomposes into three linked readings that share a referent (the standing study-based arrangement) but assign the same labor different structural meaning: performance_only (physical execution is the fulfillment condition; the commandment is suspended), study_as_performance (study is the exercise of the commandment), and archive_maintenance (study preserves the corpus for future restoration). This reading forecloses study_as_performance's strong fulfillment claim and supplies the premise for archive_maintenance. Each reading authors its own extractiveness, beneficiary/victim structure, and claimed type; they are separate constraints, not one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
