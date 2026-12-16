% ============================================================================
% CONSTRAINT STORY: personhood_boundary__birth_threshold_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_personhood_boundary__birth_threshold_reading, []).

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
 *   constraint_id: personhood_boundary__birth_threshold_reading
 *   human_readable: Birth Threshold: Standing Attaches at Live Birth
 *   domain: moral_philosophy/legal_status/commitment_systems
 *
 * SUMMARY:
 *   The birth threshold is the rule that moral and legal standing attach at
 *   live birth, that every born human is inside the protected class, and that
 *   the state has no authority to exclude anyone from it. It is one reading
 *   of the personhood_boundary kernel: the fitness-contingent reading would
 *   make standing depend on demonstrated capacity, and the potential-based
 *   reading would ground it in potential for rational agency, with the
 *   consequence that some born infants could fall outside. The line solves a
 *   real coordination problem, giving homicide law, medicine, registration,
 *   nationality, and rights claims a single observable criterion that
 *   requires no metaphysical adjudication case by case. It is enforced rather
 *   than merely declared, and its enforcement allocates discretion: state
 *   authorities define the exceptions to homicide, clinicians decide in the
 *   first hours who is resuscitated, pregnant persons carry the legal and
 *   bodily burden of the boundary's administration, and humans before birth
 *   are outside standing entirely. The claimed type is tangled_rope,
 *   coordination for the included class and asymmetric administrative
 *   discretion in the same structure. Metrics are authored from the described
 *   operation, independently of the claim.
 *
 * KEY AGENTS:
 *   - born_infants: protected class (powerless/identity_locked) â receives standing, has no voice
 *   - pre_birth_humans: excluded class (powerless/trapped) â bears the cost of the boundary if it has any moral status
 *   - medically_fragile_newborns: administered class (powerless/identity_locked) â standing exercised by others
 *   - pregnant_persons: boundary-site class (moderate/constrained) â bears the physical and legal costs of administration
 *   - state_authorities: administrators (institutional/constrained) â enforce the line and define its exceptions
 *   - neonatal_clinicians: front-line administrators (organized/mobile) â determine live birth and treatment
 *   - pre_birth_standing_advocates: excluded claimants (organized/mobile) â hold rival readings
 *   - bioethicists: analytical observers (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(personhood_boundary__birth_threshold_reading, 0.38).
domain_priors:suppression_score(personhood_boundary__birth_threshold_reading, 0.45).
domain_priors:theater_ratio(personhood_boundary__birth_threshold_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(personhood_boundary__birth_threshold_reading, extractiveness, 0.38).
narrative_ontology:constraint_metric(personhood_boundary__birth_threshold_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(personhood_boundary__birth_threshold_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(personhood_boundary__birth_threshold_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(personhood_boundary__birth_threshold_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(personhood_boundary__birth_threshold_reading, tangled_rope).
narrative_ontology:human_readable(personhood_boundary__birth_threshold_reading, "Birth Threshold: Standing Attaches at Live Birth").
narrative_ontology:topic_domain(personhood_boundary__birth_threshold_reading, "moral_philosophy/legal_status/commitment_systems").

domain_priors:requires_active_enforcement(personhood_boundary__birth_threshold_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(personhood_boundary__birth_threshold_reading, 'c5ba84b7-077a-49c3-95e5-a927dbb3ccf9').
narrative_ontology:cs_kernel_codification('c5ba84b7-077a-49c3-95e5-a927dbb3ccf9', formalized).
narrative_ontology:cs_authority_grounding('c5ba84b7-077a-49c3-95e5-a927dbb3ccf9', practice).
narrative_ontology:cs_interpretation_layer_present('c5ba84b7-077a-49c3-95e5-a927dbb3ccf9').
narrative_ontology:cs_reading_relation('c5ba84b7-077a-49c3-95e5-a927dbb3ccf9', personhood_boundary__fitness_contingent_reading, forecloses).
narrative_ontology:cs_reading_relation('c5ba84b7-077a-49c3-95e5-a927dbb3ccf9', personhood_boundary__potential_based_reading, influences).
narrative_ontology:cs_axiom('c5ba84b7-077a-49c3-95e5-a927dbb3ccf9', foundational, born_human_moral_status_unconditional).
narrative_ontology:cs_axiom_status(born_human_moral_status_unconditional, holdable).
narrative_ontology:cs_axiom_grounding('c5ba84b7-077a-49c3-95e5-a927dbb3ccf9', born_human_moral_status_unconditional, deontological).
narrative_ontology:cs_axiom('c5ba84b7-077a-49c3-95e5-a927dbb3ccf9', foundational, state_cannot_exclude_born_persons).
narrative_ontology:cs_axiom_status(state_cannot_exclude_born_persons, holdable).
narrative_ontology:cs_axiom_grounding('c5ba84b7-077a-49c3-95e5-a927dbb3ccf9', state_cannot_exclude_born_persons, conventional).
narrative_ontology:cs_reference_frame('c5ba84b7-077a-49c3-95e5-a927dbb3ccf9', live_birth_standing_universalism).
narrative_ontology:cs_drift_state('c5ba84b7-077a-49c3-95e5-a927dbb3ccf9', contemporary_neonatal_medicine, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('c5ba84b7-077a-49c3-95e5-a927dbb3ccf9', '').
narrative_ontology:cs_kernel_id(personhood_boundary__birth_threshold_reading, personhood_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(personhood_boundary__birth_threshold_reading, born_infants).
narrative_ontology:constraint_victim(personhood_boundary__birth_threshold_reading, pre_birth_humans).
narrative_ontology:constraint_victim(personhood_boundary__birth_threshold_reading, medically_fragile_newborns).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(personhood_boundary__birth_threshold_reading, medically_fragile_newborns).
narrative_ontology:constraint_victim(personhood_boundary__birth_threshold_reading, born_infants).
narrative_ontology:constraint_victim(personhood_boundary__birth_threshold_reading, pregnant_persons).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Every human who survives birth enters the standing class automatically: legal personality, homicide protection, a claim to care. The infant does nothing to earn it and cannot lose it, but it also cannot speak, litigate, or leave; every interest it has is asserted by someone else, and the boundary that includes it is drawn by people who were born before it.
narrative_ontology:constraint_stakeholder(personhood_boundary__birth_threshold_reading, born_infants, beneficiary,
    powerless, biographical, identity_locked, universal).
narrative_ontology:stakeholder_secondary_role(personhood_boundary__birth_threshold_reading, born_infants, payer).

% Newborns whose survival depends on resuscitation, surgery, or prolonged intensive care. Formally they hold the same standing as any born person; practically, decisions to escalate, withhold, or withdraw treatment are made by clinicians and parents under quality-of-life standards, so their standing is exercised on their behalf and their lives can be ended by omission inside lawful medical practice. Infants with disabilities were historically left to die with little legal consequence, and the modern disputes over born-alive protections show the gap narrowed but not closed.
narrative_ontology:constraint_stakeholder(personhood_boundary__birth_threshold_reading, medically_fragile_newborns, payer,
    powerless, biographical, identity_locked, universal).
narrative_ontology:stakeholder_secondary_role(personhood_boundary__birth_threshold_reading, medically_fragile_newborns, beneficiary).

% Humans before live birth. Under this reading they hold no standing of their own; whatever protection they receive comes from the choices or duties of others, such as pregnant persons, legislatures, and courts. They have no voice in the proceedings that decide their status, and in jurisdictions with fetal homicide laws they are treated as victims in some legal contexts while denied personality in others. If any pre-birth moral status exists, this class bears the cost of the boundary.
narrative_ontology:constraint_stakeholder(personhood_boundary__birth_threshold_reading, pre_birth_humans, payer,
    powerless, biographical, trapped, universal).
narrative_ontology:stakeholder_secondary_role(personhood_boundary__birth_threshold_reading, pre_birth_humans, excluded).

% Bear pregnancy, birth, and the legal responsibility that follows. The threshold protects them from having another's personhood asserted against their bodies, but they remain the site where the boundary is administered: fetal homicide prosecutions, court-ordered interventions, restrictions on care, and the medical decisions that determine whether a live birth occurs all run through them. Their exit is constrained by biological, economic, and jurisdictional facts.
narrative_ontology:constraint_stakeholder(personhood_boundary__birth_threshold_reading, pregnant_persons, payer,
    moderate, biographical, constrained, national).

% Legislatures, courts, registries, and police who define and enforce the line. They must treat every born human as a homicide victim, register births, and assign nationality, but they also define the exceptions: lawful killing in war, policing, and capital punishment; born-alive protections; citizenship rules that still exclude some born persons. The reading tells them they have no authority to exclude, while the machinery they operate still allocates exclusion at the margins.
narrative_ontology:constraint_stakeholder(personhood_boundary__birth_threshold_reading, state_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Obstetricians, neonatologists, and nurses who determine whether a live birth has occurred and what happens in the first hours and days. They decide resuscitation, viability judgments, and treatment limitation. Their professional judgment is where formal standing meets fact, and they have mobility across jurisdictions, professional bodies, and employers that the subjects of their decisions do not.
narrative_ontology:constraint_stakeholder(personhood_boundary__birth_threshold_reading, neonatal_clinicians, agenda_setter,
    organized, biographical, mobile, national).

% Hold the rival readings: that personhood is contingent on fitness, or grounded in potential, or begins before birth. They can organize, litigate, legislate, and counsel, but under this reading their central claim is not admissible as a ground for standing. They would say the boundary is miscarried; the reading's answer is that their claim cannot be adjudicated at the line.
narrative_ontology:constraint_stakeholder(personhood_boundary__birth_threshold_reading, pre_birth_standing_advocates, excluded,
    organized, generational, mobile, national).

% Analyze the boundary from outside any single seat: they articulate the competing readings, compare legal regimes, and advise committees. They hold no stake in the protection or the exclusion, only in the correctness of the description, and they move freely between academic, clinical, and policy settings.
narrative_ontology:constraint_stakeholder(personhood_boundary__birth_threshold_reading, bioethicists, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(personhood_boundary__birth_threshold_reading, state_authorities).
narrative_ontology:fixing_cost_class(personhood_boundary__birth_threshold_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one observable, administrable criterion for who holds moral and legal standing, so that homicide law, medical duty, birth registration, nationality, and rights claims can operate without deciding metaphysical questions case by case.
% TRANSFER_FUNCTION: Confers standing on every born human at live birth; withholds it from humans before birth; grants the administrators of the line, states and clinicians, discretion to define its exceptions; and places the costs of that administration on pregnant persons and on newborns whose treatment is decided by others.
% ABSENT_VOICES: Humans before birth, who cannot speak and, under this reading, have no standing from which to object; born persons excluded in practice despite birth, such as the stateless, the condemned, and the disabled newborn, whose exclusion is the reading's own embarrassment; and future generations, who inherit whichever boundary is codified. The pre-born are represented only by advocates whose central claim the reading does not admit.
% DISAPPEARANCE_RATIONALE: Homicide law, abortion law, neonatal decision-making, registration, and citizenship all reference the birth line. If it vanished overnight, courts and legislatures would have to choose an alternative criterion (capacity, potential, gestational age), each more contestable, and a large set of rights and duties would be relocated. The rearrangement in medicine and law would be immediate.
% FOUNDING_PROBLEM: How to give human beings standing without requiring metaphysical adjudication in every case, and how to prevent the arbitrary exclusion of persons already born, as in infanticide, slavery, and disability-based killing, while giving legal and medical institutions a workable boundary.
% FOUNDING_PROBLEM_CORROBORATION: Attested outside the benefiting institutions by the human-rights instruments that codified the line (UDHR Article 6, ICCPR Article 6, the Convention on the Rights of the Child), by the continuing rival readings in bioethics and law, and by the documented history of born-alive and disability cases where the line failed. The reading's own administrators also attest it, but the independent legal record is what shows the exclusion problem was real and that the boundary problem remains unresolved.
narrative_ontology:disappearance_verdict(personhood_boundary__birth_threshold_reading, world_rearranges).
narrative_ontology:founding_problem_status(personhood_boundary__birth_threshold_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(personhood_boundary__birth_threshold_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(personhood_boundary__birth_threshold_reading, 'none', 1).
narrative_ontology:epsilon_provenance(personhood_boundary__birth_threshold_reading, 0.38, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(personhood_boundary__birth_threshold_reading_tests).
:- end_tests(personhood_boundary__birth_threshold_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.38: the line is mostly protective for born humans, but it withholds standing absolutely before birth and is administered with discretion at the margins (treatment limitation, lawful killing, citizenship). Suppression 0.45: backed by homicide law and by the legal unavailability of rival criteria rather than by direct coercion of most participants. Theater 0.28: a visible gap between the universalism of the rule and the exceptions the same order maintains. Accessibility collapse 0.60: rival readings remain intellectually available but are legally foreclosed in most jurisdictions. Resistance 0.55: the boundary is actively contested by organized advocates on all sides. The temporal series shows slow accumulation, with extractiveness rising as medicine pushes viability earlier and theater rising as the formal line is layered with administrative exceptions. The single shared time grid keeps every metric authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the infant's seat the constraint is pure protection with no obligation; from the pre-born seat it is an absolute barrier decided by others; from the pregnant person's seat it is both a shield against third-party personhood claims and a regime administered through her body; from the clinician's seat it is a duty of judgment with real discretion; from the state's seat it is a legitimating commitment that also constrains it. The same rule reads as coordination, extraction, or natural necessity depending on the seat, and the engine computes that divergence from the structural data rather than from the claim.
 *
 * DIRECTIONALITY LOGIC:
 *   The infant seat is a beneficiary: standing flows to it without any act of its own, though it cannot exit the status (identity-locked). The pre-born seat is the target of the line: standing is withheld and it cannot contest the decision. Medically fragile newborns are beneficiaries in form and targets in administration, since decisions about their lives are made by others. Pregnant persons bear costs without collecting the boundary's benefits. State authorities and clinicians are declared as agenda setters rather than as beneficiaries or victims: they hold discretion, and the derivation should place them nearer the middle than either the infants or the pre-born. The receipt of the boundary's discretion is named in gain_flow as state_authorities, the seat that administers the exceptions and holds sovereignty over the line, with clinicians as delegated administrators. No overrides are declared; the structural declarations are the input.
 *
 * MANDATROPHY ANALYSIS:
 *   There is no mandatrophy declaration here. The founding problem is live and the disappearance verdict is world_rearranges: the line is load-bearing, not a vestigial rule maintained by inertia. The question this story raises is not obsolescence but capture, whether administrative discretion has outgrown the coordination the line was built to provide. That is tracked by the theater trajectory and by the formal-versus-administrative gap omega, not by a mandatrophy flag.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    pre_birth_moral_status,
    'Does the human before birth have any moral status, and if so from when?',
    'Neuroscientific and developmental evidence on sentience and the capacity for suffering, combined with normative argument, and cross-cultural comparison of legal regimes that assign partial status before birth.',
    'If non-zero, the boundary withholds standing from a morally considerable class and the constraint is entangled extraction rather than clean coordination; if zero, the exclusion costs nothing and the line is pure coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(pre_birth_moral_status, conceptual, 'Whether the excluded class is morally considerable.').

omega_variable(
    kernel_reading_placement,
    'Is this constraint correctly identified as one reading of the personhood_boundary kernel rather than the kernel itself?',
    'Compare the birth-threshold, fitness-contingent, and potential-based readings on identical cases (newborn with severe disability, pre-viable birth, anencephaly) and check whether they diverge in victim sets and standing verdicts.',
    'If the readings converge on all cases, the kernel decomposition is over-engineered and this is the kernel; if they diverge, as they do on the disability case, this is one reading among several and its classification must be read relative to the others.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_placement, conceptual, 'Whether the birth line is a reading or the kernel.').

omega_variable(
    formal_rule_vs_administration,
    'How wide is the gap between the formal universalism of the birth line and its operative administration (born-alive protections, treatment withdrawal, capital punishment, citizenship exclusion)?',
    'Comparative legal audit of born-alive enforcement, neonatal end-of-life decisions, executions, and statelessness, measuring the share of born humans whose standing is nominal in practice.',
    'A wide gap raises the theater ratio and supports a capture analysis; a narrow gap supports the coordination reading and lowers the extraction estimate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(formal_rule_vs_administration, empirical, 'Size of the formalism versus administration gap.').

omega_variable(
    capacity_threshold_alternative,
    'Would a capacity-based line (sentience, or viability) do the coordinating work with less exclusion than birth?',
    'Compare the administrability and error rates of birth versus capacity or viability lines, including jurisdictions that have adopted viability-based rules and the disputes those rules generated.',
    'If a capacity line coordinates equally well with less exclusion, birth is a convention rather than a necessity and the extraction estimate should rise; if birth is uniquely administrable, its exclusion is the price of coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(capacity_threshold_alternative, empirical, 'Whether birth is the best administrable threshold.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(personhood_boundary__birth_threshold_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(personhood_birth_tr_t0, personhood_boundary__birth_threshold_reading, theater_ratio, 0, 0.14).
narrative_ontology:measurement(personhood_birth_tr_t6, personhood_boundary__birth_threshold_reading, theater_ratio, 6, 0.17).
narrative_ontology:measurement(personhood_birth_tr_t12, personhood_boundary__birth_threshold_reading, theater_ratio, 12, 0.2).
narrative_ontology:measurement(personhood_birth_tr_t18, personhood_boundary__birth_threshold_reading, theater_ratio, 18, 0.23).
narrative_ontology:measurement(personhood_birth_tr_t24, personhood_boundary__birth_threshold_reading, theater_ratio, 24, 0.26).
narrative_ontology:measurement(personhood_birth_tr_t30, personhood_boundary__birth_threshold_reading, theater_ratio, 30, 0.28).

% Extraction over time
narrative_ontology:measurement(personhood_birth_be_t0, personhood_boundary__birth_threshold_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(personhood_birth_be_t6, personhood_boundary__birth_threshold_reading, base_extractiveness, 6, 0.32).
narrative_ontology:measurement(personhood_birth_be_t12, personhood_boundary__birth_threshold_reading, base_extractiveness, 12, 0.33).
narrative_ontology:measurement(personhood_birth_be_t18, personhood_boundary__birth_threshold_reading, base_extractiveness, 18, 0.35).
narrative_ontology:measurement(personhood_birth_be_t24, personhood_boundary__birth_threshold_reading, base_extractiveness, 24, 0.37).
narrative_ontology:measurement(personhood_birth_be_t30, personhood_boundary__birth_threshold_reading, base_extractiveness, 30, 0.38).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(personhood_boundary__birth_threshold_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(personhood_boundary__birth_threshold_reading, identity_coordination).
narrative_ontology:affects_constraint(personhood_boundary__birth_threshold_reading, personhood_boundary__fitness_contingent_reading).
narrative_ontology:affects_constraint(personhood_boundary__birth_threshold_reading, personhood_boundary__potential_based_reading).

% DUAL FORMULATION NOTE:
% Kernel decomposition of personhood_boundary: three structurally distinct constraints that share a single contested commitment but diverge in victim sets and epsilon. The birth-threshold reading has the widest included class and the sharpest pre-birth exclusion; the fitness-contingent reading narrows the included class to those who demonstrate capacity; the potential-based reading includes most born humans but can exclude the severely disabled. They are linked rather than merged because measuring one with another's observable changes epsilon.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
