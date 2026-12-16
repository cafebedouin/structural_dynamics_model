% ============================================================================
% CONSTRAINT STORY: kodashim_commandment_status__performance_only
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_kodashim_commandment_status__performance_only, []).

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
 *   constraint_id: kodashim_commandment_status__performance_only
 *   human_readable: Suspension of the Sacrificial Commandments Without the Altar (Performance-Only Reading)
 *   domain: religious_studies/halakhic_theory/commitment_system
 *
 * SUMMARY:
 *   The sacrificial commandments of the Torah are performable only where the
 *   Temple and its altar stand. This constraint is one reading of that kernel
 *   -- the performance_only reading: with the altar absent, the commandment
 *   is suspended, and the legal apparatus that surrounds it is a husk,
 *   preserving the text without performing the service. The reading is
 *   modeled as a commitment system: the kernel is the fixed scriptural text,
 *   the authority that adjudicates its status is the rabbinic chain of
 *   transmission, and an interpretive layer absorbs the gap between the text
 *   and its impossible performance. Extraction runs through the study
 *   apparatus: communal funds, years of scholarly labor, and institutional
 *   prestige are directed to an order that cannot be performed, while the
 *   academies and scholars who administer the corpus collect the status and
 *   resources the direction produces. The metrics describe that operation;
 *   the claimed type records what the reading holds structurally true, and
 *   the two are authored independently.
 *
 * KEY AGENTS:
 *   - rabbinic_authorities: agenda setter (institutional/constrained) -- rules on the commandment's status and sets the curriculum
 *   - kodashim_academies: beneficiary (organized/constrained) -- receive the communal funds and prestige attached to Kodashim study
 *   - kodashim_scholars: beneficiary (moderate/identity_locked) -- status built on mastery of the sacrificial tractates
 *   - lay_donor_community: payer (moderate/constrained) -- funds the apparatus without setting its allocation
 *   - kohanim: payer and beneficiary (moderate/constrained) -- bear an unperformable office while receiving its perquisites
 *   - seminary_students: payer (moderate/constrained) -- spend finite study years on the sacrificial corpus
 *   - communal_service_seekers: payer (powerless/constrained) -- live legal and pastoral needs that redirected effort could address
 *   - women_excluded_from_agenda: excluded (moderate/constrained) -- study but do not sit in the bodies that set curriculum
 *   - academic_judaic_studies_scholars: observer (analytical/analytical) -- study the institution from outside the halakhic authority structure
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(kodashim_commandment_status__performance_only, 0.6).
domain_priors:suppression_score(kodashim_commandment_status__performance_only, 0.48).
domain_priors:theater_ratio(kodashim_commandment_status__performance_only, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(kodashim_commandment_status__performance_only, extractiveness, 0.6).
narrative_ontology:constraint_metric(kodashim_commandment_status__performance_only, suppression_requirement, 0.48).
narrative_ontology:constraint_metric(kodashim_commandment_status__performance_only, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(kodashim_commandment_status__performance_only, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(kodashim_commandment_status__performance_only, resistance, 0.32).

% --- Constraint claim ---
narrative_ontology:constraint_claim(kodashim_commandment_status__performance_only, tangled_rope).
narrative_ontology:human_readable(kodashim_commandment_status__performance_only, "Suspension of the Sacrificial Commandments Without the Altar (Performance-Only Reading)").
narrative_ontology:topic_domain(kodashim_commandment_status__performance_only, "religious_studies/halakhic_theory/commitment_system").

domain_priors:requires_active_enforcement(kodashim_commandment_status__performance_only).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(kodashim_commandment_status__performance_only, '56bf7393-81c0-4c6d-8298-29b129916478').
narrative_ontology:cs_kernel_codification('56bf7393-81c0-4c6d-8298-29b129916478', fixed_text).
narrative_ontology:cs_authority_grounding('56bf7393-81c0-4c6d-8298-29b129916478', lineage).
narrative_ontology:cs_interpretation_layer_present('56bf7393-81c0-4c6d-8298-29b129916478').
narrative_ontology:cs_reading_relation('56bf7393-81c0-4c6d-8298-29b129916478', kodashim_commandment_status__study_as_performance, forecloses).
narrative_ontology:cs_reading_relation('56bf7393-81c0-4c6d-8298-29b129916478', kodashim_commandment_status__messianic_deferral, coexists_with).
narrative_ontology:cs_axiom('56bf7393-81c0-4c6d-8298-29b129916478', foundational, commandment_contingent_on_altar).
narrative_ontology:cs_axiom_status(commandment_contingent_on_altar, holdable).
narrative_ontology:cs_axiom_grounding('56bf7393-81c0-4c6d-8298-29b129916478', commandment_contingent_on_altar, empirically_contingent).
narrative_ontology:cs_axiom('56bf7393-81c0-4c6d-8298-29b129916478', secondary, study_does_not_discharge_suspended_commandment).
narrative_ontology:cs_axiom_status(study_does_not_discharge_suspended_commandment, holdable).
narrative_ontology:cs_axiom_grounding('56bf7393-81c0-4c6d-8298-29b129916478', study_does_not_discharge_suspended_commandment, conventional).
narrative_ontology:cs_reference_frame('56bf7393-81c0-4c6d-8298-29b129916478', altar_dependent_performance).
narrative_ontology:cs_drift_state('56bf7393-81c0-4c6d-8298-29b129916478', post_destruction_contemporary, gap(codification_collapse, severe, true)).
narrative_ontology:cs_created_at('56bf7393-81c0-4c6d-8298-29b129916478', '').
narrative_ontology:cs_kernel_id(kodashim_commandment_status__performance_only, kodashim_commandment_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(kodashim_commandment_status__performance_only, kodashim_academies).
narrative_ontology:constraint_beneficiary(kodashim_commandment_status__performance_only, kodashim_scholars).
narrative_ontology:constraint_victim(kodashim_commandment_status__performance_only, lay_donor_community).
narrative_ontology:constraint_victim(kodashim_commandment_status__performance_only, kohanim).
narrative_ontology:constraint_victim(kodashim_commandment_status__performance_only, seminary_students).
narrative_ontology:constraint_victim(kodashim_commandment_status__performance_only, communal_service_seekers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(kodashim_commandment_status__performance_only, kohanim).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interpret the sacrificial laws and rule on whether they remain obligatory. They set the yeshiva curriculum, ordain the scholars who teach it, and administer the communal funds attached to it. Their authority is transmitted through a chain of teachers, so they cannot step outside the tradition they interpret; a ruling that redirected the community's investment would put their own legitimacy at risk. They receive deference and institutional authority, not the material perquisites of the priesthood.
narrative_ontology:constraint_stakeholder(kodashim_commandment_status__performance_only, rabbinic_authorities, agenda_setter,
    institutional, generational, constrained, global).

% Maintain the study programs, faculty positions, and publishing projects devoted to the sacrificial tractates. They receive communal tithes, donations, and the prestige that attaches to hosting advanced Talmudic study. Their budgets and reputations are tied to the curriculum: a shift of resources toward other subjects would shrink them. They do not perform the service; they teach, edit, and transmit it.
narrative_ontology:constraint_stakeholder(kodashim_commandment_status__performance_only, kodashim_academies, beneficiary,
    organized, generational, constrained, national).

% Build their professional identity and communal standing on mastery of Kodashim. The subject is prestigious and expected of advanced students, and years of investment make exit a redefinition of the self rather than a change of job. They receive honor, and often stipends, from the same communal fund that supports the academies. They can leave the specialty, but leaving costs them the status the specialty conferred.
narrative_ontology:constraint_stakeholder(kodashim_commandment_status__performance_only, kodashim_scholars, beneficiary,
    moderate, biographical, identity_locked, regional).

% Fund the institutions through tithes, membership dues, and donations. The allocation is set by the authorities, so individual donors can redirect their giving only at the price of communal standing. They carry the material cost of an apparatus whose service they do not perform and whose curriculum they do not decide.
narrative_ontology:constraint_stakeholder(kodashim_commandment_status__performance_only, lay_donor_community, payer,
    moderate, biographical, constrained, national).

% Bear the hereditary status of the priesthood: marriage restrictions, corpse-impurity rules, and the impossibility of performing the service that defines the office. They receive terumah, firstborn animals, and liturgical honor, while the interpretation of their office is set by the rabbinic authorities. Their function is preserved as lineage and perquisite rather than practice.
narrative_ontology:constraint_stakeholder(kodashim_commandment_status__performance_only, kohanim, payer,
    moderate, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(kodashim_commandment_status__performance_only, kohanim, beneficiary).

% Spend years on the sacrificial tractates as part of ordination requirements and status competition. The time is finite and could go to applied legal subjects, pastoral training, or a profession. They can leave the program, but only by giving up the credentials and standing it confers.
narrative_ontology:constraint_stakeholder(kodashim_commandment_status__performance_only, seminary_students, payer,
    moderate, biographical, constrained, regional).

% Bring live legal and pastoral needs -- divorce disputes, business questions, illness, poverty -- to a community whose scholarly corps is partly directed to a corpus that cannot be performed. They have no voice in the curriculum and no seat at the funding decisions. Their needs are addressed by whoever remains available.
narrative_ontology:constraint_stakeholder(kodashim_commandment_status__performance_only, communal_service_seekers, payer,
    powerless, biographical, constrained, local).

% Study Talmud, and at some institutions Kodashim, but are not seated on the bodies that set curriculum or rule on the commandments' status. They would have something to say about the meaning of the sacrificial order and the allocation of study resources. The conversation proceeds without them.
narrative_ontology:constraint_stakeholder(kodashim_commandment_status__performance_only, women_excluded_from_agenda, excluded,
    moderate, biographical, constrained, national).

% Study the same tractates from outside the halakhic authority structure, using historical, philological, and comparative methods. They neither perform nor rule. Their published accounts of the institution's history are available to all the other seats, including the authorities they describe.
narrative_ontology:constraint_stakeholder(kodashim_commandment_status__performance_only, academic_judaic_studies_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(kodashim_commandment_status__performance_only, kodashim_academies).
narrative_ontology:fixing_cost_class(kodashim_commandment_status__performance_only, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a continuous legal memory of the sacrificial order across generations without performance; keeps the priestly lineage and the agricultural and slaughter portions of the corpus (terumah, firstborn, blemishes, shechita) in working order; and preserves the community's shared orientation to the Temple.
% TRANSFER_FUNCTION: Moves communal tithes, donations, and years of scholarly labor into the maintenance of the sacrificial corpus; status and interpretive authority flow to the academies and scholars who master it, material perquisites to the priestly class, and the costs to donors and students.
% ABSENT_VOICES: Women, who study but do not sit on the bodies that set curriculum or rule on the commandments' status; the donors who fund the apparatus without deciding its allocation; the kohanim, who bear the office's restrictions without interpreting it; and those with unmet legal or pastoral needs who would argue for redirected scholarly effort.
% DISAPPEARANCE_RATIONALE: If the rule that suspends the commandment were removed overnight, the sacrificial obligations would be read as operative without an altar, forcing an immediate halakhic crisis over what can be performed and where. If the study apparatus instead disappeared, the yeshivot would reallocate their faculties, the priestly perquisites would lose their legal custodians, and the community's orientation to the Temple would be left without authorized interpreters. Either disappearance rearranges the arrangements that currently depend on the constraint.
% FOUNDING_PROBLEM: After the Temple's destruction, the sacrificial commandments had no place of performance; the community needed an account of what remained obligatory and a way to transmit the laws intact.
% FOUNDING_PROBLEM_CORROBORATION: The rabbinic authorities attest that the problem is live and that the arrangement answers it by preserving the laws. Outside the benefiting institutions, historians of Judaism date the end of the performative order to 70 CE, the kohanim are defined by an office they cannot exercise, and no party outside the study institutions attests that the arrangement performs the service it preserves.
narrative_ontology:disappearance_verdict(kodashim_commandment_status__performance_only, world_rearranges).
narrative_ontology:founding_problem_status(kodashim_commandment_status__performance_only, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(kodashim_commandment_status__performance_only, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(kodashim_commandment_status__performance_only, 'none', 1).
narrative_ontology:epsilon_provenance(kodashim_commandment_status__performance_only, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(kodashim_commandment_status__performance_only_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(kodashim_commandment_status__performance_only, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(kodashim_commandment_status__performance_only_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.60 because the reading holds the commandment suspended: the study, the institutional apparatus, and the priestly perquisites are justified by an obligation that cannot be discharged, and the resources are diverted from live alternatives. Suppression is moderate (0.48) rather than high: the arrangement is maintained by prestige, curriculum, and communal authority rather than by coercion, and exit (to other study priorities, other movements, or secular life) is costly but available. Theater is 0.45: much of the activity is genuine legal scholarship and does preserve the live portions of the corpus, but a growing share is commemorative -- recited offerings, study cycles, restoration-oriented preparation -- performing the memory of a service it cannot perform. Accessibility collapse is 0.52: once the halakhic framework is accepted, alternatives inside it narrow, though alternatives outside it remain available. Resistance is 0.32: the reading itself is an internal critical voice, and some communal actors argue for redirection, but the arrangement is not widely contested. The measurement series run on a single shared grid (0, 6, 12, 18, 24, 30) so every metric is authored at every examined point; extractiveness and theater rise as the apparatus consolidates, while the suppression requirement declines as the arrangement becomes normalized.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge structurally. From the rabbinic authorities' seat the arrangement is the maintenance of a commanded tradition under impossible conditions -- coordination, not extraction. From the academies' and scholars' seat it is a source of status and funding that would shrink if the sacrificial corpus lost its prestige. From the donor and student seats it is a cost paid in money and years. From the kohanim's seat it is an office that confers honor and restrictions without the service that defines it. From the communal service seekers' seat it is a diversion. The engine computes each seat's classification from power, exit, and beneficiary/victim position; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiaries are the academies and scholars who collect the funding and status produced by the apparatus; their exit is constrained or identity-locked, which puts them near the beneficiary end. The payers are the donors, students, kohanim, and service seekers who bear the material and biographical costs; their directionality sits nearer the target end, amplified by constrained exit. The authorities are the agenda setters: they administer the arrangement and are bound by the tradition they interpret, so they sit between -- they do not capture the extraction directly, but they depend on the status it produces. Women and the kohanim are structurally adjacent: they participate but do not set the agenda.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification keeps two errors apart. Read as pure coordination, the arrangement's extraction through status and diverted labor disappears; read as pure extraction, the genuine preservation of a legal corpus and of the live portions of Kodashim practice is denied. Tangled rope holds both: the same structure that transmits the laws also concentrates the benefits of transmitting them, and it requires active institutional enforcement to persist. The cost of fixing is prohibitive because the apparatus is fused with the authority structure that would have to do the fixing. The R5 genealogy records the obsolescence question in the open -- the founding problem is marked contested -- rather than letting a metric settle whether the mandate has outlived its function.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_divergence,
    'This constraint is the performance_only reading of kernel kodashim_commandment_status; where do the sibling readings differ structurally?',
    'Compare the readings'' beneficiary/victim structures and epsilon values over the same referent (the standing study apparatus): study_as_performance would relocate the coordination function into the study act itself, and messianic_deferral would make the suspension temporary, giving the arrangement a declared sunset at restoration.',
    'If study_as_performance is correct, the study discharges the obligation and extraction falls; if messianic_deferral is correct, the arrangement is transitional readiness rather than present performance, and its justification shifts from steady-state to sunset.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_divergence, conceptual, 'Location of the kernel contest across readings of kodashim_commandment_status.').

omega_variable(
    husk_versus_dormant_obligation,
    'Is the sacrificial commandment an empty husk without the altar, or a dormant obligation that revives with the Temple?',
    'Halakhic analysis of the obligation structure and the historical record of restoration expectation; compare how each reading justifies the continued study investment.',
    'If the obligation is dormant rather than empty, the study investment is a preservation duty and extraction falls; if it is a husk, the investment is diverted from live obligations and extraction rises.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(husk_versus_dormant_obligation, conceptual, 'Whether suspension empties the commandment or only pauses it.').

omega_variable(
    donor_transfer_voluntariness,
    'Is the transfer from donors extraction or voluntary religious giving?',
    'Measure donor exit costs: how much giving is tithe-obligated versus discretionary, and whether a donor can redirect funds to other institutions without loss of communal standing.',
    'Cheap, discretionary exit lowers extractiveness toward coordination; obligatory, socially enforced transfer raises it toward extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(donor_transfer_voluntariness, empirical, 'Voluntary giving versus socially enforced transfer.').

omega_variable(
    kohanim_net_position,
    'Do the kohanim net-benefit or net-pay under the arrangement?',
    'Compare the value of perquisites (terumah, firstborn, liturgical honor) against the cost of restrictions (marriage limits, impurity rules, an office that cannot be exercised).',
    'Determines whether the priestly seat''s directionality sits on the beneficiary or the target side.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kohanim_net_position, empirical, 'Net position of the priestly class.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(kodashim_commandment_status__performance_only, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(koda_tr_t0, kodashim_commandment_status__performance_only, theater_ratio, 0, 0.3).
narrative_ontology:measurement(koda_tr_t6, kodashim_commandment_status__performance_only, theater_ratio, 6, 0.33).
narrative_ontology:measurement(koda_tr_t12, kodashim_commandment_status__performance_only, theater_ratio, 12, 0.36).
narrative_ontology:measurement(koda_tr_t18, kodashim_commandment_status__performance_only, theater_ratio, 18, 0.39).
narrative_ontology:measurement(koda_tr_t24, kodashim_commandment_status__performance_only, theater_ratio, 24, 0.42).
narrative_ontology:measurement(koda_tr_t30, kodashim_commandment_status__performance_only, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(koda_be_t0, kodashim_commandment_status__performance_only, base_extractiveness, 0, 0.48).
narrative_ontology:measurement(koda_be_t6, kodashim_commandment_status__performance_only, base_extractiveness, 6, 0.51).
narrative_ontology:measurement(koda_be_t12, kodashim_commandment_status__performance_only, base_extractiveness, 12, 0.54).
narrative_ontology:measurement(koda_be_t18, kodashim_commandment_status__performance_only, base_extractiveness, 18, 0.56).
narrative_ontology:measurement(koda_be_t24, kodashim_commandment_status__performance_only, base_extractiveness, 24, 0.58).
narrative_ontology:measurement(koda_be_t30, kodashim_commandment_status__performance_only, base_extractiveness, 30, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(koda_su_t0, kodashim_commandment_status__performance_only, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(koda_su_t6, kodashim_commandment_status__performance_only, suppression_requirement, 6, 0.54).
narrative_ontology:measurement(koda_su_t12, kodashim_commandment_status__performance_only, suppression_requirement, 12, 0.52).
narrative_ontology:measurement(koda_su_t18, kodashim_commandment_status__performance_only, suppression_requirement, 18, 0.51).
narrative_ontology:measurement(koda_su_t24, kodashim_commandment_status__performance_only, suppression_requirement, 24, 0.49).
narrative_ontology:measurement(koda_su_t30, kodashim_commandment_status__performance_only, suppression_requirement, 30, 0.48).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(kodashim_commandment_status__performance_only, identity_coordination).
narrative_ontology:affects_constraint(kodashim_commandment_status__performance_only, kodashim_commandment_status__study_as_performance).
narrative_ontology:affects_constraint(kodashim_commandment_status__performance_only, kodashim_commandment_status__messianic_deferral).

% DUAL FORMULATION NOTE:
% The kernel kodashim_commandment_status decomposes into readings that differ on what occupies the sacrificial commandment in the Temple's absence. This reading (performance_only) treats the commandment as suspended and the study apparatus as a husk; the siblings treat study as performance or the suspension as temporary. Each reading authors its own epsilon over the same referent (the standing study apparatus), per the epsilon-invariance principle.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
