% ============================================================================
% CONSTRAINT STORY: end_of_life_authority__sanctity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_end_of_life_authority__sanctity_reading, []).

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
 *   constraint_id: end_of_life_authority__sanctity_reading
 *   human_readable: Categorical Prohibition on Intentional Life-Ending (Sanctity of Life Authority over Dying)
 *   domain: medical ethics / bioethics / end-of-life policy
 *
 * SUMMARY:
 *   The sanctity reading of end-of-life authority holds that human life has
 *   an intrinsic value no individual preference can authorize ending.
 *   Operationally it is a categorical prohibition on intentional life-ending,
 *   enforced through criminal law, medical licensure and institutional ethics
 *   review, with the physician's role confined to preservation and comfort.
 *   The prohibition is not merely a rule about killing: it allocates
 *   authority over the circumstances of dying to medical institutions,
 *   licensure boards and doctrinal authorities, and it channels the demand of
 *   the dying into hospice and palliative services. The story records the
 *   arrangement as a tangled rope: a real coordination function (the trust
 *   boundary that lets patients enter medical care, protection against
 *   coercion) fused with asymmetric extraction (the dying are denied
 *   authority over their dying, and the institutions that administer the
 *   prohibition hold the gatekeeping power and the resources). The seated
 *   parties experience the same structure very differently: from the
 *   institutional seat it is protective custody; from the dying patient's
 *   seat it is an enforced continuation of suffering whose only exits are
 *   refusal of treatment or terminal sedation at a physician's discretion.
 *   The epsilon referent is this standing arrangement as the reading would
 *   have it enforced, assessed by the reading's own lights; the reading's
 *   endorsed alternative is not the referent.
 *
 * KEY AGENTS:
 *   - - terminally_ill_requesting_patients: Primary target (powerless/constrained) - bears the prohibition's extraction; requests denied while dying
 *   - - pressured_vulnerable_patients: Named protected class, structurally cost-bearing (powerless/trapped) - the seat where the kernel's readings invert
 *   - - treating_physicians: Frontline enforcer and cost-bearer (organized/constrained) - administers the denial and absorbs the moral injury
 *   - - family_caregivers: Secondary target (moderate/constrained) - carries prolonged caregiving and legal exposure
 *   - - medical_institutions: Primary beneficiary and administrator (institutional/arbitrage) - controls access to the dying process and its resources
 *   - - hospice_and_palliative_providers: Beneficiary of demand channeling (organized/constrained) - receives every request the prohibition diverts
 *   - - religious_authorities: Doctrinal authority and beneficiary (institutional/arbitrage) - supplies the premise the prohibition vindicates
 *   - - licensure_and_prosecution_authorities: Enforcement seat (institutional/mobile) - operationalizes suppression
 *   - - dying_patients_advocacy_groups: Excluded voice (organized/trapped) - would object, has no standing, constituents are dying
 *   - - clinical_ethics_observers: Analytical observer (analytical/analytical) - sees the full structure without collecting or paying
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(end_of_life_authority__sanctity_reading, 0.58).
domain_priors:suppression_score(end_of_life_authority__sanctity_reading, 0.66).
domain_priors:theater_ratio(end_of_life_authority__sanctity_reading, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(end_of_life_authority__sanctity_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(end_of_life_authority__sanctity_reading, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(end_of_life_authority__sanctity_reading, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(end_of_life_authority__sanctity_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(end_of_life_authority__sanctity_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(end_of_life_authority__sanctity_reading, tangled_rope).
narrative_ontology:human_readable(end_of_life_authority__sanctity_reading, "Categorical Prohibition on Intentional Life-Ending (Sanctity of Life Authority over Dying)").
narrative_ontology:topic_domain(end_of_life_authority__sanctity_reading, "medical ethics / bioethics / end-of-life policy").

domain_priors:requires_active_enforcement(end_of_life_authority__sanctity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(end_of_life_authority__sanctity_reading, '000f0fb6-4103-4e11-89e2-a9978803a5d5').
narrative_ontology:cs_kernel_codification('000f0fb6-4103-4e11-89e2-a9978803a5d5', formalized).
narrative_ontology:cs_authority_grounding('000f0fb6-4103-4e11-89e2-a9978803a5d5', lineage).
narrative_ontology:cs_interpretation_layer_present('000f0fb6-4103-4e11-89e2-a9978803a5d5').
narrative_ontology:cs_reading_relation('000f0fb6-4103-4e11-89e2-a9978803a5d5', end_of_life_authority__autonomy_reading, forecloses).
narrative_ontology:cs_reading_relation('000f0fb6-4103-4e11-89e2-a9978803a5d5', end_of_life_authority__slippery_slope_mechanism, influences).
narrative_ontology:cs_axiom('000f0fb6-4103-4e11-89e2-a9978803a5d5', foundational, intentional_life_ending_categorically_impermissible).
narrative_ontology:cs_axiom_status(intentional_life_ending_categorically_impermissible, holdable).
narrative_ontology:cs_axiom_grounding('000f0fb6-4103-4e11-89e2-a9978803a5d5', intentional_life_ending_categorically_impermissible, deontological).
narrative_ontology:cs_axiom('000f0fb6-4103-4e11-89e2-a9978803a5d5', secondary, legalization_expands_coercion_of_vulnerable).
narrative_ontology:cs_axiom_status(legalization_expands_coercion_of_vulnerable, holdable).
narrative_ontology:cs_axiom_grounding('000f0fb6-4103-4e11-89e2-a9978803a5d5', legalization_expands_coercion_of_vulnerable, empirically_contingent).
narrative_ontology:cs_reference_frame('000f0fb6-4103-4e11-89e2-a9978803a5d5', inviolability_of_innocent_life).
narrative_ontology:cs_drift_state('000f0fb6-4103-4e11-89e2-a9978803a5d5', contemporary_assisted_dying_legalization, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('000f0fb6-4103-4e11-89e2-a9978803a5d5', '').
narrative_ontology:cs_kernel_id(end_of_life_authority__sanctity_reading, end_of_life_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(end_of_life_authority__sanctity_reading, medical_institutions).
narrative_ontology:constraint_beneficiary(end_of_life_authority__sanctity_reading, religious_authorities).
narrative_ontology:constraint_beneficiary(end_of_life_authority__sanctity_reading, hospice_and_palliative_providers).
narrative_ontology:constraint_victim(end_of_life_authority__sanctity_reading, terminally_ill_requesting_patients).
narrative_ontology:constraint_victim(end_of_life_authority__sanctity_reading, pressured_vulnerable_patients).
narrative_ontology:constraint_victim(end_of_life_authority__sanctity_reading, treating_physicians).
narrative_ontology:constraint_victim(end_of_life_authority__sanctity_reading, family_caregivers).
narrative_ontology:constraint_vindicates(end_of_life_authority__sanctity_reading, intrinsic_value_of_life_doctrine).
narrative_ontology:constraint_vindicates(end_of_life_authority__sanctity_reading, hippocratic_nonmaleficence_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hospitals, health systems and ethics committees that administer end-of-life policy at the bedside: they govern withdrawal of treatment, sedation, do-not-resuscitate orders, and the institutional response to a request for assistance in dying. The prohibition leaves them the gatekeepers of the dying process and the custodians of its resources. Their exit is real: they can shift policy, relocate services, or lobby, and they collect institutional authority from the arrangement they administer.
narrative_ontology:constraint_stakeholder(end_of_life_authority__sanctity_reading, medical_institutions, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(end_of_life_authority__sanctity_reading, medical_institutions, beneficiary).

% Doctrinal bodies that supply the premise that life has a value no preference can override. They provide no clinical care, but the prohibition vindicates their doctrine in law and medical practice and their moral standing is sustained by it. Their horizon is civilizational and their exit is broad: they can reinterpret doctrine, tolerate permissive jurisdictions, or retreat from policy engagement without losing institutional existence.
narrative_ontology:constraint_stakeholder(end_of_life_authority__sanctity_reading, religious_authorities, beneficiary,
    institutional, civilizational, arbitrage, global).

% Institutions and professional groups whose funding, staffing and standing depend on the mandate that dying patients be served only by comfort care. The prohibition channels every request for a hastened death into their services. They relieve real suffering, and they also capture the demand the prohibition produces. Their exit is constrained: they cannot serve patients who want assistance without risking licensure, and they cannot easily refuse the role the prohibition assigns them.
narrative_ontology:constraint_stakeholder(end_of_life_authority__sanctity_reading, hospice_and_palliative_providers, beneficiary,
    organized, biographical, constrained, national).

% Competent dying patients who ask for help in ending their lives and are refused. They bear the prohibition directly: their suffering is not theirs to end, their requests are routed to palliative alternatives they may not want, and their only legal exits are refusal of life-sustaining treatment, physician-discretionary terminal sedation, or travel to a permissive jurisdiction if they have the resources. They are not in the policy conversation; they die inside the regime.
narrative_ontology:constraint_stakeholder(end_of_life_authority__sanctity_reading, terminally_ill_requesting_patients, payer,
    powerless, immediate, constrained, local).

% Elderly, disabled and economically disadvantaged patients at risk of coercion in any direction. The prohibition names them as the class it protects from pressure to die; they also bear its costs, being subject to pressure to decline burdensome treatment, spoken for rather than with, and without exit from the institution that controls their care. They are the seat where the kernel's readings disagree most sharply: protected or silenced.
narrative_ontology:constraint_stakeholder(end_of_life_authority__sanctity_reading, pressured_vulnerable_patients, payer,
    powerless, biographical, trapped, local).

% Bedside clinicians who must deny requests, offer alternatives, document capacity, and expose themselves to licensure and criminal risk if they act. They administer the prohibition and bear its moral cost: many enter medicine to relieve suffering and find the prohibition forces them to prolong it. Their exit is constrained; changing practice means changing specialty, jurisdiction, or career.
narrative_ontology:constraint_stakeholder(end_of_life_authority__sanctity_reading, treating_physicians, payer,
    organized, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(end_of_life_authority__sanctity_reading, treating_physicians, agenda_setter).

% Partners, children and parents who provide care through a prolonged dying and who may be legally exposed if they assist. They carry the extended caregiving burden the prohibition imposes, and they are usually the ones who hear the request the patient cannot legally act on. Their exit is constrained: they cannot leave the dying person, and the arrangement extends the period over which they must watch.
narrative_ontology:constraint_stakeholder(end_of_life_authority__sanctity_reading, family_caregivers, payer,
    moderate, biographical, constrained, local).

% Medical boards, prosecutors and coroners who enforce the prohibition through discipline and criminal exposure. They hold institutional authority and could in principle shift enforcement priorities, but they are bound by statute and political accountability. They are the seat where suppression is operational rather than doctrinal.
narrative_ontology:constraint_stakeholder(end_of_life_authority__sanctity_reading, licensure_and_prosecution_authorities, agenda_setter,
    institutional, generational, mobile, national).

% Organizations and individuals who would argue for legal access to assistance in dying. In prohibition jurisdictions they are structurally excluded from the clinical and legislative conversation: no seat at the ethics committee, no standing in hospital policy, and their constituents are dying. They are trapped in that their members cannot wait out the prohibition.
narrative_ontology:constraint_stakeholder(end_of_life_authority__sanctity_reading, dying_patients_advocacy_groups, excluded,
    organized, biographical, trapped, national).

% Comparative bioethicists, non-authoritative ethics committee members, and researchers who study end-of-life policy across jurisdictions. They see the full structure: the coordination function, the extraction, and the divergence between the seats. They neither collect from the arrangement nor bear its costs directly.
narrative_ontology:constraint_stakeholder(end_of_life_authority__sanctity_reading, clinical_ethics_observers, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(end_of_life_authority__sanctity_reading, medical_institutions).
narrative_ontology:fixing_cost_class(end_of_life_authority__sanctity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single moral boundary around the medical role so that a patient can enter a physician's care without fear of being killed, and coordinates a shared standard that shields people facing coercion, depression or economic pressure from a decision made under duress.
% TRANSFER_FUNCTION: Moves authority over the timing and manner of death from patients to medical institutions, licensure boards and doctrinal authorities; channels the demand of the dying into hospice and palliative services; converts terminal suffering into institutional custody.
% ABSENT_VOICES: Competent dying patients who want assistance, and patients in under-resourced settings whose suffering palliative care does not actually relieve, are not in the policy conversation in prohibition jurisdictions; they die inside the regime without a seat. Disability-rights organizations are themselves split and appear on both sides. Pairs with dying_patients_advocacy_groups (excluded).
% DISAPPEARANCE_RATIONALE: If the prohibition vanished overnight, criminal codes, medical licensure, hospice financing, ethics-committee authority and the moral identity of the physician would all reorganize within a decade: patients would gain direct authority over dying and the palliative sector would lose its monopoly on the demand. The rearrangement is not merely administrative; the trust boundary the Hippocratic tradition established would be renegotiated.
% FOUNDING_PROBLEM: In an era with no anesthesia, no reliable prognosis and no consent framework, a patient entering a physician's care had no guarantee against being killed for convenience or family interest; the Hippocratic prohibition created a trust boundary that made medicine possible, and religious and legal authority generalized it into the inviolability of innocent life.
% FOUNDING_PROBLEM_CORROBORATION: Religious authorities and sanctity-oriented medical organizations attest the problem is still live, citing coercion of the vulnerable in permissive jurisdictions. Hospice and palliative researchers, comparative data from Oregon, the Netherlands, Canada and Belgium, and disability-rights voices on both sides contest it from outside the beneficiary set. No beneficiary-independent consensus exists; the founding problem's status is the kernel's central dispute.
narrative_ontology:disappearance_verdict(end_of_life_authority__sanctity_reading, world_rearranges).
narrative_ontology:founding_problem_status(end_of_life_authority__sanctity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(end_of_life_authority__sanctity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(end_of_life_authority__sanctity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(end_of_life_authority__sanctity_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(end_of_life_authority__sanctity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(end_of_life_authority__sanctity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(end_of_life_authority__sanctity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed type is tangled_rope, and the claim is authored independently of the metrics. It is not a mountain: the prohibition meets organized resistance (0.58), alternatives are only partly collapsed (0.52), and its persistence depends on active enforcement rather than natural necessity. It is not a pure snare: the coordination function is genuine - a patient can enter a physician's care without fear of being killed, and coercion risk is a real collective-action problem. It is not a pure rope either, because the extraction is asymmetric and institutionalized. Extraction 0.58 reflects that most of the arrangement's cost lands on those denied authority over dying, their caregivers, and bedside physicians, while part of the arrangement's work is genuine protection. Suppression 0.66 reflects criminal exposure, licensure threat, and gatekeeping over analgesia and sedation. Theater 0.44: the palliative justification is partly real (hospice relieves genuine suffering) and partly performative (the existence of palliative care is offered as a complete answer to requests it does not relieve, and ethics consultation absorbs objections without changing outcomes). The shared six-point measurement grid tracks the historical substitution: as cure became less central at the end of life, the justification migrated from saving lives to palliative sufficiency without the prohibition's scope contracting, while enforcement softened (0.82 to 0.66) as medical boards absorbed what criminal courts once did.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter and beneficiary seats the arrangement reads as lawful protection and legitimate moral authority: the constraint is a shield. From the payer seats the same structure reads as externally imposed continuation of suffering whose justification is not theirs to evaluate: the constraint is a cage. Bedside physicians sit between - they administer the prohibition and bear its moral cost - which is why their seat should compute nearer the target end than the institutional seats despite comparable nominal power. The engine computes this divergence from the structural data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations drive d down for medical_institutions, religious_authorities and hospice_and_palliative_providers: the arrangement channels demand, authority and resources to them, and all three hold arbitrage or constrained exits from their own position. Victim declarations drive d up for terminally_ill_requesting_patients and pressured_vulnerable_patients: they bear the denial, and their exit options (constrained and trapped respectively) keep them near the full-target end. Treating_physicians and family_caregivers are payers with constrained exit: they carry enforcement risk and caregiving cost without collecting the gains. No overrides are declared: the derivation from beneficiary/victim declarations plus exit options already separates the seats, because the exits differ sharply (arbitrage for the institutional seats, constrained or trapped for the cost-bearing ones).
 *
 * MANDATROPHY ANALYSIS:
 *   The R5 mismatch test is the key here: founding_problem_status is contested rather than dead, so the mismatch consumer (dead plus world_rearranges) does not fire and the prohibition is not flagged as a zombie. The theater trend is the evidence that would matter if the status were resolved: the founding problem - a trust boundary in an era of unanesthetized surgery and no consent framework - is plausibly obsolete in its original form while the arrangement persists on a different justification (protection of the vulnerable). Whether that is a genuine successor function or a post-hoc rationalization is exactly what the contested status records. The classification prevents both errors: it does not read the prohibition as a pure snare (which would ignore the real coordination) and does not read it as a pure rope (which would ignore who pays).
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_end_of_life_authority,
    'This constraint is one reading (sanctity_reading) of the contested kernel end_of_life_authority. Where is the disagreement located, and what would the sibling readings change structurally?',
    'Cross-reading compilation: generate end_of_life_authority__autonomy_reading and end_of_life_authority__slippery_slope_mechanism from the same kernel and compare victim sets, directionality and epsilon.',
    'The sanctity reading locates authority in a value prior to preference; the autonomy reading locates it in the patient; the slope reading locates it in the empirical record of expansion. Sanctity and autonomy invert the victim set (pressured-vulnerable protected vs endangered; dying requesters denied vs served). If the autonomy reading''s evidence prevails, this reading''s deontological axiom is not refuted but its secondary empirical axiom is overridden.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_end_of_life_authority, conceptual, 'Committer omega: kernel identity, reading location, and sibling structural deltas.').

omega_variable(
    vulnerability_protection_or_silencing,
    'Are pressured-vulnerable patients protected by the categorical prohibition, or do they bear its costs while being spoken for?',
    'Empirical study of end-of-life decision-making for elderly, disabled and economically disadvantaged patients in prohibition versus permissive jurisdictions, including those who never request assistance; interview data on whether patients experience the prohibition as protection or as pressure to accept burdensome treatment.',
    'Determines whether pressured_vulnerable_patients belongs in the victim set (as authored here) or the beneficiary set (as the reading''s own account has it) - a seat-level inversion that would flip the sign of the constraint''s coordination function.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(vulnerability_protection_or_silencing, empirical, 'Whether the vulnerable are protected or silenced by the prohibition.').

omega_variable(
    coercion_direction_ambiguity,
    'Does coercion risk run toward death (if assistance is legalized) or toward prolonged suffering and unwanted treatment (under prohibition)?',
    'Comparative survey of end-of-life experience in permissive and prohibition jurisdictions, including patients who never request assistance; track both assisted-dying requests made under duress and unwanted life-sustaining treatment under prohibition.',
    'Flips which population is the constraint''s victim. If coercion runs toward suffering, the prohibition manufactures victims where it claims to prevent them; if toward death, the autonomy reading''s framework manufactures them.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coercion_direction_ambiguity, empirical, 'Direction of coercion pressure at the end of life.').

omega_variable(
    intrinsic_value_grounding_type,
    'Is the intrinsic value of human life a deontological premise immune to evidence, or a compressed empirical claim about the social consequences of permitting killing?',
    'Forensic analysis of legal, clinical and doctrinal documents tracking whether the argument shifts registers between deontology and empirical consequence when challenged.',
    'If deontological, the reading''s axiom does not route to foreclosure regardless of drift. If empirically contingent, comparative data from permissive jurisdictions can override it and the reading becomes vulnerable to axiom_overriding.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(intrinsic_value_grounding_type, conceptual, 'Grounding type of the sanctity axiom.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression experienced by patients structural (criminal law, licensure, institutional gatekeeping) or internalized (moral guilt, religious formation, the medicalization of suffering)?',
    'Post-relaxation trajectory: in jurisdictions that legalized, do patients still fail to request because of internalized prohibition, and does the request rate lag legal availability?',
    'If internalized, effective suppression is higher than the structural 0.66 suggests and exit options are more constrained than the recorded fields show; the seat''s directionality sits nearer the full-target end than the structural derivation gives.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression of the wish to die.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(end_of_life_authority__sanctity_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(end__tr_t0, end_of_life_authority__sanctity_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(end__tr_t12, end_of_life_authority__sanctity_reading, theater_ratio, 12, 0.18).
narrative_ontology:measurement(end__tr_t24, end_of_life_authority__sanctity_reading, theater_ratio, 24, 0.24).
narrative_ontology:measurement(end__tr_t36, end_of_life_authority__sanctity_reading, theater_ratio, 36, 0.31).
narrative_ontology:measurement(end__tr_t48, end_of_life_authority__sanctity_reading, theater_ratio, 48, 0.38).
narrative_ontology:measurement(end__tr_t60, end_of_life_authority__sanctity_reading, theater_ratio, 60, 0.44).

% Extraction over time
narrative_ontology:measurement(end__be_t0, end_of_life_authority__sanctity_reading, base_extractiveness, 0, 0.48).
narrative_ontology:measurement(end__be_t12, end_of_life_authority__sanctity_reading, base_extractiveness, 12, 0.5).
narrative_ontology:measurement(end__be_t24, end_of_life_authority__sanctity_reading, base_extractiveness, 24, 0.53).
narrative_ontology:measurement(end__be_t36, end_of_life_authority__sanctity_reading, base_extractiveness, 36, 0.55).
narrative_ontology:measurement(end__be_t48, end_of_life_authority__sanctity_reading, base_extractiveness, 48, 0.57).
narrative_ontology:measurement(end__be_t60, end_of_life_authority__sanctity_reading, base_extractiveness, 60, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(end__su_t0, end_of_life_authority__sanctity_reading, suppression_requirement, 0, 0.82).
narrative_ontology:measurement(end__su_t12, end_of_life_authority__sanctity_reading, suppression_requirement, 12, 0.8).
narrative_ontology:measurement(end__su_t24, end_of_life_authority__sanctity_reading, suppression_requirement, 24, 0.76).
narrative_ontology:measurement(end__su_t36, end_of_life_authority__sanctity_reading, suppression_requirement, 36, 0.72).
narrative_ontology:measurement(end__su_t48, end_of_life_authority__sanctity_reading, suppression_requirement, 48, 0.69).
narrative_ontology:measurement(end__su_t60, end_of_life_authority__sanctity_reading, suppression_requirement, 60, 0.66).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(end_of_life_authority__sanctity_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(end_of_life_authority__sanctity_reading, end_of_life_authority__autonomy_reading).
narrative_ontology:affects_constraint(end_of_life_authority__sanctity_reading, end_of_life_authority__slippery_slope_mechanism).

% DUAL FORMULATION NOTE:
% Constraint family end_of_life_authority (kernel: who holds authority over the circumstances of dying). This story is the sanctity_reading; sibling stories are end_of_life_authority__autonomy_reading and end_of_life_authority__slippery_slope_mechanism. The family is decomposed rather than merged because the readings assign different epsilon, different victim sets and different grounding types to the same referent; per DP-001 each gets its own stable epsilon. The deltas are recorded in the kernel omegas rather than folded into this constraint's classification.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
