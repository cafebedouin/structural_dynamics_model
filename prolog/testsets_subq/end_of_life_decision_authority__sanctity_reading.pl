% ============================================================================
% CONSTRAINT STORY: end_of_life_decision_authority__sanctity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_end_of_life_decision_authority__sanctity_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: end_of_life_decision_authority__sanctity_reading
 *   human_readable: Sanctity of Life at the End of Life: Intrinsic Value Independent of Will
 *   domain: medical_ethics/bioethics/end_of_life_policy
 *
 * SUMMARY:
 *   The sanctity reading of end-of-life authority holds that human life has
 *   value independent of the will of the one whose life it is, so that
 *   intentionally ending a life is always a violation and authority over
 *   dying rests in a value no one can waive. Structurally it is a normative
 *   order enforced through criminal law, professional licensure, and
 *   institutional ethics: medical boards draw the line between letting die
 *   and killing, religious authority supplies the doctrine the line rests on,
 *   hospice institutions are the mandated alternative to the death that may
 *   not be provided, and dying patients, families, and incapacitated people
 *   bear the cost of the line. The reading is a genuine protection for people
 *   whose wishes may be compromised by depression, coercion, or family
 *   interest, and it is also an authority structure that extracts from people
 *   whose suffering it treats as external to the question. This story authors
 *   it as a tangled rope: coordination and extraction through the same
 *   structure, neither reducible to the other.
 *
 * KEY AGENTS:
 *   - medical_licensing_and_regulatory_boards: agenda setter (institutional/constrained) - draw and enforce the treatment-versus-killing line
 *   - religious_magisterium: beneficiary and agenda setter (institutional/constrained) - moral authority whose doctrine the line enacts
 *   - hospice_and_palliative_care_institutions: beneficiary (institutional/constrained) - the mandated alternative that receives the demand
 *   - bedside_clinicians: agenda setter and payer (moderate/constrained) - apply the line and absorb the moral distress
 *   - terminally_ill_patients_with_intractable_suffering: primary payer (powerless/constrained) - refused, and bearing the suffering
 *   - cognitively_impaired_patients: payer (powerless/trapped) - decided for, by an apparatus that discounts their statements
 *   - family_caregivers: payer (moderate/constrained) - carry care costs and surrogate authority
 *   - disability_advocacy_coalitions: beneficiary and payer (organized/constrained) - protected and discounted by the same apparatus
 *   - hastened_death_providers_in_permissive_jurisdictions: excluded (organized/mobile) - hold evidence the regime does not admit
 *   - bioethics_commissions: analytical observer (institutional/analytical) - formulate the doctrinal distinctions
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(end_of_life_decision_authority__sanctity_reading, 0.52).
domain_priors:suppression_score(end_of_life_decision_authority__sanctity_reading, 0.72).
domain_priors:theater_ratio(end_of_life_decision_authority__sanctity_reading, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(end_of_life_decision_authority__sanctity_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(end_of_life_decision_authority__sanctity_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(end_of_life_decision_authority__sanctity_reading, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(end_of_life_decision_authority__sanctity_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(end_of_life_decision_authority__sanctity_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(end_of_life_decision_authority__sanctity_reading, tangled_rope).
narrative_ontology:human_readable(end_of_life_decision_authority__sanctity_reading, "Sanctity of Life at the End of Life: Intrinsic Value Independent of Will").
narrative_ontology:topic_domain(end_of_life_decision_authority__sanctity_reading, "medical_ethics/bioethics/end_of_life_policy").

domain_priors:requires_active_enforcement(end_of_life_decision_authority__sanctity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(end_of_life_decision_authority__sanctity_reading, '73d23bac-34a7-4fdf-825d-3b5111b2d25a').
narrative_ontology:cs_kernel_codification('73d23bac-34a7-4fdf-825d-3b5111b2d25a', formalized).
narrative_ontology:cs_authority_grounding('73d23bac-34a7-4fdf-825d-3b5111b2d25a', lineage).
narrative_ontology:cs_interpretation_layer_present('73d23bac-34a7-4fdf-825d-3b5111b2d25a').
narrative_ontology:cs_reading_relation('73d23bac-34a7-4fdf-825d-3b5111b2d25a', end_of_life_decision_authority__autonomy_reading, forecloses).
narrative_ontology:cs_reading_relation('73d23bac-34a7-4fdf-825d-3b5111b2d25a', end_of_life_decision_authority__vulnerability_protection_reading, influences).
narrative_ontology:cs_axiom('73d23bac-34a7-4fdf-825d-3b5111b2d25a', foundational, life_value_independent_of_will).
narrative_ontology:cs_axiom_status(life_value_independent_of_will, holdable).
narrative_ontology:cs_axiom_grounding('73d23bac-34a7-4fdf-825d-3b5111b2d25a', life_value_independent_of_will, deontological).
narrative_ontology:cs_axiom('73d23bac-34a7-4fdf-825d-3b5111b2d25a', secondary, healer_role_excludes_lethal_provision).
narrative_ontology:cs_axiom_status(healer_role_excludes_lethal_provision, holdable).
narrative_ontology:cs_axiom_grounding('73d23bac-34a7-4fdf-825d-3b5111b2d25a', healer_role_excludes_lethal_provision, conventional).
narrative_ontology:cs_axiom('73d23bac-34a7-4fdf-825d-3b5111b2d25a', secondary, opioid_risk_of_hastened_death_categorically_forbidden).
narrative_ontology:cs_axiom_status(opioid_risk_of_hastened_death_categorically_forbidden, overridden).
narrative_ontology:cs_axiom_grounding('73d23bac-34a7-4fdf-825d-3b5111b2d25a', opioid_risk_of_hastened_death_categorically_forbidden, deontological).
narrative_ontology:cs_reference_frame('73d23bac-34a7-4fdf-825d-3b5111b2d25a', intrinsic_life_sanctity_frame).
narrative_ontology:cs_drift_state('73d23bac-34a7-4fdf-825d-3b5111b2d25a', contemporary_secularized_biomedicine, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('73d23bac-34a7-4fdf-825d-3b5111b2d25a', '').
narrative_ontology:cs_kernel_id(end_of_life_decision_authority__sanctity_reading, end_of_life_decision_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(end_of_life_decision_authority__sanctity_reading, religious_magisterium).
narrative_ontology:constraint_beneficiary(end_of_life_decision_authority__sanctity_reading, hospice_and_palliative_care_institutions).
narrative_ontology:constraint_beneficiary(end_of_life_decision_authority__sanctity_reading, disability_advocacy_coalitions).
narrative_ontology:constraint_victim(end_of_life_decision_authority__sanctity_reading, terminally_ill_patients_with_intractable_suffering).
narrative_ontology:constraint_victim(end_of_life_decision_authority__sanctity_reading, cognitively_impaired_patients).
narrative_ontology:constraint_victim(end_of_life_decision_authority__sanctity_reading, family_caregivers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(end_of_life_decision_authority__sanctity_reading, bedside_clinicians).
narrative_ontology:constraint_victim(end_of_life_decision_authority__sanctity_reading, disability_advocacy_coalitions).
narrative_ontology:constraint_vindicates(end_of_life_decision_authority__sanctity_reading, intrinsic_life_value_doctrine).
narrative_ontology:constraint_vindicates(end_of_life_decision_authority__sanctity_reading, healer_role_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Define what counts as treatment rather than killing at the bedside: withdrawing a ventilator is lawful, injecting a lethal dose is not. They discipline clinicians who cross the line, control access to controlled substances, and staff the committees that adjudicate hard cases. They bear almost none of the suffering the prohibition produces, and they lose jurisdiction if the line moves.
narrative_ontology:constraint_stakeholder(end_of_life_decision_authority__sanctity_reading, medical_licensing_and_regulatory_boards, agenda_setter,
    institutional, generational, constrained, national).

% Holds that life is a gift under a sovereignty not one's own, and teaches that intentional ending is always a violation. Its doctrine is enacted in criminal law and echoed in professional codes across many jurisdictions; its moral authority is vindicated each time the prohibition is enforced. It bears no legal liability for the suffering the prohibition produces, though it claims pastoral care of the dying.
narrative_ontology:constraint_stakeholder(end_of_life_decision_authority__sanctity_reading, religious_magisterium, beneficiary,
    institutional, civilizational, constrained, global).
narrative_ontology:stakeholder_secondary_role(end_of_life_decision_authority__sanctity_reading, religious_magisterium, agenda_setter).

% Are the designated alternative: the prohibition routes every request for a hastened death into their care, and their public funding and professional standing rest on being the answer to suffering. Their clinicians are divided on legalization, and they absorb the hardest cases, including patients whose pain does not yield to what they can offer.
narrative_ontology:constraint_stakeholder(end_of_life_decision_authority__sanctity_reading, hospice_and_palliative_care_institutions, beneficiary,
    institutional, biographical, constrained, national).

% Carry out the prohibition at the bedside: refuse the request, offer sedation, titrate opioids, write the orders, document intent. They bear moral distress when suffering continues and legal exposure when a dose hastens death, and their professional identity is bound up with the role that decides. They can leave the specialty, but not the decision at the bedside.
narrative_ontology:constraint_stakeholder(end_of_life_decision_authority__sanctity_reading, bedside_clinicians, agenda_setter,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(end_of_life_decision_authority__sanctity_reading, bedside_clinicians, payer).

% Ask for an end to their dying and are refused. They can refuse treatment, accept deep sedation, stop eating and drinking, or travel to a permissive jurisdiction if they have money, capacity, and mobility; those without any of these are held in place. Their suffering is the cost by which the prohibition is justified, and under the norm it is not theirs to weigh.
narrative_ontology:constraint_stakeholder(end_of_life_decision_authority__sanctity_reading, terminally_ill_patients_with_intractable_suffering, payer,
    powerless, biographical, constrained, national).

% Their advance directives and prior statements are weighed by surrogates, guardians, and boards that may discount them as non-autonomous. They are protected from being killed and also from deciding, and they cannot exit the institution that decides for them.
narrative_ontology:constraint_stakeholder(end_of_life_decision_authority__sanctity_reading, cognitively_impaired_patients, payer,
    powerless, biographical, trapped, local).

% Provide unpaid care for months to years and hold surrogate authority in the final weeks. They bear the financial and emotional costs the prohibition leaves with the household, and are suspected of pressure whichever way they decide: too eager to end it, or too reluctant to let go.
narrative_ontology:constraint_stakeholder(end_of_life_decision_authority__sanctity_reading, family_caregivers, payer,
    moderate, biographical, constrained, local).

% Support the prohibition as protection against the message that life with disability is not worth living, and are in the same breath told their own judgments about their lives are not reliable. Their members are protected by the apparatus and have their autonomy discounted by it.
narrative_ontology:constraint_stakeholder(end_of_life_decision_authority__sanctity_reading, disability_advocacy_coalitions, beneficiary,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(end_of_life_decision_authority__sanctity_reading, disability_advocacy_coalitions, payer).

% Hold the empirical record on outcomes, complication rates, coercion review, and regret from jurisdictions where hastened death is lawful. Their evidence is not admitted as legislative testimony in the jurisdictions that maintain the prohibition, and they have no standing in its enforcement.
narrative_ontology:constraint_stakeholder(end_of_life_decision_authority__sanctity_reading, hastened_death_providers_in_permissive_jurisdictions, excluded,
    organized, biographical, mobile, global).

% Adjudicate hard cases and recommend policy, and produce the doctrinal formulations (double effect, ordinary versus extraordinary means, proportionate sedation) that let the apparatus distinguish permitted from prohibited acts. They neither bear the suffering nor collect the authority those distinctions protect.
narrative_ontology:constraint_stakeholder(end_of_life_decision_authority__sanctity_reading, bioethics_commissions, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(end_of_life_decision_authority__sanctity_reading, diffuse).
narrative_ontology:fixing_cost_class(end_of_life_decision_authority__sanctity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a shared and non-waivable moral baseline against intentional killing, which underwrites medical trust (a patient need not fear that the clinician may end their life), protects people whose judgment is compromised by depression, coercion, or family interest, and routes the dying into care rather than into a decision burden.
% TRANSFER_FUNCTION: Moves authority over the end of life from the patient and family to medical boards, religious authority, and the state; moves the cost of the prohibition (unrelieved suffering, care labor) onto patients and households; moves the mandate and the funding to hospice institutions.
% ABSENT_VOICES: The people actually dying are rarely in the room: they are sedated, incapacitated, or represented by surrogates. The structurally excluded voices are those patients themselves and the practitioners from permissive jurisdictions whose outcome data is not admitted into the legislative record.
% DISAPPEARANCE_RATIONALE: If the prohibition and its enforcement vanished overnight, licensing boards would lose their central gatekeeping question, hospice would lose its mandated position, criminal codes would be rewritten, and dying patients would face an open decision rather than a closed one. The moral order that makes the healer's role meaningful would reorganize within a generation.
% FOUNDING_PROBLEM: Twentieth-century medicine acquired the power both to extend dying and to end it: ventilators, antibiotics, dialysis, opioids, anesthesia. A line was needed between acts that let death come and acts that cause it, so that clinicians, patients, and families could act at the bedside without every decision becoming a killing.
% FOUNDING_PROBLEM_CORROBORATION: The magisterium and hospice institutions attest that the problem is live: without the line, medicine would be licensed to kill under pressure. Patients, families, and the excluded permissive-jurisdiction providers attest that the line has become an instrument of authority as much as a protection, since jurisdictions with lawful hastened death have not collapsed into the abuse the prohibition predicted. Disability coalitions attest the protective concern is real while disputing that the prohibition is what delivers it. No party outside the benefiting institutions attests that the original problem remains unchanged.
narrative_ontology:disappearance_verdict(end_of_life_decision_authority__sanctity_reading, world_rearranges).
narrative_ontology:founding_problem_status(end_of_life_decision_authority__sanctity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(end_of_life_decision_authority__sanctity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(end_of_life_decision_authority__sanctity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(end_of_life_decision_authority__sanctity_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(end_of_life_decision_authority__sanctity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(end_of_life_decision_authority__sanctity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(end_of_life_decision_authority__sanctity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is authored at 0.52: not the near-zero a natural-law claim would carry, and not the near-one a pure extraction would carry. The prohibition really does protect people whose judgment is compromised, and it really does impose unrelieved suffering on people who are refused. Suppression is 0.72 because persistence is not self-enforcing: criminal prohibition, controlled-substance regulation, licensure, capacity assessment, and border control are all part of holding the line. Accessibility collapse is 0.55 because alternatives persist around the prohibition: refusal of treatment, palliative sedation, stopping eating and drinking, and travel for those with money and capacity. Resistance is 0.55: litigation, referenda, and clinical practice in permissive jurisdictions are real opposition, not noise. Theater is 0.34: the double-effect boundary and the claim that palliative care can relieve essentially all suffering do justificatory work that practice does not fully support, while enforcement itself remains functional rather than ritual. The measurement grid is shared across all three tracked metrics, so no row substitutes an end-state scalar for a missing point. The receipt surface is authored as diffuse because no single seat concentrates the gains (authority is split among boards, the magisterium, and hospice) with a prohibitive fixing cost given constitutional-level entrenchment where the norm persists; the inert-piton reading does not follow, because enforcement is active, the coordination function is live, and resistance is real.
 *
 * PERSPECTIVAL GAP:
 *   From the boards' and the magisterium's seats the arrangement is a protective order that costs them nothing; from the patient's seat it is a refusal of the only exit they are asking for, delivered by people who do not bear the pain. The engine should compute these seats differently from the same structural data: the magisterium is a beneficiary with constrained exit (low directionality), the dying patient a powerless payer with constrained exit (high directionality). The reading's own claim is that there is no gap, because the patient's good is identical with the life preserved; the structural data says there is one, because the cost and the authority sit in different seats.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the seats that collect without bearing: religious authority whose doctrine is enacted, hospice institutions that receive the mandated demand, and disability coalitions whose protective concern is served while their members' autonomy is discounted. Payers are the seats that bear: dying patients with intractable suffering, incapacitated patients whose prior statements are weighed away, and families carrying care costs and surrogate responsibility. Clinicians are dual: they administer the line and absorb its moral distress. Permissive-jurisdiction providers are excluded rather than coordinated: their evidence is not admitted, so they sit outside the structure rather than paying into it.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate was to keep medicine from becoming an instrument of killing and to protect the vulnerable from being dispatched. It is partly live and partly outlived: the protection is genuine for people under pressure, while the doctrines sustaining the prohibition are doing more justificatory work each decade and the institutions holding the line collect authority from it. Classifying the reading as it claims to be, a mountain of moral fact, would hide both the enforcement and the beneficiaries; classifying it as a pure snare would hide the real protection. Tangled rope keeps both in view, and the R5 status 'contested' records that the founding problem is neither plainly live nor plainly dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    suffering_externalization,
    'The reading treats the patient''s suffering as not decisive against the intrinsic value of their life. Is that a defensible moral weighting, or a cost shifted onto the only person who bears it?',
    'Compare jurisdictions with and without lawful hastened death on terminal suffering, sedation use, and household burden, and test whether the sanctity position can be held without treating the sufferer''s own testimony as irrelevant.',
    'If the reading cannot answer the sufferer''s testimony, the constraint''s extractiveness is higher than its protectiveness; if it can, the measured extraction is the price of a genuine moral good.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suffering_externalization, preference, 'Whether externalizing the patient''s suffering is a moral stance or a shifted cost.').

omega_variable(
    natural_law_or_constructed,
    'Is the sanctity norm a feature of moral reality that would hold regardless of who defends it, or a constructed institutional arrangement sustained by identifiable beneficiaries?',
    'Structural test: check persistence without enforcement. The legal form of the norm tracks political power across jurisdictions (Oregon, Canada, Belgium versus Poland, Japan), which settles the constructed question for the legal arrangement and leaves the moral-fact question open.',
    'If natural law, the beneficiaries'' gains are incidental; if constructed, the beneficiaries'' presence is diagnostic of a false summit.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(natural_law_or_constructed, conceptual, 'Natural moral law versus constructed arrangement.').

omega_variable(
    pressured_vulnerable_direction,
    'Does the prohibition protect pressured and vulnerable people from being pushed toward death, or does it also push them toward continued suffering through family burden, cost, and institutional convenience?',
    'Post-legalization coercion-review outcomes, plus interviews with disabled and chronically ill people under both regimes about which direction the pressure runs.',
    'If pressure runs both ways, the vulnerability justification covers only half the structure and the victim set must include the pressured-to-continue as well as the pressured-to-die.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(pressured_vulnerable_direction, empirical, 'Direction of pressure on vulnerable patients.').

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the end_of_life_decision_authority kernel. Where exactly does the sanctity reading differ structurally from its sibling readings?',
    'Compare the readings'' authored structures: the autonomy reading seats authority in the competent individual and puts the suffering patient in the beneficiary set; the vulnerability reading distributes authority across institutional checkpoints and puts the pressured patient in the victim set under either legal regime. This reading seats authority in a will-independent value, keeps the pressured patient in the protected set, and externalizes the sufferer''s cost.',
    'The disagreement is located in the victim set and the seat of authority, not in the empirical facts about coercion; resolving it would change which agents are payers.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the sanctity reading diverges from its sibling readings.').

omega_variable(
    double_effect_boundary,
    'Does the double-effect distinction (permitted sedation that may hasten death versus prohibited lethal prescription) mark a real moral boundary or an administrable line that lets the same outcome proceed under a different label?',
    'Compare terminal sedation practice and outcomes with hastened-death outcomes in matched cohorts, and examine whether intent is reliably distinguishable at the bedside.',
    'If the distinction is not stable in practice, the theater ratio is higher than measured and part of the prohibition is symbolic rather than functional.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(double_effect_boundary, empirical, 'Whether double effect marks a real boundary or an administrative one.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(end_of_life_decision_authority__sanctity_reading, 1995, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(end__tr_t1995, end_of_life_decision_authority__sanctity_reading, theater_ratio, 1995, 0.18).
narrative_ontology:measurement_basis(end__tr_t1995, projected).
narrative_ontology:measurement(end__tr_t2001, end_of_life_decision_authority__sanctity_reading, theater_ratio, 2001, 0.22).
narrative_ontology:measurement_basis(end__tr_t2001, projected).
narrative_ontology:measurement(end__tr_t2007, end_of_life_decision_authority__sanctity_reading, theater_ratio, 2007, 0.26).
narrative_ontology:measurement_basis(end__tr_t2007, projected).
narrative_ontology:measurement(end__tr_t2013, end_of_life_decision_authority__sanctity_reading, theater_ratio, 2013, 0.29).
narrative_ontology:measurement_basis(end__tr_t2013, projected).
narrative_ontology:measurement(end__tr_t2019, end_of_life_decision_authority__sanctity_reading, theater_ratio, 2019, 0.32).
narrative_ontology:measurement_basis(end__tr_t2019, projected).
narrative_ontology:measurement(end__tr_t2025, end_of_life_decision_authority__sanctity_reading, theater_ratio, 2025, 0.34).
narrative_ontology:measurement_basis(end__tr_t2025, observed).

% Extraction over time
narrative_ontology:measurement(end__be_t1995, end_of_life_decision_authority__sanctity_reading, base_extractiveness, 1995, 0.44).
narrative_ontology:measurement_basis(end__be_t1995, projected).
narrative_ontology:measurement(end__be_t2001, end_of_life_decision_authority__sanctity_reading, base_extractiveness, 2001, 0.47).
narrative_ontology:measurement_basis(end__be_t2001, projected).
narrative_ontology:measurement(end__be_t2007, end_of_life_decision_authority__sanctity_reading, base_extractiveness, 2007, 0.49).
narrative_ontology:measurement_basis(end__be_t2007, projected).
narrative_ontology:measurement(end__be_t2013, end_of_life_decision_authority__sanctity_reading, base_extractiveness, 2013, 0.51).
narrative_ontology:measurement_basis(end__be_t2013, projected).
narrative_ontology:measurement(end__be_t2019, end_of_life_decision_authority__sanctity_reading, base_extractiveness, 2019, 0.52).
narrative_ontology:measurement_basis(end__be_t2019, projected).
narrative_ontology:measurement(end__be_t2025, end_of_life_decision_authority__sanctity_reading, base_extractiveness, 2025, 0.52).
narrative_ontology:measurement_basis(end__be_t2025, observed).

% Suppression requirement over time
narrative_ontology:measurement(end__su_t1995, end_of_life_decision_authority__sanctity_reading, suppression_requirement, 1995, 0.58).
narrative_ontology:measurement_basis(end__su_t1995, projected).
narrative_ontology:measurement(end__su_t2001, end_of_life_decision_authority__sanctity_reading, suppression_requirement, 2001, 0.62).
narrative_ontology:measurement_basis(end__su_t2001, projected).
narrative_ontology:measurement(end__su_t2007, end_of_life_decision_authority__sanctity_reading, suppression_requirement, 2007, 0.65).
narrative_ontology:measurement_basis(end__su_t2007, projected).
narrative_ontology:measurement(end__su_t2013, end_of_life_decision_authority__sanctity_reading, suppression_requirement, 2013, 0.68).
narrative_ontology:measurement_basis(end__su_t2013, projected).
narrative_ontology:measurement(end__su_t2019, end_of_life_decision_authority__sanctity_reading, suppression_requirement, 2019, 0.7).
narrative_ontology:measurement_basis(end__su_t2019, projected).
narrative_ontology:measurement(end__su_t2025, end_of_life_decision_authority__sanctity_reading, suppression_requirement, 2025, 0.72).
narrative_ontology:measurement_basis(end__su_t2025, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(end_of_life_decision_authority__sanctity_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(end_of_life_decision_authority__sanctity_reading, end_of_life_decision_authority__autonomy_reading).
narrative_ontology:affects_constraint(end_of_life_decision_authority__sanctity_reading, end_of_life_decision_authority__vulnerability_protection_reading).

% DUAL FORMULATION NOTE:
% The end_of_life_decision_authority kernel decomposes into readings that share a referent, the standing arrangement of authority over dying, but differ in where authority is seated and who is in the victim set. Each reading is authored as its own constraint with its own epsilon; the sibling readings are separate files, not alternative measurements of this one.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
