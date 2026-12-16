% ============================================================================
% CONSTRAINT STORY: dignified_death__sanctity_primary
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dignified_death__sanctity_primary, []).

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
 *   constraint_id: dignified_death__sanctity_primary
 *   human_readable: Sanctity-of-Life Prohibition on Intentional Termination
 *   domain: bioethics/medical law/political philosophy
 *
 * SUMMARY:
 *   The sanctity norm in medical law holds that human life has intrinsic
 *   value that no consent can alienate, so intentional termination is
 *   prohibited even at the patient's own request. The prohibition is morally
 *   articulated by the magisterial authority that owns the doctrine,
 *   operationally administered by the medical bodies that control end-of-life
 *   decisions, and enforced through licensing, criminal law, and ethics
 *   consultation. The dying who want to end their suffering, the poor who
 *   cannot reach any permissive alternative, and disabled people whose lives
 *   the norm claims to protect are the seats that bear its costs. Over a
 *   thirty-year interval, enforcement has loosened and the performative share
 *   of the protective rationale has grown, while medicine's growing capacity
 *   to extend dying has kept the underlying burden high.
 *
 * KEY AGENTS:
 *   - - magisterial_religious_authority: agenda setter, secondary beneficiary (institutional/constrained) â owns the doctrine and gains moral authority from its public maintenance
 *   - - medical_licensing_bodies: agenda setter (organized/constrained) â administer the prohibition through standards of care, capacity adjudication, and discipline
 *   - - institutional_healthcare_providers: beneficiary (institutional/arbitrage) â terminal care is a major share of activity and revenue; can adapt to either regime
 *   - - terminally_ill_sufferers: primary target (powerless/constrained) â bear the prolongation; the decision is refused on grounds they cannot consent away
 *   - - impoverished_dying_patients: primary target (powerless/trapped) â the exits that exist are priced out of reach
 *   - - disabled_and_chronically_ill_people: target with a double position (organized/constrained) â the class the norm claims to protect and a class that dies under it
 *   - - families_of_dying_patients: payer with mixed benefit (moderate/constrained) â spared the decision, burdened by the care and the watching
 *   - - conscientious_providers: target (organized/constrained) â negotiate the bright line at the edge of sedation, withdrawal, and stopping eating and drinking
 *   - - patients_lacking_decision_capacity: excluded (powerless/trapped) â cannot speak in the debate; represented by proxies
 *   - - constitutional_courts: analytical seat (institutional/analytical) â adjudicate the conflict and can reshape the prohibition
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dignified_death__sanctity_primary, 0.55).
domain_priors:suppression_score(dignified_death__sanctity_primary, 0.7).
domain_priors:theater_ratio(dignified_death__sanctity_primary, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dignified_death__sanctity_primary, extractiveness, 0.55).
narrative_ontology:constraint_metric(dignified_death__sanctity_primary, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(dignified_death__sanctity_primary, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dignified_death__sanctity_primary, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(dignified_death__sanctity_primary, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dignified_death__sanctity_primary, tangled_rope).
narrative_ontology:human_readable(dignified_death__sanctity_primary, "Sanctity-of-Life Prohibition on Intentional Termination").
narrative_ontology:topic_domain(dignified_death__sanctity_primary, "bioethics/medical law/political philosophy").

domain_priors:requires_active_enforcement(dignified_death__sanctity_primary).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dignified_death__sanctity_primary, 'bd499197-3f1e-44cb-bac9-a75d27091642').
narrative_ontology:cs_kernel_codification('bd499197-3f1e-44cb-bac9-a75d27091642', fixed_text).
narrative_ontology:cs_authority_grounding('bd499197-3f1e-44cb-bac9-a75d27091642', lineage).
narrative_ontology:cs_interpretation_layer_present('bd499197-3f1e-44cb-bac9-a75d27091642').
narrative_ontology:cs_reading_relation('bd499197-3f1e-44cb-bac9-a75d27091642', dignified_death__autonomy_primary, forecloses).
narrative_ontology:cs_reading_relation('bd499197-3f1e-44cb-bac9-a75d27091642', dignified_death__relational_autonomy, influences).
narrative_ontology:cs_axiom('bd499197-3f1e-44cb-bac9-a75d27091642', foundational, intrinsic_life_value_grounds_dignity).
narrative_ontology:cs_axiom_status(intrinsic_life_value_grounds_dignity, holdable).
narrative_ontology:cs_axiom_grounding('bd499197-3f1e-44cb-bac9-a75d27091642', intrinsic_life_value_grounds_dignity, deontological).
narrative_ontology:cs_axiom('bd499197-3f1e-44cb-bac9-a75d27091642', foundational, consent_cannot_authorize_termination_of_innocent_life).
narrative_ontology:cs_axiom_status(consent_cannot_authorize_termination_of_innocent_life, holdable).
narrative_ontology:cs_axiom_grounding('bd499197-3f1e-44cb-bac9-a75d27091642', consent_cannot_authorize_termination_of_innocent_life, theological).
narrative_ontology:cs_axiom('bd499197-3f1e-44cb-bac9-a75d27091642', secondary, suffering_does_not_reduce_life_value).
narrative_ontology:cs_axiom_status(suffering_does_not_reduce_life_value, holdable).
narrative_ontology:cs_axiom_grounding('bd499197-3f1e-44cb-bac9-a75d27091642', suffering_does_not_reduce_life_value, deontological).
narrative_ontology:cs_reference_frame('bd499197-3f1e-44cb-bac9-a75d27091642', inviolable_life_under_transcendent_law).
narrative_ontology:cs_drift_state('bd499197-3f1e-44cb-bac9-a75d27091642', contemporary_pluralist_bioethics, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('bd499197-3f1e-44cb-bac9-a75d27091642', '').
narrative_ontology:cs_kernel_id(dignified_death__sanctity_primary, dignified_death).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dignified_death__sanctity_primary, magisterial_religious_authority).
narrative_ontology:constraint_beneficiary(dignified_death__sanctity_primary, institutional_healthcare_providers).
narrative_ontology:constraint_victim(dignified_death__sanctity_primary, terminally_ill_sufferers).
narrative_ontology:constraint_victim(dignified_death__sanctity_primary, impoverished_dying_patients).
narrative_ontology:constraint_victim(dignified_death__sanctity_primary, disabled_and_chronically_ill_people).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(dignified_death__sanctity_primary, disabled_and_chronically_ill_people).
narrative_ontology:constraint_beneficiary(dignified_death__sanctity_primary, families_of_dying_patients).
narrative_ontology:constraint_victim(dignified_death__sanctity_primary, families_of_dying_patients).
narrative_ontology:constraint_victim(dignified_death__sanctity_primary, conscientious_providers).
narrative_ontology:constraint_vindicates(dignified_death__sanctity_primary, inviolability_of_life_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Teaches and interprets the sanctity doctrine and supplies the moral vocabulary that legislators, clinicians, and courts cite. Its institutional standing is magnified where the norm is publicly maintained. It neither runs hospitals nor decides cases, but it holds the doctrine that others administer. Its exit is constrained: it cannot abandon the teaching without ceasing to be what it is, and it cannot enforce it directly in secular legal orders.
narrative_ontology:constraint_stakeholder(dignified_death__sanctity_primary, magisterial_religious_authority, agenda_setter,
    institutional, civilizational, constrained, global).
narrative_ontology:stakeholder_secondary_role(dignified_death__sanctity_primary, magisterial_religious_authority, beneficiary).

% Define the professional standard of care, adjudicate capacity, and discipline clinicians who hasten death. They are the operational gatekeepers of the prohibition and are also exposed to blame for the suffering it produces; their authority depends on the norm remaining publicly legitimate. They can revise guidelines and have done so at the edges (sedation, withdrawal of treatment), but they cannot legalize what the criminal law forbids.
narrative_ontology:constraint_stakeholder(dignified_death__sanctity_primary, medical_licensing_bodies, agenda_setter,
    organized, generational, constrained, national).

% Terminal care is a substantial share of their activity and their revenue, particularly where payment follows treatment. The prohibition keeps dying patients inside the treatment pathway and gives providers discretion over what is offered. They can adapt to either regime, which is why their position is closer to arbitrage across jurisdictions than to commitment to the doctrine.
narrative_ontology:constraint_stakeholder(dignified_death__sanctity_primary, institutional_healthcare_providers, beneficiary,
    institutional, generational, arbitrage, national).

% Bear the cost of the prohibition directly: life continues past the point they would choose to end it, and the one decision that concerns only them is refused on grounds they cannot consent away. Their alternatives are palliative care, sedation to unconsciousness, stopping eating and drinking, or travel to a permissive jurisdiction, each of which depends on resources and on a clinician's willingness.
narrative_ontology:constraint_stakeholder(dignified_death__sanctity_primary, terminally_ill_sufferers, payer,
    powerless, immediate, constrained, local).

% Have the fewest alternatives: no specialist palliative care, no funds to travel, no advocate, often no one who will document their wishes. The prohibition's exceptions are rationed by money and by the ability to articulate a case, so they bear its cost in its purest form, with no exit they can reach.
narrative_ontology:constraint_stakeholder(dignified_death__sanctity_primary, impoverished_dying_patients, payer,
    powerless, immediate, trapped, local).

% Their organizations are split. Some insist the prohibition protects them from a world that already regards disabled lives as worth less; others insist it devalues them by forcing endurance and by treating their suffering as something to be protected rather than relieved. They are simultaneously the class the norm claims to protect and a class whose members die under it, constrained by dependence on institutional care.
narrative_ontology:constraint_stakeholder(dignified_death__sanctity_primary, disabled_and_chronically_ill_people, payer,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(dignified_death__sanctity_primary, disabled_and_chronically_ill_people, beneficiary).

% Carry caregiving costs, moral conflict, and often the burden of decision. The prohibition spares them from having to authorize a death and also leaves them watching someone they love suffer. Some are the very source of pressure the protection norm fears; others are the ones pressing for the option the dying person wants.
narrative_ontology:constraint_stakeholder(dignified_death__sanctity_primary, families_of_dying_patients, payer,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(dignified_death__sanctity_primary, families_of_dying_patients, beneficiary).

% Clinicians who believe hastening death is sometimes the humane act work at the edge of what is permitted: sedation, withdrawal of treatment, stopping eating and drinking, where intent is ambiguous and documentation matters. They are constrained by licensing, liability, and stigma, and their practice is where the prohibition's bright line is actually negotiated.
narrative_ontology:constraint_stakeholder(dignified_death__sanctity_primary, conscientious_providers, payer,
    organized, biographical, constrained, national).

% They cannot speak in the debate: people with dementia, the sedated, those with cognitive disability. Their interests are represented by proxies chosen by others, and they have no exit from decisions made about them. What they would say is structurally absent from the negotiation.
narrative_ontology:constraint_stakeholder(dignified_death__sanctity_primary, patients_lacking_decision_capacity, excluded,
    powerless, immediate, trapped, local).

% Adjudicate the conflict between the right to life, the protection of the vulnerable, and self-determination. They hear testimony from the other seats, examine foreign legalization regimes, and can invalidate or reshape the prohibition, as several have. Their relation to the constraint is analytical rather than participatory.
narrative_ontology:constraint_stakeholder(dignified_death__sanctity_primary, constitutional_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(dignified_death__sanctity_primary, magisterial_religious_authority).
narrative_ontology:fixing_cost_class(dignified_death__sanctity_primary, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single administrable bright line for end-of-life decisions: because intent to hasten death is prohibited, clinicians, courts, and families share a rule that does not require adjudicating the worth of a life. It protects patients who cannot or would not resist pressure to die, preserves the expectation that clinicians are not agents of death, and spares families the burden of authorizing termination.
% TRANSFER_FUNCTION: Moves the burden of a shared moral order onto the bodies of the dying: continued existence, unwanted treatment, and prolonged suffering flow from patients while moral authority flows to religious institutions and discretionary authority and terminal-care revenue flow to medical institutions, with the costs borne by patients and their families.
% ABSENT_VOICES: Those who cannot speak in the debate: patients with dementia or cognitive disability, the sedated, and the poor without advocacy or access to palliative care. Also absent are those who would want the option but fear the moral and legal consequences of saying so. The constraint's administrators speak in the first person while those who bear it speak through proxies.
% DISAPPEARANCE_RATIONALE: End-of-life medicine, criminal law, professional licensing, hospice funding, and the public standing of religious institutions would all reorganize: clinicians would face new authorization duties, hospitals would reprice terminal care, and the sanctity tradition would lose its legal anchor. The coordination problem the constraint solved (protecting the vulnerable from pressure) would need a new solution, which is why the verdict is rearrange rather than unchanged.
% FOUNDING_PROBLEM: Without a shared prohibition on intentional killing, the terminally ill and disabled would be exposed to cost-driven and convenience-driven termination, and medicine would lose the trust that patients will not be killed by those caring for them. The moral community also needed a limit on what may be done to a human life even with consent.
% FOUNDING_PROBLEM_CORROBORATION: The magisterial authority and medical bodies attest the problem is live, but both are beneficiaries of the arrangement's continuation. Outside that set, disability-rights organizations opposing legalization attest it from their own experience of devaluation, while assisted-dying advocates and independent researchers reviewing permissive jurisdictions attest that coercion risk is real but small and manageable with safeguards, and that the prolongation harm is large and documented. No single outside source resolves the dispute.
narrative_ontology:disappearance_verdict(dignified_death__sanctity_primary, world_rearranges).
narrative_ontology:founding_problem_status(dignified_death__sanctity_primary, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dignified_death__sanctity_primary, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(dignified_death__sanctity_primary, 'none', 1).
narrative_ontology:epsilon_provenance(dignified_death__sanctity_primary, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dignified_death__sanctity_primary_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dignified_death__sanctity_primary, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dignified_death__sanctity_primary_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The constraint is claimed as a tangled rope: protecting patients who could not resist pressure to die is a genuine coordination function, and the same structure extracts from the suffering through active enforcement. The metrics are authored independently of the claim. Extractiveness is 0.55 because the burden is real and continuous but palliative alternatives absorb part of it. Suppression is 0.70 because the prohibition is backed by criminal law and professional licensing, though it has loosened over the interval. Theater is 0.48: roughly half of the enforcement activity is genuine screening and care, and half is ritual maintenance of a moral order that no longer tracks the resources actually provided. Accessibility collapse is 0.60: palliative care, sedation, stopping eating and drinking, and travel remain available but are rationed by money and clinician willingness. Resistance is 0.60, carried by assisted-dying litigation and advocacy. All measurements run on one shared seven-point time grid so every metric is authored at every examined time point. The manifest hypothesized a snare; the story authors tangled_rope because the coordination function survives inspection, and preserves the snare hypothesis as the omega protective_function_genuineness.
 *
 * PERSPECTIVAL GAP:
 *   From the magisterial seat the constraint is a protective boundary that shields the vulnerable from a culture of death, and its costs are the price of a moral order. From the medical body's seat it is an administrable rule that preserves professional discretion while exposing the profession to blame for suffering it cannot relieve. From the terminally ill patient's seat the same rule is coercion without appeal: the one decision that concerns them alone is made by others on grounds they cannot consent away. From the impoverished patient's seat even the exits (travel, private palliative care, legal counsel) are priced out of reach. The engine computes these divergences from power and exit; the story does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The magisterial authority and institutional providers are declared beneficiaries: the doctrine's public maintenance magnifies the former's moral authority, and terminal care is a substantial share of the latter's activity and revenue. They sit near the beneficiary end. The terminally ill, the impoverished dying, and disabled people are declared victims: they bear the prolongation and the suppressed option, and their exit options range from constrained to trapped, which pushes them toward the full-target end. Families and conscientious providers are payers with mixed positions. Medical licensing bodies are agenda setters without a beneficiary declaration: they administer the rule and are bound by it, so their derived position is near symmetric. No directionality override is used: the beneficiary/victim declarations plus exit differentiation already separate the seats, and an override keyed to a power atom could not separate seats that share one.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate was to keep the vulnerable from being killed for convenience or cost. Two things have changed: the coercion risk is now measurable and appears small under safeguards, and the prolongation harm is large and documented. If the protective function can be preserved by procedural safeguards, the blanket prohibition is a mandate that has outlived its function and persists by institutional inertia and moral identity, which would make it piton-like where enforcement is nominal. The classification prevents both errors: calling it pure rope would hide the extraction, and calling it pure snare would hide the protection that keeps the prohibition legitimate to most of its subjects. In cs_structure terms, the reading's drift from its inviolability reference frame is practice drift of substantial magnitude, acknowledged by its own authority structure rather than denied. The (founding_problem_status x disappearance_verdict) pair is contested x world_rearranges: the problem is disputed, but arrangements do depend on the constraint, so no zombie-capture flag is asserted here.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_locus,
    'This story instantiates the sanctity_primary reading of the dignified_death kernel; at which structural element does it diverge from the sibling readings, and would a sibling reading change the constraint''s identity or only its assessment?',
    'Compare the three readings'' structural data: decision authority (individual, triad, or moral law and its interpreters), victim-set direction, and extractiveness over the same referent. If extractiveness and victim sets invert across readings, they are distinct constraints in one family; if only the procedure differs, they are one constraint with a distribution parameter.',
    'If the readings are structurally distinct constraints, each must be classified separately and the family links carry contamination analysis; if they differ only in procedure, the kernel is one constraint and the readings are parameterizations.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_locus, conceptual, 'Where sanctity_primary structurally diverges from autonomy_primary and relational_autonomy.').

omega_variable(
    protective_function_genuineness,
    'Is the prohibition''s protection of vulnerable patients a genuine coordination function, or a legitimating cover for coercive prolongation?',
    'Coercion data from permissive jurisdictions (Oregon, Washington, the Netherlands, Canada, Switzerland): rates of non-voluntary termination, reported pressure, and the socioeconomic composition of those who seek assisted dying, compared with the composition of those whose suffering goes untreated under prohibition.',
    'If coercion is rare and safeguards hold, the protective function is genuine and the constraint is a tangled rope with asymmetric extraction; if coercion is systematic or the safeguards are performative, the coordination story is cover and the constraint is a snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(protective_function_genuineness, empirical, 'Whether the protection of the vulnerable is genuine coordination or legitimating cover.').

omega_variable(
    victim_set_direction,
    'Are the vulnerable classes the prohibition names (elderly, disabled, poor) its protected beneficiaries or its actual payers?',
    'Disaggregate outcomes by class under both regimes: under legalization, pressure to choose death; under prohibition, denied palliative access, forced prolongation, and financial exclusion from the few exits that exist.',
    'If prohibition harms the same classes it claims to protect, the directionality inverts: declared beneficiaries become payers, and the seat classification changes at every level.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_set_direction, empirical, 'Whether the vulnerable are the protected class or the harmed class.').

omega_variable(
    transcendent_law_public_reason,
    'Can a transcendent moral law that not all citizens share ground medical law in a pluralist polity, or must the sanctity reading be restated in secular terms (inviolability, nonmaleficence, dignity) to be legitimate?',
    'Read the constitutional jurisprudence: Germany''s secular inviolability clause, Ireland''s religious preamble and its repeal, and US cases grounded in liberty and medical ethics rather than theology.',
    'If the theological grounding is not publicly admissible, the constraint''s legal operation is a secular administration of moral order, and the beneficiary structure shifts from the magisterial seat to the medical-institutional one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(transcendent_law_public_reason, conceptual, 'Whether the reading''s transcendent grounding is publicly admissible in pluralist medical law.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dignified_death__sanctity_primary, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dign_tr_t0, dignified_death__sanctity_primary, theater_ratio, 0, 0.28).
narrative_ontology:measurement(dign_tr_t5, dignified_death__sanctity_primary, theater_ratio, 5, 0.31).
narrative_ontology:measurement(dign_tr_t10, dignified_death__sanctity_primary, theater_ratio, 10, 0.35).
narrative_ontology:measurement(dign_tr_t15, dignified_death__sanctity_primary, theater_ratio, 15, 0.38).
narrative_ontology:measurement(dign_tr_t20, dignified_death__sanctity_primary, theater_ratio, 20, 0.42).
narrative_ontology:measurement(dign_tr_t25, dignified_death__sanctity_primary, theater_ratio, 25, 0.45).
narrative_ontology:measurement(dign_tr_t30, dignified_death__sanctity_primary, theater_ratio, 30, 0.48).

% Extraction over time
narrative_ontology:measurement(dign_be_t0, dignified_death__sanctity_primary, base_extractiveness, 0, 0.44).
narrative_ontology:measurement(dign_be_t5, dignified_death__sanctity_primary, base_extractiveness, 5, 0.47).
narrative_ontology:measurement(dign_be_t10, dignified_death__sanctity_primary, base_extractiveness, 10, 0.49).
narrative_ontology:measurement(dign_be_t15, dignified_death__sanctity_primary, base_extractiveness, 15, 0.51).
narrative_ontology:measurement(dign_be_t20, dignified_death__sanctity_primary, base_extractiveness, 20, 0.52).
narrative_ontology:measurement(dign_be_t25, dignified_death__sanctity_primary, base_extractiveness, 25, 0.54).
narrative_ontology:measurement(dign_be_t30, dignified_death__sanctity_primary, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(dign_su_t0, dignified_death__sanctity_primary, suppression_requirement, 0, 0.82).
narrative_ontology:measurement(dign_su_t5, dignified_death__sanctity_primary, suppression_requirement, 5, 0.8).
narrative_ontology:measurement(dign_su_t10, dignified_death__sanctity_primary, suppression_requirement, 10, 0.78).
narrative_ontology:measurement(dign_su_t15, dignified_death__sanctity_primary, suppression_requirement, 15, 0.76).
narrative_ontology:measurement(dign_su_t20, dignified_death__sanctity_primary, suppression_requirement, 20, 0.74).
narrative_ontology:measurement(dign_su_t25, dignified_death__sanctity_primary, suppression_requirement, 25, 0.72).
narrative_ontology:measurement(dign_su_t30, dignified_death__sanctity_primary, suppression_requirement, 30, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(dignified_death__sanctity_primary, enforcement_mechanism).
narrative_ontology:affects_constraint(dignified_death__sanctity_primary, dignified_death__autonomy_primary).
narrative_ontology:affects_constraint(dignified_death__sanctity_primary, dignified_death__relational_autonomy).

% DUAL FORMULATION NOTE:
% The dignified_death kernel decomposes into three readings: autonomy_primary, relational_autonomy, and sanctity_primary. They share one referent (the standing end-of-life decision regime) and differ in who holds decision authority and in which classes they count as protected versus harmed. Each is authored as its own constraint with its own extractiveness, victim set, and type; the family links let contamination analysis propagate between them. This story is the sanctity reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
