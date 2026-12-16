% ============================================================================
% CONSTRAINT STORY: article_2_7_chapter_vii_tension__sovereignty_first_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_article_2_7_chapter_vii_tension__sovereignty_first_reading, []).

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
 *   constraint_id: article_2_7_chapter_vii_tension__sovereignty_first_reading
 *   human_readable: Sovereignty-First Reading of Article 2(7)/Chapter VII: Intervention Requires Consent or Council Authorization
 *   domain: international_law/political_philosophy/security_studies
 *
 * SUMMARY:
 *   The UN Charter forbids force against the territorial integrity and
 *   political independence of states (Article 2(4)) and bars intervention in
 *   matters essentially within domestic jurisdiction (Article 2(7)); Chapter
 *   VII is the exception, and the Security Council decides when it applies.
 *   This constraint is the sovereignty-first reading of that architecture:
 *   intervention into a state is lawful only with that government's consent
 *   or with Council authorization, and Chapter VII's original target is
 *   inter-state aggression rather than a government's conduct toward its own
 *   people. Under this reading the arrangement is genuine coordination, since
 *   weak states cannot be annexed and great powers cannot dismember at will,
 *   with a real residual cost: populations under domestic atrocity have no
 *   lawful route to rescue that does not pass through their own government or
 *   a possibly vetoed Council vote. The interval 0 to 30 maps 1995 to 2025,
 *   spanning the interventionist decade, the 2005 endorsement of R2P, the
 *   2011 Libya operation, and the subsequent retrenchment.
 *
 * KEY AGENTS:
 *   - post_colonial_states: beneficiary (organized/constrained) â protected from external subordination, not the seat that captures the extraction
 *   - authoritarian_regimes: beneficiary and receipt seat (organized/constrained) â impunity for domestic conduct
 *   - populations_under_domestic_atrocity: primary target (powerless/trapped) â bear the blocked-protection cost
 *   - permanent_members_of_the_security_council: agenda setter and secondary beneficiary (institutional/arbitrage) â hold the Chapter VII gate
 *   - human_rights_organizations: excluded (moderate/constrained) â can document, cannot decide
 *   - regional_security_organizations: payer (organized/constrained) â bear the veto bottleneck's legal ambiguity
 *   - international_court_of_justice: analytical observer (analytical/analytical) â states the legal line in judgments
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(article_2_7_chapter_vii_tension__sovereignty_first_reading, 0.72).
domain_priors:suppression_score(article_2_7_chapter_vii_tension__sovereignty_first_reading, 0.78).
domain_priors:theater_ratio(article_2_7_chapter_vii_tension__sovereignty_first_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(article_2_7_chapter_vii_tension__sovereignty_first_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(article_2_7_chapter_vii_tension__sovereignty_first_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(article_2_7_chapter_vii_tension__sovereignty_first_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(article_2_7_chapter_vii_tension__sovereignty_first_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(article_2_7_chapter_vii_tension__sovereignty_first_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(article_2_7_chapter_vii_tension__sovereignty_first_reading, tangled_rope).
narrative_ontology:human_readable(article_2_7_chapter_vii_tension__sovereignty_first_reading, "Sovereignty-First Reading of Article 2(7)/Chapter VII: Intervention Requires Consent or Council Authorization").
narrative_ontology:topic_domain(article_2_7_chapter_vii_tension__sovereignty_first_reading, "international_law/political_philosophy/security_studies").

domain_priors:requires_active_enforcement(article_2_7_chapter_vii_tension__sovereignty_first_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(article_2_7_chapter_vii_tension__sovereignty_first_reading, '257eb344-f7de-4d28-9afc-f76d8da971fb').
narrative_ontology:cs_kernel_codification('257eb344-f7de-4d28-9afc-f76d8da971fb', fixed_text).
narrative_ontology:cs_authority_grounding('257eb344-f7de-4d28-9afc-f76d8da971fb', lineage).
narrative_ontology:cs_interpretation_layer_present('257eb344-f7de-4d28-9afc-f76d8da971fb').
narrative_ontology:cs_reading_relation('257eb344-f7de-4d28-9afc-f76d8da971fb', article_2_7_chapter_vii_tension__r2p_reading, coexists_with).
narrative_ontology:cs_axiom('257eb344-f7de-4d28-9afc-f76d8da971fb', foundational, consent_or_council_authorization_is_necessary_for_lawful_intervention).
narrative_ontology:cs_axiom_status(consent_or_council_authorization_is_necessary_for_lawful_intervention, holdable).
narrative_ontology:cs_axiom_grounding('257eb344-f7de-4d28-9afc-f76d8da971fb', consent_or_council_authorization_is_necessary_for_lawful_intervention, conventional).
narrative_ontology:cs_axiom('257eb344-f7de-4d28-9afc-f76d8da971fb', foundational, sovereignty_protects_political_independence_from_external_subordination).
narrative_ontology:cs_axiom_status(sovereignty_protects_political_independence_from_external_subordination, holdable).
narrative_ontology:cs_axiom_grounding('257eb344-f7de-4d28-9afc-f76d8da971fb', sovereignty_protects_political_independence_from_external_subordination, deontological).
narrative_ontology:cs_reference_frame('257eb344-f7de-4d28-9afc-f76d8da971fb', charter_non_intervention_baseline).
narrative_ontology:cs_drift_state('257eb344-f7de-4d28-9afc-f76d8da971fb', post_2005_world_summit, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('257eb344-f7de-4d28-9afc-f76d8da971fb', '').
narrative_ontology:cs_kernel_id(article_2_7_chapter_vii_tension__sovereignty_first_reading, article_2_7_chapter_vii_tension).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(article_2_7_chapter_vii_tension__sovereignty_first_reading, post_colonial_states).
narrative_ontology:constraint_beneficiary(article_2_7_chapter_vii_tension__sovereignty_first_reading, authoritarian_regimes).
narrative_ontology:constraint_beneficiary(article_2_7_chapter_vii_tension__sovereignty_first_reading, permanent_members_of_the_security_council).
narrative_ontology:constraint_victim(article_2_7_chapter_vii_tension__sovereignty_first_reading, populations_under_domestic_atrocity).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(article_2_7_chapter_vii_tension__sovereignty_first_reading, regional_security_organizations).
narrative_ontology:constraint_vindicates(article_2_7_chapter_vii_tension__sovereignty_first_reading, sovereign_equality_doctrine).
narrative_ontology:constraint_vindicates(article_2_7_chapter_vii_tension__sovereignty_first_reading, non_intervention_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Governments that gained independence from empires and treat non-intervention as the legal guarantee against re-subordination. Article 2(7) gives them standing to refuse foreign inspection, mediation, or rescue on their territory, and they invoke it routinely in General Assembly debates. Leaving the Charter order is not a real option: exit would forfeit the only legal protection they hold against stronger states, so they live inside the constraint and call on it.
narrative_ontology:constraint_stakeholder(article_2_7_chapter_vii_tension__sovereignty_first_reading, post_colonial_states, beneficiary,
    organized, generational, constrained, global).

% Governments whose hold on power does not depend on electoral consent. The sovereignty shield turns outside concern with their domestic conduct into an unlawful intervention, buying them time and impunity while no external actor can hold them accountable. They argue, often sincerely, that relaxing the shield would restore great-power predation; they are also the seat whose impunity is most directly purchased by the constraint.
narrative_ontology:constraint_stakeholder(article_2_7_chapter_vii_tension__sovereignty_first_reading, authoritarian_regimes, beneficiary,
    organized, biographical, constrained, national).

% People living under a government that kills, starves, or displaces them. The constraint gives them no standing: their government is the only voice at the UN, they cannot consent to outside help, and rescue requires either that government's permission, which will not come, or a Security Council decision, which can be vetoed. Their practical exits are flight, often blocked, or death.
narrative_ontology:constraint_stakeholder(article_2_7_chapter_vii_tension__sovereignty_first_reading, populations_under_domestic_atrocity, payer,
    powerless, immediate, trapped, local).

% The five governments holding permanent seats and the veto. They decide whether Chapter VII is read narrowly, as directed at inter-state aggression, or broadly, as reaching domestic atrocity; they can block authorization against themselves or their clients and are immune from authorized force. They are also bound by the norm, and the veto's legitimacy depends on the shield remaining plausible for everyone, not only for them.
narrative_ontology:constraint_stakeholder(article_2_7_chapter_vii_tension__sovereignty_first_reading, permanent_members_of_the_security_council, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(article_2_7_chapter_vii_tension__sovereignty_first_reading, permanent_members_of_the_security_council, beneficiary).

% Documentary and advocacy groups that can witness atrocities and publish, but hold no vote, no standing in the Council's decision, and no way to compel a Chapter VII finding. Their evidence would be the evidentiary base of the rival reading; under this reading it enters the record and changes nothing legally operative.
narrative_ontology:constraint_stakeholder(article_2_7_chapter_vii_tension__sovereignty_first_reading, human_rights_organizations, excluded,
    moderate, biographical, constrained, global).

% The principal judicial organ, which in Nicaragua (1986) treated non-intervention and the prohibition of force as customary cornerstones and has given contested readings of consent, intervention, and self-determination since. It neither collects from nor pays the constraint; its judgments are the nearest thing the order has to an authoritative statement of where the line sits.
narrative_ontology:constraint_stakeholder(article_2_7_chapter_vii_tension__sovereignty_first_reading, international_court_of_justice, observer,
    analytical, generational, analytical, global).

% Continental bodies such as the AU, ECOWAS, and the Arab League that can muster political will and troops before the Council acts, yet must live with legal ambiguity: authorized operations are legitimate, unauthorized ones carry legal exposure even when welcomed locally, and their own member governments invoke sovereignty against them. They bear the cost of the veto's bottleneck without controlling it.
narrative_ontology:constraint_stakeholder(article_2_7_chapter_vii_tension__sovereignty_first_reading, regional_security_organizations, payer,
    organized, biographical, constrained, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(article_2_7_chapter_vii_tension__sovereignty_first_reading, authoritarian_regimes).
narrative_ontology:fixing_cost_class(article_2_7_chapter_vii_tension__sovereignty_first_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single legal baseline against cross-border force: states do not have to arm against every neighbor's possible intervention, weak states are not annexable by strong ones, disputes have a forum, and decolonized states have a legal ground against re-subordination. The rule works even for states that never invoke it, which is what makes it coordination rather than a private arrangement.
% TRANSFER_FUNCTION: Moves security from the populations governed by a state to that state's government: the government's hold on power is shielded from external rescue of its subjects, and decision rights over the exception move to the five veto-holding Council members, who can authorize or block force anywhere. Materially it also transfers the costs of internal repression onto the repressed, who cannot lawfully call in help.
% ABSENT_VOICES: Populations under domestic atrocity have no seat: their government speaks for them in the General Assembly and Council deliberations are closed to them. Human rights organizations can document but not decide. Would-be rescuers without a veto are excluded from the gate. The sibling R2P reading exists to give these seats a hearing.
% DISAPPEARANCE_RATIONALE: Without the sovereignty constraint states would intervene wherever they judged it useful, whether to rescue or to conquer; weak states would lose their only legal protection against annexation and would arm for self-help; the Council's Chapter VII monopoly would be meaningless. The rearrangement is of the whole international legal order, not merely the atrocity dimension, which is why this reading treats the constraint as foundational rather than as a policy choice.
% FOUNDING_PROBLEM: Great-power predation across centuries, culminating in the Thirty Years' War and the Second World War: how can states, including weak ones, exist without being absorbed or invaded by stronger neighbors, and how can newly decolonized states avoid re-subordination?
% FOUNDING_PROBLEM_CORROBORATION: The anti-predation problem is attested outside the beneficiary set by the ICJ's Nicaragua judgment (1986), which treats non-intervention and the prohibition of force as customary cornerstones, and by the record of annexed or occupied weak states (Kuwait, Ukraine, Tibet, Western Sahara). A shifted problem is attested by humanitarian organizations, UN special rapporteurs, and the R2P literature: the dominant threat to populations is now domestic atrocity, not inter-state aggression. Beneficiary governments also attest the original problem, which is exactly why their attestation alone cannot settle its status.
narrative_ontology:disappearance_verdict(article_2_7_chapter_vii_tension__sovereignty_first_reading, world_rearranges).
narrative_ontology:founding_problem_status(article_2_7_chapter_vii_tension__sovereignty_first_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(article_2_7_chapter_vii_tension__sovereignty_first_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(article_2_7_chapter_vii_tension__sovereignty_first_reading, 'none', 1).
narrative_ontology:epsilon_provenance(article_2_7_chapter_vii_tension__sovereignty_first_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(article_2_7_chapter_vii_tension__sovereignty_first_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(article_2_7_chapter_vii_tension__sovereignty_first_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(article_2_7_chapter_vii_tension__sovereignty_first_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness is high (0.72) because the cost of blocked protection falls on people with no exit, and it is not offset by any service delivered to them. Suppression is higher (0.78) because lawful alternatives are structurally closed rather than merely discouraged: without consent or a Council decision there is no lawful route at all, and the veto closes even that. Theater is moderate (0.42): the Charter's stated purposes (human rights, we the peoples) diverge from the operative rule, and Article 2(7) is ritually invoked in debates whose real function is coalition maintenance; but the norm is not merely performative, since it demonstrably stops interventions. Accessibility collapse is 0.60 because exceptions exist (Chapter VII, consent, regional practice) but are gated. Resistance is 0.55 from R2P advocates, human rights organizations, and states that have pushed humanitarian authorization. The measurement series run on one shared grid: extraction rises as atrocity cases multiply and Council paralysis hardens, while suppression requirement rises with the post-2011 retrenchment.
 *
 * PERSPECTIVAL GAP:
 *   Seats should compute very differently. From the permanent members' seat this is a functioning constitutional order with a safety valve; from the atrocity population's seat it is a closed system whose every exit is owned by someone else; from post-colonial states it is a shield against predation; from the R2P reading it is a cover story. The engine derives these divergences from power, exit, and beneficiary-victim declarations; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared for the states that collect the shield and the gatekeepers who administer it: they receive protection or discretion and sit toward the beneficiary end. Populations under domestic atrocity are the declared victims: trapped, powerless, with no lawful exit, they sit at the full-target end. Receipt is not benefit: post-colonial states collect protection without capturing extraction, whereas the authoritarian-regimes seat is where the shield converts into impunity for domestic conduct, so gain flow is named there. Regional organizations bear cost without being victims, and the ICJ is analytical.
 *
 * MANDATROPHY ANALYSIS:
 *   The anti-atrocity mandate of the Charter's stated purposes is plausibly atrophied relative to its anti-predation function, but this is not a piton: the coordination function is still actively exercised (annexation responses after 2022), a concentrated beneficiary set maintains the arrangement deliberately, and the theatrical component is well below the piton regime. The founding problem's status is contested rather than dead, which is the honest classification for a norm whose original problem is live and whose extended problem is unresolved.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Is the Charter''s intervention architecture properly read as a foundational shield (sovereignty-first) or as a conditional status (R2P), and does the answer change what the constraint is?',
    'Authoritative interpretation by the ICJ or the General Assembly, state practice in a decisive case, a Charter amendment, or corpus comparison of the two compiled readings.',
    'Under the R2P reading the beneficiary set shifts from incumbent governments to populations under atrocity and extraction falls for those populations while rising for perpetrating governments; under this reading the reverse. Same kernel, different constraint with a different epsilon.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'This story is one reading of kernel article_2_7_chapter_vii_tension; the sibling r2p_reading locates the disagreement at whether sovereignty is foundational or conditional.').

omega_variable(
    humanitarian_exception_customary_status,
    'Has a humanitarian exception crystallized in customary international law or Charter interpretation despite Article 2(7)?',
    'Review of state practice and opinio juris after Kosovo, Libya, and the Syria vetoes, together with ICJ or International Law Commission statements and General Assembly resolutions.',
    'If a customary exception exists, this reading''s constraint is partly superseded and extraction falls for atrocity populations; if not, the sovereignty-first reading is descriptively accurate law.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(humanitarian_exception_customary_status, empirical, 'Whether an unwritten humanitarian exception modifies the sovereignty-first rule.').

omega_variable(
    consent_under_pressure,
    'When intervention proceeds by consent, is the consent genuine or extracted from a government dependent on the intervener?',
    'Case-level examination of consent instruments and their durability after the intervener''s goals change.',
    'If consent is largely manufactured, the sovereignty-first criterion is met on paper while violated in substance, and the constraint''s actual protection of populations is lower than the text implies.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consent_under_pressure, empirical, 'Whether consent-based intervention is a real exception or a laundering mechanism.').

omega_variable(
    veto_safety_valve_or_impunity,
    'Is the veto an essential safety valve that keeps great powers inside a legal order, or pure extraction that converts the shield into impunity?',
    'Comparative record of Council-authorized and blocked interventions, and of great-power war involvement where the veto did or did not apply.',
    'If the veto is a safety valve, high suppression is coordination cost; if it is impunity, it is extraction layered on top of coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(veto_safety_valve_or_impunity, conceptual, 'Whether the Chapter VII gate''s asymmetry is functional or extractive.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(article_2_7_chapter_vii_tension__sovereignty_first_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(arti_tr_t0, article_2_7_chapter_vii_tension__sovereignty_first_reading, theater_ratio, 0, 0.3).
narrative_ontology:measurement(arti_tr_t8, article_2_7_chapter_vii_tension__sovereignty_first_reading, theater_ratio, 8, 0.34).
narrative_ontology:measurement(arti_tr_t15, article_2_7_chapter_vii_tension__sovereignty_first_reading, theater_ratio, 15, 0.38).
narrative_ontology:measurement(arti_tr_t22, article_2_7_chapter_vii_tension__sovereignty_first_reading, theater_ratio, 22, 0.41).
narrative_ontology:measurement(arti_tr_t30, article_2_7_chapter_vii_tension__sovereignty_first_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(arti_be_t0, article_2_7_chapter_vii_tension__sovereignty_first_reading, base_extractiveness, 0, 0.63).
narrative_ontology:measurement(arti_be_t8, article_2_7_chapter_vii_tension__sovereignty_first_reading, base_extractiveness, 8, 0.62).
narrative_ontology:measurement(arti_be_t15, article_2_7_chapter_vii_tension__sovereignty_first_reading, base_extractiveness, 15, 0.65).
narrative_ontology:measurement(arti_be_t22, article_2_7_chapter_vii_tension__sovereignty_first_reading, base_extractiveness, 22, 0.7).
narrative_ontology:measurement(arti_be_t30, article_2_7_chapter_vii_tension__sovereignty_first_reading, base_extractiveness, 30, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(arti_su_t0, article_2_7_chapter_vii_tension__sovereignty_first_reading, suppression_requirement, 0, 0.66).
narrative_ontology:measurement(arti_su_t8, article_2_7_chapter_vii_tension__sovereignty_first_reading, suppression_requirement, 8, 0.68).
narrative_ontology:measurement(arti_su_t15, article_2_7_chapter_vii_tension__sovereignty_first_reading, suppression_requirement, 15, 0.7).
narrative_ontology:measurement(arti_su_t22, article_2_7_chapter_vii_tension__sovereignty_first_reading, suppression_requirement, 22, 0.75).
narrative_ontology:measurement(arti_su_t30, article_2_7_chapter_vii_tension__sovereignty_first_reading, suppression_requirement, 30, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(article_2_7_chapter_vii_tension__sovereignty_first_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(article_2_7_chapter_vii_tension__sovereignty_first_reading, article_2_7_chapter_vii_tension__r2p_reading).

% DUAL FORMULATION NOTE:
% This story and article_2_7_chapter_vii_tension__r2p_reading are two readings of one kernel, the Article 2(7)/Chapter VII tension. They share the referent, the Charter's intervention architecture, but not epsilon: this reading sees protective coordination with atrocity populations as residual cost-bearers; the R2P reading sees the same architecture as an extraction device whose coordination story is sovereignty. Each links to the other via affects_constraints.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
