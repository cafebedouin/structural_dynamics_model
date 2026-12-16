% ============================================================================
% CONSTRAINT STORY: marriage_commitment_reversal__exogenous_override_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_marriage_commitment_reversal__exogenous_override_reading, []).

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
 *   constraint_id: marriage_commitment_reversal__exogenous_override_reading
 *   human_readable: Federally Coerced Suspension of Plural Marriage with Section 132 Preserved
 *   domain: religious/legal/political
 *
 * SUMMARY:
 *   Between 1882 and 1905 the U.S. federal government dismantled the LDS
 *   church's marriage system by statute, prosecution, disincorporation, and
 *   receivership, and the church responded by suspending the practice while
 *   leaving D&C 132 in its canon. This story is the exogenous-override
 *   reading of that reversal: federal coercion is the operative cause and no
 *   doctrinal revision occurred. In 1887 the Edmunds-Tucker Act dissolved the
 *   church corporation, placed its property with a receiver, and revoked
 *   women's suffrage in Utah; in 1890 the Manifesto suspended new plural
 *   marriages; through 1904 sealings were still solemnized with leadership
 *   sanction, largely in Mexico and Canada; the Second Manifesto and the
 *   Smoot hearings brought the church's own disciplinary machinery down on
 *   those who continued. Section 132 has never been renounced. The time grid
 *   runs 0 to 20, one unit per year: t0 is 1885 and t20 is 1905.
 *
 * KEY AGENTS:
 *   - us_federal_government: agenda setter and declared beneficiary (institutional/mobile) â collects the compliance and the sovereignty
 *   - lds_church_leadership: agenda setter of the reversal, secondary payer (institutional/constrained) â administers the Manifesto and bears prosecution
 *   - lds_institutional_sovereignty: primary target (institutional/identity_locked) â the autonomy that is taken
 *   - plural_marriage_households: target (powerless/identity_locked) â bear the legal and doctrinal costs
 *   - fundamentalist_successor_movements: excluded (powerless/trapped) â hold Section 132 binding and are disciplined
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(marriage_commitment_reversal__exogenous_override_reading, 0.8).
domain_priors:suppression_score(marriage_commitment_reversal__exogenous_override_reading, 0.85).
domain_priors:theater_ratio(marriage_commitment_reversal__exogenous_override_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(marriage_commitment_reversal__exogenous_override_reading, extractiveness, 0.8).
narrative_ontology:constraint_metric(marriage_commitment_reversal__exogenous_override_reading, suppression_requirement, 0.85).
narrative_ontology:constraint_metric(marriage_commitment_reversal__exogenous_override_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(marriage_commitment_reversal__exogenous_override_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(marriage_commitment_reversal__exogenous_override_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(marriage_commitment_reversal__exogenous_override_reading, tangled_rope).
narrative_ontology:human_readable(marriage_commitment_reversal__exogenous_override_reading, "Federally Coerced Suspension of Plural Marriage with Section 132 Preserved").
narrative_ontology:topic_domain(marriage_commitment_reversal__exogenous_override_reading, "religious/legal/political").

domain_priors:requires_active_enforcement(marriage_commitment_reversal__exogenous_override_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(marriage_commitment_reversal__exogenous_override_reading, '8e131a68-6274-4f18-8c00-57f0d1f7d7bf').
narrative_ontology:cs_kernel_codification('8e131a68-6274-4f18-8c00-57f0d1f7d7bf', fixed_text).
narrative_ontology:cs_authority_grounding('8e131a68-6274-4f18-8c00-57f0d1f7d7bf', lineage).
narrative_ontology:cs_interpretation_layer_present('8e131a68-6274-4f18-8c00-57f0d1f7d7bf').
narrative_ontology:cs_reading_relation('8e131a68-6274-4f18-8c00-57f0d1f7d7bf', marriage_commitment_reversal__endogenous_reinterpretation_reading, coexists_with).
narrative_ontology:cs_reading_relation('8e131a68-6274-4f18-8c00-57f0d1f7d7bf', marriage_commitment_reversal__practice_doctrine_gap, influences).
narrative_ontology:cs_axiom('8e131a68-6274-4f18-8c00-57f0d1f7d7bf', foundational, coercion_is_the_operative_cause_of_reversal).
narrative_ontology:cs_axiom_status(coercion_is_the_operative_cause_of_reversal, holdable).
narrative_ontology:cs_axiom_grounding('8e131a68-6274-4f18-8c00-57f0d1f7d7bf', coercion_is_the_operative_cause_of_reversal, empirically_contingent).
narrative_ontology:cs_axiom('8e131a68-6274-4f18-8c00-57f0d1f7d7bf', foundational, section_132_remains_binding_without_revision).
narrative_ontology:cs_axiom_status(section_132_remains_binding_without_revision, holdable).
narrative_ontology:cs_axiom_grounding('8e131a68-6274-4f18-8c00-57f0d1f7d7bf', section_132_remains_binding_without_revision, conventional).
narrative_ontology:cs_reference_frame('8e131a68-6274-4f18-8c00-57f0d1f7d7bf', covenant_practice_continuity).
narrative_ontology:cs_drift_state('8e131a68-6274-4f18-8c00-57f0d1f7d7bf', post_1904_enforcement, gap(practice_drift, severe, true)).
narrative_ontology:cs_created_at('8e131a68-6274-4f18-8c00-57f0d1f7d7bf', '').
narrative_ontology:cs_kernel_id(marriage_commitment_reversal__exogenous_override_reading, marriage_commitment_reversal).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(marriage_commitment_reversal__exogenous_override_reading, us_federal_government).
narrative_ontology:constraint_victim(marriage_commitment_reversal__exogenous_override_reading, lds_institutional_sovereignty).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(marriage_commitment_reversal__exogenous_override_reading, lds_church_leadership).
narrative_ontology:constraint_victim(marriage_commitment_reversal__exogenous_override_reading, plural_marriage_households).
narrative_ontology:constraint_victim(marriage_commitment_reversal__exogenous_override_reading, fundamentalist_successor_movements).
narrative_ontology:constraint_vindicates(marriage_commitment_reversal__exogenous_override_reading, secular_marital_jurisdiction_supremacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Congress, the territorial governorship, and the federal courts enforce the anti-polygamy statutes (Morrill, Poland, Edmunds, Edmunds-Tucker). Enforcement includes prosecution, fines, imprisonment, exclusion from juries and office, revocation of women's suffrage in the territory, dissolution of the church corporation, and a receivership over its property. The stated aim is one marriage law for the territory; the practical result is that federal authority replaces the church's civil authority over marriage, property, and membership.
narrative_ontology:constraint_stakeholder(marriage_commitment_reversal__exogenous_override_reading, us_federal_government, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(marriage_commitment_reversal__exogenous_override_reading, us_federal_government, beneficiary).

% The First Presidency and Quorum of the Twelve administer the church's marriage covenants and its public compliance. In the 1880s its members are indicted, fined, imprisoned, or in hiding; John Taylor dies in hiding in 1887. In 1890 Woodruff issues the Manifesto suspending new plural marriages while Section 132 stays in the canon. After 1904 they run the disciplinary councils that excommunicate members who continue plural marriage, and they testify in the Smoot hearings.
narrative_ontology:constraint_stakeholder(marriage_commitment_reversal__exogenous_override_reading, lds_church_leadership, agenda_setter,
    institutional, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(marriage_commitment_reversal__exogenous_override_reading, lds_church_leadership, payer).

% The church's corporate capacity to define its own marriage doctrine, hold and manage property, run its own courts, and govern its members' civil status. The corporation is dissolved in 1887 and the property goes to a federal receiver; it returns after statehood in 1896. Its autonomy over the marriage covenant is never restored: the practice stays prohibited while the canon stays intact.
narrative_ontology:constraint_stakeholder(marriage_commitment_reversal__exogenous_override_reading, lds_institutional_sovereignty, payer,
    institutional, generational, identity_locked, national).

% Wives, children, and husbands in plural marriages. Their marriages have no legal standing, so inheritance, legitimacy, and property claims run through church records and church courts. After 1890 they cannot publicly claim new sealings; after 1904 continued households face excommunication, loss of standing, and legal exposure. They lose either way: abandonment if they stop, discipline if they continue.
narrative_ontology:constraint_stakeholder(marriage_commitment_reversal__exogenous_override_reading, plural_marriage_households, payer,
    powerless, biographical, identity_locked, local).

% Individuals and communities that hold Section 132 still binding and continue plural marriage after the suspension. They are excommunicated, prosecuted by state and federal authorities, and pushed into remote settlements in Mexico, Canada, and later the Short Creek area. They sit in no church council that suspended the practice and in no federal office that shaped those councils.
narrative_ontology:constraint_stakeholder(marriage_commitment_reversal__exogenous_override_reading, fundamentalist_successor_movements, excluded,
    powerless, generational, trapped, regional).
narrative_ontology:stakeholder_secondary_role(marriage_commitment_reversal__exogenous_override_reading, fundamentalist_successor_movements, payer).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(marriage_commitment_reversal__exogenous_override_reading, us_federal_government).
narrative_ontology:fixing_cost_class(marriage_commitment_reversal__exogenous_override_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: A single marriage law across a polity: one set of rules governing inheritance, legitimacy, contract, and civil status, rather than two overlapping jurisdictions in which church courts and federal courts each claim authority over the same household.
% TRANSFER_FUNCTION: Church property and corporate standing move to a federal receiver; franchise, office, and physical liberty move from church members to the federal government; after 1890 the same burden is redirected through church courts onto plural households, whose membership and social standing move to the institution as the price of continuing.
% ABSENT_VOICES: Plural wives and children had no seat at the 1890 decision, and Utah women had lost the franchise in 1887. Members who read Section 132 as still binding were answered with excommunication rather than negotiation. They would argue that a canonized 'everlasting covenant' was suspended by administrative action and never renounced.
% DISAPPEARANCE_RATIONALE: Under this reading the suspension does not sustain itself doctrinally: Section 132 remains canon, plural sealings continued with leadership sanction after 1890, and only the coercive apparatus (escheat, disincorporation, disenfranchisement, imprisonment) plus the institution's will to survive explains the timing. If the coercion vanished, the practice would have continued; if the Manifesto vanished, the federal settlement of Utah would have taken a different form.
% FOUNDING_PROBLEM: How can a republic govern a territory in which a church administers its own marriage law, courts, and property? And how can a church keep a covenant it holds to be everlasting when the surrounding state has made the covenant a felony?
% FOUNDING_PROBLEM_CORROBORATION: The federal record (statutes, the Reynolds decision, receivership filings) attests the state's problem, but it is the beneficiary's own account. Outside the federal beneficiary set: the canonized Section 132 and the church's continuing temple sealing practice attest that the doctrinal problem is not dead; fundamentalist successor communities attest the same from the other side; LDS historiography (Hardy, Quinn, Compton) documents leadership-sanctioned post-Manifesto sealings. The church leadership attests the problem is resolved by revelation, an attestation from the party that administers the settlement.
narrative_ontology:disappearance_verdict(marriage_commitment_reversal__exogenous_override_reading, world_rearranges).
narrative_ontology:founding_problem_status(marriage_commitment_reversal__exogenous_override_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(marriage_commitment_reversal__exogenous_override_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(marriage_commitment_reversal__exogenous_override_reading, 'none', 1).
narrative_ontology:epsilon_provenance(marriage_commitment_reversal__exogenous_override_reading, 0.8, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(marriage_commitment_reversal__exogenous_override_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(marriage_commitment_reversal__exogenous_override_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(marriage_commitment_reversal__exogenous_override_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claim is tangled_rope because the arrangement does coordinate something real â a single secular marriage law across a territory where church and federal courts both adjudicated marriage, inheritance, and legitimacy â while the costs of that coordination fall asymmetrically on one church and its households. The metrics describe the coercion honestly rather than the claim: extractiveness is high (0.80 at the end of the interval) because the state took corporate property, franchise, and liberty, and because after 1904 the church's own courts took membership and family standing from those who continued; suppression is higher still (0.85) because both the federal statutes and the post-1904 disciplinary trials removed the practical alternatives. The measurement grid is shared across all three tracked metrics. There are two peaks: federal coercion at 1887 (Edmunds-Tucker: disincorporation, receivership, revocation of women's suffrage) and internal enforcement at 1905 (Second Manifesto, Smoot hearings, excommunications). The theater ratio peaks around 1900, when public denial and continued sealings were furthest apart, and falls after 1904 when enforcement became real. Claim and metrics are authored independently: the engine may compute a different type for individual seats, and that divergence is the measurement.
 *
 * PERSPECTIVAL GAP:
 *   The federal seat experiences the arrangement as law enforcement and the resolution of a jurisdictional anomaly; the institutional seat experiences it as an externally imposed suspension of a canonized covenant; the household seat experiences it as a bargain made above them, in which their marriages had no legal standing before 1890 and lost their religious standing after 1904. The leadership seat is dual: it negotiated the reversal that preserved the institution and it was indicted, hid, and was imprisoned. These are different seats in one structure, not different opinions about it.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary and victim declarations drive the derivation. The federal government collects the compliance and the sovereignty, and its exit from the campaign is unconstrained, so it sits near the beneficiary end. The church's institutional sovereignty is the declared victim: it loses autonomy it cannot recover, and its exit is identity-locked, since the church cannot cease to be the church. The households are powerless with identity-locked exit, so they sit near the full-target end. The leadership is declared agenda setter with a payer secondary role: it administers the reversal and bears prosecution, so its position is closer to symmetric. Fundamentalist movements are excluded from the conversation and disciplined when they speak, which is a target position without a seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The federal anti-polygamy apparatus outlived its immediate object after statehood in 1896, and the apparatus that replaced it is the interesting case: an enforcement machine that lost its original object and was re-tasked to the church's own courts. A reading that looked only at post-1896 quiet would classify this as voluntary covenant compliance; a reading that looked only at 1887 would classify it as pure extraction. Keeping the coercion record, the doctrinal record (132 unchanged), and the disciplinary record in one story is what prevents either mislabel. The mandate of the 1890 suspension is not resolved: the doctrinal warrant remains while the practice is prohibited, so the arrangement persists on the maintenance of the gap rather than on consent.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    exogenous_vs_endogenous_causation,
    'Is the 1890 reversal best explained by federal coercion (this reading) or by an internal reinterpretation of divine will, and how does the practice-doctrine-gap reading change the accounting?',
    'Compare the timing of the Manifesto against the enforcement record (Edmunds-Tucker receivership, indictments), the sealings records for post-1890 plural marriages, and leadership correspondence with federal officials; compare the doctrinal record (Section 132 unchanged) with the disciplinary record.',
    'If endogenous, the directionality shifts: the church leadership becomes the primary agenda setter of the change and the costs run internally from households to the institution; if exogenous, the federal government is the beneficiary and the institution is the target. The practice-doctrine-gap reading keeps both accounts and locates the ongoing burden in the maintenance of the gap itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exogenous_vs_endogenous_causation, conceptual, 'Which causal account of the reversal the evidence supports, and where the burden lands under each.').

omega_variable(
    post_manifesto_authorization,
    'Did church leadership authorize plural sealings after 1890?',
    'Sealing records, Mexican and Canadian colony records, and leadership correspondence (as documented by Quinn, Compton, and Hardy).',
    'If yes, the 1890-1904 theater ratio is high and the reversal was a public-compliance performance; if no, the Manifesto was functionally enforced and the theater ratio is lower.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(post_manifesto_authorization, empirical, 'Whether the suspension was operational or performative before 1904.').

omega_variable(
    canonical_status_of_section_132,
    'Can a canonized ''everlasting covenant'' remain binding while its practice is permanently prohibited?',
    'Canonical and theological analysis of the church''s own statements (Official Declaration 1, the 1904 Second Manifesto, the 1933 First Presidency statement) alongside the fundamentalist reading of the same canon.',
    'If the principle remains binding, the doctrine-practice gap is structural and persists; if the suspension is itself doctrinal, the gap closes and this reading collapses toward the endogenous reading.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(canonical_status_of_section_132, conceptual, 'Whether the doctrine-practice gap is permanent or transitional.').

omega_variable(
    federal_motive_reform_or_control,
    'Was federal anti-polygamy enforcement primarily moral-reform coordination or political-territorial extraction?',
    'Legislative history, the distribution of prosecutions and seized property, and the political gains to the Republican coalition and non-Mormon Utah interests.',
    'If extraction dominates, the coordination story is cover and the constraint sits nearer pure extraction; if moral reform dominates, the coordination function is genuine and the classification is closer to a hybrid.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(federal_motive_reform_or_control, empirical, 'Whether the federal campaign''s coordination framing matches its actual function.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(marriage_commitment_reversal__exogenous_override_reading, 0, 20).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(marr_tr_t0, marriage_commitment_reversal__exogenous_override_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(marr_tr_t2, marriage_commitment_reversal__exogenous_override_reading, theater_ratio, 2, 0.15).
narrative_ontology:measurement(marr_tr_t5, marriage_commitment_reversal__exogenous_override_reading, theater_ratio, 5, 0.35).
narrative_ontology:measurement(marr_tr_t10, marriage_commitment_reversal__exogenous_override_reading, theater_ratio, 10, 0.45).
narrative_ontology:measurement(marr_tr_t15, marriage_commitment_reversal__exogenous_override_reading, theater_ratio, 15, 0.5).
narrative_ontology:measurement(marr_tr_t20, marriage_commitment_reversal__exogenous_override_reading, theater_ratio, 20, 0.4).

% Extraction over time
narrative_ontology:measurement(marr_be_t0, marriage_commitment_reversal__exogenous_override_reading, base_extractiveness, 0, 0.68).
narrative_ontology:measurement(marr_be_t2, marriage_commitment_reversal__exogenous_override_reading, base_extractiveness, 2, 0.85).
narrative_ontology:measurement(marr_be_t5, marriage_commitment_reversal__exogenous_override_reading, base_extractiveness, 5, 0.8).
narrative_ontology:measurement(marr_be_t10, marriage_commitment_reversal__exogenous_override_reading, base_extractiveness, 10, 0.72).
narrative_ontology:measurement(marr_be_t15, marriage_commitment_reversal__exogenous_override_reading, base_extractiveness, 15, 0.7).
narrative_ontology:measurement(marr_be_t20, marriage_commitment_reversal__exogenous_override_reading, base_extractiveness, 20, 0.8).

% Suppression requirement over time
narrative_ontology:measurement(marr_su_t0, marriage_commitment_reversal__exogenous_override_reading, suppression_requirement, 0, 0.72).
narrative_ontology:measurement(marr_su_t2, marriage_commitment_reversal__exogenous_override_reading, suppression_requirement, 2, 0.92).
narrative_ontology:measurement(marr_su_t5, marriage_commitment_reversal__exogenous_override_reading, suppression_requirement, 5, 0.9).
narrative_ontology:measurement(marr_su_t10, marriage_commitment_reversal__exogenous_override_reading, suppression_requirement, 10, 0.78).
narrative_ontology:measurement(marr_su_t15, marriage_commitment_reversal__exogenous_override_reading, suppression_requirement, 15, 0.7).
narrative_ontology:measurement(marr_su_t20, marriage_commitment_reversal__exogenous_override_reading, suppression_requirement, 20, 0.85).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(marriage_commitment_reversal__exogenous_override_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(marriage_commitment_reversal__exogenous_override_reading, marriage_commitment_reversal__endogenous_reinterpretation_reading).
narrative_ontology:affects_constraint(marriage_commitment_reversal__exogenous_override_reading, marriage_commitment_reversal__practice_doctrine_gap).

% DUAL FORMULATION NOTE:
% The kernel marriage_commitment_reversal decomposes into three readings sharing one referent (the 1890 reversal) but authoring different structure: exogenous_override_reading (coercion causal, doctrine unchanged), endogenous_reinterpretation_reading (revelation causal, doctrine reinterpreted), and practice_doctrine_gap (the ambiguity itself as the object). They are separate constraints because the causal account changes who is beneficiary and who is victim, and therefore changes effective extraction; they are linked as a family rather than averaged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
