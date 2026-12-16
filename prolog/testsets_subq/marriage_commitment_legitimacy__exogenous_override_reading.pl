% ============================================================================
% CONSTRAINT STORY: marriage_commitment_legitimacy__exogenous_override_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_marriage_commitment_legitimacy__exogenous_override_reading, []).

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
 *   constraint_id: marriage_commitment_legitimacy__exogenous_override_reading
 *   human_readable: Federal Anti-Polygamy Coercion and the 1890 Suspension of Plural Marriage Practice
 *   domain: religious/political/institutional
 *
 * SUMMARY:
 *   This story is one reading of the marriage_commitment_legitimacy kernel:
 *   the exogenous_override_reading. It reads the 1890 Manifesto as the formal
 *   record of a coerced suspension, not a doctrinal revision. From 1879
 *   (Reynolds) onward the federal government applied escalating statutory
 *   pressure: the Edmunds Act (1882) criminalized cohabitation and
 *   disenfranchised convicted polygamists; the Edmunds-Tucker Act (1887)
 *   dissolved the church's corporate arms, abolished women's suffrage in
 *   Utah, made wives competent to testify against husbands, and put church
 *   property into receivership; and in May 1890 the Supreme Court upheld the
 *   escheat. On 24-25 September 1890 Woodruff issued the Manifesto, sustained
 *   at the October conference. D&C 132 remained canon and plural sealings
 *   continued at a reduced rate in Canada, Mexico, and Utah until the Second
 *   Manifesto (1904) and the Smoot hearings. The reading's claim is
 *   structural: doctrine was not repealed, practice was suspended, and the
 *   suspension was administered by an institution under duress. Time axis:
 *   t=0 is 1882 and t=22 is 1904; every metric is authored on that one shared
 *   grid.
 *
 * KEY AGENTS:
 *   - federal_government: Primary beneficiary and agenda setter (institutional/mobile) - enacts and enforces the statutes, collects the escheated property, gains political control of Utah
 *   - federal_courts: Enforcement and adjudication seat (institutional/constrained) - upholds the statutes and administers the receivership
 *   - federal_raid_officials: Beneficiary (powerful/mobile) - live off fees and patronage from prosecutions
 *   - anti_polygamy_reform_coalition: Beneficiary (organized/mobile) - gains moral standing and offices without exposure to penalties
 *   - lds_first_presidency_and_quorum: Dual seat (institutional/constrained) - administers the suspension while under prosecution and property seizure
 *   - lds_membership: Target (organized/constrained) - bears the doctrinal legitimacy crisis and legal penalties
 *   - plural_wives_and_children: Primary target (powerless/trapped) - bear material abandonment with no legal standing
 *   - imprisoned_plural_husbands: Target (moderate/constrained) - fined, jailed, disenfranchised
 *   - post_manifesto_practitioners: Target (moderate/trapped) - disciplined under the ambiguous post-1890 regime
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(marriage_commitment_legitimacy__exogenous_override_reading, 0.72).
domain_priors:suppression_score(marriage_commitment_legitimacy__exogenous_override_reading, 0.72).
domain_priors:theater_ratio(marriage_commitment_legitimacy__exogenous_override_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(marriage_commitment_legitimacy__exogenous_override_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(marriage_commitment_legitimacy__exogenous_override_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(marriage_commitment_legitimacy__exogenous_override_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(marriage_commitment_legitimacy__exogenous_override_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(marriage_commitment_legitimacy__exogenous_override_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(marriage_commitment_legitimacy__exogenous_override_reading, tangled_rope).
narrative_ontology:human_readable(marriage_commitment_legitimacy__exogenous_override_reading, "Federal Anti-Polygamy Coercion and the 1890 Suspension of Plural Marriage Practice").
narrative_ontology:topic_domain(marriage_commitment_legitimacy__exogenous_override_reading, "religious/political/institutional").

domain_priors:requires_active_enforcement(marriage_commitment_legitimacy__exogenous_override_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(marriage_commitment_legitimacy__exogenous_override_reading, '52966189-6370-4d04-abb4-3b297826c0ee').
narrative_ontology:cs_kernel_codification('52966189-6370-4d04-abb4-3b297826c0ee', fixed_text).
narrative_ontology:cs_authority_grounding('52966189-6370-4d04-abb4-3b297826c0ee', extraction).
narrative_ontology:cs_interpretation_layer_present('52966189-6370-4d04-abb4-3b297826c0ee').
narrative_ontology:cs_reading_relation('52966189-6370-4d04-abb4-3b297826c0ee', marriage_commitment_legitimacy__endogenous_reinterpretation_reading, coexists_with).
narrative_ontology:cs_reading_relation('52966189-6370-4d04-abb4-3b297826c0ee', marriage_commitment_legitimacy__hybrid_pragmatic_reading, influences).
narrative_ontology:cs_axiom('52966189-6370-4d04-abb4-3b297826c0ee', foundational, manifesto_is_coerced_capitulation_not_revelation).
narrative_ontology:cs_axiom_status(manifesto_is_coerced_capitulation_not_revelation, holdable).
narrative_ontology:cs_axiom_grounding('52966189-6370-4d04-abb4-3b297826c0ee', manifesto_is_coerced_capitulation_not_revelation, empirically_contingent).
narrative_ontology:cs_axiom('52966189-6370-4d04-abb4-3b297826c0ee', secondary, plural_marriage_doctrine_unrevoked_by_practice_suspension).
narrative_ontology:cs_axiom_status(plural_marriage_doctrine_unrevoked_by_practice_suspension, holdable).
narrative_ontology:cs_axiom_grounding('52966189-6370-4d04-abb4-3b297826c0ee', plural_marriage_doctrine_unrevoked_by_practice_suspension, conventional).
narrative_ontology:cs_reference_frame('52966189-6370-4d04-abb4-3b297826c0ee', dc_132_canonical_marriage_norm).
narrative_ontology:cs_drift_state('52966189-6370-4d04-abb4-3b297826c0ee', post_1904_consolidation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('52966189-6370-4d04-abb4-3b297826c0ee', '').
narrative_ontology:cs_kernel_id(marriage_commitment_legitimacy__exogenous_override_reading, marriage_commitment_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(marriage_commitment_legitimacy__exogenous_override_reading, federal_government).
narrative_ontology:constraint_beneficiary(marriage_commitment_legitimacy__exogenous_override_reading, federal_raid_officials).
narrative_ontology:constraint_beneficiary(marriage_commitment_legitimacy__exogenous_override_reading, anti_polygamy_reform_coalition).
narrative_ontology:constraint_victim(marriage_commitment_legitimacy__exogenous_override_reading, lds_membership).
narrative_ontology:constraint_victim(marriage_commitment_legitimacy__exogenous_override_reading, plural_wives_and_children).
narrative_ontology:constraint_victim(marriage_commitment_legitimacy__exogenous_override_reading, imprisoned_plural_husbands).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(marriage_commitment_legitimacy__exogenous_override_reading, lds_first_presidency_and_quorum).
narrative_ontology:constraint_victim(marriage_commitment_legitimacy__exogenous_override_reading, post_manifesto_practitioners).
narrative_ontology:constraint_vindicates(marriage_commitment_legitimacy__exogenous_override_reading, dc_132_continuing_canonical_authority).
narrative_ontology:constraint_vindicates(marriage_commitment_legitimacy__exogenous_override_reading, practice_suspension_not_doctrinal_revision).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Enacts the anti-polygamy statutes, directs the escheat proceedings, appoints territorial officers, and decides when Utah may become a state. It takes church property into receivership, collects fines, and gains political control of the territory. Enforcement costs it little relative to the political gains, and it can change posture cheaply, which is what 1890-1896 shows.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__exogenous_override_reading, federal_government, agenda_setter,
    institutional, generational, mobile, national).

% Hears prosecution and receivership cases, upholds the anti-polygamy statutes (1879 and May 1890), and administers the property seizure. Judges hold interpretive latitude but act inside the prevailing constitutional reading and political settlement of the period; a contrary ruling would carry heavy institutional cost.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__exogenous_override_reading, federal_courts, agenda_setter,
    institutional, generational, constrained, national).

% Deputy marshals, commissioners, and federal prosecutors who pursue polygamy and unlawful cohabitation cases in Utah. Their pay came in part from fees and per-diem provisions, so enforcement was financially self-sustaining, and they gained patronage and standing from the work. They can leave for other postings; the households they pursue cannot.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__exogenous_override_reading, federal_raid_officials, beneficiary,
    powerful, biographical, mobile, regional).

% Protestant moral-reform societies and Utah's non-Mormon Liberal Party: they petition Congress, circulate testimony, and take territorial offices once federal control is complete. They gain moral standing and political power without administering the enforcement machinery, and their organizations are not exposed to the penalties they advocate.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__exogenous_override_reading, anti_polygamy_reform_coalition, beneficiary,
    organized, generational, mobile, national).

% Wilford Woodruff and the Twelve hold sealing authority and issue the Manifesto as a statement of intent to submit to the law. Church property is in receivership, several leaders have served prison terms or are in hiding, and they face personal prosecution. They keep D&C 132 in canon and continue limited sealings afterward; what the declaration resolves is the institution's survival, not the doctrine.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__exogenous_override_reading, lds_first_presidency_and_quorum, agenda_setter,
    institutional, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(marriage_commitment_legitimacy__exogenous_override_reading, lds_first_presidency_and_quorum, payer).

% The body of Saints who are asked to sustain the Manifesto at conference. They face disenfranchisement (women lost the vote in 1887), legal penalties for cohabitation, and a doctrinal crisis: the eternal principle they were taught remains in canon while its practice is withdrawn. Exit for them means leaving a community and its salvation claims, not just a legal status.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__exogenous_override_reading, lds_membership, payer,
    organized, generational, constrained, regional).

% Women sealed in plural marriages and the children of those households, whose unions had no legal standing and no enforceable claim to support or inheritance. They had no seat in the councils that issued the Manifesto; after 1890 many supported their households themselves, and household composition changed without their consent. Leaving the community meant abandoning their spiritual claims as well as their material ties.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__exogenous_override_reading, plural_wives_and_children, payer,
    powerless, biographical, trapped, regional).

% Men convicted of polygamy or unlawful cohabitation, fined and held in the territorial penitentiary, and disenfranchised while serving. The statutes gave them a coerced choice: renounce or conceal the household to shorten the term, or serve it out. Some were prominent civic and religious figures; others were ordinary farmers and artisans.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__exogenous_override_reading, imprisoned_plural_husbands, payer,
    moderate, biographical, constrained, regional).

% Those who entered or continued plural sealings after 1890 in Canada, Mexico, and Utah, with varying degrees of authorization. They were exposed to renewed federal investigation (the Smoot hearings) and to church discipline after the 1904 Second Manifesto, and the public record did not let them know what was authorized and what was not.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__exogenous_override_reading, post_manifesto_practitioners, payer,
    moderate, biographical, trapped, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(marriage_commitment_legitimacy__exogenous_override_reading, federal_government).
narrative_ontology:fixing_cost_class(marriage_commitment_legitimacy__exogenous_override_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a single enforceable legal definition of marriage across the territories, terminates the conflict between a polygamous religious polity and the national legal order, and administers the transfer of contested corporate property and political authority in Utah.
% TRANSFER_FUNCTION: Moves real property and corporate funds from the LDS church into federal receivership; moves political rights (suffrage, officeholding), legal capacity, and physical liberty from LDS men and women to federal enforcement authority; and after 1890 moves the material burden of dissolved households onto plural wives and children while the church retains corporate standing.
% ABSENT_VOICES: Plural wives and their children had no seat in the councils that issued the Manifesto and no recognized legal standing to defend their households. Utah women, who had voted since 1870, were disenfranchised by the 1887 Act and protested it in mass meetings, but were not party to the settlement. The general membership was not consulted before the declaration; it was asked to sustain it afterward.
% DISAPPEARANCE_RATIONALE: The suspension is load-bearing: if it vanished, plural sealings would resume openly (they continued covertly until 1904, requiring the Second Manifesto), federal enforcement would re-engage over church property and corporate standing, and the households that were dissolved would not reconstitute. Because the doctrine remains canonical, the church, not only the state, would have to change.
% FOUNDING_PROBLEM: The federal government would not tolerate a polygamous polity within its territory: it sought a uniform marriage law and the dissolution of LDS theocratic control in Utah, and it made statehood conditional on national terms, while the church sought the survival of its marital theology and corporate existence. The arrangement was built to end that conflict.
% FOUNDING_PROBLEM_CORROBORATION: Federal legislative and judicial records (the Edmunds-Tucker Act; the May 1890 Supreme Court escheat decision) attest the coercion from the federal seat. Corroboration from outside the beneficiary set comes from the LDS church's own institutional record: the Manifesto's text, the continued canonization of D&C 132, the 1893 amnesty, the 1896 property restoration, and the 1904 Second Manifesto's disciplinary record, which only makes sense if the practice continued after 1890. Independent academic historians, LDS and non-LDS, attest the post-1890 sealings. No party outside the church's authority structure attests that the Manifesto was a revelatory doctrinal revocation.
narrative_ontology:disappearance_verdict(marriage_commitment_legitimacy__exogenous_override_reading, world_rearranges).
narrative_ontology:founding_problem_status(marriage_commitment_legitimacy__exogenous_override_reading, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(marriage_commitment_legitimacy__exogenous_override_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(marriage_commitment_legitimacy__exogenous_override_reading, 'none', 1).
narrative_ontology:epsilon_provenance(marriage_commitment_legitimacy__exogenous_override_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(marriage_commitment_legitimacy__exogenous_override_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(marriage_commitment_legitimacy__exogenous_override_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(marriage_commitment_legitimacy__exogenous_override_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.72) because the arrangement transfers property, liberty, political rights, and household support away from the governed community, and because the transfer did not end when the coercion did: dissolved plural households carried their costs forward. Suppression is equally high but not flat: it peaks near 0.92 in 1890, when the escheat was affirmed, the church corporation was being dissolved, and leaders faced prison; it declines after the 1893 amnesty and 1896 statehood, then flattens as enforcement passes to the church's own disciplinary machinery after 1904. Theater rises from 0.15 to 0.55 because the post-1890 period combines a public declaration of submission with continued sealings and an unrevised doctrine - performative settlement alongside functional continuation. Accessibility collapse (0.55) and resistance (0.6) are moderate: migration, concealment, and compliance were all available, and substantial resistance was mounted (continued practice, litigation, women's protest against the 1887 Act). The claimed type and the metrics are authored independently: late in the interval the profile drifts toward a theatrical, inertia-maintained shape, and the engine, not the author, decides what that computes.
 *
 * PERSPECTIVAL GAP:
 *   From the federal seat this is lawful enforcement that resolves a territorial conflict and ends an insurrectionary theocracy: low net cost, high coordination value. From the plural wives' seat the same structure is household dissolution with no standing to object: high cost, no exit. From the hierarchy's seat it is a survival transaction: corporate existence and canon preserved at the price of a public submission it privately qualifies. From the reform coalition's seat it is a moral victory won by others' enforcement labor. The seats differ because their exit options and exposure to penalties differ, not because they describe different events; the engine computes each seat's type from power and exit, and this story only names them.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are the federal government, the raid officials, and the reform coalition: each collects something (sovereignty, fees, offices and moral standing) without bearing the penalties. Declared targets are the membership, plural wives and children, and imprisoned husbands: each bears costs with constrained or no exit. The hierarchy is deliberately in neither array: it is both coerced (receivership, personal prosecution) and the administrator of the suspension, so its directionality is genuinely intermediate. No override is authored because federal_government and the hierarchy share the institutional power atom, and an atom-level override would move both in the same direction; the structural derivation from the declared arrays plus exit options is left to do the work.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate at issue is federal anti-polygamy enforcement, and its atrophy is visible across the interval: the legal conflict was settled by 1896, yet the disciplinary arrangement it produced persists. The R5 interview records founding_problem_status = dead with disappearance_verdict = world_rearranges, which is the mismatch consumed as a capture/zombie flag: the problem is gone but the arrangement is still load-bearing, and the theater ratio rising to 0.55 over the same span is consistent with maintenance by framing rather than function. The tangled_rope claim blocks two mislabelings: pure extraction (snare) would erase the genuine coordination function - uniform marriage law, end of a territorial conflict, statehood - that the federal and non-Mormon seats experienced; pure coordination (rope) would erase the property seizure, imprisonment, disenfranchisement, and household dissolution that the LDS seats experienced. Both sit in one structure.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its siblings located: in the causal status of the 1890 declaration, in the doctrinal status of the suspension, or in what counts as revelation under duress?',
    'Archival evidence of Woodruff''s reasoning and of contemporaneous statements by the First Presidency and Twelve; the authorization record of post-1890 sealings; normative argument about whether a coerced declaration can still be revelatory.',
    'The endogenous reading would lower extractiveness and recast the hierarchy as a beneficiary of genuine doctrinal authority; the hybrid reading would split the account, crediting real crisis management while locating the theology in scope ambiguity. This reading locates the disagreement in the causal status of the declaration.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'One reading of the marriage_commitment_legitimacy kernel; siblings differ on the causal status of the Manifesto.').

omega_variable(
    coerced_declaration_vs_revelation,
    'Did Woodruff and the quorum act from a theological conviction that the principle was being withdrawn, or from a judgment that the institution would be destroyed if the practice continued?',
    'Read the Manifesto''s own language (advice, intent to submit) against Woodruff''s later statements and the timing relative to the May 1890 Supreme Court decision; check whether any doctrinal argument for the change was presented.',
    'If the declaration was a survival decision, extractiveness is high and doctrinal continuity holds; if it was a doctrinal repudiation, this reading collapses into the endogenous one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coerced_declaration_vs_revelation, empirical, 'Whether the Manifesto records a doctrinal change or a coerced practice suspension.').

omega_variable(
    covert_continuation_scope,
    'How many plural marriages were solemnized after 1890, with what authorization, and who bore the cost?',
    'Sealing records and the church''s later institutional histories; Smoot-hearing testimony; the disciplinary record following the 1904 Second Manifesto.',
    'A larger authorized continuation supports the claim that practice was suspended while doctrine was unchanged and raises the theater ratio; a smaller one supports reading 1890 as a functional end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(covert_continuation_scope, empirical, 'Scale and authorization of post-Manifesto plural marriages.').

omega_variable(
    household_cost_allocation,
    'Who carried the material cost of the suspension: the church corporation, the plural wives, or the men who had formed the households?',
    'Estate and alimony records, census household composition before and after 1890, and church welfare disbursement records.',
    'If the cost fell primarily on plural wives and children, the victim classification should be weighted toward them rather than to the membership at large, and extractiveness is higher than a church-wide average suggests.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(household_cost_allocation, empirical, 'Distribution of costs after the suspension.').

omega_variable(
    coordination_extraction_separability,
    'Was the federal anti-polygamy regime necessary to establish a uniform marriage law and political order, or could the same coordination have been achieved without property seizure, imprisonment, and disenfranchisement?',
    'Comparison with other territories'' admission paths and counterfactual legal history on whether plural marriage could have been accommodated under the First Amendment as then interpreted.',
    'If separable, the constraint moves toward snare; if not, part of the measured extraction is the price of the coordination itself.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Whether extraction is separable from coordination in the federal regime.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(marriage_commitment_legitimacy__exogenous_override_reading, 0, 22).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(marr_tr_t0, marriage_commitment_legitimacy__exogenous_override_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement_basis(marr_tr_t0, observed).
narrative_ontology:measurement(marr_tr_t8, marriage_commitment_legitimacy__exogenous_override_reading, theater_ratio, 8, 0.3).
narrative_ontology:measurement_basis(marr_tr_t8, observed).
narrative_ontology:measurement(marr_tr_t12, marriage_commitment_legitimacy__exogenous_override_reading, theater_ratio, 12, 0.38).
narrative_ontology:measurement_basis(marr_tr_t12, observed).
narrative_ontology:measurement(marr_tr_t14, marriage_commitment_legitimacy__exogenous_override_reading, theater_ratio, 14, 0.44).
narrative_ontology:measurement_basis(marr_tr_t14, observed).
narrative_ontology:measurement(marr_tr_t18, marriage_commitment_legitimacy__exogenous_override_reading, theater_ratio, 18, 0.5).
narrative_ontology:measurement_basis(marr_tr_t18, observed).
narrative_ontology:measurement(marr_tr_t22, marriage_commitment_legitimacy__exogenous_override_reading, theater_ratio, 22, 0.55).
narrative_ontology:measurement_basis(marr_tr_t22, observed).

% Extraction over time
narrative_ontology:measurement(marr_be_t0, marriage_commitment_legitimacy__exogenous_override_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement_basis(marr_be_t0, observed).
narrative_ontology:measurement(marr_be_t8, marriage_commitment_legitimacy__exogenous_override_reading, base_extractiveness, 8, 0.85).
narrative_ontology:measurement_basis(marr_be_t8, observed).
narrative_ontology:measurement(marr_be_t12, marriage_commitment_legitimacy__exogenous_override_reading, base_extractiveness, 12, 0.8).
narrative_ontology:measurement_basis(marr_be_t12, observed).
narrative_ontology:measurement(marr_be_t14, marriage_commitment_legitimacy__exogenous_override_reading, base_extractiveness, 14, 0.77).
narrative_ontology:measurement_basis(marr_be_t14, observed).
narrative_ontology:measurement(marr_be_t18, marriage_commitment_legitimacy__exogenous_override_reading, base_extractiveness, 18, 0.74).
narrative_ontology:measurement_basis(marr_be_t18, observed).
narrative_ontology:measurement(marr_be_t22, marriage_commitment_legitimacy__exogenous_override_reading, base_extractiveness, 22, 0.72).
narrative_ontology:measurement_basis(marr_be_t22, observed).

% Suppression requirement over time
narrative_ontology:measurement(marr_su_t0, marriage_commitment_legitimacy__exogenous_override_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement_basis(marr_su_t0, observed).
narrative_ontology:measurement(marr_su_t8, marriage_commitment_legitimacy__exogenous_override_reading, suppression_requirement, 8, 0.92).
narrative_ontology:measurement_basis(marr_su_t8, observed).
narrative_ontology:measurement(marr_su_t12, marriage_commitment_legitimacy__exogenous_override_reading, suppression_requirement, 12, 0.8).
narrative_ontology:measurement_basis(marr_su_t12, observed).
narrative_ontology:measurement(marr_su_t14, marriage_commitment_legitimacy__exogenous_override_reading, suppression_requirement, 14, 0.74).
narrative_ontology:measurement_basis(marr_su_t14, observed).
narrative_ontology:measurement(marr_su_t18, marriage_commitment_legitimacy__exogenous_override_reading, suppression_requirement, 18, 0.7).
narrative_ontology:measurement_basis(marr_su_t18, observed).
narrative_ontology:measurement(marr_su_t22, marriage_commitment_legitimacy__exogenous_override_reading, suppression_requirement, 22, 0.72).
narrative_ontology:measurement_basis(marr_su_t22, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(marriage_commitment_legitimacy__exogenous_override_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(marriage_commitment_legitimacy__exogenous_override_reading, marriage_commitment_legitimacy__endogenous_reinterpretation_reading).
narrative_ontology:affects_constraint(marriage_commitment_legitimacy__exogenous_override_reading, marriage_commitment_legitimacy__hybrid_pragmatic_reading).

% DUAL FORMULATION NOTE:
% The marriage_commitment_legitimacy kernel decomposes into three readings linked as a constraint family. This reading (exogenous override) assigns the highest epsilon to the standing arrangement because it treats the 1890 declaration as coerced submission. The endogenous reading assigns the lowest epsilon because it credits a genuine doctrinal development. The hybrid sits between them by treating the crisis management as real coordination while locating the theology in scope ambiguity. Each reading has its own stakeholders and its own epsilon; none averages over the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
