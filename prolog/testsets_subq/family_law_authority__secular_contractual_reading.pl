% ============================================================================
% CONSTRAINT STORY: family_law_authority__secular_contractual_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_family_law_authority__secular_contractual_reading, []).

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
 *   constraint_id: family_law_authority__secular_contractual_reading
 *   human_readable: Marriage as Civil Contract Between Autonomous Individuals Under State Law
 *   domain: comparative_law/political_theory/religious_governance
 *
 * SUMMARY:
 *   The civil-contractual account of marriage holds that the parties, not
 *   their communities, create the marital relation, and that the state, not a
 *   religious body, determines whether it exists. This constraint authors the
 *   actually-existing civil regime that institutionalizes that account inside
 *   a plural legal order, not the ideal it announces. The regime performs
 *   genuine coordination: it gives a union legal existence independent of the
 *   parties' faith, enforces monogamy, supplies symmetric default terms for
 *   divorce, maintenance and succession, and produces the state's only
 *   independent record of who is married. It also places the cost of that
 *   existence on the parties who seek it: public notice, a waiting period,
 *   documentary proof of age and religion, and an objection window open to
 *   relatives, neighbours and strangers. The claim/metric gap is deliberate.
 *   The regime's own framing is autonomy and neutrality; the authored metrics
 *   describe a regime that is substantially extractive of the couples who use
 *   it while remaining the only route for those whose communities oppose
 *   them.
 *
 * KEY AGENTS:
 *   - civil_registration_authority: administers validity and holds the record (institutional/constrained)
 *   - marrying_couples: bear the procedure's costs and receive its validity (moderate/constrained)
 *   - interfaith_and_cross_community_couples: carry the highest exposure with the least protection (powerless/trapped)
 *   - women_relying_on_civil_defaults: collect symmetric statutory default terms (moderate/constrained)
 *   - family_and_kin_groups: collect the residual veto the notice window returns to them (moderate/mobile)
 *   - religious_personal_law_bodies: displaced in law, present in fact (organized/constrained)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(family_law_authority__secular_contractual_reading, 0.55).
domain_priors:suppression_score(family_law_authority__secular_contractual_reading, 0.6).
domain_priors:theater_ratio(family_law_authority__secular_contractual_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(family_law_authority__secular_contractual_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(family_law_authority__secular_contractual_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(family_law_authority__secular_contractual_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(family_law_authority__secular_contractual_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(family_law_authority__secular_contractual_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(family_law_authority__secular_contractual_reading, tangled_rope).
narrative_ontology:human_readable(family_law_authority__secular_contractual_reading, "Marriage as Civil Contract Between Autonomous Individuals Under State Law").
narrative_ontology:topic_domain(family_law_authority__secular_contractual_reading, "comparative_law/political_theory/religious_governance").

domain_priors:requires_active_enforcement(family_law_authority__secular_contractual_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(family_law_authority__secular_contractual_reading, 'dd74910d-22f5-4e7f-a5d4-32b2bbe774c2').
narrative_ontology:cs_kernel_codification('dd74910d-22f5-4e7f-a5d4-32b2bbe774c2', formalized).
narrative_ontology:cs_authority_grounding('dd74910d-22f5-4e7f-a5d4-32b2bbe774c2', practice).
narrative_ontology:cs_interpretation_layer_present('dd74910d-22f5-4e7f-a5d4-32b2bbe774c2').
narrative_ontology:cs_reading_relation('dd74910d-22f5-4e7f-a5d4-32b2bbe774c2', family_law_authority__christian_canonical_reading, coexists_with).
narrative_ontology:cs_reading_relation('dd74910d-22f5-4e7f-a5d4-32b2bbe774c2', family_law_authority__hindu_dharmashastra_reading, influences).
narrative_ontology:cs_reading_relation('dd74910d-22f5-4e7f-a5d4-32b2bbe774c2', family_law_authority__muslim_shariat_reading, coexists_with).
narrative_ontology:cs_reading_relation('dd74910d-22f5-4e7f-a5d4-32b2bbe774c2', family_law_authority__parsi_zoroastrian_reading, influences).
narrative_ontology:cs_axiom('dd74910d-22f5-4e7f-a5d4-32b2bbe774c2', foundational, marital_obligation_grounded_in_party_consent).
narrative_ontology:cs_axiom_status(marital_obligation_grounded_in_party_consent, holdable).
narrative_ontology:cs_axiom_grounding('dd74910d-22f5-4e7f-a5d4-32b2bbe774c2', marital_obligation_grounded_in_party_consent, deontological).
narrative_ontology:cs_axiom('dd74910d-22f5-4e7f-a5d4-32b2bbe774c2', foundational, civil_registration_is_the_sole_validity_criterion).
narrative_ontology:cs_axiom_status(civil_registration_is_the_sole_validity_criterion, holdable).
narrative_ontology:cs_axiom_grounding('dd74910d-22f5-4e7f-a5d4-32b2bbe774c2', civil_registration_is_the_sole_validity_criterion, conventional).
narrative_ontology:cs_axiom('dd74910d-22f5-4e7f-a5d4-32b2bbe774c2', secondary, spouses_hold_equal_contracting_capacity).
narrative_ontology:cs_axiom_status(spouses_hold_equal_contracting_capacity, holdable).
narrative_ontology:cs_axiom_grounding('dd74910d-22f5-4e7f-a5d4-32b2bbe774c2', spouses_hold_equal_contracting_capacity, deontological).
narrative_ontology:cs_reference_frame('dd74910d-22f5-4e7f-a5d4-32b2bbe774c2', state_registered_civil_contract).
narrative_ontology:cs_drift_state('dd74910d-22f5-4e7f-a5d4-32b2bbe774c2', plural_personal_law_contemporary, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('dd74910d-22f5-4e7f-a5d4-32b2bbe774c2', '').
narrative_ontology:cs_kernel_id(family_law_authority__secular_contractual_reading, family_law_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(family_law_authority__secular_contractual_reading, women_relying_on_civil_defaults).
narrative_ontology:constraint_beneficiary(family_law_authority__secular_contractual_reading, family_and_kin_groups).
narrative_ontology:constraint_beneficiary(family_law_authority__secular_contractual_reading, civil_registration_authority).
narrative_ontology:constraint_victim(family_law_authority__secular_contractual_reading, marrying_couples).
narrative_ontology:constraint_victim(family_law_authority__secular_contractual_reading, interfaith_and_cross_community_couples).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(family_law_authority__secular_contractual_reading, marrying_couples).
narrative_ontology:constraint_vindicates(family_law_authority__secular_contractual_reading, marital_status_is_a_civil_status).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sits at the registrar's counter and in the family courts. Decides whether a notice is valid, whether an objection is reasonable, whether the documents prove age and religion, and when the marriage may be entered in the register. Collects registration fees and produces the state's only independent record of who is married. Its discretion is wide and its resources thin, so outcomes vary by office and by judge. It is bound by the statute it administers and cannot decline to apply it.
narrative_ontology:constraint_stakeholder(family_law_authority__secular_contractual_reading, civil_registration_authority, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(family_law_authority__secular_contractual_reading, civil_registration_authority, beneficiary).

% Must give public notice of the intended marriage, wait out an objection window, prove age and religion, and appear in person. What flows to them is a legally valid union independent of their families' faith, with monogamy enforced, divorce grounds running in both directions, and enforceable maintenance and succession claims. What flows from them is time, money, and privacy: their names and addresses are posted where relatives, neighbours, and strangers can object, and they carry the burden of the resulting inquiry. Withdrawing is easy in form and costly in substance, because it leaves the marriage with no legal standing at all.
narrative_ontology:constraint_stakeholder(family_law_authority__secular_contractual_reading, marrying_couples, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(family_law_authority__secular_contractual_reading, marrying_couples, beneficiary).

% For unions that families and communities oppose, the civil route is often the only lawful path and it is the most public one. Their notice announces the marriage in advance to exactly the parties most likely to contest it, and they are the least protected from the consequences: pressure to withdraw, coerced conversion, confinement, and violence. They hold no power over the procedure and no standing that the office must weigh. Many withdraw before the window closes, leaving no record.
narrative_ontology:constraint_stakeholder(family_law_authority__secular_contractual_reading, interfaith_and_cross_community_couples, payer,
    powerless, biographical, trapped, national).

% Stand before the civil authority rather than a community tribunal. What flows to them is a set of default terms they did not have to negotiate: monogamy enforced by civil and criminal process, divorce on grounds that run in both directions, maintenance, and a statutory share in succession rather than a community's allocation. Their exit is constrained because using these terms still requires the public procedure, and because the community retains authority over their standing afterwards.
narrative_ontology:constraint_stakeholder(family_law_authority__secular_contractual_reading, women_relying_on_civil_defaults, beneficiary,
    moderate, biographical, constrained, national).

% The couple's relatives and community. They cannot in law refuse the marriage, but the notice window hands them the state's timetable: they can object, appear, contest the documents, or act outside the office entirely. What flows to them is the couple's privacy at the moment of maximum vulnerability and a residual veto that the statute no longer grants them in principle. They are not administered by the regime and are not bound by its purposes; their obligations are communal and often precede it.
narrative_ontology:constraint_stakeholder(family_law_authority__secular_contractual_reading, family_and_kin_groups, beneficiary,
    moderate, biographical, mobile, local).

% Administer the law that governs most marriages and are displaced only for couples who choose the civil route, losing jurisdiction over those couples and over their children's status. They hold no standing in the civil proceeding, which determines validity without reference to them, though the objection window admits anyone. They argue the regime strips marriage of its sacramental character and permits unions their law forbids. Their authority over the couple's standing in the community survives the registration.
narrative_ontology:constraint_stakeholder(family_law_authority__secular_contractual_reading, religious_personal_law_bodies, excluded,
    organized, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(family_law_authority__secular_contractual_reading, family_and_kin_groups).
narrative_ontology:fixing_cost_class(family_law_authority__secular_contractual_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Creates a single enforceable status for a marital union independent of the parties' faith: it fixes who is married for the purposes of property, succession, custody, maintenance, and divorce, supplies default terms (monogamy, symmetric grounds, mutual consent) the parties can rely on without negotiating them, and lets two people from different communities marry without either converting.
% TRANSFER_FUNCTION: Moves legal authority over the union from the couple's kin and community to the state registrar, while moving the cost of that transfer onto the couple as publicity, waiting time, documentary proof, and exposure to objection. Kin groups and community authorities collect the residual: the objection window returns to them, in practice, a veto they no longer hold in law.
% ABSENT_VOICES: The couples subject to the procedure have no voice in designing it; the notice period, waiting time, and documentation demands were settled without them and their objections are heard only in litigation after the fact. The religious bodies whose jurisdiction the regime displaces are excluded from the civil proceeding by construction and speak only in the political contest over the statute. Those who withdrew after intimidation are absent entirely, leaving no record.
% DISAPPEARANCE_RATIONALE: If the civil-contractual regime vanished overnight, marriages would be valid only as their communities recognize them: cross-community unions would have no legal status, divorce would return to community tribunals with asymmetric grounds, succession and maintenance would follow birth-ascribed law, and the registrar's record, the state's only independent account of who is married, would disappear with it.
% FOUNDING_PROBLEM: In a plural legal order, marriages across religious lines had no valid status at all, and the terms of a marriage were fixed by the community into which each party was born rather than by the parties. The civil-contractual regime was built to give a marriage validity independent of faith and to give spouses default terms they could rely on as individuals.
% FOUNDING_PROBLEM_CORROBORATION: Attested by the statute's legislative history, by judgments of courts on the notice requirement, by law-commission reports, and by petitions filed by couples who went through the procedure. The religious personal law bodies dispute the framing, holding that the regime solves no problem and creates one. No party attests with equal force to the second half of the founding problem (party autonomy), since the procedure itself re-admits the community the regime claims to displace.
narrative_ontology:disappearance_verdict(family_law_authority__secular_contractual_reading, world_rearranges).
narrative_ontology:founding_problem_status(family_law_authority__secular_contractual_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(family_law_authority__secular_contractual_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(family_law_authority__secular_contractual_reading, 'none', 1).
narrative_ontology:epsilon_provenance(family_law_authority__secular_contractual_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(family_law_authority__secular_contractual_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(family_law_authority__secular_contractual_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(family_law_authority__secular_contractual_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate-high (0.55 at the end of the interval) because the regime's procedural costs are borne almost entirely by the parties: notice, delay, documentation, and the risk of contestation, with no corresponding cost to the office that administers them or the kin who exploit them. It is not higher because the coordination delivered is real and the terms delivered are genuinely better than the community defaults for the parties who reach the register. Suppression is 0.60: the procedure is not optional for anyone who wants civil validity, and the alternative for a cross-community couple is no marriage at all. Theater is 0.30 and rising: the autonomy framing is honest about the statute's purpose and increasingly detached from the procedure's operation, which still treats the couple as a filing whose announcement belongs to their families. Accessibility collapse is 0.50: for a couple inside an approving community, alternatives abound; for a couple outside one, the civil route is the only route and its alternatives have collapsed entirely. Resistance is 0.55, mounted from opposite directions by couples and reformers who want the notice requirement removed and by communal interests who want it strengthened. The measurement series run on one shared grid of seven time points so every metric is authored at every examined point; the suppression series tracks hardening documentation demands and the political environment rather than the notice period itself, which has been stable.
 *
 * PERSPECTIVAL GAP:
 *   From the registrar's counter the arrangement is an administrative rule-set applied to filings, with reasonable objections to be screened. From the couple's seat the same rule-set is a public announcement of their private decision to everyone with an interest in stopping it, followed by a waiting period during which they can be stopped. From the kin group's seat it is an opportunity delivered by the state. From the religious body's seat it is a jurisdiction that has been taken without being replaced socially. The engine computes these divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The registrar seat sits near the beneficiary end of the derivation: it collects fees and legibility, exercises discretion, and bears none of the procedure's risk. Women relying on statutory defaults also sit near the beneficiary end, since the terms flow to them without their having to run anything. Kin groups are beneficiaries in the structural sense, collecting a veto they do not administer. Marrying couples sit near symmetric-to-target: they receive a real good and pay a real cost through the same proceeding, which is why the constraint is authored as a hybrid rather than as either pure coordination or pure extraction. Interfaith and cross-community couples sit nearest the full-target end: trapped exit, no power, and the largest share of the exposure the procedure creates. The religious bodies sit near target on the jurisdiction dimension (they lose authority over registered couples) and near beneficiary on the social dimension (their standing survives the registration), which is exactly why they are recorded as excluded rather than as victims.
 *
 * MANDATROPHY ANALYSIS:
 *   The regime as a whole is not mandatrophic: the validity function it performs is live, and no party disputes that a civil status is needed. The notice-and-objection machinery is a mandatrophic component inside it. It was designed for a world in which marriage was a communal transaction and the couple had no legal standing, so announcement to the community was the operative act. The couple is now the legal principal and the community has no legal veto, yet the procedure still runs as if the older arrangement were in force. It persists because the parties who would have to remove it face organized resistance from the very interests it serves, while the parties who bear it have no voice in the fixing. The mismatch consumer should read founding_problem_status contested with disappearance_verdict world_rearranges as a live capture contest rather than a zombie arrangement.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_specification,
    'Which reading of the family_law_authority kernel does this constraint instantiate, and what does the space of sibling readings change structurally?',
    'Cross-reading comparison: generate the sibling readings as separate epsilon-invariant constraints and compare their validity criteria, capacity structure, and beneficiary/victim sets at the level of compiled facts.',
    'If the sibling readings converge on the validity criterion, the kernel contest is smaller than the corpus assumes; if they diverge on capacity and consent, this reading''s gender-symmetry claim is doing more classificatory work than its registration claim.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_specification, conceptual, 'This story is the secular_contractual_reading of the family_law_authority kernel, not the kernel itself.').

omega_variable(
    reading_disagreement_locus,
    'Where is the disagreement between readings located: the validity criterion (state registration versus ritual or sacramental performance), the capacity structure (symmetric versus asymmetric), or the community-membership boundary (endogamy versus permission)?',
    'Map each sibling reading''s core premise onto the three candidate loci and check which one alone can regenerate its classification when the other two are held fixed.',
    'Locating the disagreement determines which structural element drives each reading''s extractiveness. If it is the validity criterion alone, the readings are closer than their metric values suggest; if it is capacity, the readings differ in who can be a party at all, and the classification gap is structural rather than procedural.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_disagreement_locus, conceptual, 'The structural element on which readings of this kernel actually diverge.').

omega_variable(
    notice_requirement_causal_harm,
    'Does the objection window causally increase harm to couples, or does it merely formalize opposition that would have occurred anyway?',
    'Compare outcomes for couples in jurisdictions that have removed or shortened the notice period against those that retain it, holding community composition constant; interview couples who withdrew before registration.',
    'If causal, the extraction measured here is a property of the procedure and can be fixed by amendment, and the constraint''s classification shifts toward the extractive end. If merely formalizing, the procedure is largely theater and the harms trace to kin and community rather than to the regime, which shifts the classification toward the piton side.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(notice_requirement_causal_harm, empirical, 'Whether the public notice and objection window is itself a mechanism of harm.').

omega_variable(
    succession_position_of_civil_marriages,
    'Do couples married under the civil statute and their children end up with weaker or stronger property and succession positions than couples married under community law?',
    'Comparative analysis of the succession statutes that attach to civil marriages versus the personal-law regimes the couple would otherwise have been governed by, disaggregated by gender and by community of origin.',
    'If the civil route leaves women and children materially worse off in succession, part of the benefit I attribute to the regime is not real and the beneficiary seat for women should be reweighted. If it is equal or better, the case for treating the procedure''s costs as pure extraction is strengthened.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(succession_position_of_civil_marriages, empirical, 'Net succession position of civilly married couples relative to personal-law alternatives.').

omega_variable(
    marginality_versus_deterrence,
    'Is the civil regime marginal because couples prefer community forms, or because the procedure deters them?',
    'Demand analysis separating stated preference for religious ceremony from abandonment attributable to notice, delay, and documentation, using the withdrawal rate and the behavior of couples in jurisdictions with simpler procedures.',
    'If deterrence dominates, the regime''s apparent consent to its own marginality is false and the suppression measure should be read upward. If preference dominates, the regime is a genuine minority option and its extraction is borne only by those who need it most, which sharpens rather than softens the finding.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(marginality_versus_deterrence, conceptual, 'Why the civil route remains a minority route.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is the suppression the couples experience structural (the procedure, the documents, the waiting period) or internalized (the belief that the marriage is illegitimate absent a family''s blessing)?',
    'Post-reform trajectory: if couples still do not use the civil route after the procedure is simplified, the suppression is substantially internalized and travels with the parties after the barrier is removed.',
    'If internalized, the effective suppression is higher than the structural measure suggests and the regime''s claim to be an exit is weaker than its statute indicates.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Structural versus internalized suppression of civil marriage.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(family_law_authority__secular_contractual_reading, 0, 70).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fami_tr_t0, family_law_authority__secular_contractual_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(fami_tr_t12, family_law_authority__secular_contractual_reading, theater_ratio, 12, 0.16).
narrative_ontology:measurement(fami_tr_t24, family_law_authority__secular_contractual_reading, theater_ratio, 24, 0.2).
narrative_ontology:measurement(fami_tr_t35, family_law_authority__secular_contractual_reading, theater_ratio, 35, 0.24).
narrative_ontology:measurement(fami_tr_t47, family_law_authority__secular_contractual_reading, theater_ratio, 47, 0.26).
narrative_ontology:measurement(fami_tr_t58, family_law_authority__secular_contractual_reading, theater_ratio, 58, 0.28).
narrative_ontology:measurement(fami_tr_t70, family_law_authority__secular_contractual_reading, theater_ratio, 70, 0.3).

% Extraction over time
narrative_ontology:measurement(fami_be_t0, family_law_authority__secular_contractual_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(fami_be_t12, family_law_authority__secular_contractual_reading, base_extractiveness, 12, 0.44).
narrative_ontology:measurement(fami_be_t24, family_law_authority__secular_contractual_reading, base_extractiveness, 24, 0.43).
narrative_ontology:measurement(fami_be_t35, family_law_authority__secular_contractual_reading, base_extractiveness, 35, 0.47).
narrative_ontology:measurement(fami_be_t47, family_law_authority__secular_contractual_reading, base_extractiveness, 47, 0.5).
narrative_ontology:measurement(fami_be_t58, family_law_authority__secular_contractual_reading, base_extractiveness, 58, 0.52).
narrative_ontology:measurement(fami_be_t70, family_law_authority__secular_contractual_reading, base_extractiveness, 70, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(fami_su_t0, family_law_authority__secular_contractual_reading, suppression_requirement, 0, 0.45).
narrative_ontology:measurement(fami_su_t12, family_law_authority__secular_contractual_reading, suppression_requirement, 12, 0.5).
narrative_ontology:measurement(fami_su_t24, family_law_authority__secular_contractual_reading, suppression_requirement, 24, 0.52).
narrative_ontology:measurement(fami_su_t35, family_law_authority__secular_contractual_reading, suppression_requirement, 35, 0.55).
narrative_ontology:measurement(fami_su_t47, family_law_authority__secular_contractual_reading, suppression_requirement, 47, 0.57).
narrative_ontology:measurement(fami_su_t58, family_law_authority__secular_contractual_reading, suppression_requirement, 58, 0.59).
narrative_ontology:measurement(fami_su_t70, family_law_authority__secular_contractual_reading, suppression_requirement, 70, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(family_law_authority__secular_contractual_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(family_law_authority__secular_contractual_reading, family_law_authority__christian_canonical_reading).
narrative_ontology:affects_constraint(family_law_authority__secular_contractual_reading, family_law_authority__hindu_dharmashastra_reading).
narrative_ontology:affects_constraint(family_law_authority__secular_contractual_reading, family_law_authority__muslim_shariat_reading).
narrative_ontology:affects_constraint(family_law_authority__secular_contractual_reading, family_law_authority__parsi_zoroastrian_reading).

% DUAL FORMULATION NOTE:
% One member of the family_law_authority constraint family. Each reading of the kernel is a separate constraint with its own extractiveness, beneficiary set and victim set, because the readings differ in what makes a marriage exist, in who has capacity to enter it, and in whose authority adjudicates it. Sharing a kernel does not make them one constraint: comparing them requires them to be compiled separately and linked here. This reading is the only one in the family whose validity criterion is state registration alone, which is why it is the family's upstream source for questions about civil status and the downstream target of the family's claims about sacramental or communal authority.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
