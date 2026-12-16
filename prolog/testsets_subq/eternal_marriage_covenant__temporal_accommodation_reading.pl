% ============================================================================
% CONSTRAINT STORY: eternal_marriage_covenant__temporal_accommodation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_eternal_marriage_covenant__temporal_accommodation_reading, []).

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
 *   constraint_id: eternal_marriage_covenant__temporal_accommodation_reading
 *   human_readable: Eternal Marriage Covenant under Temporal Accommodation (doctrine retained, plural practice suspended)
 *   domain: religious/political_theology
 *
 * SUMMARY:
 *   The eternal-marriage covenant is a contested kernel: the same canon (D&C
 *   132), the same sealing authority, and the same historical record are read
 *   as an immutable command, as a doctrine a living prophet may supersede, or
 *   as a permanent principle whose practice yields to civil law. This story
 *   is the third reading. In 1890 the First Presidency suspended new plural
 *   marriages under federal prosecution, disenfranchisement, and the seizure
 *   of church property; in 1904 it reaffirmed the suspension and began
 *   expelling those who continued. The doctrine was not renounced: D&C 132
 *   remained canon, sealing authority continued, and leaders kept teaching
 *   that the principle was eternal while holding it in abeyance. What this
 *   story measures is that arrangement: a commitment system that keeps its
 *   kernel and defers its practice, distributing the costs of deferral onto
 *   plural wives, continuationists, and the disenfranchised, and the benefits
 *   of continuity onto the institution that administers it.
 *
 * KEY AGENTS:
 *   - lds_general_authorities: agenda_setter and beneficiary (institutional/arbitrage) - administer the sealing keys and the suspension
 *   - us_federal_government: agenda_setter and coercer (institutional/mobile) - legislates, prosecutes, escheats
 *   - federal_courts: agenda_setter and analytical seat (institutional/analytical) - set the boundary conditions
 *   - plural_wives: primary target (powerless/constrained) - bear the household and post-suspension costs
 *   - plural_husbands: beneficiary and partial payer (moderate/constrained) - household gains against carceral risk
 *   - continuationist_fundamentalists: target of church discipline (moderate/constrained) - keep the practice, lose standing
 *   - utah_women_voters: collateral target (organized/constrained) - disenfranchised in the marriage fight
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(eternal_marriage_covenant__temporal_accommodation_reading, 0.45).
domain_priors:suppression_score(eternal_marriage_covenant__temporal_accommodation_reading, 0.3).
domain_priors:theater_ratio(eternal_marriage_covenant__temporal_accommodation_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(eternal_marriage_covenant__temporal_accommodation_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(eternal_marriage_covenant__temporal_accommodation_reading, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(eternal_marriage_covenant__temporal_accommodation_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(eternal_marriage_covenant__temporal_accommodation_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(eternal_marriage_covenant__temporal_accommodation_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(eternal_marriage_covenant__temporal_accommodation_reading, tangled_rope).
narrative_ontology:human_readable(eternal_marriage_covenant__temporal_accommodation_reading, "Eternal Marriage Covenant under Temporal Accommodation (doctrine retained, plural practice suspended)").
narrative_ontology:topic_domain(eternal_marriage_covenant__temporal_accommodation_reading, "religious/political_theology").

domain_priors:requires_active_enforcement(eternal_marriage_covenant__temporal_accommodation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(eternal_marriage_covenant__temporal_accommodation_reading, '8eb72b65-8e05-49af-830c-1fbb0928eff3').
narrative_ontology:cs_kernel_codification('8eb72b65-8e05-49af-830c-1fbb0928eff3', fixed_text).
narrative_ontology:cs_authority_grounding('8eb72b65-8e05-49af-830c-1fbb0928eff3', lineage).
narrative_ontology:cs_interpretation_layer_present('8eb72b65-8e05-49af-830c-1fbb0928eff3').
narrative_ontology:cs_reading_relation('8eb72b65-8e05-49af-830c-1fbb0928eff3', eternal_marriage_covenant__immutable_commandment_reading, coexists_with).
narrative_ontology:cs_reading_relation('8eb72b65-8e05-49af-830c-1fbb0928eff3', eternal_marriage_covenant__prophetic_override_reading, influences).
narrative_ontology:cs_axiom('8eb72b65-8e05-49af-830c-1fbb0928eff3', foundational, civil_law_precedence_binds_practice).
narrative_ontology:cs_axiom_status(civil_law_precedence_binds_practice, holdable).
narrative_ontology:cs_axiom_grounding('8eb72b65-8e05-49af-830c-1fbb0928eff3', civil_law_precedence_binds_practice, deontological).
narrative_ontology:cs_axiom('8eb72b65-8e05-49af-830c-1fbb0928eff3', foundational, covenant_validity_independent_of_practice).
narrative_ontology:cs_axiom_status(covenant_validity_independent_of_practice, holdable).
narrative_ontology:cs_axiom_grounding('8eb72b65-8e05-49af-830c-1fbb0928eff3', covenant_validity_independent_of_practice, theological).
narrative_ontology:cs_reference_frame('8eb72b65-8e05-49af-830c-1fbb0928eff3', covenant_doctrine_abides_lawful_practice).
narrative_ontology:cs_drift_state('8eb72b65-8e05-49af-830c-1fbb0928eff3', contemporary_consolidation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('8eb72b65-8e05-49af-830c-1fbb0928eff3', '').
narrative_ontology:cs_kernel_id(eternal_marriage_covenant__temporal_accommodation_reading, eternal_marriage_covenant).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(eternal_marriage_covenant__temporal_accommodation_reading, lds_general_authorities).
narrative_ontology:constraint_beneficiary(eternal_marriage_covenant__temporal_accommodation_reading, plural_husbands).
narrative_ontology:constraint_victim(eternal_marriage_covenant__temporal_accommodation_reading, plural_wives).
narrative_ontology:constraint_victim(eternal_marriage_covenant__temporal_accommodation_reading, continuationist_fundamentalists).
narrative_ontology:constraint_victim(eternal_marriage_covenant__temporal_accommodation_reading, utah_women_voters).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(eternal_marriage_covenant__temporal_accommodation_reading, plural_husbands).
narrative_ontology:constraint_vindicates(eternal_marriage_covenant__temporal_accommodation_reading, covenant_continuity_doctrine).
narrative_ontology:constraint_vindicates(eternal_marriage_covenant__temporal_accommodation_reading, law_of_the_land_precedence).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The First Presidency and Quorum of the Twelve hold and administer the sealing keys. They issued the 1890 Manifesto suspending new plural marriages, reaffirmed the suspension in 1904, removed apostles who kept officiating, and kept D&C 132 in canon while teaching obedience to civil law. What flows to them is unbroken institutional authority over marriage and sealing plus restored legal standing; what flows from them is sealing authority, doctrinal interpretation, and disciplinary power. Their exit is arbitrage: they can change practice or emphasis while the structure itself persists.
narrative_ontology:constraint_stakeholder(eternal_marriage_covenant__temporal_accommodation_reading, lds_general_authorities, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(eternal_marriage_covenant__temporal_accommodation_reading, lds_general_authorities, beneficiary).

% Congress, the President, and territorial officials set the legal terms: the Morrill Act, the Edmunds Act, and the Edmunds-Tucker Act criminalized cohabitation, disincorporated the church, disenfranchised Utah women, and provided for escheat of church property. Federal officers collected fines, took property into receivership, and imprisoned men. The government obtained the end of open plural marriage as a condition of Utah statehood. Its exit is mobile: it can legislate, negotiate amnesty, or stop enforcing, and it has done all three.
narrative_ontology:constraint_stakeholder(eternal_marriage_covenant__temporal_accommodation_reading, us_federal_government, agenda_setter,
    institutional, generational, mobile, national).

% Territorial judges tried the cohabitation cases; the Supreme Court's 1879 Reynolds decision held that religious duty is no defense to a marriage-law prosecution, and its 1890 decision affirmed the government's seizure of church property. The courts set the boundary conditions that made accommodation the only remaining option. They rule on the terms rather than bearing them, though their rulings moved real property and real people.
narrative_ontology:constraint_stakeholder(eternal_marriage_covenant__temporal_accommodation_reading, federal_courts, agenda_setter,
    institutional, generational, analytical, national).
narrative_ontology:stakeholder_secondary_role(eternal_marriage_covenant__temporal_accommodation_reading, federal_courts, observer).

% Women sealed to a husband in plural marriage bore childbearing, household labor, and the economic risk of a household split many ways. They had no independent property claim, and after 1890 many households were quietly de-cohabited as the institution moved toward monogamy, leaving wives without civil remedies because their marriages had no civil status at all. Divorce, an alternative church, or a separate household were possible exits, but each meant social ruin and often worse prospects for their children; for many, a sealing that promised eternal standing made leaving feel like forfeiting salvation.
narrative_ontology:constraint_stakeholder(eternal_marriage_covenant__temporal_accommodation_reading, plural_wives, payer,
    powerless, biographical, constrained, regional).

% Men in plural households received additional labor, fertility, and household capacity, and often local political standing. They also carried legal jeopardy: hundreds were fined or imprisoned under the cohabitation laws, many went into hiding or fled to Canada and Mexico, and some lost property and the vote. Abandoning plural households was possible but meant economic and religious ruin. The 1890 suspension ended their open practice without ending their obligations to multiple households.
narrative_ontology:constraint_stakeholder(eternal_marriage_covenant__temporal_accommodation_reading, plural_husbands, beneficiary,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(eternal_marriage_covenant__temporal_accommodation_reading, plural_husbands, payer).

% Those committed to continuing plural marriage after 1904, including apostles who resigned rather than stop officiating, were disfellowshipped or excommunicated; later communities in Short Creek and elsewhere kept the practice and faced state prosecution in their turn. What flows to them is expulsion, denial of sealing access, and periodic criminal process; what they hold is the claim that they are keeping a doctrine the main body has suspended. Their exit is constrained: returning requires repudiating their households.
narrative_ontology:constraint_stakeholder(eternal_marriage_covenant__temporal_accommodation_reading, continuationist_fundamentalists, payer,
    moderate, generational, constrained, regional).

% Utah women had voted since 1870; the Edmunds-Tucker Act stripped the franchise in 1887, and the standard account is that federal officials treated their votes as padding for pluralist government. They regained it with the 1896 state constitution. They bore a cost imposed in the course of a marriage fight they were not party to. Their exit was constrained: they could organize and petition, and they did, but they could not vote until the legal settlement.
narrative_ontology:constraint_stakeholder(eternal_marriage_covenant__temporal_accommodation_reading, utah_women_voters, payer,
    organized, biographical, constrained, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(eternal_marriage_covenant__temporal_accommodation_reading, lds_general_authorities).
narrative_ontology:fixing_cost_class(eternal_marriage_covenant__temporal_accommodation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates the marriage and kinship system of a covenantal community so that a foundational eternal-marriage doctrine can be maintained while outward marriage practice conforms to civil law, letting the community keep its theology, its property, and its legal standing at once.
% TRANSFER_FUNCTION: Moves conjugal labor, fertility, household property, and religious standing among households (from plural wives toward husbands' households and the institution), and moves institutional loyalty toward the hierarchy in exchange for sealing authority. After 1890 it also moves legal jeopardy downward onto individual practitioners while the institution claims discipline over them.
% ABSENT_VOICES: Plural wives, whose consent was theologically assumed rather than politically solicited and whose post-1890 economic vulnerability was not represented in the decision; continuationist dissenters, removed from the conversation by excommunication after 1904; and the children of plural households. The federal government's voice was present and decisive.
% DISAPPEARANCE_RATIONALE: If the accommodation vanished overnight, in either direction (the doctrine renounced, or the suspension lifted), the sealing system, eternal-family theology, temple practice, and the kinship structure of millions of members would reorganize, and a schism would be immediate. Wills, dynastic expectations, and the fundamentalist communities' relation to the main body are all built on the present split.
% FOUNDING_PROBLEM: From 1862 onward federal statutes, criminal prosecution, disenfranchisement, and the escheat of church property made plural marriage legally and institutionally unsustainable; the church needed a way to remain a covenantal community with an eternal-marriage theology while ceasing the practice that made it a criminal organization.
% FOUNDING_PROBLEM_CORROBORATION: Outside the benefiting parties: federal records (the Edmunds-Tucker Act, the 1890 Supreme Court affirmance of the escheat, the 1893 amnesty) attest the coercive problem; continuationist fundamentalists, who have no stake in the main body's self-presentation, attest from the opposite seat that the doctrine was suspended rather than renounced; professional historians inside and outside the faith document the post-1904 enforcement gap. No source outside the church attests that the doctrine remains binding on the church; that claim rests on the church's own canon and sealing policy.
narrative_ontology:disappearance_verdict(eternal_marriage_covenant__temporal_accommodation_reading, world_rearranges).
narrative_ontology:founding_problem_status(eternal_marriage_covenant__temporal_accommodation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(eternal_marriage_covenant__temporal_accommodation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(eternal_marriage_covenant__temporal_accommodation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(eternal_marriage_covenant__temporal_accommodation_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(eternal_marriage_covenant__temporal_accommodation_reading_tests).
:- end_tests(eternal_marriage_covenant__temporal_accommodation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. The claimed type is tangled_rope because the arrangement solves a real coordination problem (holding a covenant community together across an incompatible legal order) while moving costs asymmetrically: wives, continuationists, and disenfranchised women pay while the institutional seat keeps the keys. Îµ at the end of the interval is 0.45: modern extraction is mostly the sealing asymmetry and disciplinary enforcement against continuationists rather than open coercion. Suppression ends at 0.30 but was 0.88 at the start, when federal marshals, prison, and escheat did the suppressing; the series records that handoff from external coercion to internal discipline. Theater peaks at 0.42 around the Second Manifesto decade, when public denials and known plural sealings in Mexico and Canada coexisted. All three metrics share one grid (0, 14, 20, 45, 70, 95, 130), so no metric's end value is backfilled into an earlier time point. The trajectory is drift, not a cycle: coercion falls monotonically as concealment and discipline replace it.
 *
 * PERSPECTIVAL GAP:
 *   From the institutional seat the arrangement reads as faithful stewardship: the doctrine is preserved, the law is obeyed, and the church survives to teach both. From the plural wives' seat the same structure reads as a covenant that claimed their households and then dissolved them without legal remedy. From the continuationist seat it reads as apostasy dressed as obedience. From the federal seat it reads as a criminal conspiracy that finally complied. The engine computes each seat's type from power, exit options, and declared role; the divergence is the measurement, and no seat's view is the authored verdict.
 *
 * DIRECTIONALITY LOGIC:
 *   lds_general_authorities and plural_husbands are declared beneficiaries, so their d is damped toward the beneficiary end; plural_wives, continuationist_fundamentalists, and utah_women_voters are declared victims, so their d is amplified toward the target end. Exit options modulate within that: the wives' constrained exit keeps them nearer the target end than a mobile agent with the same role, and the general authorities' arbitrage pulls them nearer the beneficiary end. No directionality override is used, deliberately: overrides are keyed to the power atom, and plural_husbands and continuationist_fundamentalists both sit at moderate power with opposite structural positions, so one atom-level override would erase a distinction the role declarations already carry.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was legal survival, and that problem is dead in its original form: Utah is a state, the church is incorporated and wealthy, and no polygamist is prosecuted at the church's behest. If the doctrinal mandate has atrophied while the sealing apparatus continues, the arrangement would drift toward ceremonial maintenance of a principle no one is asked to obey. Against that, sealing ordinances are the church's central ritual activity and plural sealings for eternity continue in policy, so the mandate is not merely theatrical. The R5 interview therefore records the founding problem as contested rather than dead, and the theater ratio (0.28) says performance is present but not dominant. The classification must not let the coordination story (eternal family, welfare, community) absorb the asymmetric costs documented in the wives' and continuationists' seats; nor may it let those costs erase the genuine coordination the arrangement performs. The receipt surface names the institutional seat as the capturer of the gains while fixing cost stays prohibitive, which is exactly the tension a tangled structure should show rather than resolve.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'The eternal_marriage_covenant kernel admits at least three readings (immutable_commandment_reading, prophetic_override_reading, temporal_accommodation_reading); is temporal_accommodation_reading the one that correctly describes the standing arrangement, or does the arrangement actually operate under a sibling reading?',
    'Compare each reading''s predictions against the same evidence: the continued canonical status of D&C 132, sealing handbook policy on plural sealings, the church''s statements about the Manifesto, and the enforcement record against continuationists. The immutable reading predicts quiet plural sealings and no doctrinal softening; the override reading predicts explicit supersession; the accommodation reading predicts formal retention with practical dormancy.',
    'If a sibling reading is operative, the measured Îµ, the victim set, and the claimed type all move, and this document becomes one reading of the kernel rather than the description of the arrangement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'Which reading of the eternal-marriage kernel governs the standing arrangement.').

omega_variable(
    suspension_versus_renunciation,
    'Did the 1890 Manifesto and the 1904 statement suspend the practice while retaining the doctrine, or effectively renounce the doctrine while keeping its language?',
    'Archival record of plural marriages and plural sealings after 1904 (Mexico, Canada, later Short Creek), Joseph F. Smith''s statements, and current sealing policy, which still permits a man to be sealed to more than one woman while restricting the symmetric case for women.',
    'If renunciation, the arrangement is closer to a piton with a high theater ratio and the reading''s central claim (''eternal principle remains valid'') is the performance; if suspension, the arrangement is a lawful dormancy and the reading is accurate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suspension_versus_renunciation, empirical, 'Whether the Manifesto suspended practice or effectively abandoned the doctrine.').

omega_variable(
    post_manifesto_enforcement_knowledge,
    'How much of the post-1904 plural marriage activity was known to the leadership that publicly denied it, and what does that do to the theater ratio?',
    'The 1904-1911 quorum investigations, the resignations of the apostles who kept officiating, the Short Creek records, and the excommunication registers.',
    'If knowledge is established, the theater ratio rises and the institutional seat''s reading shifts from honest accommodation to double bookkeeping; if the activity was genuinely hidden from the leadership, it is institutional lag instead.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(post_manifesto_enforcement_knowledge, empirical, 'Leadership knowledge of continuing plural marriages after 1904.').

omega_variable(
    women_burden_attribution,
    'How much of the cost borne by plural wives belongs to the covenant arrangement itself rather than to the general condition of women in the nineteenth-century American West?',
    'Comparative household economics against contemporaneous monogamous frontier households, together with diaries, divorce petitions, and support records from plural households before and after 1890.',
    'If most of the burden is era-general, Îµ falls and the wives'' seat moves toward symmetric; if the arrangement concentrated it (for example by denying legal remedies while demanding the seal), Îµ rises and the wives'' seat stays near the target end.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(women_burden_attribution, empirical, 'Attribution of the wives'' burden to the arrangement versus the era.').

omega_variable(
    suppression_mechanism_plural_wives,
    'Is the suppression borne by plural wives primarily structural (property law, criminal exposure, absent civil remedies) or internalized (a covenantal identity that made exit feel like damnation)?',
    'Post-exit trajectories: whether women who left plural households still carried the covenantal obligation, and whether the removal of legal barriers after 1890 changed their behavior.',
    'If internalized, effective suppression is higher than the structural measure and identity_locked is the better exit code; if structural, constrained is correct and the 1890 settlement should have relieved most of it.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(suppression_mechanism_plural_wives, empirical, 'Structural versus internalized suppression for plural wives.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(eternal_marriage_covenant__temporal_accommodation_reading, 0, 130).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(eter_tr_t0, eternal_marriage_covenant__temporal_accommodation_reading, theater_ratio, 0, 0.25).
narrative_ontology:measurement(eter_tr_t14, eternal_marriage_covenant__temporal_accommodation_reading, theater_ratio, 14, 0.35).
narrative_ontology:measurement(eter_tr_t20, eternal_marriage_covenant__temporal_accommodation_reading, theater_ratio, 20, 0.42).
narrative_ontology:measurement(eter_tr_t45, eternal_marriage_covenant__temporal_accommodation_reading, theater_ratio, 45, 0.38).
narrative_ontology:measurement(eter_tr_t70, eternal_marriage_covenant__temporal_accommodation_reading, theater_ratio, 70, 0.32).
narrative_ontology:measurement(eter_tr_t95, eternal_marriage_covenant__temporal_accommodation_reading, theater_ratio, 95, 0.3).
narrative_ontology:measurement(eter_tr_t130, eternal_marriage_covenant__temporal_accommodation_reading, theater_ratio, 130, 0.28).

% Extraction over time
narrative_ontology:measurement(eter_be_t0, eternal_marriage_covenant__temporal_accommodation_reading, base_extractiveness, 0, 0.68).
narrative_ontology:measurement(eter_be_t14, eternal_marriage_covenant__temporal_accommodation_reading, base_extractiveness, 14, 0.62).
narrative_ontology:measurement(eter_be_t20, eternal_marriage_covenant__temporal_accommodation_reading, base_extractiveness, 20, 0.58).
narrative_ontology:measurement(eter_be_t45, eternal_marriage_covenant__temporal_accommodation_reading, base_extractiveness, 45, 0.52).
narrative_ontology:measurement(eter_be_t70, eternal_marriage_covenant__temporal_accommodation_reading, base_extractiveness, 70, 0.48).
narrative_ontology:measurement(eter_be_t95, eternal_marriage_covenant__temporal_accommodation_reading, base_extractiveness, 95, 0.46).
narrative_ontology:measurement(eter_be_t130, eternal_marriage_covenant__temporal_accommodation_reading, base_extractiveness, 130, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(eter_su_t0, eternal_marriage_covenant__temporal_accommodation_reading, suppression_requirement, 0, 0.88).
narrative_ontology:measurement(eter_su_t14, eternal_marriage_covenant__temporal_accommodation_reading, suppression_requirement, 14, 0.72).
narrative_ontology:measurement(eter_su_t20, eternal_marriage_covenant__temporal_accommodation_reading, suppression_requirement, 20, 0.68).
narrative_ontology:measurement(eter_su_t45, eternal_marriage_covenant__temporal_accommodation_reading, suppression_requirement, 45, 0.52).
narrative_ontology:measurement(eter_su_t70, eternal_marriage_covenant__temporal_accommodation_reading, suppression_requirement, 70, 0.42).
narrative_ontology:measurement(eter_su_t95, eternal_marriage_covenant__temporal_accommodation_reading, suppression_requirement, 95, 0.34).
narrative_ontology:measurement(eter_su_t130, eternal_marriage_covenant__temporal_accommodation_reading, suppression_requirement, 130, 0.3).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(eternal_marriage_covenant__temporal_accommodation_reading, identity_coordination).
narrative_ontology:affects_constraint(eternal_marriage_covenant__temporal_accommodation_reading, eternal_marriage_covenant__immutable_commandment_reading).
narrative_ontology:affects_constraint(eternal_marriage_covenant__temporal_accommodation_reading, eternal_marriage_covenant__prophetic_override_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the eternal_marriage_covenant kernel. This story is the temporal_accommodation reading. The edge to the immutable_commandment reading records that the continuationist reading defines itself against this one while sharing its canon; the edge to the prophetic_override reading records that this reading's suspension-without-renunciation template is the institutional precedent later prophetic overrides draw on. The readings carry different Îµ because they assess the same standing arrangement by different lights: lawful dormancy, apostate suspension, or superseded revelation.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
