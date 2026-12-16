% ============================================================================
% CONSTRAINT STORY: marriage_authority__gender_rights_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_marriage_authority__gender_rights_reading, []).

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
 *   constraint_id: marriage_authority__gender_rights_reading
 *   human_readable: Religious personal-law authority over marriage, contested by constitutional gender-equality guarantees
 *   domain: legal/constitutional/family
 *
 * SUMMARY:
 *   This story instantiates the gender-rights reading of the
 *   marriage_authority kernel: the standing arrangement in which religious
 *   community bodies, backed by state courts, hold authority over marriage,
 *   divorce, maintenance and succession, assessed by a reading that treats
 *   constitutional equality guarantees as binding on that authority. The
 *   reading's litigation targets specific practices (unilateral divorce,
 *   time-capped maintenance, exclusion from marital and inherited property)
 *   rather than the existence of religious family law, which is why it
 *   cross-cuts the communal/secular divide: it is pressed by religiously
 *   observant feminists and by secularists, opposed by community bodies, and
 *   viewed warily by advocates of a uniform code who think it entrenches
 *   pluralism. The referent for epsilon is the standing arrangement, not the
 *   reform the reading endorses. Sibling readings are recorded in
 *   commentary.kernel_context and in the kernel_reading_location omega.
 *
 * KEY AGENTS:
 *   - women_within_patriarchal_personal_law: Primary target (powerless/constrained) - bear unequal divorce, maintenance and property rules
 *   - religious_personal_law_bodies: Primary institutional beneficiary (institutional/mobile) - hold and administer the authority
 *   - male_household_heads: Material beneficiary (moderate/mobile) - capture property, maintenance savings and unilateral exit
 *   - constitutional_court: Reform seat (institutional/constrained) - interprets equality into personal law, subject to reversal
 *   - state_legislature: Reversal seat (institutional/constrained) - codifies the codes and can undo judicial expansion
 *   - women_rights_advocates: Organized constituency (organized/constrained) - litigates and brokers, does not adjudicate
 *   - converted_or_apostate_women: Excluded seat (powerless/trapped) - the living evidence about exit
 *   - interfaith_and_queer_couples: Excluded seat (moderate/constrained) - outside the codes' recognition
 *   - comparative_family_law_scholars: Analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(marriage_authority__gender_rights_reading, 0.72).
domain_priors:suppression_score(marriage_authority__gender_rights_reading, 0.7).
domain_priors:theater_ratio(marriage_authority__gender_rights_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(marriage_authority__gender_rights_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(marriage_authority__gender_rights_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(marriage_authority__gender_rights_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(marriage_authority__gender_rights_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(marriage_authority__gender_rights_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(marriage_authority__gender_rights_reading, tangled_rope).
narrative_ontology:human_readable(marriage_authority__gender_rights_reading, "Religious personal-law authority over marriage, contested by constitutional gender-equality guarantees").
narrative_ontology:topic_domain(marriage_authority__gender_rights_reading, "legal/constitutional/family").

domain_priors:requires_active_enforcement(marriage_authority__gender_rights_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(marriage_authority__gender_rights_reading, 'abddc97b-ef3a-4996-9f97-32486d0c1b59').
narrative_ontology:cs_kernel_codification('abddc97b-ef3a-4996-9f97-32486d0c1b59', fixed_text).
narrative_ontology:cs_authority_grounding('abddc97b-ef3a-4996-9f97-32486d0c1b59', expertise).
narrative_ontology:cs_interpretation_layer_present('abddc97b-ef3a-4996-9f97-32486d0c1b59').
narrative_ontology:cs_reading_relation('abddc97b-ef3a-4996-9f97-32486d0c1b59', marriage_authority__communal_autonomy_reading, influences).
narrative_ontology:cs_reading_relation('abddc97b-ef3a-4996-9f97-32486d0c1b59', marriage_authority__federalist_millet_reading, influences).
narrative_ontology:cs_reading_relation('abddc97b-ef3a-4996-9f97-32486d0c1b59', marriage_authority__secularist_reading, coexists_with).
narrative_ontology:cs_reading_relation('abddc97b-ef3a-4996-9f97-32486d0c1b59', marriage_authority__judicial_harmonization_reading, coexists_with).
narrative_ontology:cs_axiom('abddc97b-ef3a-4996-9f97-32486d0c1b59', foundational, intra_community_gender_equality_is_binding).
narrative_ontology:cs_axiom_status(intra_community_gender_equality_is_binding, holdable).
narrative_ontology:cs_axiom_grounding('abddc97b-ef3a-4996-9f97-32486d0c1b59', intra_community_gender_equality_is_binding, deontological).
narrative_ontology:cs_axiom('abddc97b-ef3a-4996-9f97-32486d0c1b59', secondary, judicial_equality_expansion_is_legitimate_reform_path).
narrative_ontology:cs_axiom_status(judicial_equality_expansion_is_legitimate_reform_path, holdable).
narrative_ontology:cs_axiom_grounding('abddc97b-ef3a-4996-9f97-32486d0c1b59', judicial_equality_expansion_is_legitimate_reform_path, conventional).
narrative_ontology:cs_reference_frame('abddc97b-ef3a-4996-9f97-32486d0c1b59', equality_guarantee_governs_marriage_authority).
narrative_ontology:cs_drift_state('abddc97b-ef3a-4996-9f97-32486d0c1b59', contemporary_legislative_reassertion, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('abddc97b-ef3a-4996-9f97-32486d0c1b59', '').
narrative_ontology:cs_kernel_id(marriage_authority__gender_rights_reading, marriage_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(marriage_authority__gender_rights_reading, religious_personal_law_bodies).
narrative_ontology:constraint_beneficiary(marriage_authority__gender_rights_reading, male_household_heads).
narrative_ontology:constraint_victim(marriage_authority__gender_rights_reading, women_within_patriarchal_personal_law).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Community councils, clerical tribunals and customary elders who declare who is married under which law, grant or refuse divorce, fix maintenance and allocate marital property. State courts recognize their determinations, and their standing rests on religious continuity. They can shift forum and adjust doctrine when courts intervene, so their hold does not depend on any single ruling.
narrative_ontology:constraint_stakeholder(marriage_authority__gender_rights_reading, religious_personal_law_bodies, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(marriage_authority__gender_rights_reading, religious_personal_law_bodies, beneficiary).

% Husbands and male kin who, under the community code governing their marriage, can often dissolve it unilaterally, keep marital property, and pay limited or time-capped maintenance. Remarriage is socially available to them and they can move between codes by conversion or by adopting custom, so the arrangement costs them little and returns much.
narrative_ontology:constraint_stakeholder(marriage_authority__gender_rights_reading, male_household_heads, beneficiary,
    moderate, biographical, mobile, national).

% Women whose marriage, divorce, alimony and inheritance are governed by a community code with unequal rules. Seeking a secular forum is possible but invites community and family pressure; divorce often means losing maintenance, custody or housing; formal exit from the community runs through conversion, which carries legal and social penalties. Many value the religious identity the same code carries.
narrative_ontology:constraint_stakeholder(marriage_authority__gender_rights_reading, women_within_patriarchal_personal_law, payer,
    powerless, biographical, constrained, national).

% The apex court that reads equality guarantees into personal law case by case. It can invalidate a practice or expand a right, but its judgments depend on legislation and community compliance for effect, and it has been reversed by statute before. Its standing gains from taking jurisdiction over religion-state questions and loses from communal backlash.
narrative_ontology:constraint_stakeholder(marriage_authority__gender_rights_reading, constitutional_court, agenda_setter,
    institutional, generational, constrained, national).

% The legislature that codifies the personal codes, funds the family courts, and can enact a uniform civil code or carve-outs. It has reversed a landmark maintenance judgment with a dedicated statute and later criminalized unilateral divorce. Its members face communal electoral mobilization on both sides, so inaction is usually cheaper than reform.
narrative_ontology:constraint_stakeholder(marriage_authority__gender_rights_reading, state_legislature, agenda_setter,
    institutional, generational, constrained, national).

% Feminist lawyers, litigation collectives and women's organizations who bring test cases, draft interventions and broker between women petitioners and party politics. Their influence runs through courts they do not control, and their constituency is split between those seeking reform within communities and those seeking a uniform code; funding and public standing depend on visible wins.
narrative_ontology:constraint_stakeholder(marriage_authority__gender_rights_reading, women_rights_advocates, agenda_setter,
    organized, biographical, constrained, national).

% Women who leave a community code by converting, often to escape a marriage, and find themselves outside the family law they knew, exposed to anti-conversion statutes, cut off from kin, and with contested maintenance claims. They are the proof that exit exists on paper but not in practice, and they are not seated at the reform table.
narrative_ontology:constraint_stakeholder(marriage_authority__gender_rights_reading, converted_or_apostate_women, excluded,
    powerless, biographical, trapped, national).

% Couples whose unions no personal code recognizes, or recognizes only on unequal terms, who must fall back on a civil marriage statute with its own limits on inheritance and adoption, or on no formal status at all. The equality litigation that reforms personal law is not addressed to them, and community mobilization against their claims is often stronger than against women's claims within marriage.
narrative_ontology:constraint_stakeholder(marriage_authority__gender_rights_reading, interfaith_and_queer_couples, excluded,
    moderate, biographical, constrained, national).

% Researchers who compare personal-law regimes across jurisdictions and document how constitutional courts penetrate religious family law. They neither collect from the arrangement nor bear its costs; their analyses inform courts and advocates, and their verdicts on whether a given case is coordination or extraction are themselves contested.
narrative_ontology:constraint_stakeholder(marriage_authority__gender_rights_reading, comparative_family_law_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(marriage_authority__gender_rights_reading, male_household_heads).
narrative_ontology:fixing_cost_class(marriage_authority__gender_rights_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides settled rules for marriage, divorce, maintenance and succession in religiously plural societies, and lets communities reproduce their identity through family law; the state enforces the outcomes instead of adjudicating every family dispute itself.
% TRANSFER_FUNCTION: Moves decision rights over a woman's marital status, residence, maintenance and property from her to her husband and community adjudicators, with the state recognizing and enforcing the transfer.
% ABSENT_VOICES: Women governed by the codes are largely absent from the bodies that interpret them; converts and apostates, interfaith and queer couples, and children of unequal marriages have no seat. Their objections appear only as petitions routed through advocates.
% DISAPPEARANCE_RATIONALE: If the community codes and their state enforcement vanished overnight, millions of existing marriages, divorces, maintenance claims and inheritance expectations would need another legal basis within weeks; courts and the legislature would face a rush of reclassification, and communities would mobilize to restore authority even if they accepted a uniform civil code. Social practice might persist informally, which is the argument of those who say formal reform changes little, but the legal arrangements clearly depend on the codes.
% FOUNDING_PROBLEM: How to govern marriage and inheritance across religiously diverse populations without imposing one family law, while preserving community legitimacy and public order.
% FOUNDING_PROBLEM_CORROBORATION: Historians of colonial law attest the administrative genealogy of the plural codes; women's organizations, the constitutional court and comparative scholars outside the benefiting religious bodies attest that community autonomy alone no longer justifies the gender asymmetry, while community bodies attest that the problem of religious autonomy is still live. The parties disagree about whether the founding problem has been solved for women or only redefined.
narrative_ontology:disappearance_verdict(marriage_authority__gender_rights_reading, world_rearranges).
narrative_ontology:founding_problem_status(marriage_authority__gender_rights_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(marriage_authority__gender_rights_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(marriage_authority__gender_rights_reading, 'none', 1).
narrative_ontology:epsilon_provenance(marriage_authority__gender_rights_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(marriage_authority__gender_rights_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(marriage_authority__gender_rights_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(marriage_authority__gender_rights_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.72: the arrangement transfers decision rights over women's marital status, maintenance and property to husbands and community adjudicators, and the transfer survives repeated reform. Suppression 0.70: enforcement is active - statutory codification of the codes, family and community pressure, economic dependency after divorce, and the legal costs of conversion as an exit. Theater ratio 0.38: adjudication is real, but a substantial share of activity is pronouncement and symbolic codification that does not alter property or maintenance outcomes. Accessibility collapse 0.52: alternatives (civil marriage statutes, secular courts, conversion) exist and are known, but are costly, partial or socially punished, so they are partly rather than fully collapsed. Resistance 0.58: sustained resistance from women's organizations and from community bodies, in opposite directions. Claimed type: I claim tangled_rope because the codes genuinely coordinate family life and religious identity for both sexes while extracting asymmetrically along gender lines, and the arrangement requires active enforcement. A reader who judged the coordination story to be cover would claim snare; the metrics are consistent with either and I have not tuned them. Measurements share one grid (T=0,8,16,24,32,40) and trace a mild ratchet with a reversal bump: extraction falls slowly as divorce-form and maintenance expansions accumulate, while suppression and theater rise as the state substitutes codification and criminalization for structural change.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the community bodies' seat the arrangement is a trust they administer at cost; from the constitutional court's seat it is a constitutional defect being slowly corrected, with the court itself gaining jurisdiction and losing to backlash; from the legislature's seat it is an electoral minefield where inaction is rational; from the women's seat it is a daily schedule of exit costs, where the same code that gives identity gives inequality. The engine computes per-seat types from power and exit data; I do not assign them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared as the community bodies (which hold the authority and its fees) and male household heads (who capture property, maintenance savings and unilateral exit). The victim group is women under the codes, whose exit is constrained and whose identity is bound to the community, placing them nearer the full-target end. The court, legislature and advocates are neither declared beneficiaries nor victims: their relationship is mixed and institutional, and I did not author power-atom overrides because the derivation from declared roles and exits already separates the seats; an override keyed to a shared power atom would flatten distinct seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement has a documented obsolete mandate: a maintenance expansion was judicially declared, legislatively reversed with a dedicated statute, then partly restored by interpretation, and unilateral divorce was invalidated after decades of declared protection. The R5 fields record founding_problem_status=contested with disappearance_verdict=world_rearranges, so the mismatch consumer should not flag a zombie: the parties genuinely dispute whether the founding problem (governing family law across plural communities without imposing one code) is still live or has been reduced to a cover for asymmetry. Calling this a rope because it coordinates would hide the gender asymmetry; calling it pure extraction would hide the coordination that keeps millions of people voluntarily inside it. The tangled_rope claim holds both, and the per-seat computation decides where each seat lands.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Which structural element do the sibling readings of the marriage_authority kernel actually dispute, and does this reading''s location of authority in constitutional equality capture it?',
    'Compare sibling stories'' authority_grounding, beneficiary and victim declarations: divergence on the authority-bearing institution (community, legislature, court, fragmented authority) versus convergence on the existence of authority.',
    'If the kernel is better described as state-authorized pluralism, the victim set shifts from women under community authority to women under fragmented statutory regimes, and the beneficiary set shifts from community bodies to the state''s own adjudication savings.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-axis reading location for the marriage_authority kernel').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression measured here structural (state enforcement, family pressure, economic dependency) or internalized (women''s own religious commitment and identity fusion)?',
    'Post-reform trajectory: if compliance and non-claiming persist after the legal barrier is removed, as with maintenance claims after judicial expansion, reclassify as partly internalized.',
    'If internalized, effective suppression is higher than the structural measure suggests, and judicial expansion alone will show less change than the accessibility metric predicts.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression under personal-law authority').

omega_variable(
    coordination_extraction_separability,
    'Can the religious-identity and family-dispute coordination the personal codes provide be separated from the gender-asymmetric authority that delivers it?',
    'Compare jurisdictions with equality-bounded religious family law (rights floors inside religious courts) against uniform civil codes: women''s outcomes, community satisfaction, and dispute-resolution quality.',
    'If separable, the asymmetric extraction is not the price of coordination and the arrangement is nearer pure extraction; if inseparable, part of epsilon is the cost of the coordination itself.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Whether coordination and gender extraction in personal law are structurally separable').

omega_variable(
    reform_apparatus_capture,
    'Does the judicial-expansion reform primarily deliver to women inside the codes, or to the professionalized advocacy and litigation class that administers it?',
    'Distributional audit of reform gains: who receives maintenance awards, who uses the new fora, how many women obtain relief, and what share of reform resources goes to advocacy organizations and lawyers.',
    'If gains concentrate in the advocacy class, the reading''s beneficiary set should include the advocates and the case for treating the reform as a subsidy to a profession strengthens; if gains reach women, the reading''s beneficiaries are the women themselves.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reform_apparatus_capture, empirical, 'Whether the reform''s gains reach women or its professional apparatus').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(marriage_authority__gender_rights_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(marriage_gender_tr_t0, marriage_authority__gender_rights_reading, theater_ratio, 0, 0.28).
narrative_ontology:measurement(marriage_gender_tr_t8, marriage_authority__gender_rights_reading, theater_ratio, 8, 0.3).
narrative_ontology:measurement(marriage_gender_tr_t16, marriage_authority__gender_rights_reading, theater_ratio, 16, 0.31).
narrative_ontology:measurement(marriage_gender_tr_t24, marriage_authority__gender_rights_reading, theater_ratio, 24, 0.34).
narrative_ontology:measurement(marriage_gender_tr_t32, marriage_authority__gender_rights_reading, theater_ratio, 32, 0.36).
narrative_ontology:measurement(marriage_gender_tr_t40, marriage_authority__gender_rights_reading, theater_ratio, 40, 0.38).

% Extraction over time
narrative_ontology:measurement(marriage_gender_be_t0, marriage_authority__gender_rights_reading, base_extractiveness, 0, 0.78).
narrative_ontology:measurement(marriage_gender_be_t8, marriage_authority__gender_rights_reading, base_extractiveness, 8, 0.79).
narrative_ontology:measurement(marriage_gender_be_t16, marriage_authority__gender_rights_reading, base_extractiveness, 16, 0.74).
narrative_ontology:measurement(marriage_gender_be_t24, marriage_authority__gender_rights_reading, base_extractiveness, 24, 0.75).
narrative_ontology:measurement(marriage_gender_be_t32, marriage_authority__gender_rights_reading, base_extractiveness, 32, 0.71).
narrative_ontology:measurement(marriage_gender_be_t40, marriage_authority__gender_rights_reading, base_extractiveness, 40, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(marriage_gender_su_t0, marriage_authority__gender_rights_reading, suppression_requirement, 0, 0.6).
narrative_ontology:measurement(marriage_gender_su_t8, marriage_authority__gender_rights_reading, suppression_requirement, 8, 0.66).
narrative_ontology:measurement(marriage_gender_su_t16, marriage_authority__gender_rights_reading, suppression_requirement, 16, 0.63).
narrative_ontology:measurement(marriage_gender_su_t24, marriage_authority__gender_rights_reading, suppression_requirement, 24, 0.66).
narrative_ontology:measurement(marriage_gender_su_t32, marriage_authority__gender_rights_reading, suppression_requirement, 32, 0.68).
narrative_ontology:measurement(marriage_gender_su_t40, marriage_authority__gender_rights_reading, suppression_requirement, 40, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(marriage_authority__gender_rights_reading, resource_allocation).
narrative_ontology:affects_constraint(marriage_authority__gender_rights_reading, marriage_authority__communal_autonomy_reading).
narrative_ontology:affects_constraint(marriage_authority__gender_rights_reading, marriage_authority__federalist_millet_reading).
narrative_ontology:affects_constraint(marriage_authority__gender_rights_reading, marriage_authority__secularist_reading).
narrative_ontology:affects_constraint(marriage_authority__gender_rights_reading, marriage_authority__judicial_harmonization_reading).

% DUAL FORMULATION NOTE:
% This story is one reading of the marriage_authority kernel. Sibling readings share the referent but instantiate different constraints with different authority groundings, beneficiary sets and epsilon; they are linked here as a constraint family rather than folded into one story. This reading's epsilon is invariant to the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
