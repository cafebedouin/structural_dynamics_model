% ============================================================================
% CONSTRAINT STORY: marriage_authority_kernel__parsi_communal_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_marriage_authority_kernel__parsi_communal_reading, []).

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
 *   constraint_id: marriage_authority_kernel__parsi_communal_reading
 *   human_readable: Parsi communal marriage authority under the Parsi Marriage and Divorce Act 1936
 *   domain: comparative law / constitutional pluralism / religious governance
 *
 * SUMMARY:
 *   The Parsi Marriage and Divorce Act 1936 codifies the community's
 *   matrimonial custom into a statutory code administered by a court that
 *   sits with Parsi delegates, while the community's charitable trusts and
 *   hereditary priesthood administer the membership boundary the code
 *   presupposes. This story treats that arrangement as one reading of the
 *   marriage-authority kernel: authority over marriage, divorce, ritual
 *   admission and communal charity derives from the community's own custom as
 *   codified and administered by its institutions rather than from a civil
 *   contract of individuals. The expected structural delta appears as
 *   community tribunals, endogamy enforcement, comparatively strong gender
 *   equity inside the marriage code itself, and a demographic collapse that
 *   puts the whole arrangement's viability in question.
 *
 * KEY AGENTS:
 *   - parsi_chief_matrimonial_court: statutory matrimonial court with community delegates (institutional/constrained) -- administers the code and custom
 *   - bombay_parsi_punchayet_trustees: trust administrators (institutional/constrained) -- beneficiaries of the boundary rule and setters of the beneficiary class
 *   - parsi_priesthood: hereditary ritual authority (moderate/constrained) -- beneficiaries and gatekeepers of admission
 *   - conforming_parsi_members: ordinary members (moderate/mobile) -- receive housing, charity and ritual services
 *   - parsi_women_married_out: primary targets (moderate/identity_locked) -- lose temple entry, burial and trust standing
 *   - mixed_marriage_children: targets (powerless/identity_locked) -- refused initiation and standing
 *   - non_parsi_spouses: excluded (moderate/constrained) -- outside ritual and beneficiary life
 *   - parsi_reform_advocates: excluded advocates (organized/mobile) -- press equality claims without a seat
 *   - constitutional_courts: analytical observer (institutional/analytical) -- review religious autonomy against equality
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(marriage_authority_kernel__parsi_communal_reading, 0.54).
domain_priors:suppression_score(marriage_authority_kernel__parsi_communal_reading, 0.62).
domain_priors:theater_ratio(marriage_authority_kernel__parsi_communal_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(marriage_authority_kernel__parsi_communal_reading, extractiveness, 0.54).
narrative_ontology:constraint_metric(marriage_authority_kernel__parsi_communal_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(marriage_authority_kernel__parsi_communal_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(marriage_authority_kernel__parsi_communal_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(marriage_authority_kernel__parsi_communal_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(marriage_authority_kernel__parsi_communal_reading, tangled_rope).
narrative_ontology:human_readable(marriage_authority_kernel__parsi_communal_reading, "Parsi communal marriage authority under the Parsi Marriage and Divorce Act 1936").
narrative_ontology:topic_domain(marriage_authority_kernel__parsi_communal_reading, "comparative law / constitutional pluralism / religious governance").

domain_priors:requires_active_enforcement(marriage_authority_kernel__parsi_communal_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(marriage_authority_kernel__parsi_communal_reading, 'bbbb8026-5d7c-4d16-b8a9-aa4a25a1a1d2').
narrative_ontology:cs_kernel_codification('bbbb8026-5d7c-4d16-b8a9-aa4a25a1a1d2', formalized).
narrative_ontology:cs_authority_grounding('bbbb8026-5d7c-4d16-b8a9-aa4a25a1a1d2', practice).
narrative_ontology:cs_interpretation_layer_present('bbbb8026-5d7c-4d16-b8a9-aa4a25a1a1d2').
narrative_ontology:cs_reading_relation('bbbb8026-5d7c-4d16-b8a9-aa4a25a1a1d2', marriage_authority_kernel__hindu_codified_reading, coexists_with).
narrative_ontology:cs_reading_relation('bbbb8026-5d7c-4d16-b8a9-aa4a25a1a1d2', marriage_authority_kernel__muslim_shariat_reading, coexists_with).
narrative_ontology:cs_reading_relation('bbbb8026-5d7c-4d16-b8a9-aa4a25a1a1d2', marriage_authority_kernel__christian_canonical_reading, coexists_with).
narrative_ontology:cs_reading_relation('bbbb8026-5d7c-4d16-b8a9-aa4a25a1a1d2', marriage_authority_kernel__secular_civil_reading, influences).
narrative_ontology:cs_axiom('bbbb8026-5d7c-4d16-b8a9-aa4a25a1a1d2', foundational, parsi_custom_is_binding_marriage_authority).
narrative_ontology:cs_axiom_status(parsi_custom_is_binding_marriage_authority, holdable).
narrative_ontology:cs_axiom_grounding('bbbb8026-5d7c-4d16-b8a9-aa4a25a1a1d2', parsi_custom_is_binding_marriage_authority, conventional).
narrative_ontology:cs_axiom('bbbb8026-5d7c-4d16-b8a9-aa4a25a1a1d2', foundational, parsi_ritual_membership_follows_communal_boundary).
narrative_ontology:cs_axiom_status(parsi_ritual_membership_follows_communal_boundary, holdable).
narrative_ontology:cs_axiom_grounding('bbbb8026-5d7c-4d16-b8a9-aa4a25a1a1d2', parsi_ritual_membership_follows_communal_boundary, theological).
narrative_ontology:cs_axiom('bbbb8026-5d7c-4d16-b8a9-aa4a25a1a1d2', secondary, parsi_equal_divorce_standing_within_community).
narrative_ontology:cs_axiom_status(parsi_equal_divorce_standing_within_community, holdable).
narrative_ontology:cs_axiom_grounding('bbbb8026-5d7c-4d16-b8a9-aa4a25a1a1d2', parsi_equal_divorce_standing_within_community, deontological).
narrative_ontology:cs_reference_frame('bbbb8026-5d7c-4d16-b8a9-aa4a25a1a1d2', communal_customary_marriage_authority).
narrative_ontology:cs_drift_state('bbbb8026-5d7c-4d16-b8a9-aa4a25a1a1d2', post_constitutional_rights_review, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('bbbb8026-5d7c-4d16-b8a9-aa4a25a1a1d2', '').
narrative_ontology:cs_kernel_id(marriage_authority_kernel__parsi_communal_reading, marriage_authority_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(marriage_authority_kernel__parsi_communal_reading, bombay_parsi_punchayet_trustees).
narrative_ontology:constraint_beneficiary(marriage_authority_kernel__parsi_communal_reading, parsi_priesthood).
narrative_ontology:constraint_beneficiary(marriage_authority_kernel__parsi_communal_reading, conforming_parsi_members).
narrative_ontology:constraint_victim(marriage_authority_kernel__parsi_communal_reading, parsi_women_married_out).
narrative_ontology:constraint_victim(marriage_authority_kernel__parsi_communal_reading, mixed_marriage_children).
narrative_ontology:constraint_vindicates(marriage_authority_kernel__parsi_communal_reading, personal_law_pluralism).
narrative_ontology:constraint_vindicates(marriage_authority_kernel__parsi_communal_reading, communal_trust_autonomy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sits as the statutory matrimonial court for Parsi couples, granting nullity, judicial separation, divorce, maintenance and custody under the 1936 Act, with Parsi delegates drawn from the community advising on questions of custom and ritual form. Its jurisdiction reaches only marriages solemnized under the Act, which in practice means marriages in which both spouses are Parsi, and its rulings on custom carry weight well beyond the couples in front of it.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__parsi_communal_reading, parsi_chief_matrimonial_court, agenda_setter,
    institutional, generational, constrained, national).

% Elected trustees administer a large charitable estate: housing colonies, medical aid, fire temples, funeral grounds and scholarship funds for the community. They decide who counts as a beneficiary, defend the trust against claims from married-out women and their children, and run an electoral machinery whose electorate is drawn from the community's own membership rolls. Their standing depends on the boundary of the beneficiary class remaining legible and defensible.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__parsi_communal_reading, bombay_parsi_punchayet_trustees, beneficiary,
    institutional, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(marriage_authority_kernel__parsi_communal_reading, bombay_parsi_punchayet_trustees, agenda_setter).

% Hereditary athornan priests perform the solemnization, initiation and funeral rites on which admission to community life depends. They decide case by case whether to officiate for children of mixed marriages, collect fees for the ceremonies they perform, and are themselves divided between those who treat the boundary as doctrinal and those who admit children of Parsi mothers. Their livelihood and standing rest on the same boundary rules the trusts administer.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__parsi_communal_reading, parsi_priesthood, beneficiary,
    moderate, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(marriage_authority_kernel__parsi_communal_reading, parsi_priesthood, agenda_setter).

% Ordinary community members who marry within the fold receive priority for trust housing, medical charity, ritual services and burial rights, and can vote in Punchayet elections. The same rules that deliver those benefits bind them: they must marry endogamously to keep them, and they pay for ceremonies whose terms the priests set. Many are simply attached to the community's institutions and never meet the rules as a decision.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__parsi_communal_reading, conforming_parsi_members, beneficiary,
    moderate, biographical, mobile, national).

% Women born into the community who married non-Parsis. Many still regard themselves as Zoroastrian and observe the faith, but they are treated as outside it: fire temples may refuse them entry, funeral grounds may refuse their bodies, they are removed from some membership rolls, and their children are refused initiation. They can litigate, convert formally, or stay away, but they cannot shed the identity that makes the exclusion hurtful, and their only leverage runs through courts that hear them slowly.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__parsi_communal_reading, parsi_women_married_out, payer,
    moderate, biographical, identity_locked, national).

% Children of Parsi mothers married to non-Parsis, and more contestedly children of Parsi fathers and non-Parsi mothers, grow up inside a community that may refuse them initiation, temple entry and burial. Their exclusion is settled before they can speak to it; they inherit a religious identity and a denial of it at the same time, and they have no standing in the trusts that would otherwise serve them.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__parsi_communal_reading, mixed_marriage_children, payer,
    powerless, biographical, identity_locked, national).

% Husbands and wives married into Parsi families who are not themselves Parsi. They sit outside the ritual system: many fire temples exclude them, they cannot take part in the ceremonies that define the family's religious life, and they are counted in neither the electorate nor the beneficiary class. Their children's standing is settled by institutions they cannot address, and their own voice in the matter is generally treated as an intrusion.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__parsi_communal_reading, non_parsi_spouses, excluded,
    moderate, biographical, constrained, national).

% Community members, mostly women and younger activists, organized to demand equal treatment for children of Parsi mothers, removal of the gendered membership rule, and reform of the trusts. They petition, litigate, contest Punchayet elections and publish against the orthodox associations. They hold no formal seat in the trust administration and are routinely characterized as disloyal by the institutions they criticize.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__parsi_communal_reading, parsi_reform_advocates, excluded,
    organized, biographical, mobile, national).

% High Courts and the Supreme Court hear challenges that set religious autonomy against sex equality and the right to religion. They decide whether the trusts are public charities bound by non-discrimination, whether married-out women retain religious status, and whether a statute defining marriage by community survives fundamental-rights review. Their doctrine moves slowly, and their intervention would rewrite the constraint's legal basis.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__parsi_communal_reading, constitutional_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(marriage_authority_kernel__parsi_communal_reading, conforming_parsi_members).
narrative_ontology:fixing_cost_class(marriage_authority_kernel__parsi_communal_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single community-administered matrimonial code for a small religious minority -- ritual solemnization, grounds for nullity, separation, divorce, maintenance and custody, adjudicated by a court sitting with Parsi delegates who know the custom -- and backs it with charitable trusts that supply housing, medical aid and ritual services.
% TRANSFER_FUNCTION: Moves marital status, ritual admission and access to community trust benefits (housing, charity, temple entry, funeral rites) from individual members to community institutions, conditional on endogamous conformity; it also moves the burden of demographic continuity onto women's marital and reproductive choices, since a mother's marriage determines her children's membership in a way a father's does not.
% ABSENT_VOICES: Non-Parsi spouses and the children of Parsi mothers married outside have no standing in the trusts or the Punchayet electorate; they would argue for bilateral descent and for treating the trusts as public charities. Reformist Parsi women and the constitutional courts press the same points from outside the trustees' chamber, while many younger community members simply emigrate rather than contest.
% DISAPPEARANCE_RATIONALE: Without the Act the Parsi matrimonial court and its delegates would dissolve into the general marriage law, and divorce, custody and maintenance for Parsi couples would be recoded. The trust-based membership boundary would survive in some form because it rests on private endowments and priestly practice, but it would have to re-legitimize itself without a statutory definition of who is a Parsi -- which is precisely the part the community currently treats as settled.
% FOUNDING_PROBLEM: Nineteenth and early twentieth century Parsi marriage and divorce were handled by panchayat arbitration and an 1865 statute that reformers judged inadequate; the problem was to give the community a modern matrimonial code with equal grounds for either spouse and judicial oversight while preserving Parsi ritual form, and to sustain charitable and ritual institutions for a small minority.
% FOUNDING_PROBLEM_CORROBORATION: Legislative history and Parsi reformist jurists outside the present trustees' interest attest the matrimonial-code purpose, and Census of India counts plus the Government of India's fertility-support scheme attest the continuity problem. No source outside the community institutions attests that endogamous exclusion solves continuity; demographers and the excluded women themselves attest the opposite reading, that the boundary rule now contributes to the decline it claims to address.
narrative_ontology:disappearance_verdict(marriage_authority_kernel__parsi_communal_reading, world_rearranges).
narrative_ontology:founding_problem_status(marriage_authority_kernel__parsi_communal_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(marriage_authority_kernel__parsi_communal_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(marriage_authority_kernel__parsi_communal_reading, 'none', 1).
narrative_ontology:epsilon_provenance(marriage_authority_kernel__parsi_communal_reading, 0.54, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(marriage_authority_kernel__parsi_communal_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(marriage_authority_kernel__parsi_communal_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(marriage_authority_kernel__parsi_communal_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. The claim is tangled_rope: the arrangement performs real coordination (a functioning matrimonial code, ritual services, mutual aid for a small minority) and extracts through the very same structure, since standing in the trusts and the ritual community is conditional on endogamous conformity and that condition falls asymmetrically on women and their children. Extractiveness is moderate at 0.54: most members receive more than they pay, while the excluded minority pays in ritual standing, family burial and their children's admission; the 1988 reforms lowered extraction for married couples while leaving the boundary rule untouched, which is why the series rises slowly rather than flattening. Suppression is higher (0.62) than extraction because compliance is enforced through material dependency on trust housing and medical aid and through ritual exclusion rather than force. Theater is 0.42: the purity justification is partly functional and partly a post-hoc account of a boundary the trusts also administer as an eligibility rule. All three series share one grid (0,15,30,45,60,75,90) so no metric is sampled on a different clock; suppression traces a U-shape -- strong colonial-era communal authority, a mid-century trough under secularization and emigration, then renewed dependency as housing scarcity and the demographic squeeze intensified.
 *
 * PERSPECTIVAL GAP:
 *   From the trustees' and priests' seats the arrangement is stewardship: they administer property and rites on behalf of a community that asks to be served. From the married-out woman's seat the same arrangement is a gate that defines her as outside the religion she still practices, and from her child's seat it is a decision made before they can speak. From the court's seat it is a statute with a custom clause. The engine computes these divergences from power, exit options and the beneficiary/victim declarations; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The Punchayet trustees, the priesthood and conforming members are declared beneficiaries: the boundary rule preserves a trust estate and a ritual clientele for them, so their directionality sits nearer the beneficiary end. Married-out women and their children are declared victims: the same rule costs them temple entry, burial, initiation and trust eligibility, and their exit is identity-locked -- they cannot stop being what the rule excludes -- so their directionality sits nearer the target end. Non-Parsi spouses and reform advocates are excluded rather than coordinated. The asymmetry that matters is gendered: admission has been more available to children of Parsi fathers than of Parsi mothers, so an identical marital choice yields a different directionality for men and women. Parsi men who marry out are not listed as victims because the admission ledger runs the other way for them; that asymmetry is the point of the declaration, not an omission.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification refuses both flattering readings. It is not pure coordination: nothing in the matrimonial code's function requires gendered exclusion, a community could run its courts and trusts without it, and the exclusion produces identifiable losers. It is not pure extraction: the code does resolve real problems (divorce, custody, maintenance) and the trusts deliver genuine mutual aid. Tangled rope names the hybrid. The founding problem has two halves with different lifecycles -- the matrimonial-code half is largely solved, which is why the status is contested rather than live, while the continuity half is now pursued through rules that demographers suspect work against it. That mismatch is exactly what the R5 mismatch consumer is built to catch, and it is why the story does not declare the founding problem dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its sibling readings actually located?',
    'Compare the constraint family''s cs_structure kernels, authority groundings and axiom sets: if readings differ at the source-of-authority layer they are distinct constraints, if only at the remedy layer they are one constraint under different observables.',
    'If the disagreement is only remedial, the readings should be merged into one constraint with a remedy parameter, and this story''s epsilon would be reading-dependent rather than kernel-stable.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-axis omega: one reading of marriage_authority_kernel, recording what the sibling readings would change structurally.').

omega_variable(
    endogamy_continuity_effect,
    'Does endogamous exclusion actually preserve the Parsi community, or does it accelerate its demographic decline?',
    'Compare fertility, marriage and retention outcomes between communities with strict endogamy and those with bilateral admission, using census and community demographic data rather than institutional assertion.',
    'If exclusion accelerates decline, the continuity justification inverts and extractiveness rises relative to the stated purpose; if exclusion preserves a distinctive community that would otherwise assimilate, part of the measured extraction is the price of the good the community claims to be preserving.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(endogamy_continuity_effect, empirical, 'Whether the endogamy rule serves or undermines demographic continuity.').

omega_variable(
    trust_public_or_private,
    'Are the Punchayet''s funds public charitable trusts bound by non-discrimination norms, or private religious endowments protected by religious autonomy?',
    'Trust deed analysis plus appellate adjudication: a public-charity characterization invites constitutional equality review, a private-religious characterization shields the boundary rule.',
    'A public-charity holding would turn the gendered membership rule into a constitutional problem and raise the measured suppression of the excluded class; a private-endowment holding would leave the boundary entirely to the community.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(trust_public_or_private, conceptual, 'Whether the trust estate is public charity or private religious endowment.').

omega_variable(
    gendered_membership_ground,
    'Is the different treatment of children of Parsi mothers and Parsi fathers grounded in Zoroastrian doctrine, in social custom, or in trust-administration convenience?',
    'Comparative analysis of priestly rulings, historical practice and trust eligibility rules, including documented cases where children of Parsi fathers and non-Parsi mothers were admitted while children of Parsi mothers were refused.',
    'If the asymmetry is administrative rather than doctrinal, the suppression of married-out women is an institutional choice rather than a religious necessity, which changes what reform would require and who bears responsibility for the extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gendered_membership_ground, conceptual, 'What actually grounds the matrilineal exclusion.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is the suppression experienced by married-out women structural (trust rules, temple refusals, funeral refusals) or internalized (guilt, shame, family pressure, self-concept of impurity)?',
    'Post-exclusion trajectory: if women who win legal standing still report exclusion, or women who accept the ruling still report distress, the suppression is partly internalized.',
    'If internalized, effective suppression is higher than the structural measure suggests and legal reform alone would not lift it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Structural versus internalized suppression mechanism.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(marriage_authority_kernel__parsi_communal_reading, 0, 90).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(marr_tr_t0, marriage_authority_kernel__parsi_communal_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(marr_tr_t15, marriage_authority_kernel__parsi_communal_reading, theater_ratio, 15, 0.24).
narrative_ontology:measurement(marr_tr_t30, marriage_authority_kernel__parsi_communal_reading, theater_ratio, 30, 0.28).
narrative_ontology:measurement(marr_tr_t45, marriage_authority_kernel__parsi_communal_reading, theater_ratio, 45, 0.32).
narrative_ontology:measurement(marr_tr_t60, marriage_authority_kernel__parsi_communal_reading, theater_ratio, 60, 0.36).
narrative_ontology:measurement(marr_tr_t75, marriage_authority_kernel__parsi_communal_reading, theater_ratio, 75, 0.4).
narrative_ontology:measurement(marr_tr_t90, marriage_authority_kernel__parsi_communal_reading, theater_ratio, 90, 0.42).

% Extraction over time
narrative_ontology:measurement(marr_be_t0, marriage_authority_kernel__parsi_communal_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(marr_be_t15, marriage_authority_kernel__parsi_communal_reading, base_extractiveness, 15, 0.45).
narrative_ontology:measurement(marr_be_t30, marriage_authority_kernel__parsi_communal_reading, base_extractiveness, 30, 0.48).
narrative_ontology:measurement(marr_be_t45, marriage_authority_kernel__parsi_communal_reading, base_extractiveness, 45, 0.5).
narrative_ontology:measurement(marr_be_t60, marriage_authority_kernel__parsi_communal_reading, base_extractiveness, 60, 0.52).
narrative_ontology:measurement(marr_be_t75, marriage_authority_kernel__parsi_communal_reading, base_extractiveness, 75, 0.53).
narrative_ontology:measurement(marr_be_t90, marriage_authority_kernel__parsi_communal_reading, base_extractiveness, 90, 0.54).

% Suppression requirement over time
narrative_ontology:measurement(marr_su_t0, marriage_authority_kernel__parsi_communal_reading, suppression_requirement, 0, 0.68).
narrative_ontology:measurement(marr_su_t15, marriage_authority_kernel__parsi_communal_reading, suppression_requirement, 15, 0.64).
narrative_ontology:measurement(marr_su_t30, marriage_authority_kernel__parsi_communal_reading, suppression_requirement, 30, 0.6).
narrative_ontology:measurement(marr_su_t45, marriage_authority_kernel__parsi_communal_reading, suppression_requirement, 45, 0.58).
narrative_ontology:measurement(marr_su_t60, marriage_authority_kernel__parsi_communal_reading, suppression_requirement, 60, 0.6).
narrative_ontology:measurement(marr_su_t75, marriage_authority_kernel__parsi_communal_reading, suppression_requirement, 75, 0.62).
narrative_ontology:measurement(marr_su_t90, marriage_authority_kernel__parsi_communal_reading, suppression_requirement, 90, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(marriage_authority_kernel__parsi_communal_reading, identity_coordination).
narrative_ontology:affects_constraint(marriage_authority_kernel__parsi_communal_reading, hindu_codified_reading).
narrative_ontology:affects_constraint(marriage_authority_kernel__parsi_communal_reading, muslim_shariat_reading).
narrative_ontology:affects_constraint(marriage_authority_kernel__parsi_communal_reading, christian_canonical_reading).
narrative_ontology:affects_constraint(marriage_authority_kernel__parsi_communal_reading, secular_civil_reading).

% DUAL FORMULATION NOTE:
% The five readings of marriage_authority_kernel are separate constraints, not one constraint viewed from five angles: each locates authority differently (community custom codified, statutory code interpreted by civil courts, shariat through boards and qazis, canonical law under the 1872 Act, constitutional individual rights under the Special Marriage Act), and their epsilon values, victim sets and enforcement machinery differ accordingly. They are linked as a family so contamination and legitimacy pressure can propagate between them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
