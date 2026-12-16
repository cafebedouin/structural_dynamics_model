% ============================================================================
% CONSTRAINT STORY: marriage_authority__secularist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_marriage_authority__secularist_reading, []).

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
 *   constraint_id: marriage_authority__secularist_reading
 *   human_readable: Legislative Supremacy over Marriage Law (Secularist Reading of the Marriage-Authority Kernel)
 *   domain: legal/constitutional/religious
 *
 * SUMMARY:
 *   The Indian constitutional order allocates authority over marriage across
 *   three institutions at once: the democratic legislature (Article 44's
 *   directive toward a uniform civil code, plus piecemeal statutes),
 *   religious communities (personal law administered through communal
 *   authorities), and the courts (adjudication under Articles 14, 15, 21, 25
 *   and 26). The marriage_authority kernel is this contested allocation, and
 *   the secularist reading holds that the legislature is its proper author
 *   and that personal law pluralism is a transitional anomaly awaiting
 *   elimination through a Uniform Civil Code. This story is that reading
 *   alone: per the kernel-reading discipline, epsilon is authored for the
 *   standing pluralist arrangement as this reading sees it (substantial
 *   extraction: non-chosen normative jurisdiction, fragmented equality,
 *   communal authority rents), not for the code the reading would put in
 *   place. Sibling readings author different epsilon over the same referent:
 *   the communal autonomy and federalist millet readings would place it low
 *   (pluralism as coordination and anti-tyranny protection), the gender
 *   rights reading locates extraction inside communities on equality grounds,
 *   and the judicial harmonization reading treats the court-imposed floor as
 *   the operative remedy. The reading's own risk of extracting from minority
 *   communities is recorded as an omega rather than folded into its epsilon.
 *
 * KEY AGENTS:
 *   - indian_parliament: agenda setter (institutional/constrained) - formal authority over marriage law, directed by Article 44, risk-averse in practice
 *   - supreme_court_of_india: agenda setter (institutional/constrained) - enforces constitutional floors and urges uniformity in obiter without legislating
 *   - personal_law_authorities: agenda setter and beneficiary (organized/constrained) - hold communal jurisdiction, collect standing and fees, lose both under a code
 *   - secular_modernist_coalition: beneficiary (organized/mobile) - advances the code, collects policy influence and vindication
 *   - majoritarian_ucc_mobilizers: beneficiary (organized/mobile) - advances the same code for cultural assertion, collects electoral mobilization
 *   - minority_religious_communities: payer (organized/identity_locked) - the named target, bear the imposition
 *   - women_subject_to_family_law: payer (powerless/constrained) - bear unequal family law now and uncertain code content later, with no drafting seat
 *   - tribal_customary_law_holders: excluded (organized/constrained) - affected but out of scope and out of the conversation
 *   - law_commission_of_india: observer (institutional/analytical) - recommends, cannot legislate
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(marriage_authority__secularist_reading, 0.65).
domain_priors:suppression_score(marriage_authority__secularist_reading, 0.52).
domain_priors:theater_ratio(marriage_authority__secularist_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(marriage_authority__secularist_reading, extractiveness, 0.65).
narrative_ontology:constraint_metric(marriage_authority__secularist_reading, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(marriage_authority__secularist_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(marriage_authority__secularist_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(marriage_authority__secularist_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(marriage_authority__secularist_reading, tangled_rope).
narrative_ontology:human_readable(marriage_authority__secularist_reading, "Legislative Supremacy over Marriage Law (Secularist Reading of the Marriage-Authority Kernel)").
narrative_ontology:topic_domain(marriage_authority__secularist_reading, "legal/constitutional/religious").

domain_priors:requires_active_enforcement(marriage_authority__secularist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(marriage_authority__secularist_reading, '066ac396-8701-4e01-b8be-e87c71aa1446').
narrative_ontology:cs_kernel_codification('066ac396-8701-4e01-b8be-e87c71aa1446', fixed_text).
narrative_ontology:cs_authority_grounding('066ac396-8701-4e01-b8be-e87c71aa1446', lineage).
narrative_ontology:cs_interpretation_layer_present('066ac396-8701-4e01-b8be-e87c71aa1446').
narrative_ontology:cs_reading_relation('066ac396-8701-4e01-b8be-e87c71aa1446', marriage_authority__communal_autonomy_reading, forecloses).
narrative_ontology:cs_reading_relation('066ac396-8701-4e01-b8be-e87c71aa1446', marriage_authority__federalist_millet_reading, forecloses).
narrative_ontology:cs_reading_relation('066ac396-8701-4e01-b8be-e87c71aa1446', marriage_authority__gender_rights_reading, coexists_with).
narrative_ontology:cs_reading_relation('066ac396-8701-4e01-b8be-e87c71aa1446', marriage_authority__judicial_harmonization_reading, influences).
narrative_ontology:cs_axiom('066ac396-8701-4e01-b8be-e87c71aa1446', foundational, democratic_legislature_authors_marriage_law).
narrative_ontology:cs_axiom_status(democratic_legislature_authors_marriage_law, holdable).
narrative_ontology:cs_axiom_grounding('066ac396-8701-4e01-b8be-e87c71aa1446', democratic_legislature_authors_marriage_law, conventional).
narrative_ontology:cs_axiom('066ac396-8701-4e01-b8be-e87c71aa1446', foundational, personal_law_pluralism_is_transitional_residue).
narrative_ontology:cs_axiom_status(personal_law_pluralism_is_transitional_residue, holdable).
narrative_ontology:cs_axiom_grounding('066ac396-8701-4e01-b8be-e87c71aa1446', personal_law_pluralism_is_transitional_residue, instrumental).
narrative_ontology:cs_reference_frame('066ac396-8701-4e01-b8be-e87c71aa1446', legislative_supremacy_over_family_law).
narrative_ontology:cs_drift_state('066ac396-8701-4e01-b8be-e87c71aa1446', contemporary_pluralist_regime, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('066ac396-8701-4e01-b8be-e87c71aa1446', '').
narrative_ontology:cs_kernel_id(marriage_authority__secularist_reading, marriage_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(marriage_authority__secularist_reading, secular_modernist_coalition).
narrative_ontology:constraint_beneficiary(marriage_authority__secularist_reading, majoritarian_ucc_mobilizers).
narrative_ontology:constraint_beneficiary(marriage_authority__secularist_reading, personal_law_authorities).
narrative_ontology:constraint_victim(marriage_authority__secularist_reading, minority_religious_communities).
narrative_ontology:constraint_victim(marriage_authority__secularist_reading, women_subject_to_family_law).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the constitutional authority to legislate on marriage and has used it piecemeal: the Hindu Marriage Act and the Special Marriage Act in the 1950s, the 1986 statute that reversed Shah Bano's maintenance ruling, and the 2019 ban on instantaneous triple talaq. Article 44 directs it toward a uniform civil code without compelling it, and every comprehensive attempt meets electoral risk, communal mobilization, and the constitutional protection of religious freedom. It can change the rules but cannot leave the field.
narrative_ontology:constraint_stakeholder(marriage_authority__secularist_reading, indian_parliament, agenda_setter,
    institutional, generational, constrained, national).

% Adjudicates marriage and family disputes under personal law and the equality, liberty and religious-freedom guarantees. It has urged a uniform code in obiter (Sarla Mudgal, John Vallamattom) while enforcing constitutional floors case by case (Shah Bano on maintenance, Shayara Bano on triple talaq), and in 2023 it declined to open marriage to same-sex couples on the ground that the legislature must act. It can strike down a practice but cannot write the code.
narrative_ontology:constraint_stakeholder(marriage_authority__secularist_reading, supreme_court_of_india, agenda_setter,
    institutional, generational, constrained, national).

% Feminist organizations, legal academics, civil-liberties groups and progressive political actors who argue that personal law pluralism denies equal citizenship, especially to women. They collect policy influence, institutional positions and ideological standing as the code advances, and they can abandon the project without losing their base. The coalition is split: some demand a gender-just code before uniformity, some accept immediate uniformity as a constitutional telos, some oppose a top-down code altogether.
narrative_ontology:constraint_stakeholder(marriage_authority__secularist_reading, secular_modernist_coalition, beneficiary,
    organized, biographical, mobile, national).

% Political organizations and media networks that promote the uniform code as an assertion of national cultural unity. They collect electoral mobilization, communal goodwill and policy influence from the same legislative project the secular coalition advances, and they can shift to other issues at will. Their preferred code tends to leave majority community norms untouched while targeting minority family law.
narrative_ontology:constraint_stakeholder(marriage_authority__secularist_reading, majoritarian_ucc_mobilizers, beneficiary,
    organized, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(marriage_authority__secularist_reading, majoritarian_ucc_mobilizers, agenda_setter).

% Qazis, church marriage tribunals, community councils and pandits who solemnize marriages, adjudicate divorces and settle maintenance within their communities. They exercise jurisdiction the state recognizes, collect fees and communal standing, and would lose both under a uniform code. They answer to their communities more than to the state, and their authority depends on the religious tradition that appoints them.
narrative_ontology:constraint_stakeholder(marriage_authority__secularist_reading, personal_law_authorities, agenda_setter,
    organized, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(marriage_authority__secularist_reading, personal_law_authorities, beneficiary).

% Muslim, Christian, Parsi and Jewish communities whose family law is the named target of the uniform code project. They bear the majoritarian pressure of the project, have asked repeatedly for consultation and internal reform rather than external imposition, and experience the demand for uniformity as a condition on their equal citizenship. Leaving the arrangement would mean giving up the legal expression of communal identity, and many members also press for reform inside their traditions.
narrative_ontology:constraint_stakeholder(marriage_authority__secularist_reading, minority_religious_communities, payer,
    organized, generational, identity_locked, national).

% Women of every community whose maintenance, guardianship, divorce and inheritance rights are fixed by personal law or by whatever code replaces it. They bear the unequal provisions of the current regime and hold no drafting seat in the code project; many minority women's groups fear that a majoritarian code would install a different patriarchy. Their room to maneuver is set by family pressure, economic dependence and the cost of litigation.
narrative_ontology:constraint_stakeholder(marriage_authority__secularist_reading, women_subject_to_family_law, payer,
    powerless, biographical, constrained, local).

% Adivasi communities governed by customary law under the Fifth and Sixth Schedules and Article 366(25). They would be affected by any uniform code but are routinely left out of its scope, as the Uttarakhand code's tribal exclusion shows. They would object that the project universalizes the religious majority's family norms rather than genuinely uniform ones, but they are not in the drafting conversation.
narrative_ontology:constraint_stakeholder(marriage_authority__secularist_reading, tribal_customary_law_holders, excluded,
    organized, generational, constrained, regional).

% The statutory advisory body that studies personal law reform. Its 2018 report concluded that a uniform civil code was neither necessary nor desirable at this stage and recommended reform within personal laws, while earlier and later commissions have differed. It analyzes and recommends but cannot legislate, and its conclusions are advisory to the government of the day.
narrative_ontology:constraint_stakeholder(marriage_authority__secularist_reading, law_commission_of_india, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(marriage_authority__secularist_reading, personal_law_authorities).
narrative_ontology:fixing_cost_class(marriage_authority__secularist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides recognized, enforceable adjudication of marriage, divorce, maintenance, guardianship and succession for people embedded in religious communities, avoids imposing one community's family norms on another, and gives the state a working body of family law without requiring agreement on a single code.
% TRANSFER_FUNCTION: Moves normative and adjudicative authority over marriage from individuals to communal institutions (and from them to courts on appeal); materially it allocates maintenance, dowry, guardianship and inheritance shares. The uniform code project would move that authority from communities to the legislature and the state's courts.
% ABSENT_VOICES: Women within minority communities are the code's claimed beneficiaries but rarely hold drafting seats; tribal customary-law holders are outside the code's scope; interfaith and lower-caste couples are largely absent from the debate. They would object that uniformity without substantive equality installs a different patriarchy and that the silence on tribal law shows the project is selective.
% DISAPPEARANCE_RATIONALE: Marriage registration, divorce, maintenance and succession for hundreds of millions of people are administered through personal law. If the allocation vanished overnight, communal authorities would consolidate jurisdiction, civil marriage would become the only state-recognized route, and existing marriages would need re-adjudication under an unknown code.
% FOUNDING_PROBLEM: At independence, a plural society inherited separate colonial-era personal law systems and had to reconcile equality, religious freedom and the desire for national integration; Article 44 directed the state toward a uniform code as the resolution.
% FOUNDING_PROBLEM_CORROBORATION: The Law Commission of India's 2018 report attests that the problem is live but concludes that a uniform code is 'neither necessary nor desirable at this stage', recommending reform within personal laws; feminist legal organizations are divided, with several minority women's groups attesting that uniformity would harm the people it claims to protect; minority community bodies dispute the urgency; majoritarian political actors attest that the problem is unresolved. No consensus exists outside the benefiting parties, and the only unambiguous attestation is the constitutional text's own directive.
narrative_ontology:disappearance_verdict(marriage_authority__secularist_reading, world_rearranges).
narrative_ontology:founding_problem_status(marriage_authority__secularist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(marriage_authority__secularist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(marriage_authority__secularist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(marriage_authority__secularist_reading, 0.65, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(marriage_authority__secularist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(marriage_authority__secularist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(marriage_authority__secularist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored descriptively, independently of the claimed type. Extractiveness is set high (0.65) because the standing arrangement assigns adjudicative authority over marriage to institutions individuals do not choose and cannot easily leave, and because communal offices collect standing and fees from that authority. Suppression (0.52) is moderate: exit exists (the Special Marriage Act, court litigation) but is costly and socially penalized, and the state has reinforced personal law as often as it has constrained it (the 1986 Act after Shah Bano). Theater (0.45) is driven by Article 44's seventy-five-year deferral, repeated judicial exhortation without implementation, and consultation rituals, offset by the real daily administration of family law and the 2024 Uttarakhand enactment. Accessibility collapse (0.45) is moderate because alternatives survive: internal reform, judicial floors, civil marriage, optional codes. Resistance (0.60) comes from both directions, communities defending jurisdiction and equality advocates attacking it. The claimed type is tangled_rope because a genuine coordination function (recognized adjudication, family stability, avoidance of one community's norms being imposed on another) and asymmetric extraction (communal authority, intra-community inequality, majoritarian pressure) run through the same structure and require active enforcement. If the engine computes a different type from these inputs, that divergence is the measurement, not an error to reconcile.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge sharply. From the legislature and the court, the arrangement is constitutional management under competing legitimation claims: each institution can act but bears the political cost. From the minority community seat, it is a condition imposed on equal citizenship, with the code as the latest demand. From the women's seat, it is a double bind: personal law denies equality and a majoritarian code may deny it differently. From the communal authority seat, it is jurisdiction and livelihood. From the coalition seat, it is unfinished constitutional business.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary seats (the secular coalition, majoritarian mobilizers, communal authorities) sit toward the beneficiary end: the structure subsidizes them with influence, mobilization, or jurisdiction. Payer seats (minority communities, women) sit toward the target end: the structure binds them to norms they did not author and would impose a new set under a code. Women, being powerless and constrained, sit nearer the full-target end than organized communities. The institutional seats administer rather than collect or pay, and the observer seat is analytical.
 *
 * MANDATROPHY ANALYSIS:
 *   Both mislabels are tempting here. Reading pluralism as pure coordination would hide the communal rents and the inequality within communities; reading it as pure extraction would hide the adjudicative work it does and the anti-domination case the federalist reading makes. Reading the code as a temporary support would assume a sunset that Article 44 never operationalized. The tangled-rope claim keeps both functions visible, and the receipt surface records that the standing arrangement's gains accrue to communal authorities while the code's gains would accrue to a different set.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_position,
    'This is one reading of the marriage_authority kernel: what does the secularist reading take the kernel to be, and where do the sibling readings locate the disagreement?',
    'Compare the five kernel readings: the communal autonomy reading locates authority in community tradition, the federalist millet reading in deliberate fragmentation, the gender rights reading in constitutional equality applied intra-community, the judicial harmonization reading in case-by-case court floors, and this reading in the democratic legislature. The disagreement is located at the authority-holder and at whether pluralism is coordination or residue.',
    'If the kernel''s disagreement is primarily about authority allocation, then epsilon differences across readings are reading-indexed values over one referent rather than disagreements about facts.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_position, conceptual, 'Kernel position of the secularist reading relative to its siblings.').

omega_variable(
    ucc_majoritarian_capture,
    'Would a uniform civil code enacted by the current political configuration produce gender justice, or would it entrench majoritarian and patriarchal norms under a uniform label?',
    'Examine the content of enacted and proposed codes (e.g. the Uttarakhand Uniform Civil Code) for maintenance, guardianship, divorce, conversion and succession provisions, and compare them with existing personal law provisions.',
    'If the code entrenches patriarchy, the secularist reading''s coordination function collapses into extraction and the constraint is a snare for minority women; if it advances equality, the tangled-rope claim is vindicated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ucc_majoritarian_capture, empirical, 'Whether the uniform code''s content serves equality or majority assertion.').

omega_variable(
    gender_just_code_vs_immediate_uniformity,
    'Does the secularist reading''s telos require a gender-just code first, or is immediate uniformity itself the constitutional good?',
    'Track drafting: whether the code incorporates feminist demands (equal maintenance, guardianship, divorce grounds) or follows majoritarian preferences; compare the positions of feminist organizations over time.',
    'Determines whether the beneficiary set is the secular coalition or the majoritarian mobilizers, and whether the reading''s epsilon measures extraction from minorities or coordination toward equality.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(gender_just_code_vs_immediate_uniformity, preference, 'Internal split within the secularist reading over sequencing and content.').

omega_variable(
    tribal_scope_exclusion,
    'Does the uniform civil code''s scope include tribal customary law, and why are tribal communities routinely left out of its debates?',
    'Examine the constitutional exclusions (Fifth and Sixth Schedules, Article 366(25)) and the enacted code''s treatment of tribal communities.',
    'If tribal communities are excluded, the project targets religious minorities rather than achieving uniformity, which shifts the beneficiary set toward majoritarian mobilizers and strengthens the victim position of minority communities.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(tribal_scope_exclusion, empirical, 'Whether uniformity is universal or selective.').

omega_variable(
    article_44_justiciability,
    'Is Article 44 a non-justiciable directive principle or a constitutional mandate that courts may enforce?',
    'Doctrinal analysis of Article 37 and Supreme Court dicta across Shah Bano, Sarla Mudgal, John Vallamattom and Supriyo.',
    'If justiciable, the Supreme Court becomes the primary agenda setter and the reading''s legislative-supremacy premise is displaced; if not, the reading''s dependence on electoral politics is structural.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(article_44_justiciability, conceptual, 'The constitutional status of the uniformity directive.').

omega_variable(
    identity_lock_mechanism,
    'Is attachment to personal law structural (institutional protection) or internalized (religious identity fused with legal jurisdiction)?',
    'Survey individual preferences against community representation, and examine post-exit trajectories of those who marry under the Special Marriage Act or opt out of personal law.',
    'If internalized, the suppression measure understates the constraint: individuals carry the commitment after the legal mechanism is removed, and a uniform code alone would not liberate them.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(identity_lock_mechanism, empirical, 'Structural versus internalized attachment to personal law.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(marriage_authority__secularist_reading, 0, 75).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(marr_tr_t0, marriage_authority__secularist_reading, theater_ratio, 0, 0.3).
narrative_ontology:measurement(marr_tr_t15, marriage_authority__secularist_reading, theater_ratio, 15, 0.33).
narrative_ontology:measurement(marr_tr_t30, marriage_authority__secularist_reading, theater_ratio, 30, 0.37).
narrative_ontology:measurement(marr_tr_t45, marriage_authority__secularist_reading, theater_ratio, 45, 0.41).
narrative_ontology:measurement(marr_tr_t60, marriage_authority__secularist_reading, theater_ratio, 60, 0.44).
narrative_ontology:measurement(marr_tr_t75, marriage_authority__secularist_reading, theater_ratio, 75, 0.45).

% Extraction over time
narrative_ontology:measurement(marr_be_t0, marriage_authority__secularist_reading, base_extractiveness, 0, 0.5).
narrative_ontology:measurement(marr_be_t15, marriage_authority__secularist_reading, base_extractiveness, 15, 0.55).
narrative_ontology:measurement(marr_be_t30, marriage_authority__secularist_reading, base_extractiveness, 30, 0.6).
narrative_ontology:measurement(marr_be_t45, marriage_authority__secularist_reading, base_extractiveness, 45, 0.62).
narrative_ontology:measurement(marr_be_t60, marriage_authority__secularist_reading, base_extractiveness, 60, 0.64).
narrative_ontology:measurement(marr_be_t75, marriage_authority__secularist_reading, base_extractiveness, 75, 0.65).

% Suppression requirement over time
narrative_ontology:measurement(marr_su_t0, marriage_authority__secularist_reading, suppression_requirement, 0, 0.38).
narrative_ontology:measurement(marr_su_t15, marriage_authority__secularist_reading, suppression_requirement, 15, 0.42).
narrative_ontology:measurement(marr_su_t30, marriage_authority__secularist_reading, suppression_requirement, 30, 0.5).
narrative_ontology:measurement(marr_su_t45, marriage_authority__secularist_reading, suppression_requirement, 45, 0.46).
narrative_ontology:measurement(marr_su_t60, marriage_authority__secularist_reading, suppression_requirement, 60, 0.48).
narrative_ontology:measurement(marr_su_t75, marriage_authority__secularist_reading, suppression_requirement, 75, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(marriage_authority__secularist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(marriage_authority__secularist_reading, marriage_authority__communal_autonomy_reading).
narrative_ontology:affects_constraint(marriage_authority__secularist_reading, marriage_authority__federalist_millet_reading).
narrative_ontology:affects_constraint(marriage_authority__secularist_reading, marriage_authority__gender_rights_reading).
narrative_ontology:affects_constraint(marriage_authority__secularist_reading, marriage_authority__judicial_harmonization_reading).

% DUAL FORMULATION NOTE:
% Part of the marriage_authority family: five readings of the same constitutional allocation. This story is the secularist reading; its epsilon (0.65) is authored for the standing pluralist arrangement as this reading sees it. Sibling readings author different epsilon over the same referent: the communal autonomy and federalist millet readings would place it low (pluralism as coordination and anti-tyranny protection), the gender rights reading locates extraction intra-community on equality grounds, and the judicial harmonization reading treats the court-imposed floor as the operative remedy. The family is linked so contamination analysis can propagate across readings.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
