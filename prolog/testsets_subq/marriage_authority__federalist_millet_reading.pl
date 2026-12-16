% ============================================================================
% CONSTRAINT STORY: marriage_authority__federalist_millet_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_marriage_authority__federalist_millet_reading, []).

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
 *   constraint_id: marriage_authority__federalist_millet_reading
 *   human_readable: Consociational Personal Law Settlement (Federalist-Millet Reading)
 *   domain: legal/constitutional/comparative_family_law
 *
 * SUMMARY:
 *   The Indian personal law system: marriage, divorce, maintenance,
 *   guardianship and inheritance are governed by distinct religious codes,
 *   administered by community institutions and enforced by the same state
 *   courts. This constraint is the federalist/millet reading of the
 *   marriage_authority kernel. On this reading the fragmentation is not a
 *   colonial residue but a deliberate consociational device, a mutual veto
 *   that stops a parliamentary majority from imposing its family law on
 *   minorities. The reading is structurally close to the communal autonomy
 *   reading but differs in justification and in who benefits: autonomy is
 *   defended not because tradition is authoritative but because plural
 *   authority prevents majority tyranny, and the relevant beneficiary is the
 *   minority community as a political collectivity. Its elite-bargain shadow
 *   is that the same fragmentation gives jurisdiction to community
 *   authorities, who exercise it over women and dissenters inside the
 *   community. Deadlock over a Uniform Civil Code is read here as the
 *   settlement's stability feature, not merely as failure. Assumption: the
 *   interval 0-75 is read as years from 1950 to 2025.
 *
 * KEY AGENTS:
 *   - religious_community_authorities: agenda setters and secondary beneficiaries (organized/arbitrage) - administer community law under state enforcement
 *   - minority_communities: primary beneficiary (organized/constrained) - protected from majoritarian family-law imposition
 *   - parliamentary_majority: agenda setter (institutional/constrained) - holds lawmaking power it cannot use without breaking the settlement
 *   - constitutional_courts: agenda setter (institutional/constrained) - enforce, floor and transform personal law
 *   - women_subject_to_personal_law: primary target (powerless/constrained) - bear the internal costs of community jurisdiction
 *   - intracommunity_dissenters: target (powerless/identity_locked) - want out of community jurisdiction
 *   - uniform_civil_code_advocates: excluded (organized/constrained) - press the reform the settlement blocks
 *   - comparative_constitutional_scholars: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(marriage_authority__federalist_millet_reading, 0.34).
domain_priors:suppression_score(marriage_authority__federalist_millet_reading, 0.54).
domain_priors:theater_ratio(marriage_authority__federalist_millet_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(marriage_authority__federalist_millet_reading, extractiveness, 0.34).
narrative_ontology:constraint_metric(marriage_authority__federalist_millet_reading, suppression_requirement, 0.54).
narrative_ontology:constraint_metric(marriage_authority__federalist_millet_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(marriage_authority__federalist_millet_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(marriage_authority__federalist_millet_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(marriage_authority__federalist_millet_reading, rope).
narrative_ontology:human_readable(marriage_authority__federalist_millet_reading, "Consociational Personal Law Settlement (Federalist-Millet Reading)").
narrative_ontology:topic_domain(marriage_authority__federalist_millet_reading, "legal/constitutional/comparative_family_law").

domain_priors:requires_active_enforcement(marriage_authority__federalist_millet_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(marriage_authority__federalist_millet_reading, '6185090f-b9c8-44c8-9cce-af1c647ce0a4').
narrative_ontology:cs_kernel_codification('6185090f-b9c8-44c8-9cce-af1c647ce0a4', distributed).
narrative_ontology:cs_authority_grounding('6185090f-b9c8-44c8-9cce-af1c647ce0a4', distributed).
narrative_ontology:cs_reading_relation('6185090f-b9c8-44c8-9cce-af1c647ce0a4', marriage_authority__communal_autonomy_reading, influences).
narrative_ontology:cs_reading_relation('6185090f-b9c8-44c8-9cce-af1c647ce0a4', marriage_authority__secularist_reading, coexists_with).
narrative_ontology:cs_reading_relation('6185090f-b9c8-44c8-9cce-af1c647ce0a4', marriage_authority__gender_rights_reading, influences).
narrative_ontology:cs_reading_relation('6185090f-b9c8-44c8-9cce-af1c647ce0a4', marriage_authority__judicial_harmonization_reading, coexists_with).
narrative_ontology:cs_axiom('6185090f-b9c8-44c8-9cce-af1c647ce0a4', foundational, fragmented_family_law_authority_prevents_majoritarian_tyranny).
narrative_ontology:cs_axiom_status(fragmented_family_law_authority_prevents_majoritarian_tyranny, holdable).
narrative_ontology:cs_axiom_grounding('6185090f-b9c8-44c8-9cce-af1c647ce0a4', fragmented_family_law_authority_prevents_majoritarian_tyranny, instrumental).
narrative_ontology:cs_axiom('6185090f-b9c8-44c8-9cce-af1c647ce0a4', foundational, minority_family_law_autonomy_is_a_constitutional_commitment).
narrative_ontology:cs_axiom_status(minority_family_law_autonomy_is_a_constitutional_commitment, holdable).
narrative_ontology:cs_axiom_grounding('6185090f-b9c8-44c8-9cce-af1c647ce0a4', minority_family_law_autonomy_is_a_constitutional_commitment, deontological).
narrative_ontology:cs_axiom('6185090f-b9c8-44c8-9cce-af1c647ce0a4', secondary, legislative_deadlock_is_a_stability_asset).
narrative_ontology:cs_axiom_status(legislative_deadlock_is_a_stability_asset, holdable).
narrative_ontology:cs_axiom_grounding('6185090f-b9c8-44c8-9cce-af1c647ce0a4', legislative_deadlock_is_a_stability_asset, conventional).
narrative_ontology:cs_reference_frame('6185090f-b9c8-44c8-9cce-af1c647ce0a4', plural_family_law_settlement).
narrative_ontology:cs_drift_state('6185090f-b9c8-44c8-9cce-af1c647ce0a4', post_uttarakhand_ucc_era, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('6185090f-b9c8-44c8-9cce-af1c647ce0a4', '').
narrative_ontology:cs_kernel_id(marriage_authority__federalist_millet_reading, marriage_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(marriage_authority__federalist_millet_reading, minority_communities).
narrative_ontology:constraint_beneficiary(marriage_authority__federalist_millet_reading, religious_community_authorities).
narrative_ontology:constraint_victim(marriage_authority__federalist_millet_reading, women_subject_to_personal_law).
narrative_ontology:constraint_victim(marriage_authority__federalist_millet_reading, intracommunity_dissenters).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interpret and administer their community's family law through clergy, councils and adjudicatory bodies: they decide who is validly married, who may divorce, what maintenance or inheritance follows, and the state's courts enforce their determinations. Their authority is the settlement's currency: they can mobilize the community for or against the political order, and they keep jurisdiction as the price of communal peace. They are internally divided (clergy, male elders, reformist factions), and their standing depends on being seen to speak for the community.
narrative_ontology:constraint_stakeholder(marriage_authority__federalist_millet_reading, religious_community_authorities, agenda_setter,
    organized, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(marriage_authority__federalist_millet_reading, religious_community_authorities, beneficiary).

% Their family law, inheritance rules and religious identity are not rewritten by the parliamentary majority, and they receive that protection collectively. The price is that community institutions, not individuals, hold jurisdiction over their domestic life. To leave community law (civil marriage, conversion) is to risk inheritance, family standing and communal belonging, so exit exists but is costly. Communities differ widely in size, leverage and internal hierarchy.
narrative_ontology:constraint_stakeholder(marriage_authority__federalist_millet_reading, minority_communities, beneficiary,
    organized, generational, constrained, national).

% Holds formal lawmaking power over family law but cannot use it without paying the political price: minority mobilization, coalition collapse, legitimacy damage. It funds and administers the settlement through courts, statutes and personal-law officers, and periodically threatens to leave it through Uniform Civil Code campaigns. The deadlock is not incapacity but a veto structure it dares not break.
narrative_ontology:constraint_stakeholder(marriage_authority__federalist_millet_reading, parliamentary_majority, agenda_setter,
    institutional, generational, constrained, national).

% Adjudicate personal law under constitutional review: they give community norms the state's machinery, impose constitutional floors on maintenance and unilateral divorce, and decide boundary questions such as whether personal law counts as law under the fundamental-rights chapter. Their authority both sustains the plural structure and transforms it. They are constrained by political reaction and by their dependence on the settlement's legitimacy.
narrative_ontology:constraint_stakeholder(marriage_authority__federalist_millet_reading, constitutional_courts, agenda_setter,
    institutional, generational, constrained, national).

% Live under community jurisdiction over marriage, divorce, maintenance and inheritance, administered by authorities they did not choose. They carry the settlement's internal costs: unequal divorce rights, restricted maintenance, unequal inheritance across codes. Legal exit exists (civil marriage, conversion, constitutional petition), but it carries heavy social, familial and economic costs; many litigate anyway and obtain partial relief. Their situation varies sharply across communities, classes and regions.
narrative_ontology:constraint_stakeholder(marriage_authority__federalist_millet_reading, women_subject_to_personal_law, payer,
    powerless, biographical, constrained, national).

% Want to live outside community family-law norms (interfaith marriage, refusal of religious divorce, egalitarian reinterpretation) but remain bound by the community's jurisdiction and by family pressure. Leaving means losing inheritance, family ties and communal membership, and the civil-marriage notice process makes the exit public and contestable. They are the settlement's internal opposition and the least represented position in the bargain.
narrative_ontology:constraint_stakeholder(marriage_authority__federalist_millet_reading, intracommunity_dissenters, payer,
    powerless, biographical, identity_locked, local).

% Argue that plural family law locks individuals into community jurisdiction and that a common code is required for equality before the law. The coalition spans secular feminists who want a gender-just code and majoritarian movements that want a national normative order; defenders of the settlement treat the second as evidence about the first. They sit outside the consociational inner circle even when they hold electoral power, and their proposals are the settlement's periodic crisis.
narrative_ontology:constraint_stakeholder(marriage_authority__federalist_millet_reading, uniform_civil_code_advocates, excluded,
    organized, generational, constrained, national).

% Study the arrangement alongside other consociational and millet systems (Ottoman, Lebanese, Israeli, Dutch pillarization): they ask whether plural authority stabilizes divided societies or entrenches division, and they supply the vocabulary (mutual veto, segmental autonomy, consociation) in which the parties argue. They neither collect nor pay; their classifications feed the other seats' claims.
narrative_ontology:constraint_stakeholder(marriage_authority__federalist_millet_reading, comparative_constitutional_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(marriage_authority__federalist_millet_reading, religious_community_authorities).
narrative_ontology:fixing_cost_class(marriage_authority__federalist_millet_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single state in which several religious legal orders govern family life, so that family law is not a winner-take-all prize of national politics; after Partition it coordinated the coexistence of communities that feared each other's majorities by guaranteeing that no majority could rewrite a minority's domestic law.
% TRANSFER_FUNCTION: Moves authority over marriage, divorce, maintenance and inheritance from the legislature to community institutions, and moves the resulting costs onto individuals inside the communities (especially women and dissenters), while delivering communal authority to community leadership and political stability to the state.
% ABSENT_VOICES: Women and internal dissenters of every community, converts, interfaith couples and the non-religious are not at the table where the settlement is maintained; they would object that it protects community institutions rather than the people inside them. Their absence is structural: the bargain is between community elites and the state.
% DISAPPEARANCE_RATIONALE: If the plural arrangement vanished overnight and one code applied to all, the constitutional guarantee of minority family-law authority and the political identities built on it would collapse at once: communal mobilization, litigation and electoral realignment would follow, and existing marriages would be re-governed retroactively. The settlement is load-bearing for Indian political order, which is exactly the federalist reading's point.
% FOUNDING_PROBLEM: How to hold a post-Partition polity together when a large religious minority had reason to fear that a democratic majority would legislate away its family law, inheritance and religious identity, and how to reconcile colonial-era separate personal laws with a constitutional commitment to equality and a directive to enact a uniform code.
% FOUNDING_PROBLEM_CORROBORATION: Corroborated outside the beneficiary set by constitutional historians of the Nehru-era settlement, by the Law Commission's consultation record, and by the political record itself: the 1986 Muslim Women's Act, the 2017 Shayara Bano judgment and the 2024 Uttarakhand code show the imposition problem was never settled. Community authorities attest the same problem but are self-interested witnesses; the independent corroboration is the persistence of the conflict.
narrative_ontology:disappearance_verdict(marriage_authority__federalist_millet_reading, world_rearranges).
narrative_ontology:founding_problem_status(marriage_authority__federalist_millet_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(marriage_authority__federalist_millet_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(marriage_authority__federalist_millet_reading, 'none', 1).
narrative_ontology:epsilon_provenance(marriage_authority__federalist_millet_reading, 0.34, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(marriage_authority__federalist_millet_reading_tests).
:- end_tests(marriage_authority__federalist_millet_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   All three temporal series share one time grid (0, 15, 30, 45, 60, 75), so no metric is silently backfilled from its end state. Extractiveness is moderate-low (0.34 at the end, peaking at 0.38 around the mid-1980s to 1990s): the settlement delivers real protection, but it transfers jurisdiction to community bodies and imposes unequal internal costs. The mid-1980s peak marks the state overriding a maintenance judgment in favor of community jurisdiction. Suppression is higher than extractiveness (0.54, peaking at 0.60 in the same period): the arrangement is enforced by state courts and by the ascriptive reach of personal law, not merely chosen. Theater is moderate (0.30): the state performs neutrality while enforcing religious law, and community authorities perform autonomy while depending on state power. Accessibility collapse is 0.45 because exit routes (civil marriage, conversion, constitutional petition, judicial floors) persist but are costly; resistance is 0.55 because the arrangement is openly contested from several directions. Claim and metrics are authored independently: the reading claims coordination, the record shows coordination layered with extraction.
 *
 * PERSPECTIVAL GAP:
 *   The seats should not compute alike. From the minority-community seat the arrangement protects: it defends the community's legal identity against the majority, and its removal is the feared event. From the women's and dissenters' seats the same structure is ascriptive jurisdiction: the collective benefit does not reach them as individuals, and the costs land directly on them. From the community-authority seat it is both a trust and a resource. From the parliamentary-majority seat it is a veto it resents. The engine derives each seat's direction from power, exit and the beneficiary/victim declarations; the story deliberately does not force them into one verdict.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are minority_communities (protection, constrained exit) and religious_community_authorities (jurisdiction, arbitrage exit). Declared payers are women_subject_to_personal_law (constrained exit) and intracommunity_dissenters (identity-locked exit). Exit modulates the target seats: the dissenter sits nearer the full-target end than the woman who can credibly petition or use civil law. The two institutional seats (parliament, courts) are powerful but constrained, so they sit mid-range: they administer the settlement without collecting from it and without escaping it. Receipt is not benefit: the anti-majoritarian protection is diffuse across communities, while the authority the arrangement extracts from those under community jurisdiction is received by community authorities, which is why gain_flow names that seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandatrophy question is whether the founding problem has outlived the arrangement. This reading says no: the anti-imposition problem is live, as the Uniform Civil Code campaigns, the 1986 statute and post-2017 litigation show. The elite-bargain counter-reading says the arrangement has drifted, its main present function being community leadership's jurisdiction and the state's political convenience while the protection story is maintained theatrically. Classification matters in both directions. A pure-extraction reading would erase the real protection minorities receive; a pure-coordination reading would erase the internal costs women and dissenters bear. Because the engine resolves seats separately from the structural data, the same arrangement can come out protective for the community seat and extractive for the dissenter seat, which is the honest description of a consociation.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'This constraint is one reading (federalist_millet) of the marriage_authority kernel; the same kernel yields communal_autonomy, secularist, gender_rights and judicial_harmonization readings with different beneficiary and victim structures. Where exactly does the disagreement lie, and does it change the structural classification?',
    'Cross-reading comparison of authored extractiveness, beneficiary/victim sets and seat directionalities: if readings differ only in justification while sharing the standing arrangement, they should share extractiveness; if they differ in what the arrangement does, extractiveness diverges (reading-indexed values over a fixed referent).',
    'If the disagreement is justificatory only, this story''s metrics characterize the whole kernel; if structural, the sibling readings are separate constraints and no single classification of personal law is well-defined.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'One reading of the marriage_authority kernel; sibling readings instantiate different constraints.').

omega_variable(
    elite_bargain_vs_community_protection,
    'Does the fragmented arrangement protect minority communities as collectivities, or does it protect the authority of community elites (clergy, male elders) over their own members?',
    'Within-community survey evidence on reform preferences disaggregated from elite pronouncements; comparison of women''s outcomes under community jurisdiction versus civil-law options; measures of who holds adjudicatory office in community bodies.',
    'If elite capture dominates, the beneficiary set shifts from minority_communities to religious_community_authorities and effective extraction rises toward snare territory; if not, the anti-domination coordination function stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(elite_bargain_vs_community_protection, empirical, 'Whether the anti-majoritarian benefit is real for communities or an elite bargain.').

omega_variable(
    voluntary_vs_ascriptive_personal_law,
    'Is community family law a voluntary opt-in (exit is meaningful) or an ascriptive jurisdiction (exit costs are prohibitive in practice)?',
    'Data on civil marriage uptake by community, the actual social and inheritance costs of exit, and the burden of the notice-and-objection process under the civil marriage statute.',
    'If ascriptive, exit options for women and dissenters move from constrained to trapped or identity-locked, raising their effective extraction; if voluntary, the arrangement is closer to genuine coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(voluntary_vs_ascriptive_personal_law, empirical, 'Whether exit from community family law is meaningful or nominal.').

omega_variable(
    majoritarian_counterfactual,
    'Would a uniform civil code enacted by the parliamentary majority have been less or more oppressive to minority communities than the pluralist settlement?',
    'Comparative evidence from states that unified family law (Turkey; Greece''s mufti exception; Israel''s absence of civil marriage) and from moments when majorities could have legislated; counterfactual constitutional history.',
    'If the counterfactual code would have been more oppressive, the anti-tyranny benefit is confirmed and the settlement''s extractiveness is partly the price of protection; if less oppressive, the settlement is mostly extraction dressed as protection.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(majoritarian_counterfactual, empirical, 'Counterfactual: would majoritarian unification have been worse for minorities?').

omega_variable(
    legislative_paralysis_evaluation,
    'Is the legislative deadlock over family law a stability feature of the consociation or a rights vacuum that democratic politics should break?',
    'No empirical resolution: depends on whether one values communal self-government or individual equality more, and on one''s tolerance for the political instability removal would cause.',
    'Frames whether the constraint should be read as valued stability or blocked reform; the classification of the arrangement''s coercion depends on it.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(legislative_paralysis_evaluation, preference, 'Normative evaluation of the deadlock: stability asset or rights vacuum.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(marriage_authority__federalist_millet_reading, 0, 75).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(marr_tr_t0, marriage_authority__federalist_millet_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(marr_tr_t15, marriage_authority__federalist_millet_reading, theater_ratio, 15, 0.16).
narrative_ontology:measurement(marr_tr_t30, marriage_authority__federalist_millet_reading, theater_ratio, 30, 0.22).
narrative_ontology:measurement(marr_tr_t45, marriage_authority__federalist_millet_reading, theater_ratio, 45, 0.34).
narrative_ontology:measurement(marr_tr_t60, marriage_authority__federalist_millet_reading, theater_ratio, 60, 0.32).
narrative_ontology:measurement(marr_tr_t75, marriage_authority__federalist_millet_reading, theater_ratio, 75, 0.3).

% Extraction over time
narrative_ontology:measurement(marr_be_t0, marriage_authority__federalist_millet_reading, base_extractiveness, 0, 0.25).
narrative_ontology:measurement(marr_be_t15, marriage_authority__federalist_millet_reading, base_extractiveness, 15, 0.27).
narrative_ontology:measurement(marr_be_t30, marriage_authority__federalist_millet_reading, base_extractiveness, 30, 0.3).
narrative_ontology:measurement(marr_be_t45, marriage_authority__federalist_millet_reading, base_extractiveness, 45, 0.38).
narrative_ontology:measurement(marr_be_t60, marriage_authority__federalist_millet_reading, base_extractiveness, 60, 0.36).
narrative_ontology:measurement(marr_be_t75, marriage_authority__federalist_millet_reading, base_extractiveness, 75, 0.34).

% Suppression requirement over time
narrative_ontology:measurement(marr_su_t0, marriage_authority__federalist_millet_reading, suppression_requirement, 0, 0.36).
narrative_ontology:measurement(marr_su_t15, marriage_authority__federalist_millet_reading, suppression_requirement, 15, 0.41).
narrative_ontology:measurement(marr_su_t30, marriage_authority__federalist_millet_reading, suppression_requirement, 30, 0.48).
narrative_ontology:measurement(marr_su_t45, marriage_authority__federalist_millet_reading, suppression_requirement, 45, 0.6).
narrative_ontology:measurement(marr_su_t60, marriage_authority__federalist_millet_reading, suppression_requirement, 60, 0.57).
narrative_ontology:measurement(marr_su_t75, marriage_authority__federalist_millet_reading, suppression_requirement, 75, 0.54).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(marriage_authority__federalist_millet_reading, identity_coordination).
narrative_ontology:affects_constraint(marriage_authority__federalist_millet_reading, marriage_authority__communal_autonomy_reading).
narrative_ontology:affects_constraint(marriage_authority__federalist_millet_reading, marriage_authority__gender_rights_reading).

% DUAL FORMULATION NOTE:
% The marriage_authority kernel is decomposed into five readings. This federalist-millet reading overlaps structurally with the communal_autonomy reading (both sustain plural family law) but grounds it in anti-majoritarian power-sharing rather than religious tradition, and it creates the jurisdictional terrain that the gender-rights reading contests.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
