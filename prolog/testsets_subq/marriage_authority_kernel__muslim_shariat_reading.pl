% ============================================================================
% CONSTRAINT STORY: marriage_authority_kernel__muslim_shariat_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_marriage_authority_kernel__muslim_shariat_reading, []).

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
 *   constraint_id: marriage_authority_kernel__muslim_shariat_reading
 *   human_readable: Shariat-Derived Marriage and Family Law Authority (Muslim Personal Law Boards and Qazis)
 *   domain: legal/religious/family
 *
 * SUMMARY:
 *   In India, marriage, divorce, maintenance, and succession for Muslims are
 *   governed by religious family law: the Shariat as applied by statute since
 *   1937 and as interpreted by personal law boards, qazis, and informal
 *   dar-ul-qaza councils, with civil courts intervening only at the edges.
 *   The arrangement is presented by its defenders as the community's
 *   religiously grounded autonomy protected by the constitution, and by its
 *   critics as an unelected interpretive monopoly that leaves women with
 *   weaker claims than men. The constraint is claimed as tangled_rope: it
 *   does real coordination work (legitimate adjudication and communal
 *   self-government) and it also distributes marital and property
 *   prerogatives asymmetrically by sex. The measurement series traces the
 *   interval from the 1937 codification through the constitutional settlement
 *   of 1950-52, the founding of the All India Muslim Personal Law Board in
 *   1973, the 1986 reversal after Shah Bano, the 2017 Shayara Bano judgment,
 *   and the 2019 criminalization of instant triple talaq.
 *
 * KEY AGENTS:
 *   - muslim_personal_law_board: agenda setter and institutional beneficiary (institutional/constrained) â holds interpretive authority and speaks for the community
 *   - qazi_tribunal_network: front-line adjudicator and fee collector (moderate/constrained) â non-binding, dependent on voluntary use
 *   - husbands_and_male_agnates: structural beneficiary (moderate/mobile) â receive the divorce prerogative, residue, and double shares
 *   - muslim_women_litigants: primary cost bearer (powerless/identity_locked) â constrained by consent requirements, limited maintenance, and family dependency
 *   - daughters_and_widows_inheritance_claimants: cost bearer (powerless/trapped) â half shares and fixed fractions, with informal settlement the norm
 *   - observant_community_members: identity beneficiary (moderate/constrained) â receive legitimacy and autonomy, also bear the system's limits
 *   - women_reform_advocates: excluded voice (organized/constrained) â argue for internal reinterpretation and equal standing
 *   - indian_state_and_civil_courts: competing agenda setter (institutional/constrained) â statutory codification and constitutional review
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(marriage_authority_kernel__muslim_shariat_reading, 0.57).
domain_priors:suppression_score(marriage_authority_kernel__muslim_shariat_reading, 0.5).
domain_priors:theater_ratio(marriage_authority_kernel__muslim_shariat_reading, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(marriage_authority_kernel__muslim_shariat_reading, extractiveness, 0.57).
narrative_ontology:constraint_metric(marriage_authority_kernel__muslim_shariat_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(marriage_authority_kernel__muslim_shariat_reading, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(marriage_authority_kernel__muslim_shariat_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(marriage_authority_kernel__muslim_shariat_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(marriage_authority_kernel__muslim_shariat_reading, tangled_rope).
narrative_ontology:human_readable(marriage_authority_kernel__muslim_shariat_reading, "Shariat-Derived Marriage and Family Law Authority (Muslim Personal Law Boards and Qazis)").
narrative_ontology:topic_domain(marriage_authority_kernel__muslim_shariat_reading, "legal/religious/family").

domain_priors:requires_active_enforcement(marriage_authority_kernel__muslim_shariat_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(marriage_authority_kernel__muslim_shariat_reading, '92877657-c8d4-49f1-a050-8475638e7b30').
narrative_ontology:cs_kernel_codification('92877657-c8d4-49f1-a050-8475638e7b30', fixed_text).
narrative_ontology:cs_authority_grounding('92877657-c8d4-49f1-a050-8475638e7b30', lineage).
narrative_ontology:cs_interpretation_layer_present('92877657-c8d4-49f1-a050-8475638e7b30').
narrative_ontology:cs_reading_relation('92877657-c8d4-49f1-a050-8475638e7b30', marriage_authority_kernel__hindu_codified_reading, coexists_with).
narrative_ontology:cs_reading_relation('92877657-c8d4-49f1-a050-8475638e7b30', marriage_authority_kernel__christian_canonical_reading, coexists_with).
narrative_ontology:cs_reading_relation('92877657-c8d4-49f1-a050-8475638e7b30', marriage_authority_kernel__parsi_communal_reading, coexists_with).
narrative_ontology:cs_reading_relation('92877657-c8d4-49f1-a050-8475638e7b30', marriage_authority_kernel__secular_civil_reading, influences).
narrative_ontology:cs_axiom('92877657-c8d4-49f1-a050-8475638e7b30', foundational, shariat_binds_muslim_family_status).
narrative_ontology:cs_axiom_status(shariat_binds_muslim_family_status, holdable).
narrative_ontology:cs_axiom_grounding('92877657-c8d4-49f1-a050-8475638e7b30', shariat_binds_muslim_family_status, theological).
narrative_ontology:cs_axiom('92877657-c8d4-49f1-a050-8475638e7b30', foundational, community_interpreters_authoritative_over_state_legislature).
narrative_ontology:cs_axiom_status(community_interpreters_authoritative_over_state_legislature, holdable).
narrative_ontology:cs_axiom_grounding('92877657-c8d4-49f1-a050-8475638e7b30', community_interpreters_authoritative_over_state_legislature, conventional).
narrative_ontology:cs_axiom('92877657-c8d4-49f1-a050-8475638e7b30', secondary, qazi_adjudication_binds_state_courts).
narrative_ontology:cs_axiom_status(qazi_adjudication_binds_state_courts, overridden).
narrative_ontology:cs_axiom_grounding('92877657-c8d4-49f1-a050-8475638e7b30', qazi_adjudication_binds_state_courts, conventional).
narrative_ontology:cs_reference_frame('92877657-c8d4-49f1-a050-8475638e7b30', classical_fiqh_qazi_adjudication).
narrative_ontology:cs_drift_state('92877657-c8d4-49f1-a050-8475638e7b30', contemporary_indian_constitutional_order, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('92877657-c8d4-49f1-a050-8475638e7b30', '').
narrative_ontology:cs_kernel_id(marriage_authority_kernel__muslim_shariat_reading, marriage_authority_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(marriage_authority_kernel__muslim_shariat_reading, muslim_personal_law_board).
narrative_ontology:constraint_beneficiary(marriage_authority_kernel__muslim_shariat_reading, husbands_and_male_agnates).
narrative_ontology:constraint_beneficiary(marriage_authority_kernel__muslim_shariat_reading, observant_community_members).
narrative_ontology:constraint_victim(marriage_authority_kernel__muslim_shariat_reading, muslim_women_litigants).
narrative_ontology:constraint_victim(marriage_authority_kernel__muslim_shariat_reading, daughters_and_widows_inheritance_claimants).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(marriage_authority_kernel__muslim_shariat_reading, qazi_tribunal_network).
narrative_ontology:constraint_vindicates(marriage_authority_kernel__muslim_shariat_reading, shariat_applicability_doctrine).
narrative_ontology:constraint_vindicates(marriage_authority_kernel__muslim_shariat_reading, religious_liberty_pluralism).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% An unelected body of clerics and lawyers that issues interpretive opinions, publishes model marriage and divorce documents, and speaks publicly as the community's representative on family law. It decides no cases itself, but qazi councils, family elders, and many litigants defer to its interpretation. Its standing rests on community deference and on the state continuing to recognize religious family law; it has opposed judicial review of personal law, opposed codification, and opposed a uniform civil code. Leaving that role would mean giving up its claim to represent the community.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__muslim_shariat_reading, muslim_personal_law_board, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(marriage_authority_kernel__muslim_shariat_reading, muslim_personal_law_board, beneficiary).

% Qazis and informal dar-ul-qaza councils register marriages, receive divorce notices, attempt reconciliation, and issue certificates. They collect fees for these services and derive status from community recognition. Their determinations are not enforceable in court, and some states have declared qazi appointments illegal, so their position depends on families choosing to use them rather than on any legal power to compel.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__muslim_shariat_reading, qazi_tribunal_network, agenda_setter,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(marriage_authority_kernel__muslim_shariat_reading, qazi_tribunal_network, beneficiary).

% Women seeking divorce, maintenance, custody, or a share of property. A khula usually requires the husband's consent and often the return of mahr; maintenance during iddat is limited; the civil-court route exists but takes years and brings family and community pressure. Leaving the community's framework can cost family support, religious standing, and sometimes custody of children. Their exit is costly not only in money but because their family life, faith, and social identity are bound up in the structure they would have to leave.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__muslim_shariat_reading, muslim_women_litigants, payer,
    powerless, biographical, identity_locked, national).

% Daughters receive half a son's share under classical rules and widows a fixed fraction, with the residue going to male agnates. Most families settle property informally, so the claim is often never litigated at all. A woman who contests the distribution in court may eventually win, but she risks her family relationships, her housing, and her standing in the village while the case runs.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__muslim_shariat_reading, daughters_and_widows_inheritance_claimants, payer,
    powerless, generational, trapped, local).

% Husbands keep a unilateral divorce prerogative in forms other than instant triple talaq, may take additional wives under personal law while polygamy is criminal for other communities, receive double shares as sons, and collect the residue as agnates. They can also remarry, relocate, and use the civil system when it suits them, so the community forum constrains them far less than it constrains the women on the other side of the same case.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__muslim_shariat_reading, husbands_and_male_agnates, beneficiary,
    moderate, generational, mobile, national).

% Ordinary families who get religiously legitimate marriages, recognized status, and a familiar forum for disputes, and who understand personal law as part of a communal identity that a majoritarian state has not always respected. They also bear costs from the same system: it limits the claims of their daughters and sisters, and the political defense of it has fed communal polarization.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__muslim_shariat_reading, observant_community_members, beneficiary,
    moderate, generational, constrained, national).

% Muslim women's organizations and reformist scholars arguing for reinterpretation from within the tradition, for an end to unilateral divorce, for equal inheritance, and for compulsory marriage registration. They are rarely seated in the boards' deliberations and their proposals have been publicly rejected. They can petition courts, which is how the triple-talaq litigation reached the Supreme Court, but they are criticized both by the boards and by majoritarian critics who use their arguments for other ends.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__muslim_shariat_reading, women_reform_advocates, excluded,
    organized, biographical, constrained, national).

% The legislature and courts that recognize personal law under Articles 25 and 26, have codified parts of it in 1937, 1939, and 1986, criminalized instant triple talaq in 2019, and review it for constitutionality while historically declining to read fundamental rights into it. They depend on community compliance and face a high political price for intervention; their exit from the arrangement would mean either enforcing a uniform code or withdrawing from family law entirely.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__muslim_shariat_reading, indian_state_and_civil_courts, agenda_setter,
    institutional, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(marriage_authority_kernel__muslim_shariat_reading, husbands_and_male_agnates).
narrative_ontology:fixing_cost_class(marriage_authority_kernel__muslim_shariat_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides religiously legitimate, low-cost adjudication of marriage, divorce, maintenance, and succession for a community under a shared normative framework, and preserves community authority over family life against a majority legal order that historically did not recognize it.
% TRANSFER_FUNCTION: Moves marital and property prerogatives (mahr, maintenance, inheritance shares, the initiative to divorce) from women to husbands and male kin, and moves interpretive authority and deference from community members to the personal law boards and qazi networks.
% ABSENT_VOICES: Women litigants, women's reform organizations, and dissenting scholars are largely absent from the boards' deliberations; the poorest divorcees, who can afford neither the community forum nor the civil courts, are absent from both. They would argue for equal standing within the tradition and for enforceable maintenance and inheritance claims.
% DISAPPEARANCE_RATIONALE: Marriage registration, divorce, maintenance, and succession for a large population are organized through this authority. If it vanished overnight, litigants would fall back on civil courts and the Special Marriage Act regime, community dispute institutions would lose standing, inheritance distributions already settled informally would be re-opened, and the politics of communal identity would reorganize around a uniform code.
% FOUNDING_PROBLEM: In the colonial legal order, Muslim family disputes were governed by a mix of local custom, qazi adjudication, and British-run courts that had partly displaced both; the 1937 Shariat Application Act was built to make the Shariat the uniform family law for Muslims and to give the community a recognized forum for marital and succession disputes.
% FOUNDING_PROBLEM_CORROBORATION: The personal law boards attest that the problem is still live and that the state continues to encroach on religious authority. Outside the benefiting institutions, the Supreme Court's judgment in Shayara Bano (2017), the Law Commission's 2018 consultation paper on family law reform, and Muslim women's organizations such as the Bharatiya Muslim Mahila Andolan attest that the marital-status and succession functions are now largely served by statute and civil courts and that the surviving function is communal identity maintenance.
narrative_ontology:disappearance_verdict(marriage_authority_kernel__muslim_shariat_reading, world_rearranges).
narrative_ontology:founding_problem_status(marriage_authority_kernel__muslim_shariat_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(marriage_authority_kernel__muslim_shariat_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(marriage_authority_kernel__muslim_shariat_reading, 'none', 1).
narrative_ontology:epsilon_provenance(marriage_authority_kernel__muslim_shariat_reading, 0.57, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(marriage_authority_kernel__muslim_shariat_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(marriage_authority_kernel__muslim_shariat_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(marriage_authority_kernel__muslim_shariat_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate-high (0.57 at the end of the interval) because the asymmetries are structural and durable: inheritance shares, the divorce initiative, maintenance limits, and polygamy's one-sided permissibility. It is not higher because the coordination function is genuine and the arrangement is not a coercion trap in the ordinary legal sense: litigants can reach civil courts, and the community values the autonomy. Suppression is moderate (0.50) and mostly social and economic rather than directly coercive; the post-Shah Bano suppression peak (0.55 at 1986) reflects the legislative reversal of the Supreme Court's maintenance ruling, which is the clearest moment in the interval when the arrangement's defenders pushed back on women's claims through the state. Theater is moderate and rising (0.20 at 1937 to 0.44 at 2025) because the boards' reform, reconciliation, and women's-cell activity has grown while the core distributions have changed little; qazi adjudication is non-binding and the boards decide no cases. The measurement series share one time grid (1937, 1950, 1973, 1986, 2017, 2019, 2025) so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   The board and the state are both agenda setters with institutional power, but they sit on opposite sides of the same authority: the board experiences the constraint as its own legitimate jurisdiction under attack, while the courts experience it as a protected enclave they may review but rarely penetrate. Women litigants and inheritance claimants experience the same structure as a set of procedural and familial barriers, and husbands experience it as a default that rarely binds them. The engine computes these seat-level differences from power and exit; the claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The board, the qazi network, husbands and male agnates, and ordinary community members sit toward the beneficiary end: they collect authority, fees, property, or identity. Women litigants and inheritance claimants sit at the target end, with identity_locked and trapped exits respectively, so their effective extraction is amplified above the base value. The reform advocates are excluded rather than coordinated. The state is a partial beneficiary (it gains legitimacy by recognizing pluralism) and a partial target (it pays political costs for intervention), so it sits nearer symmetry.
 *
 * MANDATROPHY ANALYSIS:
 *   There is a real case that the adjudication mandate has atrophied: qazi determinations are not enforceable, the substantive law is statutory, and most litigation goes to civil courts, so what remains might be performance. The classification resists that reading for two reasons: the board still exercises a genuine interpretive monopoly over what the community accepts as valid, and women still route their marital disputes through it because the civil alternative is slow and socially costly. Calling the arrangement pure extraction would miss the autonomy function; calling it pure coordination would miss the sex-asymmetric distribution. Tangled rope is the honest middle, and the theater series records the drift toward the performative end without declaring that drift complete.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'Which reading of the marriage-authority kernel does this constraint instantiate, and what would a sibling reading change structurally?',
    'Compare this story against the sibling readings of marriage_authority_kernel (hindu_codified_reading, christian_canonical_reading, parsi_communal_reading, secular_civil_reading): each fixes a different source of family-law authority, a different adjudicator, and therefore a different beneficiary and victim set.',
    'A different reading changes the authority holder, the directionality of every seat, and the epsilon value. The secular_civil_reading, for example, relocates authority in the constitutional individual and shrinks the religious-institution beneficiary set toward zero.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Committer-axis: this is the muslim_shariat_reading of marriage_authority_kernel; the disagreement is located at the source of authority and at the status of women within it.').

omega_variable(
    state_intervention_boundary,
    'How far may constitutional courts and the legislature displace community interpretive authority before the reading''s legitimacy collapses?',
    'Follow the case-law trajectory after Shayara Bano (2017) and the 2019 Act, plus any codification of maintenance, custody, or inheritance; observe whether the boards'' authority declines or consolidates after each intervention.',
    'High effective state intervention moves the constraint toward a statutory regime and lowers the board''s beneficiary position; low intervention preserves its interpretive monopoly and keeps the sex-asymmetric distributions in place.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(state_intervention_boundary, empirical, 'The contested boundary between personal-law autonomy and constitutional review.').

omega_variable(
    gender_equity_remedy_locus,
    'Is the sex asymmetry a defect to be remedied by state legislation or by internal reinterpretation through ijtihad?',
    'Not resolvable by data alone: compare outcomes in jurisdictions with codified Muslim family law (for example Morocco''s 2004 mudawwana) against those relying on community tribunals, and weigh the value of communal autonomy against individual equality.',
    'If internal reinterpretation is the remedy, the boards remain the authority and the extraction is attributed to interpretation; if state legislation is the remedy, the boards are displaced and this reading is replaced by the secular_civil_reading.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(gender_equity_remedy_locus, preference, 'Where reform should be located: state law or community interpretation.').

omega_variable(
    suppression_mechanism,
    'Is the suppression borne by women litigants structural (legal barriers, cost, family dependency) or internalized (religious duty, shame, identity fusion)?',
    'Post-exit trajectory: whether women who leave the community''s framework and obtain civil remedies remain constrained, together with accounts from women who accept the arrangement as religiously binding.',
    'If internalized, effective suppression is higher than the structural measure suggests, and legal reform alone will not reduce it; exit remains costly after the formal barrier is removed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism, empirical, 'Structural versus internalized suppression of women litigants.').

omega_variable(
    shariat_interpretive_plurality,
    'Is the Shariat in this reading a determinate kernel or an internally plural interpretive tradition?',
    'Compare the Hanafi, Maliki, Shafii, and Hanbali positions on khula, maintenance, and inheritance, and the modern reformist ijtihad literature; determine whether the boards'' interpretation is one of several defensible readings.',
    'If the tradition is internally plural, the boards'' specific interpretation is a choice, which raises attributable extraction relative to a claim of necessity; if determinate, the boards are closer to a transmission function.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(shariat_interpretive_plurality, conceptual, 'Whether the boards'' interpretation is the Shariat or one reading of it.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(marriage_authority_kernel__muslim_shariat_reading, 0, 88).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(marr_tr_t0, marriage_authority_kernel__muslim_shariat_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(marr_tr_t13, marriage_authority_kernel__muslim_shariat_reading, theater_ratio, 13, 0.22).
narrative_ontology:measurement(marr_tr_t36, marriage_authority_kernel__muslim_shariat_reading, theater_ratio, 36, 0.25).
narrative_ontology:measurement(marr_tr_t49, marriage_authority_kernel__muslim_shariat_reading, theater_ratio, 49, 0.32).
narrative_ontology:measurement(marr_tr_t80, marriage_authority_kernel__muslim_shariat_reading, theater_ratio, 80, 0.38).
narrative_ontology:measurement(marr_tr_t82, marriage_authority_kernel__muslim_shariat_reading, theater_ratio, 82, 0.42).
narrative_ontology:measurement(marr_tr_t88, marriage_authority_kernel__muslim_shariat_reading, theater_ratio, 88, 0.44).

% Extraction over time
narrative_ontology:measurement(marr_be_t0, marriage_authority_kernel__muslim_shariat_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(marr_be_t13, marriage_authority_kernel__muslim_shariat_reading, base_extractiveness, 13, 0.55).
narrative_ontology:measurement(marr_be_t36, marriage_authority_kernel__muslim_shariat_reading, base_extractiveness, 36, 0.58).
narrative_ontology:measurement(marr_be_t49, marriage_authority_kernel__muslim_shariat_reading, base_extractiveness, 49, 0.62).
narrative_ontology:measurement(marr_be_t80, marriage_authority_kernel__muslim_shariat_reading, base_extractiveness, 80, 0.6).
narrative_ontology:measurement(marr_be_t82, marriage_authority_kernel__muslim_shariat_reading, base_extractiveness, 82, 0.58).
narrative_ontology:measurement(marr_be_t88, marriage_authority_kernel__muslim_shariat_reading, base_extractiveness, 88, 0.57).

% Suppression requirement over time
narrative_ontology:measurement(marr_su_t0, marriage_authority_kernel__muslim_shariat_reading, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(marr_su_t13, marriage_authority_kernel__muslim_shariat_reading, suppression_requirement, 13, 0.42).
narrative_ontology:measurement(marr_su_t36, marriage_authority_kernel__muslim_shariat_reading, suppression_requirement, 36, 0.45).
narrative_ontology:measurement(marr_su_t49, marriage_authority_kernel__muslim_shariat_reading, suppression_requirement, 49, 0.55).
narrative_ontology:measurement(marr_su_t80, marriage_authority_kernel__muslim_shariat_reading, suppression_requirement, 80, 0.5).
narrative_ontology:measurement(marr_su_t82, marriage_authority_kernel__muslim_shariat_reading, suppression_requirement, 82, 0.52).
narrative_ontology:measurement(marr_su_t88, marriage_authority_kernel__muslim_shariat_reading, suppression_requirement, 88, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(marriage_authority_kernel__muslim_shariat_reading, identity_coordination).
narrative_ontology:affects_constraint(marriage_authority_kernel__muslim_shariat_reading, marriage_authority_kernel__secular_civil_reading).
narrative_ontology:affects_constraint(marriage_authority_kernel__muslim_shariat_reading, marriage_authority_kernel__hindu_codified_reading).
narrative_ontology:affects_constraint(marriage_authority_kernel__muslim_shariat_reading, marriage_authority_kernel__christian_canonical_reading).
narrative_ontology:affects_constraint(marriage_authority_kernel__muslim_shariat_reading, marriage_authority_kernel__parsi_communal_reading).

% DUAL FORMULATION NOTE:
% This constraint is one reading of marriage_authority_kernel. The same kernel (who holds authority over marriage and family status) is read as codified Hindu law, Christian canonical law, Parsi communal custom, and secular constitutional individual rights. Each reading is a separate constraint with its own epsilon, beneficiary and victim structure, and institutional interpretation; they are not one constraint seen from different angles.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
