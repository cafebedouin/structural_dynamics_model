% ============================================================================
% CONSTRAINT STORY: marriage_authority__communal_autonomy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_marriage_authority__communal_autonomy_reading, []).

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
 *   constraint_id: marriage_authority__communal_autonomy_reading
 *   human_readable: Community-Authored Marriage Law with State Enforcement
 *   domain: legal/family/religious
 *
 * SUMMARY:
 *   This constraint models the communal-autonomy reading of marriage
 *   authority: the substantive norms of marriage, divorce, maintenance, and
 *   custody are authored by community religious tradition, communal tribunals
 *   adjudicate them, and the state registers and enforces without authoring.
 *   The reading treats personal-law pluralism as a legitimate institutional
 *   form rather than a transitional anomaly; its normative premise is that
 *   intimate norms are legitimate only when they arise from the community
 *   that lives them, and a state that merely enforces them honors the deepest
 *   facts of pluralism. The story is one reading of a contested kernel,
 *   instantiated as a single Îµ-invariant constraint with one
 *   beneficiary/victim structure. Structurally the arrangement is authored as
 *   tangled_rope rather than the pure rope the reading's self-description
 *   suggests: genuine coordination (norm-congruent marriage, familiar
 *   adjudication, legal certainty across deep disagreement) and asymmetric
 *   extraction (authority rents to communal leadership, blocked exit for
 *   dissenters and boundary-crossers) run through the same structure, and
 *   state enforcement is active, not nominal.
 *
 * KEY AGENTS:
 *   - religious_leadership: primary beneficiary and norm author (organized/arbitrage) - collects normative authority and deference
 *   - community_members: coordination recipient (moderate/constrained) - receives norm-congruent marriage and adjudication while bearing the regime's bounds
 *   - state_marriage_registrars_and_family_courts: enforcement seat (institutional/constrained) - applies and registers norms it cannot author
 *   - legislature: formal sovereign under consociational constraint (institutional/constrained) - amends only with communal consent
 *   - intra_community_dissenters: primary target (powerless/constrained) - bound by norms they reject
 *   - women_seeking_marital_exit: primary target (powerless/identity_locked) - status constituted by communal judgment
 *   - interfaith_couples: boundary target (powerless/constrained) - their marriage's existence depends on communal recognition or a costly civil route
 *   - apostates_and_converts_out: target and excluded voice (powerless/trapped) - exit voids status and offers no seat in amendment
 *   - constitutional_courts: analytical observer (institutional/analytical) - reviews and imposes floors without a formal code
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(marriage_authority__communal_autonomy_reading, 0.42).
domain_priors:suppression_score(marriage_authority__communal_autonomy_reading, 0.55).
domain_priors:theater_ratio(marriage_authority__communal_autonomy_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(marriage_authority__communal_autonomy_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(marriage_authority__communal_autonomy_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(marriage_authority__communal_autonomy_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(marriage_authority__communal_autonomy_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(marriage_authority__communal_autonomy_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(marriage_authority__communal_autonomy_reading, tangled_rope).
narrative_ontology:human_readable(marriage_authority__communal_autonomy_reading, "Community-Authored Marriage Law with State Enforcement").
narrative_ontology:topic_domain(marriage_authority__communal_autonomy_reading, "legal/family/religious").

domain_priors:requires_active_enforcement(marriage_authority__communal_autonomy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(marriage_authority__communal_autonomy_reading, '635c5db3-3845-447e-9a50-309dfd262f11').
narrative_ontology:cs_kernel_codification('635c5db3-3845-447e-9a50-309dfd262f11', distributed).
narrative_ontology:cs_authority_grounding('635c5db3-3845-447e-9a50-309dfd262f11', lineage).
narrative_ontology:cs_interpretation_layer_present('635c5db3-3845-447e-9a50-309dfd262f11').
narrative_ontology:cs_reading_relation('635c5db3-3845-447e-9a50-309dfd262f11', marriage_authority__secularist_reading, forecloses).
narrative_ontology:cs_reading_relation('635c5db3-3845-447e-9a50-309dfd262f11', marriage_authority__gender_rights_reading, coexists_with).
narrative_ontology:cs_reading_relation('635c5db3-3845-447e-9a50-309dfd262f11', marriage_authority__federalist_millet_reading, coexists_with).
narrative_ontology:cs_reading_relation('635c5db3-3845-447e-9a50-309dfd262f11', marriage_authority__judicial_harmonization_reading, influences).
narrative_ontology:cs_axiom('635c5db3-3845-447e-9a50-309dfd262f11', foundational, communal_normative_authorship).
narrative_ontology:cs_axiom_status(communal_normative_authorship, holdable).
narrative_ontology:cs_axiom_grounding('635c5db3-3845-447e-9a50-309dfd262f11', communal_normative_authorship, deontological).
narrative_ontology:cs_axiom('635c5db3-3845-447e-9a50-309dfd262f11', secondary, amendment_requires_community_consent).
narrative_ontology:cs_axiom_status(amendment_requires_community_consent, holdable).
narrative_ontology:cs_axiom_grounding('635c5db3-3845-447e-9a50-309dfd262f11', amendment_requires_community_consent, conventional).
narrative_ontology:cs_reference_frame('635c5db3-3845-447e-9a50-309dfd262f11', communal_normative_authorship).
narrative_ontology:cs_drift_state('635c5db3-3845-447e-9a50-309dfd262f11', post_constitutional_review_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('635c5db3-3845-447e-9a50-309dfd262f11', '').
narrative_ontology:cs_kernel_id(marriage_authority__communal_autonomy_reading, marriage_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(marriage_authority__communal_autonomy_reading, religious_leadership).
narrative_ontology:constraint_beneficiary(marriage_authority__communal_autonomy_reading, community_members).
narrative_ontology:constraint_victim(marriage_authority__communal_autonomy_reading, intra_community_dissenters).
narrative_ontology:constraint_victim(marriage_authority__communal_autonomy_reading, interfaith_couples).
narrative_ontology:constraint_victim(marriage_authority__communal_autonomy_reading, women_seeking_marital_exit).
narrative_ontology:constraint_victim(marriage_authority__communal_autonomy_reading, apostates_and_converts_out).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Clerics, communal councils, and personal-law boards author the marriage and divorce norms that state courts then apply. They control access to sacramental marriage, run community tribunals, and negotiate with the legislature over amendments. They move comfortably between religious and state fora, defending normative authorship while claiming continuity with tradition.
narrative_ontology:constraint_stakeholder(marriage_authority__communal_autonomy_reading, religious_leadership, agenda_setter,
    organized, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(marriage_authority__communal_autonomy_reading, religious_leadership, beneficiary).

% Register marriages, adjudicate maintenance, custody, and divorce under personal-law codes, and enforce communal norms they lack authority to author. Judges can interpret at the margins and are subject to constitutional review, but statutory reform requires the legislature, and the legislature in practice requires communal consent.
narrative_ontology:constraint_stakeholder(marriage_authority__communal_autonomy_reading, state_marriage_registrars_and_family_courts, agenda_setter,
    institutional, generational, constrained, national).

% Holds formal sovereignty over family law but operates under a consociational norm: amendments to personal law are negotiated with communal bodies and rarely imposed against their objection. It could legislate uniform rules in principle; in practice the cost is a legitimacy crisis, so it ratifies communal norms and adjusts procedure.
narrative_ontology:constraint_stakeholder(marriage_authority__communal_autonomy_reading, legislature, agenda_setter,
    institutional, generational, constrained, national).

% Get marriages matching their community's deepest norms, adjudication in familiar terms, and legal certainty without justifying intimate arrangements to a distant state. The same regime defines their status, inheritance, and legitimacy, and civil alternatives carry social cost, so opt-out is real but expensive.
narrative_ontology:constraint_stakeholder(marriage_authority__communal_autonomy_reading, community_members, beneficiary,
    moderate, biographical, constrained, regional).

% Reformers, skeptics, and members who reject their community's marriage or divorce norms remain legally governed by them. Exit requires conversion, civil marriage under a separate act, or abandoning community standing; each is costly and socially visible. Their objection has no seat where the norms are amended.
narrative_ontology:constraint_stakeholder(marriage_authority__communal_autonomy_reading, intra_community_dissenters, payer,
    powerless, biographical, constrained, regional).

% Divorce, maintenance, and custody run through communal tribunals whose norms privilege the husband's unilateral power in many traditions. Without communal recognition a woman remains religiously married after a civil decree, and her social identity as spouse is constituted by the community's judgment. Exit requires communal permission or a break with identity, family, and standing.
narrative_ontology:constraint_stakeholder(marriage_authority__communal_autonomy_reading, women_seeking_marital_exit, payer,
    powerless, biographical, identity_locked, local).

% Marriage across communities falls outside most personal-law codes: it requires conversion, special civil registration with notice and publication that invites family and communal pressure, or emigration. The authority that supposedly only enforces communal norms decides whether their relationship exists at all.
narrative_ontology:constraint_stakeholder(marriage_authority__communal_autonomy_reading, interfaith_couples, payer,
    powerless, biographical, constrained, national).

% Leaving the community voids or complicates marital status, inheritance, and custody in many traditions. They are not represented when personal law is amended, and their objection appears only through constitutional litigation or through exit itself.
narrative_ontology:constraint_stakeholder(marriage_authority__communal_autonomy_reading, apostates_and_converts_out, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(marriage_authority__communal_autonomy_reading, apostates_and_converts_out, excluded).

% Review personal-law practices against constitutional guarantees case by case, sometimes imposing floors the legislature has not enacted. They have entered the normative field through divorce remedies, maintenance, and invalidation of unilateral practices without a formal uniform code, and communal bodies contest their authority to do so.
narrative_ontology:constraint_stakeholder(marriage_authority__communal_autonomy_reading, constitutional_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(marriage_authority__communal_autonomy_reading, religious_leadership).
narrative_ontology:fixing_cost_class(marriage_authority__communal_autonomy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a legitimated marriage regime and family-dispute adjudication across a normative plural society: communities supply the substantive norms their members recognize as binding, while the state supplies registration, evidence, and enforcement capacity. It solves the problem of governing intimate life in a polity that shares no single conception of it.
% TRANSFER_FUNCTION: Authority, deference, and adjudicative control over marital status, maintenance, and custody flow from individuals to communal institutions, and the state lends its coercive machinery to community-authored norms. Costs flow from dissenters, boundary-crossers, and exit-seekers to communal authority.
% ABSENT_VOICES: Apostates, women who reject communal divorce norms, and interfaith couples are not seated when personal law is negotiated or amended; their objection appears only through constitutional litigation, civil-registration flight, or exit. Their absence is what allows the arrangement to be described as consensual.
% DISAPPEARANCE_RATIONALE: If communal marriage authority vanished overnight, marriage formation, registration, divorce, maintenance, and custody would have to be reorganized under a single civil regime; communal institutions would lose normative control over status and inheritance; dissenters would gain immediate standing; leadership would mobilize. Millions of marriages depend on the arrangement.
% FOUNDING_PROBLEM: In a polity with no shared conception of marriage, the state cannot author intimate norms acceptable to every community without imposing a majority morality or fragmenting into unenforceable private rules. Delegating authorship to communities while the state enforces was the compromise that made legal marriage possible across deep normative disagreement.
% FOUNDING_PROBLEM_CORROBORATION: Communal bodies and many believers attest the problem is live: no single civil code could honor their traditions. Constitutional courts, dissenters' litigation records, and comparative legal scholars outside the benefiting parties attest the problem is now solved differently and that the arrangement reproduces the inequality it was meant to mediate; civil-society and women's organizations seek uniform or optional codes. Historians who are not beneficiaries document personal law's colonial genealogy.
narrative_ontology:disappearance_verdict(marriage_authority__communal_autonomy_reading, world_rearranges).
narrative_ontology:founding_problem_status(marriage_authority__communal_autonomy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(marriage_authority__communal_autonomy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(marriage_authority__communal_autonomy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(marriage_authority__communal_autonomy_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(marriage_authority__communal_autonomy_reading_tests).
:- end_tests(marriage_authority__communal_autonomy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. I read the arrangement as tangled_rope: it performs a real coordination function and through the same structure channels asymmetric benefit to communal authority and cost to those whose exit is blocked; enforcement is active. Extractiveness 0.42: most of what the arrangement delivers is normative service, but authority rents and constrained exits are real. Suppression 0.55: coercion is legal-status control (tribunal jurisdiction, registration rules, recognition) rather than violence. Theater 0.28, rising: 'community consent' consultations grow more performative while substantive authority persists. Accessibility collapse 0.5: alternatives (civil-marriage acts, conversion, migration) exist but each closes part of the option set once its costs become visible. Resistance 0.4: dissent appears through litigation and exit more than open revolt. All temporal series share one six-point grid; suppression_requirement is tracked because the interval genuinely records enforcement-capacity change: codified communal jurisdiction at the start, constitutional review and civil alternatives accumulating through the middle, communal mobilization flattening the decline at the end.
 *
 * PERSPECTIVAL GAP:
 *   From the religious-leadership seat the arrangement is coordination: it sustains normative continuity and adjudicates by norms members recognize as their own. From the women-seeker and dissenter seats the same structure is extraction: their status is adjudicated by an authority they cannot exit and did not choose. Ordinary community members sit between, receiving normative fit while constrained by the same regime. The engine computes each seat's type from power, exit, and declared position; the authored claim does not adjudicate the divergence.
 *
 * DIRECTIONALITY LOGIC:
 *   religious_leadership is a declared beneficiary (collects authority and deference), organized, with arbitrage between religious and state fora, so d sits near the beneficiary end. community_members are beneficiaries of norm-congruent marriage and familiar adjudication but with constrained exit, so d is low-to-moderate. State courts and the legislature are institutional agenda-setters, neither declared beneficiary nor victim: they hold coercive capacity but lack normative authorship and absorb constitutional-tension costs, so the fallback leaves them near symmetric. intra_community_dissenters and interfaith_couples are payers with constrained exit, so d runs high. women_seeking_marital_exit are payers who are powerless and identity-locked, so d sits nearest the full-target end. apostates_and_converts_out are payers who are also excluded from the amendment conversation, with trapped exit, so d is high.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (deep normative pluralism in intimate life) is contested as to whether it remains live: communal bodies attest it does; courts and dissenters attest it is solved differently now. Because status is contested rather than dead, the R5 mismatch consumer (dead x world_rearranges) does not fire, and no capture flag is warranted from genealogy alone. The classification prevents mislabeling in both directions: the coordination function is too real to call this a pure snare, and the extraction is too structured (authority rents, blocked exits, active enforcement) to call it pure rope. On the receipt surface, gains demonstrably accrue to the religious-leadership seat, and fixing cost is prohibitive: legislative amendments require communal consent, so whoever could fix it faces a legitimacy crisis exceeding the benefit. If the coordination function atrophied while authority persisted, a rising theater series and the piton path would carry the evidence; while capture concentrates with coordination intact, it remains tangled_rope.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'This constraint is the communal_autonomy_reading of the marriage_authority kernel. Is the kernel genuinely under-determined between its readings, and where exactly is the disagreement located: at the authority locus (community vs legislature vs courts), at the justification (autonomy vs anti-domination vs equality), or at the transition mechanism (uniform code vs judicial floor)?',
    'Author and compare all sibling readings of the kernel on the same structural fields; if the readings converge on identical beneficiary/victim data and differ only in Îµ, the kernel decomposition is over-generated; if they differ in authority locus and justification, the disagreement is genuine.',
    'If under-determined, each reading''s classification is perspective-indexed and cross-reading Îµ comparison is the real measurement; if one reading is structurally correct, the others'' Îµ are misframed. A sibling reading would change the authority locus and hence the beneficiary seat (community leadership vs state institutions vs rights-litigants).',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'Where the marriage_authority kernel''s disagreement is located and whether it is genuine.').

omega_variable(
    coordination_vs_authority_rent,
    'How much of communal authority''s position is genuine coordination capacity (norm-authoring the state cannot perform) versus authority rent (institutional control over status that alternatives could supply)?',
    'Comparative evidence from polities with optional civil codes and from communities within the same state that use civil registration at different rates; measure whether normative satisfaction tracks communal authorship or merely legal-status control.',
    'A high coordination share supports the reading''s rope characterization; a high rent share supports a snare-flavored classification and a piton trajectory if the coordination function atrophies.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_vs_authority_rent, empirical, 'The tangled rope''s core ambiguity: coordination and extraction shares.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression borne by dissenters structural (legal barriers, tribunal jurisdiction, registration rules) or internalized (communal identity fusion, family pressure, moral conviction that exit is betrayal)?',
    'Post-exit trajectories: if dissenters who obtain civil marriage or conversion remain socially suppressed, the suppression is partially internalized and carried with them.',
    'If internalized, effective suppression is higher than the structural measure and identity-locked exits sit nearer full-target; if structural, removing tribunal jurisdiction would substantially relieve it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural vs internalized suppression of exit.').

omega_variable(
    state_enforcement_neutrality,
    'Does state enforcement merely apply community norms, or does it select and harden the least-exitable version of them?',
    'Compare norms applied by state courts against the range of actual community practice (customary moderation vs codified rigidity); examine how registration and evidentiary rules filter which marriages and divorces become legally real.',
    'If enforcement hardens the least-exitable norm, the state seat is a co-author in practice and the reading''s core premise (enforcement without authorship) is empirically false.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(state_enforcement_neutrality, empirical, 'Whether enforcement is neutral application or co-authorship.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(marriage_authority__communal_autonomy_reading, 0, 75).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(marr_tr_t0, marriage_authority__communal_autonomy_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(marr_tr_t15, marriage_authority__communal_autonomy_reading, theater_ratio, 15, 0.18).
narrative_ontology:measurement(marr_tr_t30, marriage_authority__communal_autonomy_reading, theater_ratio, 30, 0.21).
narrative_ontology:measurement(marr_tr_t45, marriage_authority__communal_autonomy_reading, theater_ratio, 45, 0.24).
narrative_ontology:measurement(marr_tr_t60, marriage_authority__communal_autonomy_reading, theater_ratio, 60, 0.26).
narrative_ontology:measurement(marr_tr_t75, marriage_authority__communal_autonomy_reading, theater_ratio, 75, 0.28).

% Extraction over time
narrative_ontology:measurement(marr_be_t0, marriage_authority__communal_autonomy_reading, base_extractiveness, 0, 0.52).
narrative_ontology:measurement(marr_be_t15, marriage_authority__communal_autonomy_reading, base_extractiveness, 15, 0.49).
narrative_ontology:measurement(marr_be_t30, marriage_authority__communal_autonomy_reading, base_extractiveness, 30, 0.46).
narrative_ontology:measurement(marr_be_t45, marriage_authority__communal_autonomy_reading, base_extractiveness, 45, 0.44).
narrative_ontology:measurement(marr_be_t60, marriage_authority__communal_autonomy_reading, base_extractiveness, 60, 0.43).
narrative_ontology:measurement(marr_be_t75, marriage_authority__communal_autonomy_reading, base_extractiveness, 75, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(marr_su_t0, marriage_authority__communal_autonomy_reading, suppression_requirement, 0, 0.7).
narrative_ontology:measurement(marr_su_t15, marriage_authority__communal_autonomy_reading, suppression_requirement, 15, 0.66).
narrative_ontology:measurement(marr_su_t30, marriage_authority__communal_autonomy_reading, suppression_requirement, 30, 0.62).
narrative_ontology:measurement(marr_su_t45, marriage_authority__communal_autonomy_reading, suppression_requirement, 45, 0.58).
narrative_ontology:measurement(marr_su_t60, marriage_authority__communal_autonomy_reading, suppression_requirement, 60, 0.56).
narrative_ontology:measurement(marr_su_t75, marriage_authority__communal_autonomy_reading, suppression_requirement, 75, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(marriage_authority__communal_autonomy_reading, identity_coordination).
narrative_ontology:affects_constraint(marriage_authority__communal_autonomy_reading, marriage_authority__secularist_reading).
narrative_ontology:affects_constraint(marriage_authority__communal_autonomy_reading, marriage_authority__gender_rights_reading).
narrative_ontology:affects_constraint(marriage_authority__communal_autonomy_reading, marriage_authority__federalist_millet_reading).
narrative_ontology:affects_constraint(marriage_authority__communal_autonomy_reading, marriage_authority__judicial_harmonization_reading).

% DUAL FORMULATION NOTE:
% The marriage_authority kernel decomposes into readings that locate normative authorship differently: community tradition (this story), democratic legislature, constitutional gender equality, deliberate consociational fragmentation, and judicial harmonization. Each is a separate constraint with its own Îµ; this entry is the communal-autonomy reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
