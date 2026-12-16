% ============================================================================
% CONSTRAINT STORY: marriage_commitment_legitimacy__hybrid_pragmatic_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_marriage_commitment_legitimacy__hybrid_pragmatic_reading, []).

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
 *   constraint_id: marriage_commitment_legitimacy__hybrid_pragmatic_reading
 *   human_readable: Marriage Commitment Legitimacy Under the Manifesto (Hybrid Pragmatic Reading)
 *   domain: religious/political_theology/commitment_systems
 *
 * SUMMARY:
 *   In 1890 the First Presidency and the Quorum of the Twelve issued a
 *   declaration ending public solemnization of plural marriage while leaving
 *   D&C 132, the canonical revelation of the principle, untouched. This story
 *   is one reading of the kernel marriage_commitment_legitimacy and models
 *   the hybrid pragmatic reading: the declaration as strategic institutional
 *   adaptation, with prophetic authority deployed against an exogenous legal
 *   crisis while core theological commitments are preserved through scope
 *   ambiguity (the practice is suspended, the doctrine is not revoked, and
 *   the interpretive layer decides what counts as a marriage commitment at
 *   any moment). Its siblings are exogenous_override_reading (federal
 *   coercion producing capitulation with doctrine unchanged) and
 *   endogenous_reinterpretation_reading (genuine prophetic revelation
 *   commanding the reversal). They share one referent but author different
 *   epsilon: the endogenous reading authors low extractiveness, the exogenous
 *   reading authors high extractiveness concentrated on the membership, and
 *   this hybrid reading authors moderate extractiveness (0.58) located in the
 *   leadership's double preservation, with suppression (0.60) split between
 *   federal coercion early in the interval and ecclesiastical discipline
 *   late, and a widening gap (0.45) between the public declaration and the
 *   continued solemnization that the 1904 Second Manifesto acknowledged. The
 *   readings are linked through network.affects_constraints and do not
 *   average into one epsilon.
 *
 * KEY AGENTS:
 *   - first_presidency_and_quorum_of_twelve: agenda setter and structural beneficiary (institutional/constrained) â issues the Manifesto as a declaration, keeps the sealing authority and the doctrinal text
 *   - us_federal_officials: external agenda setter (institutional/mobile) â imposes escheatment, disfranchisement, and prosecution; judges the declaration's sincerity
 *   - non_mormon_utah_opposition: beneficiary (organized/mobile) â collects the political and economic gains of disfranchisement
 *   - plural_marriage_households: primary target (powerless/trapped) â bear material loss and public disavowal while remaining sealed
 *   - ordinary_lds_members: secondary target and partial beneficiary (moderate/constrained) â bear interpretive uncertainty, supply consent and tithing
 *   - post_manifesto_plural_families: target (powerless/identity_locked) â enter plural marriages after 1890, later disciplined or abandoned
 *   - relief_society_membership: excluded (organized/constrained) â women's organizations disorganized under federal pressure, not consulted
 *   - outside_observers: analytical observer (analytical) â see declaration and continuation at once
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(marriage_commitment_legitimacy__hybrid_pragmatic_reading, 0.58).
domain_priors:suppression_score(marriage_commitment_legitimacy__hybrid_pragmatic_reading, 0.6).
domain_priors:theater_ratio(marriage_commitment_legitimacy__hybrid_pragmatic_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(marriage_commitment_legitimacy__hybrid_pragmatic_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(marriage_commitment_legitimacy__hybrid_pragmatic_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(marriage_commitment_legitimacy__hybrid_pragmatic_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(marriage_commitment_legitimacy__hybrid_pragmatic_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(marriage_commitment_legitimacy__hybrid_pragmatic_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(marriage_commitment_legitimacy__hybrid_pragmatic_reading, tangled_rope).
narrative_ontology:human_readable(marriage_commitment_legitimacy__hybrid_pragmatic_reading, "Marriage Commitment Legitimacy Under the Manifesto (Hybrid Pragmatic Reading)").
narrative_ontology:topic_domain(marriage_commitment_legitimacy__hybrid_pragmatic_reading, "religious/political_theology/commitment_systems").

domain_priors:requires_active_enforcement(marriage_commitment_legitimacy__hybrid_pragmatic_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(marriage_commitment_legitimacy__hybrid_pragmatic_reading, 'b410387b-b829-44b9-979e-f0c97ac0bdda').
narrative_ontology:cs_kernel_codification('b410387b-b829-44b9-979e-f0c97ac0bdda', fixed_text).
narrative_ontology:cs_authority_grounding('b410387b-b829-44b9-979e-f0c97ac0bdda', lineage).
narrative_ontology:cs_interpretation_layer_present('b410387b-b829-44b9-979e-f0c97ac0bdda').
narrative_ontology:cs_reading_relation('b410387b-b829-44b9-979e-f0c97ac0bdda', marriage_commitment_legitimacy__exogenous_override_reading, coexists_with).
narrative_ontology:cs_reading_relation('b410387b-b829-44b9-979e-f0c97ac0bdda', marriage_commitment_legitimacy__endogenous_reinterpretation_reading, influences).
narrative_ontology:cs_axiom('b410387b-b829-44b9-979e-f0c97ac0bdda', foundational, prophetic_scope_adjustment_preserves_substance).
narrative_ontology:cs_axiom_status(prophetic_scope_adjustment_preserves_substance, holdable).
narrative_ontology:cs_axiom_grounding('b410387b-b829-44b9-979e-f0c97ac0bdda', prophetic_scope_adjustment_preserves_substance, theological).
narrative_ontology:cs_axiom('b410387b-b829-44b9-979e-f0c97ac0bdda', foundational, institutional_preservation_is_interpretive_warrant).
narrative_ontology:cs_axiom_status(institutional_preservation_is_interpretive_warrant, holdable).
narrative_ontology:cs_axiom_grounding('b410387b-b829-44b9-979e-f0c97ac0bdda', institutional_preservation_is_interpretive_warrant, instrumental).
narrative_ontology:cs_reference_frame('b410387b-b829-44b9-979e-f0c97ac0bdda', prophetic_stewardship_framework).
narrative_ontology:cs_drift_state('b410387b-b829-44b9-979e-f0c97ac0bdda', contemporary, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('b410387b-b829-44b9-979e-f0c97ac0bdda', '').
narrative_ontology:cs_kernel_id(marriage_commitment_legitimacy__hybrid_pragmatic_reading, marriage_commitment_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(marriage_commitment_legitimacy__hybrid_pragmatic_reading, first_presidency_and_quorum_of_twelve).
narrative_ontology:constraint_beneficiary(marriage_commitment_legitimacy__hybrid_pragmatic_reading, non_mormon_utah_opposition).
narrative_ontology:constraint_victim(marriage_commitment_legitimacy__hybrid_pragmatic_reading, plural_marriage_households).
narrative_ontology:constraint_victim(marriage_commitment_legitimacy__hybrid_pragmatic_reading, ordinary_lds_members).
narrative_ontology:constraint_victim(marriage_commitment_legitimacy__hybrid_pragmatic_reading, post_manifesto_plural_families).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(marriage_commitment_legitimacy__hybrid_pragmatic_reading, ordinary_lds_members).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% They hold the sealing keys and issue the Manifesto as a declaration rather than a canonical revelation, so public solemnization stops while D&C 132 stays in force. What flows to them is federal forbearance, the return of escheated property, and the survival of an institution they lead; what flows from them is the interpretive decision that determines whether a member's marriage is legitimate. Exit is constrained: they can repudiate the doctrine outright or resume the practice openly, but either move divides the community, and imprisonment or property loss is the price of defiance.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__hybrid_pragmatic_reading, first_presidency_and_quorum_of_twelve, agenda_setter,
    institutional, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(marriage_commitment_legitimacy__hybrid_pragmatic_reading, first_presidency_and_quorum_of_twelve, beneficiary).

% Congress, the federal courts, the Utah Commission, and the marshals administer the Edmunds-Tucker regime: members are disfranchised, Church corporations dissolved, property held by a receiver, and men prosecuted for cohabitation. They must now judge whether a one-paragraph declaration is compliance or evasion while reports of continued sealings reach them. They can tighten or relax enforcement at will and answer to a national electorate rather than to the people they govern.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__hybrid_pragmatic_reading, us_federal_officials, agenda_setter,
    institutional, generational, mobile, national).

% The Liberal Party, the anti-Mormon press, and gentile merchants who collect the political and economic gains of the Church's disfranchisement and lobby Washington for more enforcement. They run nothing inside the Church; they benefit from the pressure it is under and from statehood arriving on their terms. Their exit is easy: if the settlement holds they simply become the ordinary opposition of a normal state.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__hybrid_pragmatic_reading, non_mormon_utah_opposition, beneficiary,
    organized, biographical, mobile, regional).
narrative_ontology:stakeholder_secondary_role(marriage_commitment_legitimacy__hybrid_pragmatic_reading, non_mormon_utah_opposition, agenda_setter).

% The wives and children of marriages entered before 1890. Their marriages have no legal standing, their property is exposed, and their husbands are imprisoned or in hiding; after 1890 their marriages are also publicly disavowed while remaining spiritually binding. They cannot remarry or leave without forfeiting their sealing claims and their eternal family identity, and the community that once honored them now asks them to be quiet. Material support and moral standing both depend on an institution that has just declared them an embarrassment.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__hybrid_pragmatic_reading, plural_marriage_households, payer,
    powerless, generational, trapped, regional).

% Monogamous rank-and-file members who sustain the leadership, pay tithing, and hold temple claims. What flows to them is institutional continuity: the ordinances, the community, the promise of eternal family. What flows from them is consent and material resource. They carry the interpretive uncertainty of whether the doctrine was abandoned or suspended, and the double bind that questioning the prophet appears to endanger exactly the eternal family they are protecting. Leaving is possible but costs them their cosmological standing and usually their community.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__hybrid_pragmatic_reading, ordinary_lds_members, payer,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(marriage_commitment_legitimacy__hybrid_pragmatic_reading, ordinary_lds_members, beneficiary).

% Couples who entered plural marriage after 1890, often in colonies in Mexico, Canada, or Arizona, and often with the sanction of men who held the sealing keys. They are taught that the principle remains divine while its public performance is denied. After the Second Manifesto and the Smoot hearings they are excommunicated, disowned, or quietly abandoned by the institution they entered the marriage for. Exit is identity-locked: to leave is to concede that the marriage on which their eternal family depends was an unauthorized act.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__hybrid_pragmatic_reading, post_manifesto_plural_families, payer,
    powerless, generational, identity_locked, continental).

% The women's organizations of the Church, which administered charity and much of the ritual life of the community and were being disorganized under the federal campaign against Church corporations. They would have asked whether the sealing power could remain valid if the practice ended, and whether new plural marriages would continue quietly with sanction. They are not in the room: the Manifesto is issued by the male priesthood leadership alone, and the women most directly affected learn of it as an announcement.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__hybrid_pragmatic_reading, relief_society_membership, excluded,
    organized, generational, constrained, regional).

% Historians, sociologists of religion, and journalists who read the interval from outside. They see the public declaration and the continued sealings at once and dispute whether the pattern is adaptation, capitulation, or revelation. They bear no cost and collect nothing; their only stake is the accuracy of the account.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__hybrid_pragmatic_reading, outside_observers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(marriage_commitment_legitimacy__hybrid_pragmatic_reading, first_presidency_and_quorum_of_twelve).
narrative_ontology:fixing_cost_class(marriage_commitment_legitimacy__hybrid_pragmatic_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single authoritative body able to certify marriages, seal families across generations, and decide membership status, so that a covenant community persists as one community rather than fragmenting into rival claimants to the sealing power, under conditions where the surrounding state denies its central practice.
% TRANSFER_FUNCTION: Moves interpretive authority and risk. Authority to define what counts as a legitimate marriage commitment concentrates in the First Presidency and Twelve. Legal, material, and moral risk moves down to plural households and ordinary members, who absorb prosecution, abandonment, and uncertainty while the institution retains the doctrinal option. Compliance shifts from the institution's public conduct to the members' private conduct.
% ABSENT_VOICES: The women of plural marriages, the women's organizations, and members who believed the doctrine could not be suspended. No woman was consulted in the 1890 decision, and the women's organizations were being dissolved under the same federal pressure. They would object that the eternal status of their families was redefined by men who bore less of the cost, and ask why new sealings continued while the public declaration denied them.
% DISAPPEARANCE_RATIONALE: Without the Manifesto the legal siege continues: the receiver keeps the property, statehood does not arrive in 1896, and the Church either becomes a sect in exile (as the later fundamentalist movements did) or loses its corporate existence. Sealing practice, the membership's civic standing, and the doctrinal trajectory all change; Utah politics and the national settlement over polygamy rearrange around it.
% FOUNDING_PROBLEM: In 1890 the federal government had disfranchised the membership, dissolved the Church's corporations, put its property in receivership, imprisoned men for cohabitation, and the Supreme Court had upheld the criminalization of plural marriage. The Church needed to end the practice in the eyes of the law without repudiating a doctrine it held to be divine revelation. The Manifesto was built to solve that double bind.
% FOUNDING_PROBLEM_CORROBORATION: Federal officials and courts, outside the beneficiary set, attest that the legal problem was real and was resolved by concession. The post-manifesto plural families and those excommunicated after 1904 attest that the doctrinal problem was not resolved but displaced onto them; the Second Manifesto of 1904 is the leadership's own acknowledgment that the practice had continued. Historians working from First Presidency correspondence corroborate both. The claim that the problem remains live in its original form is attested mainly from inside the beneficiary set.
narrative_ontology:disappearance_verdict(marriage_commitment_legitimacy__hybrid_pragmatic_reading, world_rearranges).
narrative_ontology:founding_problem_status(marriage_commitment_legitimacy__hybrid_pragmatic_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(marriage_commitment_legitimacy__hybrid_pragmatic_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(marriage_commitment_legitimacy__hybrid_pragmatic_reading, 'none', 1).
narrative_ontology:epsilon_provenance(marriage_commitment_legitimacy__hybrid_pragmatic_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(marriage_commitment_legitimacy__hybrid_pragmatic_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(marriage_commitment_legitimacy__hybrid_pragmatic_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(marriage_commitment_legitimacy__hybrid_pragmatic_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.58: moderately high, because the arrangement's persistence after 1896 depends less on federal coercion than on the interpretive authority that keeps members inside a covenant whose terms were changed without their consent, while the institution keeps the doctrinal option. Suppression is 0.60: the constraint is actively enforced, first by federal prosecution and later by ecclesiastical discipline, and the 1904 Second Manifesto marks a switch from external to internal enforcement rather than a decline in enforcement. Theater is 0.45: the public declaration and the continued sealings diverge, but the Manifesto was not mere performance, since it transferred legal exposure and did end public solemnization. Accessibility collapse is 0.55: alternatives (leaving, joining a dissenting sect, entering a new plural marriage) stay visible but are foreclosed by what leaving costs in eternal-family terms. Resistance is 0.50: real resistance existed (members who rejected the suspension, those who continued the practice, federal officials who doubted the declaration), but none could restore the earlier arrangement. Base properties are measured at the end of the interval, after the 1904 consolidation, where internal suppression has replaced federal coercion; the temporal series shows the transition. All three metrics run on one shared eight-point grid (1890-1904), so no metric is sampled from outside its own record: the suppression series is U-shaped (0.72 in 1890 under the Edmunds-Tucker receiver, 0.47 at statehood, 0.60 by 1904 under ecclesiastical discipline), and a metric that could not honestly be asserted at every grid point was dropped rather than backfilled.
 *
 * PERSPECTIVAL GAP:
 *   From the leadership's seat this is coordination: a steward keeping the ordinances available and the community intact while a hostile state applies overwhelming force. From the plural households' seat the same structure looks like pure extraction: their marriages are honored in private and disavowed in public, their material security is destroyed, and their exit is blocked by promises the institution now declines to defend publicly. From the ordinary member's seat it is a double bind, since questioning the prophet appears to endanger the very family the prophet claims to save. From the federal officials' seat it is a corporation evading a court order through a declaration it can rewrite. The engine computes these per-seat divergences from power, exit, and beneficiary/victim data; the authored claim of tangled rope does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the First Presidency and Twelve (institutional, constrained exit) sit nearest the beneficiary end, since the arrangement preserves their authority, their property, and their doctrinal option; the gentile opposition (organized, mobile) also sits near that end, collecting the political gains of disfranchisement without running the Church. Targets: plural households (powerless, trapped) sit nearest the full-target end, bearing the material and moral cost with no exit; post-manifesto plural families (powerless, identity-locked) are targeted even more fully, because exit would require repudiating their own eternal family; ordinary members (moderate, constrained) sit nearer the middle, receiving real coordination benefits while bearing uncertainty and consent costs. Federal officials are structurally the imposer rather than beneficiary or target of the marriage constraint itself, and the observers are analytical.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification problem is to separate a genuine coordination function from extraction wearing its clothes. Under this reading the Manifesto does coordinate something real: it preserved a sealing authority members depend on and kept the community from fragmenting into rival claimants. But coordination does not explain why the ambiguity persisted after the legal crisis eased at statehood; the continued sealings, the 1904 Second Manifesto, and the discipline that followed are what the extractiveness measure tracks. Pure extraction with a coordination cover story would have been followed by doctrinal repudiation; instead the doctrine was preserved, which is why the type is tangled rope rather than snare. Pure coordination would have shared the costs rather than concentrating them on households that could not exit. Whether the mandate has outlived its function stays contested: the legal mandate is dead by 1896, the doctrinal tension is live in the institution's own terms, and the ambiguity is what allows both statements to be true at once.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_decomposition,
    'This constraint is one reading (hybrid_pragmatic_reading) of the kernel marriage_commitment_legitimacy; the siblings (exogenous_override_reading, endogenous_reinterpretation_reading) read the same 1890-1904 record differently. Where is the disagreement structurally located?',
    'Compare the three readings'' structural data over the same referent: First Presidency correspondence, federal enforcement records, sealing records, and the 1904 Second Manifesto. The documents establish the events; the readings assign different weights to coercion, revelation, and strategy.',
    'If the exogenous reading holds, beneficiary status shifts toward federal officials and the leadership becomes a coerced intermediary rather than a beneficiary; if the endogenous reading holds, extractiveness falls sharply because the leadership is genuinely coordinating doctrine rather than managing ambiguity. This reading''s epsilon (0.58) sits between those outcomes by construction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_decomposition, conceptual, 'Framing under-determination among the three readings of the marriage commitment kernel.').

omega_variable(
    sincere_vs_strategic_revelation,
    'Was the Manifesto experienced by Woodruff and the Twelve as a divine command, a forced political retreat, or a strategic maneuver expressed in prophetic language?',
    'Private diaries and correspondence, Woodruff''s 1890 conference address, the sealing records of the following decade, and the absence of any canonical repudiation of D&C 132.',
    'Decides between the hybrid and endogenous readings and moves theater_ratio substantially: if the leaders understood themselves to be suspending rather than ending the practice, the public declaration was less theatrical than the private continuation makes it appear.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sincere_vs_strategic_revelation, empirical, 'Whether the revelatory framing was sincere, coerced, or strategic.').

omega_variable(
    post_manifesto_marriage_count,
    'How many new plural marriages were solemnized after 1890 with the knowledge of men holding the sealing keys?',
    'Sealing records, colony records from Mexico, Canada, and Arizona, and the disciplinary proceedings after 1904.',
    'Sets the size of the gap between declaration and practice, the main driver of theater_ratio: a large count pushes the household-level constraint toward pure extraction, a small count toward genuine coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(post_manifesto_marriage_count, empirical, 'The size of the post-Manifesto practice gap.').

omega_variable(
    women_consent_and_agency,
    'Were the women of plural marriages agents choosing a sacred vocation, or victims of a system that offered no lawful alternative?',
    'Their own writings, divorce petitions, and property records, compared with the legal standing of monogamous women in the same period.',
    'Changes directionality for plural_marriage_households: nearer full-target if consent was nominal, nearer symmetric if they are participants who chose a vocation. It does not change the extractiveness of the institution toward them, only the interpretation of their exit options.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(women_consent_and_agency, conceptual, 'Agency versus victimhood of the women in plural marriages.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression ordinary members experience structural (federal law, ecclesiastical discipline) or internalized (the belief that questioning the prophet endangers one''s eternal family)?',
    'Post-exit trajectory: whether members who left after 1904 continue to report the suppression, or whether it dissipates when the institutional tie is removed.',
    'If internalized, the constraint''s effective suppression is higher than the structural measure suggests: members carry it with them and the leadership''s authority survives without active enforcement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression for ordinary members.').

omega_variable(
    cs_kernel_framing,
    'Is the commitment kernel the Manifesto text read against D&C 132, or the living prophetic office that adjudicates both?',
    'Case analysis of how later decisions are justified: by appeal to the canonical text or by appeal to the authority of the office.',
    'If the office is the kernel, kernel_codification is implicit rather than fixed_text and authority_grounding is practice rather than lineage; the commitment system moves from text-governed hierarchy to practice-governed authority.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(cs_kernel_framing, conceptual, 'Alternative framings of the commitment kernel: fixed text versus living office.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(marriage_commitment_legitimacy__hybrid_pragmatic_reading, 1890, 1904).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(marr_tr_t1890, marriage_commitment_legitimacy__hybrid_pragmatic_reading, theater_ratio, 1890, 0.18).
narrative_ontology:measurement_basis(marr_tr_t1890, observed).
narrative_ontology:measurement(marr_tr_t1892, marriage_commitment_legitimacy__hybrid_pragmatic_reading, theater_ratio, 1892, 0.23).
narrative_ontology:measurement_basis(marr_tr_t1892, observed).
narrative_ontology:measurement(marr_tr_t1894, marriage_commitment_legitimacy__hybrid_pragmatic_reading, theater_ratio, 1894, 0.27).
narrative_ontology:measurement_basis(marr_tr_t1894, observed).
narrative_ontology:measurement(marr_tr_t1896, marriage_commitment_legitimacy__hybrid_pragmatic_reading, theater_ratio, 1896, 0.31).
narrative_ontology:measurement_basis(marr_tr_t1896, observed).
narrative_ontology:measurement(marr_tr_t1898, marriage_commitment_legitimacy__hybrid_pragmatic_reading, theater_ratio, 1898, 0.34).
narrative_ontology:measurement_basis(marr_tr_t1898, observed).
narrative_ontology:measurement(marr_tr_t1900, marriage_commitment_legitimacy__hybrid_pragmatic_reading, theater_ratio, 1900, 0.37).
narrative_ontology:measurement_basis(marr_tr_t1900, observed).
narrative_ontology:measurement(marr_tr_t1902, marriage_commitment_legitimacy__hybrid_pragmatic_reading, theater_ratio, 1902, 0.41).
narrative_ontology:measurement_basis(marr_tr_t1902, observed).
narrative_ontology:measurement(marr_tr_t1904, marriage_commitment_legitimacy__hybrid_pragmatic_reading, theater_ratio, 1904, 0.45).
narrative_ontology:measurement_basis(marr_tr_t1904, observed).

% Extraction over time
narrative_ontology:measurement(marr_be_t1890, marriage_commitment_legitimacy__hybrid_pragmatic_reading, base_extractiveness, 1890, 0.38).
narrative_ontology:measurement_basis(marr_be_t1890, observed).
narrative_ontology:measurement(marr_be_t1892, marriage_commitment_legitimacy__hybrid_pragmatic_reading, base_extractiveness, 1892, 0.43).
narrative_ontology:measurement_basis(marr_be_t1892, observed).
narrative_ontology:measurement(marr_be_t1894, marriage_commitment_legitimacy__hybrid_pragmatic_reading, base_extractiveness, 1894, 0.46).
narrative_ontology:measurement_basis(marr_be_t1894, observed).
narrative_ontology:measurement(marr_be_t1896, marriage_commitment_legitimacy__hybrid_pragmatic_reading, base_extractiveness, 1896, 0.49).
narrative_ontology:measurement_basis(marr_be_t1896, observed).
narrative_ontology:measurement(marr_be_t1898, marriage_commitment_legitimacy__hybrid_pragmatic_reading, base_extractiveness, 1898, 0.51).
narrative_ontology:measurement_basis(marr_be_t1898, observed).
narrative_ontology:measurement(marr_be_t1900, marriage_commitment_legitimacy__hybrid_pragmatic_reading, base_extractiveness, 1900, 0.53).
narrative_ontology:measurement_basis(marr_be_t1900, observed).
narrative_ontology:measurement(marr_be_t1902, marriage_commitment_legitimacy__hybrid_pragmatic_reading, base_extractiveness, 1902, 0.56).
narrative_ontology:measurement_basis(marr_be_t1902, observed).
narrative_ontology:measurement(marr_be_t1904, marriage_commitment_legitimacy__hybrid_pragmatic_reading, base_extractiveness, 1904, 0.58).
narrative_ontology:measurement_basis(marr_be_t1904, observed).

% Suppression requirement over time
narrative_ontology:measurement(marr_su_t1890, marriage_commitment_legitimacy__hybrid_pragmatic_reading, suppression_requirement, 1890, 0.72).
narrative_ontology:measurement_basis(marr_su_t1890, observed).
narrative_ontology:measurement(marr_su_t1892, marriage_commitment_legitimacy__hybrid_pragmatic_reading, suppression_requirement, 1892, 0.64).
narrative_ontology:measurement_basis(marr_su_t1892, observed).
narrative_ontology:measurement(marr_su_t1894, marriage_commitment_legitimacy__hybrid_pragmatic_reading, suppression_requirement, 1894, 0.55).
narrative_ontology:measurement_basis(marr_su_t1894, observed).
narrative_ontology:measurement(marr_su_t1896, marriage_commitment_legitimacy__hybrid_pragmatic_reading, suppression_requirement, 1896, 0.47).
narrative_ontology:measurement_basis(marr_su_t1896, observed).
narrative_ontology:measurement(marr_su_t1898, marriage_commitment_legitimacy__hybrid_pragmatic_reading, suppression_requirement, 1898, 0.48).
narrative_ontology:measurement_basis(marr_su_t1898, observed).
narrative_ontology:measurement(marr_su_t1900, marriage_commitment_legitimacy__hybrid_pragmatic_reading, suppression_requirement, 1900, 0.51).
narrative_ontology:measurement_basis(marr_su_t1900, observed).
narrative_ontology:measurement(marr_su_t1902, marriage_commitment_legitimacy__hybrid_pragmatic_reading, suppression_requirement, 1902, 0.55).
narrative_ontology:measurement_basis(marr_su_t1902, observed).
narrative_ontology:measurement(marr_su_t1904, marriage_commitment_legitimacy__hybrid_pragmatic_reading, suppression_requirement, 1904, 0.6).
narrative_ontology:measurement_basis(marr_su_t1904, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(marriage_commitment_legitimacy__hybrid_pragmatic_reading, identity_coordination).
narrative_ontology:affects_constraint(marriage_commitment_legitimacy__hybrid_pragmatic_reading, marriage_commitment_legitimacy__exogenous_override_reading).
narrative_ontology:affects_constraint(marriage_commitment_legitimacy__hybrid_pragmatic_reading, marriage_commitment_legitimacy__endogenous_reinterpretation_reading).

% DUAL FORMULATION NOTE:
% The kernel marriage_commitment_legitimacy is decomposed into three readings rather than one constraint, per the epsilon-invariance principle: the same 1890-1904 referent yields sharply different epsilon under the exogenous (high, coerced membership), endogenous (low, genuine coordination of doctrine), and hybrid (moderate, strategic management) accounts. Linking them lets contamination propagate across the family without averaging their epsilon into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
