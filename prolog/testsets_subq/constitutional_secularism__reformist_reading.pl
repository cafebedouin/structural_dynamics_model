% ============================================================================
% CONSTRAINT STORY: constitutional_secularism__reformist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_constitutional_secularism__reformist_reading, []).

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
 *   constraint_id: constitutional_secularism__reformist_reading
 *   human_readable: Affirmative State Duty to Reform Oppressive Religious Practice
 *   domain: constitutional/political/religious-governance
 *
 * SUMMARY:
 *   A constitutional order in which the state claims not merely permission
 *   but an affirmative duty to eliminate religious practices that oppress
 *   marginalized members, and in which that duty supersedes claims of
 *   religious autonomy. The constraint is material, not abstract: statutes
 *   voiding discriminatory personal law, temple-entry rights for
 *   caste-excluded worshippers, criminal prohibition of untouchability,
 *   penalization of instant divorce, and court orders admitting women to
 *   shrines that had excluded them. Its authority is a fixed constitutional
 *   text read through a judicial tradition, and its operation is contested at
 *   every point: religious bodies litigate, legislatures reverse, courts
 *   review, and enforcement lags declarations by years. This story is a
 *   single reading of that arrangement with a single stable extractiveness:
 *   the state's reform power assessed by its own lights as a duty, and
 *   assessed structurally as an enforced transfer of jurisdiction.
 *
 * KEY AGENTS:
 *   - constitutional_reform_authority: agenda-setter (institutional/arbitrage) â declares, enforces, and accrues jurisdiction and temple administration
 *   - scheduled_castes_dalit_worshippers: primary beneficiary (powerless/constrained) â gains standing, receives slow and modest material delivery
 *   - women_under_personal_law: beneficiary and bearer (moderate/constrained) â gains rights unevenly, pays litigation and backlash
 *   - dissenters_within_religious_communities: beneficiary (moderate/identity_locked) â gains an outside forum, pays community sanction
 *   - religious_orthodox_clergy: primary bearer (organized/identity_locked) â loses jurisdiction, revenue, and doctrinal authority
 *   - religious_conservative_laity: bearer (moderate/constrained) â loses governance of practice, gains in other roles
 *   - minority_religious_institutions: bearer (organized/constrained) â subject to doctrinal reach, less exposed to state administration
 *   - apostates_and_excommunicants: excluded (powerless/constrained) â governed by a law they left, represented by no one
 *   - comparative_constitutional_scholars: analytical observer (analytical/analytical) â supplies the comparative record
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(constitutional_secularism__reformist_reading, 0.66).
domain_priors:suppression_score(constitutional_secularism__reformist_reading, 0.55).
domain_priors:theater_ratio(constitutional_secularism__reformist_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(constitutional_secularism__reformist_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(constitutional_secularism__reformist_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(constitutional_secularism__reformist_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(constitutional_secularism__reformist_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(constitutional_secularism__reformist_reading, resistance, 0.72).

% --- Constraint claim ---
narrative_ontology:constraint_claim(constitutional_secularism__reformist_reading, tangled_rope).
narrative_ontology:human_readable(constitutional_secularism__reformist_reading, "Affirmative State Duty to Reform Oppressive Religious Practice").
narrative_ontology:topic_domain(constitutional_secularism__reformist_reading, "constitutional/political/religious-governance").

domain_priors:requires_active_enforcement(constitutional_secularism__reformist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(constitutional_secularism__reformist_reading, 'ee32761b-0964-4aad-b7da-afeaf246ab1a').
narrative_ontology:cs_kernel_codification('ee32761b-0964-4aad-b7da-afeaf246ab1a', fixed_text).
narrative_ontology:cs_authority_grounding('ee32761b-0964-4aad-b7da-afeaf246ab1a', lineage).
narrative_ontology:cs_interpretation_layer_present('ee32761b-0964-4aad-b7da-afeaf246ab1a').
narrative_ontology:cs_reading_relation('ee32761b-0964-4aad-b7da-afeaf246ab1a', constitutional_secularism__strict_neutrality_reading, influences).
narrative_ontology:cs_reading_relation('ee32761b-0964-4aad-b7da-afeaf246ab1a', constitutional_secularism__principled_intervention_reading, coexists_with).
narrative_ontology:cs_axiom('ee32761b-0964-4aad-b7da-afeaf246ab1a', foundational, affirmative_state_duty_to_end_oppressive_practice).
narrative_ontology:cs_axiom_status(affirmative_state_duty_to_end_oppressive_practice, holdable).
narrative_ontology:cs_axiom_grounding('ee32761b-0964-4aad-b7da-afeaf246ab1a', affirmative_state_duty_to_end_oppressive_practice, deontological).
narrative_ontology:cs_axiom('ee32761b-0964-4aad-b7da-afeaf246ab1a', secondary, religious_autonomy_does_not_bar_equal_membership).
narrative_ontology:cs_axiom_status(religious_autonomy_does_not_bar_equal_membership, holdable).
narrative_ontology:cs_axiom_grounding('ee32761b-0964-4aad-b7da-afeaf246ab1a', religious_autonomy_does_not_bar_equal_membership, conventional).
narrative_ontology:cs_reference_frame('ee32761b-0964-4aad-b7da-afeaf246ab1a', transformative_equality_framework).
narrative_ontology:cs_drift_state('ee32761b-0964-4aad-b7da-afeaf246ab1a', post_sabarimala_review_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('ee32761b-0964-4aad-b7da-afeaf246ab1a', '').
narrative_ontology:cs_kernel_id(constitutional_secularism__reformist_reading, constitutional_secularism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(constitutional_secularism__reformist_reading, scheduled_castes_dalit_worshippers).
narrative_ontology:constraint_beneficiary(constitutional_secularism__reformist_reading, women_under_personal_law).
narrative_ontology:constraint_beneficiary(constitutional_secularism__reformist_reading, dissenters_within_religious_communities).
narrative_ontology:constraint_victim(constitutional_secularism__reformist_reading, religious_orthodox_clergy).
narrative_ontology:constraint_victim(constitutional_secularism__reformist_reading, religious_conservative_laity).
narrative_ontology:constraint_victim(constitutional_secularism__reformist_reading, minority_religious_institutions).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(constitutional_secularism__reformist_reading, women_under_personal_law).
narrative_ontology:constraint_vindicates(constitutional_secularism__reformist_reading, equal_citizenship_over_group_autonomy).
narrative_ontology:constraint_vindicates(constitutional_secularism__reformist_reading, intra_community_dissent_standing).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Courts and legislatures that void practices, order temple entry, and criminalize conduct. It chooses which community to act against, which instrument to use (constitutional challenge, penal statute, personal-law legislation), and how hard to enforce. It gains jurisdiction and, in the majority-community case, control of temple administration and revenue; it bears the legitimacy cost when enforcement fails or provokes backlash, and it depends on religious constituencies at the ballot. Its exit is the room it has to defer, remit, shift forum, or hand enforcement to another institution.
narrative_ontology:constraint_stakeholder(constitutional_secularism__reformist_reading, constitutional_reform_authority, agenda_setter,
    institutional, generational, arbitrage, national).

% Worshippers barred from sanctuaries and priestly office by caste. The reform power gives them standing to sue, statutory entry rights, and criminal protection. Their social and economic dependence on the same communities constrains exit: migrating, converting, or breaking from village ties is possible but expensive, and remedies arrive slowly. What they receive materially is modest; what they receive in standing is real.
narrative_ontology:constraint_stakeholder(constitutional_secularism__reformist_reading, scheduled_castes_dalit_worshippers, beneficiary,
    powerless, biographical, constrained, national).

% Bound in marriage, divorce, maintenance, and inheritance by community-specific law. Reform has reached them unevenly: majority-community statute has been rewritten repeatedly, other personal-law regimes far less. They receive maintenance and divorce rights and they pay in litigation, family rupture, and backlash. Exit is constrained: civil marriage is available to few, and leaving a religion changes which law governs them.
narrative_ontology:constraint_stakeholder(constitutional_secularism__reformist_reading, women_under_personal_law, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(constitutional_secularism__reformist_reading, women_under_personal_law, payer).

% Believers who contest a practice from inside the tradition. The reform power gives them an outside forum where internal authority is absolute, but using it marks them as disloyal. They cannot exit without abandoning the faith that defines them, so they stay and argue. Their gains are the most direct and their exposure to community sanction is the highest.
narrative_ontology:constraint_stakeholder(constitutional_secularism__reformist_reading, dissenters_within_religious_communities, beneficiary,
    moderate, biographical, identity_locked, local).

% Priests, jurists, and community authorities whose jurisdiction and standing are constituted by the practices being invalidated. They lose doctrinal authority, personal-law jurisdiction, and in the majority-community case control of endowments to state boards. They contest through litigation, political parties, and claims of minority rights. Their office is the religion, so exit is not an option; they can resist, negotiate, or reinterpret.
narrative_ontology:constraint_stakeholder(constitutional_secularism__reformist_reading, religious_orthodox_clergy, payer,
    organized, generational, identity_locked, national).

% Ordinary believers whose practices are voided by courts far away. Their material position barely moves; what moves is the sense that the tradition is theirs to govern. They can comply, evade, exit the religion at high social cost, or mobilize. Many of them gain from the same reform in other roles, as women or as workers, which is part of why their opposition is not simply self-interest.
narrative_ontology:constraint_stakeholder(constitutional_secularism__reformist_reading, religious_conservative_laity, payer,
    moderate, biographical, constrained, national).

% Religious bodies with separate personal-law systems and institution protections. The reform power's doctrinal reach applies to them, but they are far less exposed to state administration than majority institutions, whose temples are run by state boards. That asymmetry is one of the things they defend. Exit from the constitutional order is unavailable; they litigate, negotiate, and build political alliances.
narrative_ontology:constraint_stakeholder(constitutional_secularism__reformist_reading, minority_religious_institutions, payer,
    organized, generational, constrained, national).

% People who have left or been expelled from a community. In several personal-law regimes they remain governed by the law of the community they left, and neither the clergy nor the reform coalitions speak for them. They would argue for a voluntary civil law rather than a better religious law. They are not in the room.
narrative_ontology:constraint_stakeholder(constitutional_secularism__reformist_reading, apostates_and_excommunicants, excluded,
    powerless, biographical, constrained, national).

% Scholars who read this arrangement against other settlements of the same problem. They hold no stake in the outcome and collect nothing from it; they supply testimony and briefs that shape how the duty is framed, and they are the seat from which the whole structure is visible at once.
narrative_ontology:constraint_stakeholder(constitutional_secularism__reformist_reading, comparative_constitutional_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(constitutional_secularism__reformist_reading, constitutional_reform_authority).
narrative_ontology:fixing_cost_class(constitutional_secularism__reformist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides an outside authority for members of religious communities who cannot leave and cannot win an internal argument: the worshipper barred at the door, the woman bound by a law she did not consent to, the dissenter whose tradition's authorities claim to speak for her. Where community authority is absolute, the reform power is the mechanism that converts exit rights and equal standing into something enforceable.
% TRANSFER_FUNCTION: Moves jurisdiction over practice and personal status from community authorities to constitutional institutions, and standing from the community to its marginalized members. What moves is doctrinal authority, temple administration and revenue, control over marriage, divorce, maintenance, and inheritance. Clergy and elders lose; courts, legislatures, state temple boards, and the named beneficiaries gain.
% ABSENT_VOICES: Apostates and excommunicants, who remain governed by the law of communities they have left and are represented by neither clergy nor reform coalitions, and believers who oppose reform on theological grounds, who appear in the record only through their clergy's claim to represent them. The first would push toward voluntary civil law; the second would push toward the autonomy claim the reform supersedes.
% DISAPPEARANCE_RATIONALE: If the reform duty vanished, personal law would revert fully to community jurisdiction, temple entry would return to custom and trustees, untouchability statutes would lose their constitutional anchor, and the coalitions built around reform would realign. The dalit and women's seats would lose their only external forum; the clergy would recover jurisdiction they have spent decades litigating to regain. The rearrangement is institutional, not cosmic.
% FOUNDING_PROBLEM: The colonial settlement codified personal law along religious lines and delegated the religious sphere to community authority, while the constitution promised equal citizenship. The founding problem is that coexistence: a state bound to equality operating a legal order that enforced inequality through religious jurisdiction, aggravated by caste exclusion from worship.
% FOUNDING_PROBLEM_CORROBORATION: Religious bodies attest that the live problem is now state subordination of religion; reformist benches and marginalized-member litigants attest the original problem persists. Independent corroboration comes from outside both camps: historians of the colonial codification of personal law, law-commission consultations, sociological surveys of caste exclusion in worship, and comparative constitutional scholarship.
narrative_ontology:disappearance_verdict(constitutional_secularism__reformist_reading, world_rearranges).
narrative_ontology:founding_problem_status(constitutional_secularism__reformist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(constitutional_secularism__reformist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(constitutional_secularism__reformist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(constitutional_secularism__reformist_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(constitutional_secularism__reformist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(constitutional_secularism__reformist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(constitutional_secularism__reformist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.66: what the reform power takes from religious bodies is substantial and material, including jurisdiction over personal status, temple administration and revenue in the majority case, doctrinal authority, and criminal liability for conduct, but it is not total, because personal-law regimes survive, exemption arrangements persist, and enforcement is uneven. Suppression is 0.55: the coercion is real (courts can order, police can prosecute, and no community may exempt itself from the constitutional order) yet partial (evasion, non-implementation, negotiated exemptions, and conversion or emigration remain). Theater is 0.42: declarations outrun implementation, as in post-judgment shrine entry, while real delivery occurred in statutory reform and maintenance rights, so the arrangement is neither pure performance nor full function. Accessibility collapse is 0.55: for religious bodies the practice-alternatives close under an adverse order but reopen as evasion, forum-shopping, or exit; for the beneficiaries the reform reopens alternatives that had closed. Resistance is 0.72: liturgical, political, and litigated opposition is sustained and cross-community. The claimed type is tangled rope because the same machinery that protects members also transfers jurisdiction, and both functions are operative. The measurement grid is shared across all three tracked metrics at six points (0, 10, 25, 40, 55, 70, mapping 1950 to 2020), with the final point of each series equal to the corresponding base property.
 *
 * PERSPECTIVAL GAP:
 *   From the reform bench's seat the arrangement is coordination delivering equality; from the clergy's seat the identical machinery is expropriation of jurisdiction backed by police power; from the woman's seat it is a partial ally that also uses her as its justification; from the state's seat it is at once instrument and burden. These are not different descriptions of different things but the same structure seen from seats with opposed roles, which is what the engine's per-seat computation is for.
 *
 * DIRECTIONALITY LOGIC:
 *   The three beneficiary groups sit near the beneficiary end: scheduled-caste worshippers and women under personal law collect standing and protection, and dissenters collect an outside forum. The three payer groups sit near the target end: clergy and conservative laity lose jurisdiction and governance of practice, and minority institutions lose doctrinal room. The reform authority is the agenda-setter and the seat to which jurisdiction and revenue accrue, which places it near the beneficiary end, though its dependence on religious constituencies and its legitimacy costs keep it off the floor. The excluded apostate seat is a target of the personal-law order without being a party to the reform, and the scholar seat is analytical with no stake.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the reform duty is coordination or extraction. A reading that counted only the beneficiaries' gains would call it rope; a reading that counted only the religious bodies' losses would call it snare. Tangled rope holds both, because the same machinery protects members and transfers jurisdiction to the state, and no observable in the current record separates the two (see the state-capture omega). If the beneficiaries' material gains turned out to be symbolic while the state captured revenue and jurisdiction, the mandate would have outlived its function and the classification should move toward snare or piton; if enforcement were withdrawn and the protections held anyway, it should move toward rope.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its sibling readings located, and what would change structurally if a sibling were adopted?',
    'Compare the three readings of the constitutional_secularism kernel on one referent: the state''s authority over religious practice. They differ on the modal structure of that authority (duty versus permission versus abstention), not on the constitutional text.',
    'Under the strict neutrality reading the state''s authority over practice collapses and the beneficiary set empties; under the principled intervention reading the duty weakens to a permission, extractiveness falls, and agenda-setting shifts from courts toward legislatures. The authored extractiveness is invariant only within the reformist reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: this constraint is the reformist reading of the constitutional_secularism kernel.').

omega_variable(
    declaration_enforcement_gap,
    'Is the reform duty actually enforced against religious bodies, or is it largely declaratory?',
    'Implementation data: temple-entry compliance records, prosecution rates under untouchability statutes, post-judgment shrine entry, and enforcement of penal personal-law reform.',
    'If largely declaratory, theater rises toward the piton range and the extractiveness is symbolic rather than material; if genuinely enforced, the tangled rope reading of an enforced transfer holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(declaration_enforcement_gap, empirical, 'Whether the duty is enforced or merely declared.').

omega_variable(
    state_capture_of_temple_governance,
    'Does the reform power chiefly transfer jurisdiction and revenue to the state rather than to the marginalized members it names?',
    'Compare temple-board revenues against spending on access for excluded worshippers, and compare state administration of majority institutions with the institution protections available to minority ones.',
    'If state capture dominates, gain flow to the state is confirmed and the arrangement is extraction-flavored for religious bodies while beneficiaries receive standing rather than material gain; if gains reach the named beneficiaries materially, the coordination component dominates.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(state_capture_of_temple_governance, empirical, 'Whether the reform transfers authority to the state or to marginalized members.').

omega_variable(
    beneficiary_consent,
    'Do the declared beneficiary seats endorse the reform, or are they represented by courts and coalitions rather than speaking for themselves?',
    'Testimony records and survey data on women devotees'' and dalit movements'' positions on shrine entry and personal-law reform.',
    'If the beneficiaries contest the reform, their directionality moves from beneficiary toward symmetric or target and the coordination function weakens; if they endorse it, the beneficiary-end placement stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_consent, conceptual, 'Whether the beneficiaries are the authors of the reform or its objects.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(constitutional_secularism__reformist_reading, 0, 70).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cons_tr_t0, constitutional_secularism__reformist_reading, theater_ratio, 0, 0.28).
narrative_ontology:measurement(cons_tr_t10, constitutional_secularism__reformist_reading, theater_ratio, 10, 0.32).
narrative_ontology:measurement(cons_tr_t25, constitutional_secularism__reformist_reading, theater_ratio, 25, 0.36).
narrative_ontology:measurement(cons_tr_t40, constitutional_secularism__reformist_reading, theater_ratio, 40, 0.4).
narrative_ontology:measurement(cons_tr_t55, constitutional_secularism__reformist_reading, theater_ratio, 55, 0.44).
narrative_ontology:measurement(cons_tr_t70, constitutional_secularism__reformist_reading, theater_ratio, 70, 0.42).

% Extraction over time
narrative_ontology:measurement(cons_be_t0, constitutional_secularism__reformist_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(cons_be_t10, constitutional_secularism__reformist_reading, base_extractiveness, 10, 0.48).
narrative_ontology:measurement(cons_be_t25, constitutional_secularism__reformist_reading, base_extractiveness, 25, 0.52).
narrative_ontology:measurement(cons_be_t40, constitutional_secularism__reformist_reading, base_extractiveness, 40, 0.56).
narrative_ontology:measurement(cons_be_t55, constitutional_secularism__reformist_reading, base_extractiveness, 55, 0.61).
narrative_ontology:measurement(cons_be_t70, constitutional_secularism__reformist_reading, base_extractiveness, 70, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(cons_su_t0, constitutional_secularism__reformist_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(cons_su_t10, constitutional_secularism__reformist_reading, suppression_requirement, 10, 0.38).
narrative_ontology:measurement(cons_su_t25, constitutional_secularism__reformist_reading, suppression_requirement, 25, 0.42).
narrative_ontology:measurement(cons_su_t40, constitutional_secularism__reformist_reading, suppression_requirement, 40, 0.46).
narrative_ontology:measurement(cons_su_t55, constitutional_secularism__reformist_reading, suppression_requirement, 55, 0.5).
narrative_ontology:measurement(cons_su_t70, constitutional_secularism__reformist_reading, suppression_requirement, 70, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(constitutional_secularism__reformist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(constitutional_secularism__reformist_reading, constitutional_secularism__strict_neutrality_reading).
narrative_ontology:affects_constraint(constitutional_secularism__reformist_reading, constitutional_secularism__principled_intervention_reading).

% DUAL FORMULATION NOTE:
% The constitutional_secularism kernel decomposes into three structurally distinct constraints, each with its own extractiveness, beneficiary set, and authority grounding: reformist (affirmative duty), strict neutrality (abstention), and principled intervention (permission). They are linked as a family because they interpret the same text.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
