% ============================================================================
% CONSTRAINT STORY: copyright_constitutional_mandate__judicial_ambiguity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_copyright_constitutional_mandate__judicial_ambiguity_reading, []).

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
    narrative_ontology:stakeholder_non_agent/2,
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
 *   constraint_id: copyright_constitutional_mandate__judicial_ambiguity_reading
 *   human_readable: Judicial Deference to Congressional Calibration of Copyright Duration
 *   domain: intellectual_property/constitutional_law/political_economy
 *
 * SUMMARY:
 *   The Copyright Clause authorizes Congress to secure exclusive rights 'for
 *   limited Times.' Congress has extended the maximum term at nearly every
 *   major revision: 28 years in 1790, 42 in 1831, 56 in 1909, life-plus-50 in
 *   1976, life-plus-70 (and 95/120 years for works made for hire) in 1998. In
 *   Eldred v. Ashcroft (2003) the Supreme Court upheld the 1998 extension,
 *   holding that 'limited Times' requires only a finite term and that
 *   duration choices get rational-basis review; Golan v. Holder (2012)
 *   extended the same deference to restoration of foreign copyrights. This
 *   reading takes the kernel to be exactly that settlement: term length is a
 *   zone of legislative discretion, the constitutional limit is formal rather
 *   than calibrated, and courts decline to measure it against the
 *   promotion-of-progress purpose. The constraint is the deference doctrine
 *   and the institutional arrangement it stabilizes, in which Congress sets
 *   duration, courts ratify, and extension proceeds without constitutional
 *   consequence. Extraction rises with the term's reach relative to the
 *   public domain, suppression rises as the doctrinal alternative closes, and
 *   theater rises as 'limited Times' analysis becomes increasingly ritual.
 *
 * KEY AGENTS:
 *   - copyright_holding_industries: Primary beneficiary (powerful/mobile) - collects extended-term rents
 *   - author_estates: Secondary beneficiary (powerful/mobile) - collects posthumous royalties
 *   - congress: Agenda setter and institutional beneficiary (institutional/mobile) - sets term length
 *   - federal_courts: Agenda setter (institutional/constrained) - applies rational-basis review
 *   - follow_on_creators: Primary target (moderate/constrained) - bears clearance and licensing costs
 *   - libraries_and_archives: Target (organized/constrained) - bears preservation and digitization costs
 *   - copyright_consumers: Diffuse target (organized/constrained) - pays monopoly prices
 *   - public_domain_advocates: Excluded (organized/constrained) - argues for the commons without bargaining power
 *   - constitutional_fixity: Non-agent casualty (analytical/analytical) - the principle that bears the cost and cannot speak
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(copyright_constitutional_mandate__judicial_ambiguity_reading, 0.38).
domain_priors:suppression_score(copyright_constitutional_mandate__judicial_ambiguity_reading, 0.55).
domain_priors:theater_ratio(copyright_constitutional_mandate__judicial_ambiguity_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(copyright_constitutional_mandate__judicial_ambiguity_reading, extractiveness, 0.38).
narrative_ontology:constraint_metric(copyright_constitutional_mandate__judicial_ambiguity_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(copyright_constitutional_mandate__judicial_ambiguity_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(copyright_constitutional_mandate__judicial_ambiguity_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(copyright_constitutional_mandate__judicial_ambiguity_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(copyright_constitutional_mandate__judicial_ambiguity_reading, tangled_rope).
narrative_ontology:human_readable(copyright_constitutional_mandate__judicial_ambiguity_reading, "Judicial Deference to Congressional Calibration of Copyright Duration").
narrative_ontology:topic_domain(copyright_constitutional_mandate__judicial_ambiguity_reading, "intellectual_property/constitutional_law/political_economy").

domain_priors:requires_active_enforcement(copyright_constitutional_mandate__judicial_ambiguity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(copyright_constitutional_mandate__judicial_ambiguity_reading, '484aa1ad-b5a6-4f20-bed4-0ead18530606').
narrative_ontology:cs_kernel_codification('484aa1ad-b5a6-4f20-bed4-0ead18530606', fixed_text).
narrative_ontology:cs_authority_grounding('484aa1ad-b5a6-4f20-bed4-0ead18530606', practice).
narrative_ontology:cs_interpretation_layer_present('484aa1ad-b5a6-4f20-bed4-0ead18530606').
narrative_ontology:cs_reading_relation('484aa1ad-b5a6-4f20-bed4-0ead18530606', copyright_constitutional_mandate__public_scaffold_reading, coexists_with).
narrative_ontology:cs_reading_relation('484aa1ad-b5a6-4f20-bed4-0ead18530606', copyright_constitutional_mandate__corporate_enclosure_reading, influences).
narrative_ontology:cs_axiom('484aa1ad-b5a6-4f20-bed4-0ead18530606', foundational, duration_is_a_policy_question_committed_to_congress).
narrative_ontology:cs_axiom_status(duration_is_a_policy_question_committed_to_congress, holdable).
narrative_ontology:cs_axiom_grounding('484aa1ad-b5a6-4f20-bed4-0ead18530606', duration_is_a_policy_question_committed_to_congress, conventional).
narrative_ontology:cs_axiom('484aa1ad-b5a6-4f20-bed4-0ead18530606', foundational, limited_times_is_satisfied_by_formal_finitude).
narrative_ontology:cs_axiom_status(limited_times_is_satisfied_by_formal_finitude, holdable).
narrative_ontology:cs_axiom_grounding('484aa1ad-b5a6-4f20-bed4-0ead18530606', limited_times_is_satisfied_by_formal_finitude, conventional).
narrative_ontology:cs_reference_frame('484aa1ad-b5a6-4f20-bed4-0ead18530606', limited_times_as_formal_constraint).
narrative_ontology:cs_drift_state('484aa1ad-b5a6-4f20-bed4-0ead18530606', post_eldred_golan_consolidation, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('484aa1ad-b5a6-4f20-bed4-0ead18530606', '').
narrative_ontology:cs_kernel_id(copyright_constitutional_mandate__judicial_ambiguity_reading, copyright_constitutional_mandate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(copyright_constitutional_mandate__judicial_ambiguity_reading, copyright_holding_industries).
narrative_ontology:constraint_beneficiary(copyright_constitutional_mandate__judicial_ambiguity_reading, author_estates).
narrative_ontology:constraint_beneficiary(copyright_constitutional_mandate__judicial_ambiguity_reading, congress).
narrative_ontology:constraint_victim(copyright_constitutional_mandate__judicial_ambiguity_reading, follow_on_creators).
narrative_ontology:constraint_victim(copyright_constitutional_mandate__judicial_ambiguity_reading, libraries_and_archives).
narrative_ontology:constraint_victim(copyright_constitutional_mandate__judicial_ambiguity_reading, copyright_consumers).
narrative_ontology:constraint_vindicates(copyright_constitutional_mandate__judicial_ambiguity_reading, legislative_supremacy_over_copyright_duration).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Owns most commercially valuable in-copyright works: film studios, music labels, publishers, and software firms. Under judicial deference their principal legal risk is not constitutional invalidation of the term but legislative reversal, so they invest in lobbying and treaty lock-in rather than in litigating the clause. Extended terms flow to them as durable rents, and their exit is easy: they can license across jurisdictions, relocate production, and diversify into new media.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__judicial_ambiguity_reading, copyright_holding_industries, beneficiary,
    powerful, generational, mobile, global).

% Heirs, foundations, and literary estates that collect royalties for decades after an author's death under life-plus-70. They are the human face of term extension in public argument, with concentrated financial stakes and little operational role. Their exit is mobile: rights can be sold, licensed, or abandoned, and they can choose where to administer the estate.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__judicial_ambiguity_reading, author_estates, beneficiary,
    powerful, generational, mobile, national).

% Sets the term, ratifies treaty-driven extensions, and distributes the rents among constituencies through the copyright statutes. Deference gives it the final say over the duration limit, with no constitutional consequence for extension and continuing support from rights holders. It is not bound to act: it can always decline to legislate, which is why its position is mobile relative to the other seats.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__judicial_ambiguity_reading, congress, agenda_setter,
    institutional, civilizational, mobile, national).
narrative_ontology:stakeholder_secondary_role(copyright_constitutional_mandate__judicial_ambiguity_reading, congress, beneficiary).

% Hear duration challenges, apply rational-basis review, and have twice ratified extension (Eldred 2003, Golan 2012). They do the interpretive work that turns 'limited Times' from an operative limit into a formal one. Their exit from the doctrine is constrained by their own precedent and by separation-of-powers norms, though the Supreme Court could revisit the question.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__judicial_ambiguity_reading, federal_courts, agenda_setter,
    institutional, civilizational, constrained, national).

% Writers, musicians, filmmakers, and developers who build on prior works. They must license, wait, or design around long-lived rights; orphan works are effectively unusable and clearance costs fall on them. They also hold copyrights in their own work, but the term asymmetry favors established catalogues. Exit is constrained: they cannot opt out of the system they work within.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__judicial_ambiguity_reading, follow_on_creators, payer,
    moderate, biographical, constrained, global).

% Preserve, lend, and digitize works whose rights holders are unknown or unfindable. Term length blocks large-scale digitization and preservation copying, and compliance costs and litigation risk fall on them. They can act only within exceptions Congress grants, so their exit is constrained.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__judicial_ambiguity_reading, libraries_and_archives, payer,
    organized, generational, constrained, national).

% The general public, which pays monopoly prices, faces restricted access, and inherits a smaller public domain with each extension. Diffuse and unorganized relative to rights holders, consumers appear in the process mainly through consumer groups and public-domain advocates. They cannot exit the copyright system.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__judicial_ambiguity_reading, copyright_consumers, payer,
    organized, biographical, constrained, global).

% Scholars, librarians, archivists, and digital-commons organizations arguing for a robust public domain. They can comment and litigate, but their constitutional claims were made and rejected in Eldred, and they carry little bargaining power. They would object that each extension takes from the commons, but they are not part of the legislative bargain that sets terms.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__judicial_ambiguity_reading, public_domain_advocates, excluded,
    organized, generational, constrained, national).

% A principle rather than an actor: the claim that the duration limit is a binding constraint on legislative drift. It appears in the room only as text and as dissent; it has no seat, no constituency, and no litigation capacity once the courts have ruled. Its situation is the structural point of the story: what bears the cost cannot speak. Declared as a non-agent so it never feeds directionality.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__judicial_ambiguity_reading, constitutional_fixity, excluded,
    analytical, civilizational, analytical, universal).
narrative_ontology:stakeholder_non_agent(copyright_constitutional_mandate__judicial_ambiguity_reading, constitutional_fixity).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(copyright_constitutional_mandate__judicial_ambiguity_reading, copyright_holding_industries).
narrative_ontology:fixing_cost_class(copyright_constitutional_mandate__judicial_ambiguity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates the duration-calibration question to the institution with policy capacity and electoral accountability, giving Congress a workable copyright system, courts a manageable standard of review, and rights holders and licensees a predictable term baseline; it also avoids case-by-case judicial line-drawing about how long is too long.
% TRANSFER_FUNCTION: Moves durable monopoly rents from the general public, follow-on creators, and cultural institutions to copyright holders and estates (with Congress as institutional intermediary collecting discretion and political support), by making the constitutional duration limit unenforceable while preserving its formal language.
% ABSENT_VOICES: Future creators and the public domain itself have no seat in the litigation or the legislative bargain; consumers are represented only diffusely; constitutional-fixity arguments have been heard and rejected (Eldred), leaving their holders without a forum. Public-domain advocates are the nearest present proxy and are structurally outmatched.
% DISAPPEARANCE_RATIONALE: If judicial deference disappeared overnight and courts began enforcing a substantive duration limit, the 1998 extension and foreign-work restoration would be constitutionally exposed, licensing markets would reprice long-lived catalogues, rights holders would lose a substantial portion of their rent horizon, and Congress would lose its freedom to ratchet. Litigation over existing terms would proliferate and the balance between the public domain and private catalogues would shift. The world would rearrange around a newly operative constitutional constraint.
% FOUNDING_PROBLEM: How to keep exclusive rights genuinely limited in time without making unelected judges the arbiters of copyright policy; the clause both authorizes monopoly and bounds it, and the founding problem is where the bound is enforced.
% FOUNDING_PROBLEM_CORROBORATION: Congress and the courts attest that duration is a live policy question they are calibrated to answer (the Eldred majority and the CTEA legislative record). Rights-holder industries attest that long terms are necessary to the founding problem's solution. From outside the beneficiary set, the Breyer and Stevens dissents in Eldred, public-domain advocates, and independent economic scholarship attest that the founding problem of preventing de facto perpetuity is dead as a judicial constraint; no external source corroborates that judicial enforcement currently protects the limit.
narrative_ontology:disappearance_verdict(copyright_constitutional_mandate__judicial_ambiguity_reading, world_rearranges).
narrative_ontology:founding_problem_status(copyright_constitutional_mandate__judicial_ambiguity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(copyright_constitutional_mandate__judicial_ambiguity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(copyright_constitutional_mandate__judicial_ambiguity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(copyright_constitutional_mandate__judicial_ambiguity_reading, 0.38, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(copyright_constitutional_mandate__judicial_ambiguity_reading_tests).
:- end_tests(copyright_constitutional_mandate__judicial_ambiguity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   claimed_type is tangled_rope: the doctrine performs genuine coordination (it assigns a policy-laden question to the institution with expertise and electoral accountability, avoids ad hoc judicial line-drawing, and supplies a predictable duration baseline for licensing), and through the same structure it transfers durable rents and forecloses the textual remedy. extractiveness 0.38 at interval end is moderate: copyright does deliver real supply and access for most works, while extension concentrates gains on the small share of catalogues with durable commercial value. suppression 0.55 is doctrinal rather than physical: after Eldred a challenger's remaining routes (fair use, First Amendment carve-outs, legislative repeal) do not reach term length. theater_ratio 0.45: the Court still performs textual analysis of 'limited Times', but no term has ever been held too long. The temporal series runs on one shared grid (1790, 1831, 1909, 1976, 1998, 2003, 2012, 2026) so every tracked metric is authored at every examined point; the 1998-2003 step is where legislative drift became constitutional settlement. accessibility_collapse 0.60 and resistance 0.45 record that alternatives are substantially though not totally closed, and that dissenting judges, scholars, and public-domain advocates still contest the doctrine.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seats the arrangement reads as ordinary allocation: Congress calibrates, courts review for rationality, rights holders rely on stable terms. From the payer seats the same structure reads as a ratchet: each generation's public domain is transferred to a shrinking set of rights holders in a forum where the transfer cannot be contested. The engine computes this from structural data rather than prose: congress and rights holders sit toward the beneficiary pole (low d), while follow-on creators, libraries, and consumers sit toward the target pole (high d) with constrained exits. constitutional_fixity has no computable directionality because it is not an agent; its absence from the derivation is itself the measurement of what the doctrine excludes.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: copyright_holding_industries, author_estates, and congress. The first two hold concentrated rents and mobile exit (license, relocate, diversify), so their derived d sits near the beneficiary end. Congress benefits institutionally (discretion, donor support) but remains an agenda setter, so its directionality is only partly subsidized. Victims: follow_on_creators, libraries_and_archives, and copyright_consumers. None can exit the copyright system; clearance costs, preservation limits, and monopoly prices are unavoidable, so constrained exit pushes their d toward the target end and amplifies effective extraction. public_domain_advocates and constitutional_fixity have no formal seat: exclusion lowers effective resistance without changing any beneficiary's d.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is coordination (rope) with overhead versus pure extraction (snare) in constitutional costume versus the hybrid (tangled_rope). A pure-rope reading takes the separation-of-powers justification at face value and misses that the same doctrine reliably transfers rents and forecloses the remedy that would check the transfer. A pure-snare reading misses that someone is genuinely coordinated: Congress gets a workable policy domain, licensing markets get predictable terms, and courts avoid an unprincipled line-drawing exercise. The tangled-rope classification keeps both facts separate: coordination function (stable duration baseline, allocation of policy authority) and asymmetric extraction (public domain to rights holders, with Congress as intermediary). The mandatrophy element is the doctrine's possible survival past its function: if 'limited Times' constrains nothing, rational-basis analysis continues by inertia while its founding problem is dead. The R5 interview records that possibility as contested, and the receipt surface (gain_flow captured, fixing_cost prohibitive) is why this is maintained extraction rather than an inert piton.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'This story is one reading (judicial_ambiguity_reading) of the copyright_constitutional_mandate kernel; would a sibling reading assign a different beneficiary structure or epsilon to the same Copyright Clause?',
    'Compare the sibling readings'' stories of the same kernel: public_scaffold_reading locates the limit in the public-domain purpose, corporate_enclosure_reading locates it in a property guarantee for maximal extension, and this reading locates it in legislative discretion. Each names different beneficiaries and victims.',
    'If the readings converge, the kernel is not genuinely contested and the per-reading decomposition collapses; if they diverge (as expected), this story''s epsilon is valid only for this reading and family linkage is required.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'One reading of a contested kernel; sibling readings would restructure beneficiaries.').

omega_variable(
    deference_versus_abdication,
    'Is rational-basis deference a genuine allocation of a policy question to the legislature, or an abdication that leaves the ''limited Times'' limit unenforced in practice?',
    'Test whether any finite term, however long, would be invalidated; compare the Court''s enforcement of other enumerated-power limits and its First Amendment copyright carve-outs; examine the internal reasoning of Eldred''s ''limited Times'' analysis.',
    'If abdication, effective extraction is higher than authored and the constraint moves toward the snare end; if genuine allocation, the coordination component is larger and tangled_rope is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(deference_versus_abdication, conceptual, 'Whether deference is coordination or abdication.').

omega_variable(
    ratchet_causality,
    'Does judicial deference cause term extension, or does it merely ratify extensions driven independently by legislative capture?',
    'Counterfactual legal history: instances where duration legislation was challenged, delayed, or modified under judicial pressure; comparison with jurisdictions whose courts review duration limits; analysis of lobbying expenditure around extension cycles.',
    'If causal, the authored extraction is attributable to this constraint; if merely ratifying, this constraint is a coordination layer over extraction located elsewhere and its own epsilon is lower.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(ratchet_causality, empirical, 'Causal direction between deference and term extension.').

omega_variable(
    beneficiary_location,
    'Do the durable gains of deference accrue primarily to private rights holders or to Congress''s institutional authority?',
    'Compare the economic value of extended terms captured by rights holders against the institutional and donor benefits accruing to legislators; trace which parties fund the defense of the doctrine.',
    'If private rights holders capture the gains, gain_flow names them and congress remains an intermediary; if congressional authority is the primary recipient, the beneficiary structure shifts and congress''s directionality moves further toward the beneficiary end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_location, empirical, 'Where the extraction actually lands.').

omega_variable(
    kernel_location_text_or_doctrine,
    'Is the kernel the Copyright Clause''s text (''limited Times'') or the judicial settlement of what that text means? The cs_structure fields could be populated either way: fixed_text/lineage for the clause, or practice/practice for the deference doctrine.',
    'Compare how each framing classifies: a text-centered framing treats the Court''s rational-basis holding as drift away from the kernel; a doctrine-centered framing treats it as the kernel''s authoritative content. The authored reading uses fixed_text for the clause but practice for the authority because the interpretive authority is the institutional practice of deference, not a chain of original-meaning transmission.',
    'If the text framing is correct, authority_grounding should be lineage and drift_state direction should read as authority_erosion or axiom_overriding against an operative limit; if the doctrine framing is correct, practice grounding and the authored drift are right. The CS pattern classification changes across the two framings.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_location_text_or_doctrine, conceptual, 'Whether the kernel is the clause text or the judicial settlement.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(copyright_constitutional_mandate__judicial_ambiguity_reading, 1790, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(copy_tr_t1790, copyright_constitutional_mandate__judicial_ambiguity_reading, theater_ratio, 1790, 0.04).
narrative_ontology:measurement(copy_tr_t1831, copyright_constitutional_mandate__judicial_ambiguity_reading, theater_ratio, 1831, 0.05).
narrative_ontology:measurement(copy_tr_t1909, copyright_constitutional_mandate__judicial_ambiguity_reading, theater_ratio, 1909, 0.08).
narrative_ontology:measurement(copy_tr_t1976, copyright_constitutional_mandate__judicial_ambiguity_reading, theater_ratio, 1976, 0.16).
narrative_ontology:measurement(copy_tr_t1998, copyright_constitutional_mandate__judicial_ambiguity_reading, theater_ratio, 1998, 0.26).
narrative_ontology:measurement(copy_tr_t2003, copyright_constitutional_mandate__judicial_ambiguity_reading, theater_ratio, 2003, 0.38).
narrative_ontology:measurement(copy_tr_t2012, copyright_constitutional_mandate__judicial_ambiguity_reading, theater_ratio, 2012, 0.41).
narrative_ontology:measurement(copy_tr_t2026, copyright_constitutional_mandate__judicial_ambiguity_reading, theater_ratio, 2026, 0.45).

% Extraction over time
narrative_ontology:measurement(copy_be_t1790, copyright_constitutional_mandate__judicial_ambiguity_reading, base_extractiveness, 1790, 0.08).
narrative_ontology:measurement(copy_be_t1831, copyright_constitutional_mandate__judicial_ambiguity_reading, base_extractiveness, 1831, 0.1).
narrative_ontology:measurement(copy_be_t1909, copyright_constitutional_mandate__judicial_ambiguity_reading, base_extractiveness, 1909, 0.14).
narrative_ontology:measurement(copy_be_t1976, copyright_constitutional_mandate__judicial_ambiguity_reading, base_extractiveness, 1976, 0.22).
narrative_ontology:measurement(copy_be_t1998, copyright_constitutional_mandate__judicial_ambiguity_reading, base_extractiveness, 1998, 0.3).
narrative_ontology:measurement(copy_be_t2003, copyright_constitutional_mandate__judicial_ambiguity_reading, base_extractiveness, 2003, 0.33).
narrative_ontology:measurement(copy_be_t2012, copyright_constitutional_mandate__judicial_ambiguity_reading, base_extractiveness, 2012, 0.36).
narrative_ontology:measurement(copy_be_t2026, copyright_constitutional_mandate__judicial_ambiguity_reading, base_extractiveness, 2026, 0.38).

% Suppression requirement over time
narrative_ontology:measurement(copy_su_t1790, copyright_constitutional_mandate__judicial_ambiguity_reading, suppression_requirement, 1790, 0.03).
narrative_ontology:measurement(copy_su_t1831, copyright_constitutional_mandate__judicial_ambiguity_reading, suppression_requirement, 1831, 0.04).
narrative_ontology:measurement(copy_su_t1909, copyright_constitutional_mandate__judicial_ambiguity_reading, suppression_requirement, 1909, 0.08).
narrative_ontology:measurement(copy_su_t1976, copyright_constitutional_mandate__judicial_ambiguity_reading, suppression_requirement, 1976, 0.16).
narrative_ontology:measurement(copy_su_t1998, copyright_constitutional_mandate__judicial_ambiguity_reading, suppression_requirement, 1998, 0.3).
narrative_ontology:measurement(copy_su_t2003, copyright_constitutional_mandate__judicial_ambiguity_reading, suppression_requirement, 2003, 0.5).
narrative_ontology:measurement(copy_su_t2012, copyright_constitutional_mandate__judicial_ambiguity_reading, suppression_requirement, 2012, 0.54).
narrative_ontology:measurement(copy_su_t2026, copyright_constitutional_mandate__judicial_ambiguity_reading, suppression_requirement, 2026, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(copyright_constitutional_mandate__judicial_ambiguity_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(copyright_constitutional_mandate__judicial_ambiguity_reading, copyright_constitutional_mandate__public_scaffold_reading).
narrative_ontology:affects_constraint(copyright_constitutional_mandate__judicial_ambiguity_reading, copyright_constitutional_mandate__corporate_enclosure_reading).

% DUAL FORMULATION NOTE:
% The copyright_constitutional_mandate kernel decomposes into three readings sharing the Copyright Clause referent but assigning different epsilon and beneficiary structures: the public-scaffold reading (monopoly as temporary means to public-domain ends), the corporate-enclosure reading (property maximization short of perpetuity), and this judicial-ambiguity reading (term length as legislative discretion). Deference is upstream of the enclosure outcome because it supplies the doctrinal permission the other readings contest, while it leaves the public-scaffold reading standing as a normative position without a judicial forum.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
