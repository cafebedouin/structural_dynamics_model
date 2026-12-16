% ============================================================================
% CONSTRAINT STORY: licensing_statute_mandate__rent_seeking_suppression
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_licensing_statute_mandate__rent_seeking_suppression, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: licensing_statute_mandate__rent_seeking_suppression
 *   human_readable: Occupational Licensing Statute as Incumbent Supply Restriction
 *   domain: economic/labor/regulatory
 *
 * SUMMARY:
 *   Every state conditions the right to work in dozens of occupations on a
 *   license: a mandated course of study, an exam, fees, and a background
 *   check, administered by a board whose members are overwhelmingly licensees
 *   of the profession. This story reads that statute through one lens among
 *   several: that the credential requirement functions as a supply
 *   restriction whose gains accrue to incumbent practitioners and to the
 *   schools that sell the mandated training, while aspiring entrants and
 *   consumers bear the costs. It is one reading of the kernel
 *   licensing_statute_mandate; sibling readings treat the same statute as a
 *   minimum competence standard (public_safety_coordination) or as a tiered
 *   barrier that sorts entrants by class and prior resources
 *   (graduated_access_filter). The claimed type and the metrics are authored
 *   independently: the claim is snare, and the metric values describe what
 *   the arrangement does rather than being tuned to produce that claim.
 *
 * KEY AGENTS:
 *   - incumbent_licensed_practitioners: primary beneficiary (organized/mobile) - collect the scarcity rents
 *   - mandatory_education_providers: beneficiary (organized/mobile) - capture the mandated training demand
 *   - licensing_board: agenda setter (institutional/constrained) - administers the entry barrier
 *   - professional_associations: agenda setter and beneficiary (organized/mobile) - draft the model statutes
 *   - aspiring_entrants: primary target (powerless/constrained) - bear the entry costs before earning
 *   - low_income_consumers: secondary target (powerless/trapped) - bear the price incidence with no lawful alternative
 *   - unlicensed_competitors: excluded (moderate/constrained) - do the work without the credential and are prosecuted for it
 *   - labor_economics_researchers: analytical observer (analytical/analytical) - measure the effects without standing at the board
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(licensing_statute_mandate__rent_seeking_suppression, 0.72).
domain_priors:suppression_score(licensing_statute_mandate__rent_seeking_suppression, 0.68).
domain_priors:theater_ratio(licensing_statute_mandate__rent_seeking_suppression, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(licensing_statute_mandate__rent_seeking_suppression, extractiveness, 0.72).
narrative_ontology:constraint_metric(licensing_statute_mandate__rent_seeking_suppression, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(licensing_statute_mandate__rent_seeking_suppression, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(licensing_statute_mandate__rent_seeking_suppression, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(licensing_statute_mandate__rent_seeking_suppression, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(licensing_statute_mandate__rent_seeking_suppression, snare).
narrative_ontology:human_readable(licensing_statute_mandate__rent_seeking_suppression, "Occupational Licensing Statute as Incumbent Supply Restriction").
narrative_ontology:topic_domain(licensing_statute_mandate__rent_seeking_suppression, "economic/labor/regulatory").

domain_priors:requires_active_enforcement(licensing_statute_mandate__rent_seeking_suppression).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(licensing_statute_mandate__rent_seeking_suppression, '7271eee4-36d7-4307-9be4-8151e5df1cb1').
narrative_ontology:cs_kernel_codification('7271eee4-36d7-4307-9be4-8151e5df1cb1', formalized).
narrative_ontology:cs_authority_grounding('7271eee4-36d7-4307-9be4-8151e5df1cb1', extraction).
narrative_ontology:cs_interpretation_layer_present('7271eee4-36d7-4307-9be4-8151e5df1cb1').
narrative_ontology:cs_reading_relation('7271eee4-36d7-4307-9be4-8151e5df1cb1', licensing_statute_mandate__public_safety_coordination, coexists_with).
narrative_ontology:cs_reading_relation('7271eee4-36d7-4307-9be4-8151e5df1cb1', licensing_statute_mandate__graduated_access_filter, influences).
narrative_ontology:cs_axiom('7271eee4-36d7-4307-9be4-8151e5df1cb1', foundational, incumbent_rent_is_the_operative_function).
narrative_ontology:cs_axiom_status(incumbent_rent_is_the_operative_function, holdable).
narrative_ontology:cs_axiom_grounding('7271eee4-36d7-4307-9be4-8151e5df1cb1', incumbent_rent_is_the_operative_function, empirically_contingent).
narrative_ontology:cs_axiom('7271eee4-36d7-4307-9be4-8151e5df1cb1', secondary, right_to_pursue_a_calling_constrains_police_power).
narrative_ontology:cs_axiom_status(right_to_pursue_a_calling_constrains_police_power, holdable).
narrative_ontology:cs_axiom_grounding('7271eee4-36d7-4307-9be4-8151e5df1cb1', right_to_pursue_a_calling_constrains_police_power, deontological).
narrative_ontology:cs_reference_frame('7271eee4-36d7-4307-9be4-8151e5df1cb1', incumbent_cartel_entry_control).
narrative_ontology:cs_drift_state('7271eee4-36d7-4307-9be4-8151e5df1cb1', contemporary_empirical_scrutiny, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('7271eee4-36d7-4307-9be4-8151e5df1cb1', '').
narrative_ontology:cs_kernel_id(licensing_statute_mandate__rent_seeking_suppression, licensing_statute_mandate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(licensing_statute_mandate__rent_seeking_suppression, incumbent_licensed_practitioners).
narrative_ontology:constraint_beneficiary(licensing_statute_mandate__rent_seeking_suppression, mandatory_education_providers).
narrative_ontology:constraint_victim(licensing_statute_mandate__rent_seeking_suppression, aspiring_entrants).
narrative_ontology:constraint_victim(licensing_statute_mandate__rent_seeking_suppression, low_income_consumers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(licensing_statute_mandate__rent_seeking_suppression, professional_associations).
narrative_ontology:constraint_vindicates(licensing_statute_mandate__rent_seeking_suppression, regulatory_capture_account).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the credential the statute requires and make up most of the boards that administer it. The entry barrier keeps the number of practitioners below what the market would otherwise admit, which supports their fees, hours, and job security. Their position is portable across employers and, with reciprocity, across states. They pay license and continuing-education fees that are small against the earnings the barrier protects, and their associations are heard first when standards are revised.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__rent_seeking_suppression, incumbent_licensed_practitioners, beneficiary,
    organized, biographical, mobile, national).

% Sell the coursework the statute requires before an entrant may sit for the exam. Because the hours are mandated, enrollment does not depend on whether the training improves practice, and revenue grows with every additional required credit. They are organized, they lobby on curriculum requirements, and they do not bear the cost of the requirement they profit from.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__rent_seeking_suppression, mandatory_education_providers, beneficiary,
    organized, generational, mobile, national).

% Administers the statute: writes exam content, defines scope of practice, handles complaints, issues and revokes licenses, and proposes rule changes to the legislature. Its members are typically licensees of the profession it regulates and its budget comes largely from license fees, so its revenue, staffing, and standing track the size of the licensed profession. It can tighten or loosen requirements at the margin but cannot renounce the mandate; only the legislature can.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__rent_seeking_suppression, licensing_board, agenda_setter,
    institutional, generational, constrained, national).

% Draft the model practice acts that state legislatures adopt, testify at hearings, staff and fund board processes, and litigate against scope-of-practice expansions by competing occupations. They do not administer the statute, but they set much of its agenda, and their members hold the licenses at issue.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__rent_seeking_suppression, professional_associations, agenda_setter,
    organized, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(licensing_statute_mandate__rent_seeking_suppression, professional_associations, beneficiary).

% Must finish the mandated schooling, pass the exam, pay fees, and often clear a background or debt check before working at all in the occupation. The cost and delay come before any income and fall hardest on people without family money or a flexible fallback job. If the barrier proves too costly they can pick another occupation, usually a lower-paid one, or work informally. They have no seat at the board that decides what the requirements are.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__rent_seeking_suppression, aspiring_entrants, payer,
    powerless, biographical, constrained, national).

% Pay the fees that restricted supply supports and usually have no lawful alternative provider: in health, legal, and personal services the licensed practitioner is the only option, and going without is the fallback. They cannot verify competence themselves and do not sit on the boards. For low-income households the effect shows up as deferred care, travel to find an available provider, or cheaper informal work. They are organized only weakly, through consumer groups, and not in the proceedings that set fees.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__rent_seeking_suppression, low_income_consumers, payer,
    powerless, immediate, trapped, local).

% Do the same work without the credential, often in trades licensed recently (braiding, catering, home repair, vending), and face cease-and-desist letters, fines, and in some states criminal charges. They would compete on price if admitted. They are rarely heard at board meetings except as the subject of complaints, and their customers are often the ones who keep using them.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__rent_seeking_suppression, unlicensed_competitors, excluded,
    moderate, biographical, constrained, regional).

% Measure the wage and price effects of licensure using cross-state variation, deregulation episodes, and comparisons with unlicensed markets. They have no formal standing at the board; their work enters through legislative audits, antitrust cases, and executive-branch reports. Their conclusions are disputed by boards and associations, and the disputes usually turn on how much of the earnings premium is selection rather than supply restriction.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__rent_seeking_suppression, labor_economics_researchers, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(licensing_statute_mandate__rent_seeking_suppression, incumbent_licensed_practitioners).
narrative_ontology:fixing_cost_class(licensing_statute_mandate__rent_seeking_suppression, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Sets a minimum competence floor and a shared signal so that a consumer can tell a qualified practitioner from an unqualified one, and provides a disciplinary channel for complaints that an individual consumer could not run alone.
% TRANSFER_FUNCTION: Moves money from consumers (higher fees) and from excluded entrants (tuition, exam fees, forgone years of earnings) to incumbent practitioners (higher fees and steadier demand) and to the training institutions that sell the mandated coursework; board fee revenue moves with the size of the licensed profession.
% ABSENT_VOICES: Unlicensed competitors, would-be entrants who abandoned the occupation, and consumers who cannot afford licensed prices would object that the barrier protects incumbents rather than them. They are absent from board proceedings: boards are composed of licensees, hearings draw practitioners and associations, and the excluded have no standing except when they are prosecuted. Consumer groups and labor economists appear only as outside critics.
% DISAPPEARANCE_RATIONALE: If the credential requirement vanished overnight, entry would rise within months, service fees would fall, incumbent earnings would drop, and the schools selling mandated training would lose captive demand. Boards would lose their revenue and their disciplinary role would have to be replaced by courts, insurers, or voluntary certification bodies. Some consumer protection would be lost with the competence floor, which is why the safety reading is not merely a cover.
% FOUNDING_PROBLEM: In the nineteenth and early twentieth centuries anyone could call themselves a doctor, dentist, or lawyer; there were no training standards, no exams, no discipline for malpractice, and consumers could not tell competent from incompetent. Licensing was built as a guarantee of a minimum standard, at a time when the professions were also organizing to raise their status and income.
% FOUNDING_PROBLEM_CORROBORATION: Boards and professional associations attest the problem is live, citing malpractice and unqualified practice. Outside the benefiting parties, researchers and government auditors (the Council of Economic Advisers' 2015 occupational licensing report, the Institute for Justice's licensing surveys, and state sunset audits) attest that for many occupations the competence problem is already addressed by accreditation, insurance, and liability while the price and entry effects persist. Neither side disputes that the original problem was real; they dispute whether it remains the operative reason for the barrier.
narrative_ontology:disappearance_verdict(licensing_statute_mandate__rent_seeking_suppression, world_rearranges).
narrative_ontology:founding_problem_status(licensing_statute_mandate__rent_seeking_suppression, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(licensing_statute_mandate__rent_seeking_suppression, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(licensing_statute_mandate__rent_seeking_suppression, 'none', 1).
narrative_ontology:epsilon_provenance(licensing_statute_mandate__rent_seeking_suppression, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(licensing_statute_mandate__rent_seeking_suppression_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(licensing_statute_mandate__rent_seeking_suppression, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(licensing_statute_mandate__rent_seeking_suppression_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness is high (0.72): the entry barrier raises the price of the service and the earnings of the practitioners, and the size of the transfer is not tied to any service the board provides. Suppression (0.68) is the active maintenance of the barrier: unlicensed practice is enjoined, fined, and sometimes criminalized, and boards process complaints against the unlicensed, so persistence depends on enforcement rather than on the voluntary participation of the governed. Theater ratio (0.45) is moderate-high: the safety review is real in some occupations (medicine, dentistry, law) but boards spend much of their activity defending scope of practice against competing occupations and maintaining requirements whose safety value is not established. Accessibility collapse (0.62) is moderate-high: for the consumer there is no lawful alternative provider, but for the entrant there are other occupations and informal work persists. Resistance (0.45) comes from excluded practitioners, reform coalitions, and antitrust litigation, and it is real but poorly resourced against the incumbents. The temporal series run on one shared grid (0, 6, 12, 18, 24, 30) so every metric is authored at every point: extractiveness rises as licensing covered a growing share of the workforce (roughly 5% in the 1950s to over 20% now), the theater ratio rises as boards added requirements whose safety value is contested, and the suppression requirement rises with board appropriations and enforcement capacity. The identity-coordination framing (see boltzmann) is exactly the cover story this reading suspects: professional identity is genuinely coordinated, and the rent rides on it.
 *
 * PERSPECTIVAL GAP:
 *   From the board's and the incumbent's seats the arrangement is a professional standard with a safety rationale, and the fees look like the cost of maintaining it. From the entrant's seat it is a gate that must be paid before earning anything, and from the consumer's seat it is a price floor with no visible quality difference. The engine computes these seats separately from the same structural data; the authored claim does not decide which seat's experience is correct.
 *
 * DIRECTIONALITY LOGIC:
 *   Incumbents and the training providers are declared beneficiaries: the barrier raises their income, so they sit near the beneficiary end (low d). Aspiring entrants and low-income consumers are declared victims: they pay the transfer and cannot avoid the arrangement, so they sit near the target end (high d) - consumers more so than entrants, since consumers are trapped with no lawful alternative while entrants can choose another occupation. Unlicensed competitors are excluded rather than coordinated; their exclusion is what enforcement maintains. The board appears in neither array, and automatic derivation from its institutional power alone would place it near the middle; an explicit override sets d = 0.25 because its members, funding, and standing are drawn from the licensed profession, which makes it closer to a beneficiary than to a neutral administrator.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate's founding problem - untrained practitioners - is contested as still operative. If it were dead while the arrangement persisted, the R5 mismatch (dead x world_rearranges) would flag a zombie institution; the contested status records honestly that some occupations retain a live competence problem while others do not. The classification also separates this reading from a pure coordination reading: if the safety function were operative, the same statute would compute as rope or tangled rope and the transfer would show up only as coordination cost. The authored metrics - high extraction, high suppression, moderate theater - are what distinguish the readings, not the label on the statute.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_function_under_determination,
    'Is the operative function of the credential requirement competence assurance or incumbent supply restriction?',
    'Compare consumer harm rates and prices in licensed and unlicensed jurisdictions for the same occupation and measure incumbent earnings before and after credential adoption; the disagreement is located at the function of the entry barrier, not at its existence.',
    'If competence assurance dominates, the story moves toward the public_safety_coordination reading and the type shifts toward rope or tangled rope; if supply restriction dominates, this reading stands with a snare classification. The sibling readings give the same statute different victim sets and different extractiveness.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_function_under_determination, empirical, 'Kernel licensing_statute_mandate, reading rent_seeking_suppression: which function the entry barrier serves.').

omega_variable(
    selection_versus_supply_restriction,
    'How much of the incumbent earnings premium is caused by restricted supply rather than by the skill the credential certifies?',
    'Cross-state variation in licensure stringency with controls for practitioner skill, plus deregulation episodes (hair braiding, dental hygienists, interior design) tracking wages and prices.',
    'A large causal component supports high base extractiveness; a mostly selection story would lower it toward the moderate range and weaken the snare classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(selection_versus_supply_restriction, empirical, 'Decomposition of the incumbent premium into selection and supply restriction.').

omega_variable(
    consumer_versus_entrant_incidence,
    'How much of the cost is borne by consumers through higher prices versus by excluded entrants through training costs and forgone earnings?',
    'Price studies across licensed and unlicensed markets compared with estimates of the incumbent wage premium and the cost of mandated training.',
    'If consumers bear most of it, the victim set is dominated by consumer groups; if entrants bear it, the victim set is dominated by entry labor, which changes which seat computes nearest the target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consumer_versus_entrant_incidence, empirical, 'Incidence of the transfer across consumer and entrant victims.').

omega_variable(
    statute_or_board_capture,
    'Is the operative constraint the statutory mandate itself or the board''s discretionary scope-of-practice authority?',
    'Compare extraction in states where boards are independent with states where a supervising agency sets requirements, holding the statutory occupation list fixed.',
    'If board discretion carries most of the extraction, the constraint should be decomposed into a separate story for board governance rather than attributed to the statute.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(statute_or_board_capture, conceptual, 'Whether the extraction lives in the statutory mandate or in the board''s discretionary administration.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(licensing_statute_mandate__rent_seeking_suppression, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(licensing_rent_tr_t0, licensing_statute_mandate__rent_seeking_suppression, theater_ratio, 0, 0.28).
narrative_ontology:measurement(licensing_rent_tr_t6, licensing_statute_mandate__rent_seeking_suppression, theater_ratio, 6, 0.31).
narrative_ontology:measurement(licensing_rent_tr_t12, licensing_statute_mandate__rent_seeking_suppression, theater_ratio, 12, 0.34).
narrative_ontology:measurement(licensing_rent_tr_t18, licensing_statute_mandate__rent_seeking_suppression, theater_ratio, 18, 0.37).
narrative_ontology:measurement(licensing_rent_tr_t24, licensing_statute_mandate__rent_seeking_suppression, theater_ratio, 24, 0.41).
narrative_ontology:measurement(licensing_rent_tr_t30, licensing_statute_mandate__rent_seeking_suppression, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(licensing_rent_be_t0, licensing_statute_mandate__rent_seeking_suppression, base_extractiveness, 0, 0.5).
narrative_ontology:measurement(licensing_rent_be_t6, licensing_statute_mandate__rent_seeking_suppression, base_extractiveness, 6, 0.56).
narrative_ontology:measurement(licensing_rent_be_t12, licensing_statute_mandate__rent_seeking_suppression, base_extractiveness, 12, 0.61).
narrative_ontology:measurement(licensing_rent_be_t18, licensing_statute_mandate__rent_seeking_suppression, base_extractiveness, 18, 0.65).
narrative_ontology:measurement(licensing_rent_be_t24, licensing_statute_mandate__rent_seeking_suppression, base_extractiveness, 24, 0.69).
narrative_ontology:measurement(licensing_rent_be_t30, licensing_statute_mandate__rent_seeking_suppression, base_extractiveness, 30, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(licensing_rent_su_t0, licensing_statute_mandate__rent_seeking_suppression, suppression_requirement, 0, 0.52).
narrative_ontology:measurement(licensing_rent_su_t6, licensing_statute_mandate__rent_seeking_suppression, suppression_requirement, 6, 0.56).
narrative_ontology:measurement(licensing_rent_su_t12, licensing_statute_mandate__rent_seeking_suppression, suppression_requirement, 12, 0.6).
narrative_ontology:measurement(licensing_rent_su_t18, licensing_statute_mandate__rent_seeking_suppression, suppression_requirement, 18, 0.63).
narrative_ontology:measurement(licensing_rent_su_t24, licensing_statute_mandate__rent_seeking_suppression, suppression_requirement, 24, 0.66).
narrative_ontology:measurement(licensing_rent_su_t30, licensing_statute_mandate__rent_seeking_suppression, suppression_requirement, 30, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(licensing_statute_mandate__rent_seeking_suppression, identity_coordination).
narrative_ontology:affects_constraint(licensing_statute_mandate__rent_seeking_suppression, licensing_statute_mandate__public_safety_coordination).
narrative_ontology:affects_constraint(licensing_statute_mandate__rent_seeking_suppression, licensing_statute_mandate__graduated_access_filter).

% DUAL FORMULATION NOTE:
% One statutory kernel, three readings: rent_seeking_suppression (this story), public_safety_coordination, and graduated_access_filter. They share the same statute and board but differ in function, victim set, and extractiveness; each is authored as its own epsilon-invariant constraint and linked here rather than averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(licensing_statute_mandate__rent_seeking_suppression, institutional, 0.25).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
