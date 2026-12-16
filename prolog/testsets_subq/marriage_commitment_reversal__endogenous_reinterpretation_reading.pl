% ============================================================================
% CONSTRAINT STORY: marriage_commitment_reversal__endogenous_reinterpretation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_marriage_commitment_reversal__endogenous_reinterpretation_reading, []).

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
 *   constraint_id: marriage_commitment_reversal__endogenous_reinterpretation_reading
 *   human_readable: Prophetic Reinterpretation of the Marriage Covenant (1890 Manifesto Reading)
 *   domain: religious/political/commitment-system
 *
 * SUMMARY:
 *   In September 1890 the leadership of the Latter-day Saints publicly
 *   suspended plural marriage, the practice that had organized the
 *   community's covenant life for four decades, after Congress had dissolved
 *   the church corporation, seized property, and disenfranchised its members.
 *   This constraint is the arrangement by which the suspension was
 *   accomplished as a divine revelation rather than a capitulation: the
 *   prophet announces that God has withdrawn the requirement, the
 *   eternal-marriage doctrine remains canonical, and the interpretive
 *   authority of the prophetic office is preserved and arguably strengthened.
 *   The reading models the reversal as endogenous reinterpretation: changed
 *   circumstances are read as changed divine will, and the authority to read
 *   them that way is the thing being preserved.
 *
 * KEY AGENTS:
 *   - lds_church_leadership: agenda setter (institutional/arbitrage) - receives, interprets, and announces the revelation; retains the sealing authority
 *   - plural_marriage_families: payer (moderate/constrained) - households whose covenant marriages lose public legitimacy
 *   - plural_wives: payer, excluded (powerless/constrained) - women with the least voice and the most material exposure
 *   - doctrinally_invested_members: payer (moderate/identity_locked) - members for whom plural marriage was essential to exaltation
 *   - lds_membership_in_good_standing: beneficiary (organized/mobile) - the wider membership that gains citizenship and institutional survival
 *   - federal_government_authorities: beneficiary (institutional/arbitrage) - the state that obtains formal compliance
 *   - post_manifesto_practitioners: payer (moderate/trapped) - families sanctioned in secret after the public suspension and disciplined later
 *   - lds_historians: observer (analytical/analytical) - reconstruct the record and supply or withhold corroboration
 *   - theological_consistency: payer, non-agent (powerless/trapped) - the coherence of the claim that God's will does not reverse itself
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(marriage_commitment_reversal__endogenous_reinterpretation_reading, 0.52).
domain_priors:suppression_score(marriage_commitment_reversal__endogenous_reinterpretation_reading, 0.58).
domain_priors:theater_ratio(marriage_commitment_reversal__endogenous_reinterpretation_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(marriage_commitment_reversal__endogenous_reinterpretation_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(marriage_commitment_reversal__endogenous_reinterpretation_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(marriage_commitment_reversal__endogenous_reinterpretation_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(marriage_commitment_reversal__endogenous_reinterpretation_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(marriage_commitment_reversal__endogenous_reinterpretation_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(marriage_commitment_reversal__endogenous_reinterpretation_reading, tangled_rope).
narrative_ontology:human_readable(marriage_commitment_reversal__endogenous_reinterpretation_reading, "Prophetic Reinterpretation of the Marriage Covenant (1890 Manifesto Reading)").
narrative_ontology:topic_domain(marriage_commitment_reversal__endogenous_reinterpretation_reading, "religious/political/commitment-system").

domain_priors:requires_active_enforcement(marriage_commitment_reversal__endogenous_reinterpretation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(marriage_commitment_reversal__endogenous_reinterpretation_reading, '2a3cc2c4-a4c8-499b-8b1b-59c47b2a6153').
narrative_ontology:cs_kernel_codification('2a3cc2c4-a4c8-499b-8b1b-59c47b2a6153', fixed_text).
narrative_ontology:cs_authority_grounding('2a3cc2c4-a4c8-499b-8b1b-59c47b2a6153', lineage).
narrative_ontology:cs_interpretation_layer_present('2a3cc2c4-a4c8-499b-8b1b-59c47b2a6153').
narrative_ontology:cs_reading_relation('2a3cc2c4-a4c8-499b-8b1b-59c47b2a6153', marriage_commitment_reversal__exogenous_override_reading, coexists_with).
narrative_ontology:cs_reading_relation('2a3cc2c4-a4c8-499b-8b1b-59c47b2a6153', marriage_commitment_reversal__practice_doctrine_gap, influences).
narrative_ontology:cs_axiom('2a3cc2c4-a4c8-499b-8b1b-59c47b2a6153', foundational, living_prophetic_reinterpretation_supersedes_dispensation).
narrative_ontology:cs_axiom_status(living_prophetic_reinterpretation_supersedes_dispensation, holdable).
narrative_ontology:cs_axiom_grounding('2a3cc2c4-a4c8-499b-8b1b-59c47b2a6153', living_prophetic_reinterpretation_supersedes_dispensation, theological).
narrative_ontology:cs_axiom('2a3cc2c4-a4c8-499b-8b1b-59c47b2a6153', foundational, circumstance_contingent_practice_preserves_eternal_principle).
narrative_ontology:cs_axiom_status(circumstance_contingent_practice_preserves_eternal_principle, holdable).
narrative_ontology:cs_axiom_grounding('2a3cc2c4-a4c8-499b-8b1b-59c47b2a6153', circumstance_contingent_practice_preserves_eternal_principle, instrumental).
narrative_ontology:cs_axiom('2a3cc2c4-a4c8-499b-8b1b-59c47b2a6153', secondary, prophetic_authority_is_self_authenticating).
narrative_ontology:cs_axiom_status(prophetic_authority_is_self_authenticating, holdable).
narrative_ontology:cs_axiom_grounding('2a3cc2c4-a4c8-499b-8b1b-59c47b2a6153', prophetic_authority_is_self_authenticating, conventional).
narrative_ontology:cs_reference_frame('2a3cc2c4-a4c8-499b-8b1b-59c47b2a6153', living_prophetic_authority_over_dispensation).
narrative_ontology:cs_drift_state('2a3cc2c4-a4c8-499b-8b1b-59c47b2a6153', contemporary, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('2a3cc2c4-a4c8-499b-8b1b-59c47b2a6153', '').
narrative_ontology:cs_kernel_id(marriage_commitment_reversal__endogenous_reinterpretation_reading, marriage_commitment_reversal).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(marriage_commitment_reversal__endogenous_reinterpretation_reading, lds_church_leadership).
narrative_ontology:constraint_beneficiary(marriage_commitment_reversal__endogenous_reinterpretation_reading, lds_membership_in_good_standing).
narrative_ontology:constraint_beneficiary(marriage_commitment_reversal__endogenous_reinterpretation_reading, federal_government_authorities).
narrative_ontology:constraint_victim(marriage_commitment_reversal__endogenous_reinterpretation_reading, plural_marriage_families).
narrative_ontology:constraint_victim(marriage_commitment_reversal__endogenous_reinterpretation_reading, doctrinally_invested_members).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(marriage_commitment_reversal__endogenous_reinterpretation_reading, plural_wives).
narrative_ontology:constraint_victim(marriage_commitment_reversal__endogenous_reinterpretation_reading, post_manifesto_practitioners).
narrative_ontology:constraint_vindicates(marriage_commitment_reversal__endogenous_reinterpretation_reading, continuing_revelation_doctrine).
narrative_ontology:constraint_vindicates(marriage_commitment_reversal__endogenous_reinterpretation_reading, prophetic_interpretive_authority).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The First Presidency and the Quorum of the Twelve receive, interpret, and announce the revelation. They hold the sealing authority, decide what counts as God's will for marriage, and administer discipline for dissent. After 1890 they publicly suspend the practice while keeping the doctrine canonical, and they continue to solemnize sealings. Their exit from the arrangement is unrestricted: they can declare a new dispensation of the principle at any time, though the institutional cost of doing so is severe.
narrative_ontology:constraint_stakeholder(marriage_commitment_reversal__endogenous_reinterpretation_reading, lds_church_leadership, agenda_setter,
    institutional, generational, arbitrage, continental).

% Households constituted under the plural covenant. They absorbed the prosecutions, property seizures, concealment, and then the withdrawal of public legitimacy: after 1890 their marriages were no longer legally recognized or publicly defensible. Leaving means giving up family and covenant; staying means legal exposure and eventual church discipline. They were not consulted about the change.
narrative_ontology:constraint_stakeholder(marriage_commitment_reversal__endogenous_reinterpretation_reading, plural_marriage_families, payer,
    moderate, biographical, constrained, regional).

% Women sealed in plural marriages. Their social standing, economic support, and eternal hopes were tied to the covenant. After the reversal they had no public standing to claim, few economic options, and no voice in the decision; many were counselled to remain in the relationships while the church publicly disavowed the practice. Their exit options were narrow in every direction.
narrative_ontology:constraint_stakeholder(marriage_commitment_reversal__endogenous_reinterpretation_reading, plural_wives, payer,
    powerless, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(marriage_commitment_reversal__endogenous_reinterpretation_reading, plural_wives, excluded).

% Members who understood plural marriage as essential to exaltation and to the restoration. The 1890 reinterpretation asks them to accept that God's will changed while the doctrine remains canonical. Leaving would mean abandoning the community that holds their whole cosmology; staying means carrying an unresolved contradiction without an official answer. Their identity is fused with the doctrinal system that changed.
narrative_ontology:constraint_stakeholder(marriage_commitment_reversal__endogenous_reinterpretation_reading, doctrinally_invested_members, payer,
    moderate, biographical, identity_locked, regional).

% The wider membership, most of whom did not practice plural marriage. They gained citizenship, voting rights, and the survival of the institution; Utah's admission as a state followed. They also had to accept the reversal on prophetic authority without explanation, and their standing depends on not pressing the question too hard.
narrative_ontology:constraint_stakeholder(marriage_commitment_reversal__endogenous_reinterpretation_reading, lds_membership_in_good_standing, beneficiary,
    organized, generational, mobile, national).

% Congress, the federal courts, and territorial officials. Through the Edmunds Act and the Edmunds-Tucker Act they disenfranchised polygamists, dissolved the church corporation, and seized property. They obtain the practical end of plural marriage and formal compliance; they do not author the doctrinal interpretation that ends it, and they do not govern the church afterward.
narrative_ontology:constraint_stakeholder(marriage_commitment_reversal__endogenous_reinterpretation_reading, federal_government_authorities, beneficiary,
    institutional, generational, arbitrage, national).

% Families entering plural marriages after 1890, often with the sanction of leaders who continued to solemnize them privately. When the church moved to enforce the public policy after 1904, these members were disciplined for acts the leadership had authorized. Their standing was extinguished by the same authority that once permitted it.
narrative_ontology:constraint_stakeholder(marriage_commitment_reversal__endogenous_reinterpretation_reading, post_manifesto_practitioners, payer,
    moderate, biographical, trapped, regional).

% Historians and theologians, inside and outside the faith, who reconstruct the deliberations, diaries, and sealing records. They cannot alter the arrangement; they supply or withhold the corroboration on which any account of the reversal depends.
narrative_ontology:constraint_stakeholder(marriage_commitment_reversal__endogenous_reinterpretation_reading, lds_historians, observer,
    analytical, biographical, analytical, national).

% Not an actor. The coherence of the claim that God's will does not reverse itself. It bears the cost of the 1890 reinterpretation: the question of why God's will changed receives no official answer beyond changed circumstances and the prophet's authority, and the question stays open because the doctrine stays canonical.
narrative_ontology:constraint_stakeholder(marriage_commitment_reversal__endogenous_reinterpretation_reading, theological_consistency, payer,
    powerless, generational, trapped, continental).
narrative_ontology:stakeholder_non_agent(marriage_commitment_reversal__endogenous_reinterpretation_reading, theological_consistency).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(marriage_commitment_reversal__endogenous_reinterpretation_reading, lds_church_leadership).
narrative_ontology:fixing_cost_class(marriage_commitment_reversal__endogenous_reinterpretation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a religious community's continuity across a legal crisis by relocating the authority to bind and loose: a single interpretive seat can suspend a practice while preserving the covenant, which releases members from legal penalty and keeps the institution intact. It solves the collective-action problem of a community whose sacred practice has been criminalized.
% TRANSFER_FUNCTION: Moves legitimacy and interpretive authority upward to the prophetic office; moves the material and coherence costs downward onto plural families and doctrinally invested members; and moves formal compliance outward to the federal state. After 1890 it also moves new plural marriages into concealed channels where the same authority privately sanctions what it publicly disavows.
% ABSENT_VOICES: Plural wives had no seat in the 1890 decision and no public standing afterward; members who held plural marriage essential were not consulted; dissidents who rejected the manifesto were excommunicated rather than answered. Their objection would be that the God whose will cannot change has now changed it, and that the explanation offered is authority rather than argument.
% DISAPPEARANCE_RATIONALE: Without the reinterpretation, federal seizure of church property, disenfranchisement of polygamists, and the refusal of statehood would have continued, and covenant households would have remained publicly legitimate. With it, the institution kept its property and political standing, the households lost their public standing, and the interpretive authority of the prophetic office became the hinge of the settlement.
% FOUNDING_PROBLEM: How can a community sustain a covenant practice that the surrounding legal order criminalizes, when its theology makes the practice essential and its survival depends on the legal order? The 1890 problem was both legal (dissolution and disenfranchisement) and doctrinal (how a God who revealed plural marriage can end it).
% FOUNDING_PROBLEM_CORROBORATION: Federal statutes, court records, and territorial petitions attest the legal problem from outside the church. LDS and non-LDS historians attest the doctrinal problem's persistence by documenting that the marriage-commitment text remains canonical while the practice is prohibited. The leadership attests that the problem was resolved by revelation; dissident groups and historians of the post-manifesto sealings attest that it was managed by a public statement while the practice continued. No single seat attests the status uncontested.
narrative_ontology:disappearance_verdict(marriage_commitment_reversal__endogenous_reinterpretation_reading, world_rearranges).
narrative_ontology:founding_problem_status(marriage_commitment_reversal__endogenous_reinterpretation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(marriage_commitment_reversal__endogenous_reinterpretation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(marriage_commitment_reversal__endogenous_reinterpretation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(marriage_commitment_reversal__endogenous_reinterpretation_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(marriage_commitment_reversal__endogenous_reinterpretation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(marriage_commitment_reversal__endogenous_reinterpretation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(marriage_commitment_reversal__endogenous_reinterpretation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Interval 0-24 maps 1880-1904: t0=1880 (pre-Edmunds), t4=1884 (Edmunds Act prosecutions), t10=1890 (the September manifesto), t14=1894 (Utah statehood), t20=1900 (post-manifesto sealings), t24=1904 (Second Manifesto and the Smoot hearings). All three tracked metrics are authored on that one grid. Extractiveness is moderate (0.52): the arrangement transfers real costs - covenant households lost their public standing, and members had to absorb an unexplained change in divine will - while delivering real coordination (the community kept its property, its political standing, and its canon). Suppression is 0.58: it combines the federal statutory coercion that produced the crisis with the church's own discipline of those who continued the practice; it is a raw structural property and I have not scaled it by scope. Theater is 0.45 and peaks near 0.52 around 1894-1900, when the public suspension coexisted with leadership-sanctioned sealings; the base value is the interval-end value, not the peak. Accessibility collapse (0.60) is moderate: after 1904 continuation meant excommunication and legal exposure, but dissident exits existed and were taken. Resistance (0.55) reflects the continued plural marriages, the separatist movements, and the quiet noncompliance of households that had no other way to keep their families intact. The claimed type is tangled_rope because the arrangement genuinely coordinates (it holds a community together across a legal assault) and genuinely extracts (the costs land on specific households and on doctrinal coherence while the interpretive authority is preserved). The claim and the metrics are authored independently.
 *
 * PERSPECTIVAL GAP:
 *   From the leadership seat the 1890 act is a dispensation: God required the practice, circumstances changed, God withdrew the requirement, and the sealing keys remain. From the plural-family seat the same act withdraws the legitimacy of marriages entered under the leadership's own covenant, leaving the households to bear legal and social consequences without a corresponding release from their obligations. From the doctrinally invested member's seat the act is an unresolved contradiction: the doctrine remains canonical, the practice is prohibited, and the official explanation appeals to authority rather than to argument. From the federal seat it is compliance, and the doctrinal interpretation is a detail. The engine computes these divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The leadership sits near the beneficiary end: it keeps the interpretive authority, the property, and the institution, and it decides what the revelation means. The membership in good standing and the federal authorities also sit on the beneficiary side, for different reasons: the former gained legal standing and institutional survival, the latter obtained formal compliance without having to govern the church. The plural families, plural wives, doctrinally invested members, and post-manifesto practitioners sit on the target side: they bear the material and coherence costs and have constrained, identity-locked, or trapped exits. The non-agent seat for theological consistency is listed for completeness and is excluded from directionality by the schema's agent gate. The derivation from beneficiary and victim declarations plus exit options is adequate, so no overrides are authored.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the 1890 arrangement is genuine coordination (holding a community together) with incidental costs, or extraction dressed as revelation (preserving leadership authority at the expense of the households). Tangled rope is the honest classification because both are true through the same structure: the community's legal survival was real, and the costs were concentrated on parties who did not consent to the change and had no seat in the decision. Classifying it as rope would accept the leadership's own account and miss the asymmetric incidence of the costs; classifying it as snare would miss the real coordination delivered and the fact that the leadership itself was under prosecution. The R5 genealogy is authored as contested rather than dead, because the marriage-commitment text remains canonical and the doctrinal problem the reversal addressed has been administratively retired rather than officially resolved. Fixing cost is authored as prohibitive: whoever could reverse the interpretation again would trade the institution's legal standing for the restoration of the practice.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    revelation_versus_duress_causation,
    'Was the September 1890 revelation the operative cause of the reversal, or a theological framing of a decision compelled by federal pressure?',
    'Archival comparison of the prophet''s diaries, the August-September 1890 deliberations, and the timing relative to the Supreme Court''s 1890 upholding of church property seizure.',
    'If duress is decisive, this reading collapses toward the exogenous_override_reading and the extractiveness attributed to the interpretive arrangement shifts to the federal state; if the revelation is decisive, the endogenous reading''s account of internal authority holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(revelation_versus_duress_causation, empirical, 'Causal weight of revelation versus legal coercion in the 1890 reversal.').

omega_variable(
    post_manifesto_authorization,
    'Were post-1890 plural marriages authorized by the leadership or the work of rogue officiators?',
    'Sealing records, quorum minutes, and the 1904-1906 Senate hearings, cross-checked against the Second Manifesto''s disciplinary actions.',
    'Extensive authorization would raise the theater ratio and recast the reversal as a public suspension rather than a doctrinal change; minimal authorization would support the reading''s account of a genuine dispensation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(post_manifesto_authorization, empirical, 'Whether the 1890 suspension was functionally operative or performative.').

omega_variable(
    theological_consistency_cost,
    'Can the coherence cost of the reversal (why did God''s will change?) be assessed independently of the parties'' testimony?',
    'Compare the official explanations across the 1890 manifesto, the 1904 Second Manifesto, and later doctrinal statements; track whether any official account addresses the change in divine will or only changed circumstances.',
    'If no official account addresses the change, the coherence cost is structural and falls on members without remedy; if later accounts resolve it, the cost is transitional.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(theological_consistency_cost, conceptual, 'Whether the doctrinal-consistency cost is structural or merely testimonial.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is the suppression in this arrangement structural (statute, seizure, excommunication) or internalized (covenant obedience, fear of losing eternal standing)?',
    'Track post-exit behavior: if members who left the institution still carried the covenant''s claims, the suppression was substantially internalized; if observance collapsed quickly after exit, it was structural.',
    'If internalized, the effective suppression is higher than the structural measure suggests, since the constraint travels with the member after exit.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Structural versus internalized suppression in the covenant transition.').

omega_variable(
    kernel_reading_underdetermination,
    'This constraint is one reading of the marriage_commitment_reversal kernel. Which reading is correct depends on where the cause of a religious decision is located.',
    'Compare the three readings against the same archival record: endogenous (revelation), exogenous (federal coercion), and practice-doctrine gap (canonical preservation with suspended practice). Each assigns the decisive event differently.',
    'Adopting the exogenous reading would lower the extractiveness attributed to the interpretive arrangement and raise the federal seat''s role; adopting the practice-doctrine-gap reading would raise the theater ratio and recast the arrangement as a permanent ambiguity rather than a resolution.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Under-determination among the three readings of the kernel.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(marriage_commitment_reversal__endogenous_reinterpretation_reading, 0, 24).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(marr_tr_t0, marriage_commitment_reversal__endogenous_reinterpretation_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(marr_tr_t4, marriage_commitment_reversal__endogenous_reinterpretation_reading, theater_ratio, 4, 0.22).
narrative_ontology:measurement(marr_tr_t10, marriage_commitment_reversal__endogenous_reinterpretation_reading, theater_ratio, 10, 0.4).
narrative_ontology:measurement(marr_tr_t14, marriage_commitment_reversal__endogenous_reinterpretation_reading, theater_ratio, 14, 0.52).
narrative_ontology:measurement(marr_tr_t20, marriage_commitment_reversal__endogenous_reinterpretation_reading, theater_ratio, 20, 0.48).
narrative_ontology:measurement(marr_tr_t24, marriage_commitment_reversal__endogenous_reinterpretation_reading, theater_ratio, 24, 0.45).

% Extraction over time
narrative_ontology:measurement(marr_be_t0, marriage_commitment_reversal__endogenous_reinterpretation_reading, base_extractiveness, 0, 0.62).
narrative_ontology:measurement(marr_be_t4, marriage_commitment_reversal__endogenous_reinterpretation_reading, base_extractiveness, 4, 0.68).
narrative_ontology:measurement(marr_be_t10, marriage_commitment_reversal__endogenous_reinterpretation_reading, base_extractiveness, 10, 0.58).
narrative_ontology:measurement(marr_be_t14, marriage_commitment_reversal__endogenous_reinterpretation_reading, base_extractiveness, 14, 0.54).
narrative_ontology:measurement(marr_be_t20, marriage_commitment_reversal__endogenous_reinterpretation_reading, base_extractiveness, 20, 0.5).
narrative_ontology:measurement(marr_be_t24, marriage_commitment_reversal__endogenous_reinterpretation_reading, base_extractiveness, 24, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(marr_su_t0, marriage_commitment_reversal__endogenous_reinterpretation_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(marr_su_t4, marriage_commitment_reversal__endogenous_reinterpretation_reading, suppression_requirement, 4, 0.68).
narrative_ontology:measurement(marr_su_t10, marriage_commitment_reversal__endogenous_reinterpretation_reading, suppression_requirement, 10, 0.6).
narrative_ontology:measurement(marr_su_t14, marriage_commitment_reversal__endogenous_reinterpretation_reading, suppression_requirement, 14, 0.45).
narrative_ontology:measurement(marr_su_t20, marriage_commitment_reversal__endogenous_reinterpretation_reading, suppression_requirement, 20, 0.42).
narrative_ontology:measurement(marr_su_t24, marriage_commitment_reversal__endogenous_reinterpretation_reading, suppression_requirement, 24, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(marriage_commitment_reversal__endogenous_reinterpretation_reading, identity_coordination).
narrative_ontology:affects_constraint(marriage_commitment_reversal__endogenous_reinterpretation_reading, marriage_commitment_reversal__exogenous_override_reading).
narrative_ontology:affects_constraint(marriage_commitment_reversal__endogenous_reinterpretation_reading, marriage_commitment_reversal__practice_doctrine_gap).

% DUAL FORMULATION NOTE:
% The three stories are one constraint family: the same 1890 events read as endogenous revelation, as exogenous coercion, and as a doctrine-practice gap. Each has its own extractiveness because each assigns the costs differently, and they are linked rather than merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
