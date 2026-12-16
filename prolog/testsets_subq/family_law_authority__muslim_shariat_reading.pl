% ============================================================================
% CONSTRAINT STORY: family_law_authority__muslim_shariat_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-26
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_family_law_authority__muslim_shariat_reading, []).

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
 *   constraint_id: family_law_authority__muslim_shariat_reading
 *   human_readable: Nikah as Divinely Governed Civil Contract (Muslim Shariat Reading of Family Law Authority)
 *   domain: comparative_law/political_theory/religious_governance
 *
 * SUMMARY:
 *   This is the shariat reading of the family_law_authority kernel: marriage
 *   (nikah) as a civil contract whose terms are set by Quranic injunctions
 *   and the Prophet's practice, elaborated by the classical schools of fiqh.
 *   The arrangement includes offer and acceptance, the mahr the husband owes
 *   the wife, maintenance (nafaqah), the husband's unilateral repudiation
 *   (talaq), the wife's routes out (khul' by consent, usually returning mahr;
 *   judicial faskh on enumerated grounds), polygyny up to four wives, and
 *   paternal guardianship. In the Indian order it is administered by qazis
 *   and darul qaza bodies, defended by personal-law boards, applied by courts
 *   under the Muslim Personal Law (Shariat) Application Act 1937, partially
 *   reformed in women's favor by the Dissolution of Muslim Marriages Act
 *   1939, reversed on maintenance in 1986, and partially overridden by
 *   Shayara Bano (2017) and the 2019 Act criminalizing instant triple talaq.
 *   Per the epsilon-invariance rule this is one reading only: the sibling
 *   readings of the kernel (christian_canonical, hindu_dharmashastra,
 *   parsi_zoroastrian, secular_contractual) are separate constraints with
 *   their own epsilon and their own beneficiary and victim structures. The
 *   epsilon referent is the standing arrangement under contest, assessed by
 *   this reading's own lights: the reading sees a divinely governed
 *   coordination that protects women through dower and maintenance, while the
 *   metrics record what the same arrangement structurally does to the parties
 *   who bear it.
 *
 * KEY AGENTS:
 *   - classical_fiqh_jurists: agenda-setting interpreters (institutional/constrained) - define valid marriage and dissolution
 *   - qadi_and_shariat_adjudicators: forum operators (institutional/constrained) - apply and certify
 *   - personal_law_governing_boards: organized defenders (organized/constrained) - claim community self-government
 *   - husbands_holding_repudiation_rights: primary beneficiary of the exit asymmetry (moderate/mobile) - hold unilateral talaq while owing mahr and maintenance
 *   - wives_without_delegated_divorce: primary target (powerless/trapped) - bear asymmetric exit costs
 *   - wives_holding_delegated_divorce_clauses: same-level contrast (moderate/constrained) - negotiate contractual leverage
 *   - children_under_paternal_guardianship: secondary target (powerless/trapped) - custody without voice
 *   - state_family_courts: inter-institutional actor (institutional/constrained) - enforce and reform
 *   - muslim_women_reform_movements: excluded voice (organized/constrained) - carry costs without seats
 *   - comparative_family_law_scholars: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(family_law_authority__muslim_shariat_reading, 0.58).
domain_priors:suppression_score(family_law_authority__muslim_shariat_reading, 0.55).
domain_priors:theater_ratio(family_law_authority__muslim_shariat_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(family_law_authority__muslim_shariat_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(family_law_authority__muslim_shariat_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(family_law_authority__muslim_shariat_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(family_law_authority__muslim_shariat_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(family_law_authority__muslim_shariat_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(family_law_authority__muslim_shariat_reading, tangled_rope).
narrative_ontology:human_readable(family_law_authority__muslim_shariat_reading, "Nikah as Divinely Governed Civil Contract (Muslim Shariat Reading of Family Law Authority)").
narrative_ontology:topic_domain(family_law_authority__muslim_shariat_reading, "comparative_law/political_theory/religious_governance").

domain_priors:requires_active_enforcement(family_law_authority__muslim_shariat_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(family_law_authority__muslim_shariat_reading, '14bfb4c3-76bf-473a-816a-6d148908caf2').
narrative_ontology:cs_kernel_codification('14bfb4c3-76bf-473a-816a-6d148908caf2', fixed_text).
narrative_ontology:cs_authority_grounding('14bfb4c3-76bf-473a-816a-6d148908caf2', lineage).
narrative_ontology:cs_interpretation_layer_present('14bfb4c3-76bf-473a-816a-6d148908caf2').
narrative_ontology:cs_reading_relation('14bfb4c3-76bf-473a-816a-6d148908caf2', family_law_authority__christian_canonical_reading, coexists_with).
narrative_ontology:cs_reading_relation('14bfb4c3-76bf-473a-816a-6d148908caf2', family_law_authority__hindu_dharmashastra_reading, coexists_with).
narrative_ontology:cs_reading_relation('14bfb4c3-76bf-473a-816a-6d148908caf2', family_law_authority__parsi_zoroastrian_reading, coexists_with).
narrative_ontology:cs_reading_relation('14bfb4c3-76bf-473a-816a-6d148908caf2', family_law_authority__secular_contractual_reading, influences).
narrative_ontology:cs_axiom('14bfb4c3-76bf-473a-816a-6d148908caf2', foundational, nikah_is_contract_under_revealed_law).
narrative_ontology:cs_axiom_status(nikah_is_contract_under_revealed_law, holdable).
narrative_ontology:cs_axiom_grounding('14bfb4c3-76bf-473a-816a-6d148908caf2', nikah_is_contract_under_revealed_law, theological).
narrative_ontology:cs_axiom('14bfb4c3-76bf-473a-816a-6d148908caf2', foundational, marital_dissolution_authority_is_gender_asymmetric).
narrative_ontology:cs_axiom_status(marital_dissolution_authority_is_gender_asymmetric, holdable).
narrative_ontology:cs_axiom_grounding('14bfb4c3-76bf-473a-816a-6d148908caf2', marital_dissolution_authority_is_gender_asymmetric, theological).
narrative_ontology:cs_axiom('14bfb4c3-76bf-473a-816a-6d148908caf2', secondary, mahr_is_wife_owned_marital_property).
narrative_ontology:cs_axiom_status(mahr_is_wife_owned_marital_property, holdable).
narrative_ontology:cs_axiom_grounding('14bfb4c3-76bf-473a-816a-6d148908caf2', mahr_is_wife_owned_marital_property, theological).
narrative_ontology:cs_reference_frame('14bfb4c3-76bf-473a-816a-6d148908caf2', classical_fiqh_personal_law_authority).
narrative_ontology:cs_drift_state('14bfb4c3-76bf-473a-816a-6d148908caf2', post_2019_indian_triple_talaq_ban, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('14bfb4c3-76bf-473a-816a-6d148908caf2', '').
narrative_ontology:cs_kernel_id(family_law_authority__muslim_shariat_reading, family_law_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(family_law_authority__muslim_shariat_reading, husbands_holding_repudiation_rights).
narrative_ontology:constraint_victim(family_law_authority__muslim_shariat_reading, wives_without_delegated_divorce).
narrative_ontology:constraint_victim(family_law_authority__muslim_shariat_reading, wives_holding_delegated_divorce_clauses).
narrative_ontology:constraint_victim(family_law_authority__muslim_shariat_reading, children_under_paternal_guardianship).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(family_law_authority__muslim_shariat_reading, wives_without_delegated_divorce).
narrative_ontology:constraint_beneficiary(family_law_authority__muslim_shariat_reading, wives_holding_delegated_divorce_clauses).
narrative_ontology:constraint_victim(family_law_authority__muslim_shariat_reading, husbands_holding_repudiation_rights).
narrative_ontology:constraint_vindicates(family_law_authority__muslim_shariat_reading, divine_law_authority_over_marriage).
narrative_ontology:constraint_vindicates(family_law_authority__muslim_shariat_reading, wife_owned_mahr_property).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Derive marriage and divorce rules from Quranic injunctions, prophetic practice, consensus, and analogical reasoning, and maintain the Sunni schools plus Shia jurisprudence. They define what makes a nikah valid (offer and acceptance, witnesses, mahr), what grounds a wife's dissolution petition, and how custody is allocated. Their standing depends on the community's continuing acceptance of their interpretive authority; individual jurists can move between schools and institutions, but the class cannot exit the tradition it interprets.
narrative_ontology:constraint_stakeholder(family_law_authority__muslim_shariat_reading, classical_fiqh_jurists, agenda_setter,
    institutional, generational, constrained, global).

% Register marriages, certify divorces, and arbitrate family disputes in darul qaza networks; some hold statutory posts as qazi registrars. Their decisions are recognized by the community and partly by state courts, which can override them. They draw fees and standing from administering marriage, and they are bound by what the Boards and the schools allow them to decide.
narrative_ontology:constraint_stakeholder(family_law_authority__muslim_shariat_reading, qadi_and_shariat_adjudicators, agenda_setter,
    institutional, generational, constrained, national).

% Claim to speak for the community on personal law, issue model nikahnamas, coordinate with qazis, and negotiate with the state over legislation. They hold interpretive and representative authority rather than gains from individual marriages, and their claim to represent all Muslims while excluding women from most internal decision-making is disputed by rival organizations. They exist only as long as the community's identity claim holds.
narrative_ontology:constraint_stakeholder(family_law_authority__muslim_shariat_reading, personal_law_governing_boards, agenda_setter,
    organized, generational, constrained, national).

% May end the marriage by talaq, may take up to four wives subject to school-specific conditions, and hold guardianship priority over children. They owe mahr and maintenance and must observe iddah and equitable-treatment requirements. Their position combines a unilateral exit right with substantial financial obligations; they can also marry under the civil statute or use another school's forum.
narrative_ontology:constraint_stakeholder(family_law_authority__muslim_shariat_reading, husbands_holding_repudiation_rights, beneficiary,
    moderate, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(family_law_authority__muslim_shariat_reading, husbands_holding_repudiation_rights, payer).

% Hold a mahr claim and a maintenance right, but must usually obtain the husband's consent for khul' (often by returning mahr) or prove enumerated grounds in court for faskh (non-support, cruelty, desertion, impotence). Legal aid, family support, and custody presumptions constrain the choice; leaving without a dissolution forfeits maintenance and weakens her custody position. She bears the marriage and its costs without holding the exit.
narrative_ontology:constraint_stakeholder(family_law_authority__muslim_shariat_reading, wives_without_delegated_divorce, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(family_law_authority__muslim_shariat_reading, wives_without_delegated_divorce, beneficiary).

% Negotiated tafwid al-talaq or condition clauses into the nikahnama, or married under a school or civil regime with broader dissolution access. She operates in the same legal framework as other wives but has literacy, assets, or family backing that turns a paper right into leverage; she can often exit without the husband's consent, at the price of mahr concessions.
narrative_ontology:constraint_stakeholder(family_law_authority__muslim_shariat_reading, wives_holding_delegated_divorce_clauses, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(family_law_authority__muslim_shariat_reading, wives_holding_delegated_divorce_clauses, beneficiary).

% Live with the consequences of a contract they were not party to. Custody (hadana) goes to the mother in early years in most schools, but guardianship (wilaya) over education, marriage, and property rests with the father or paternal line; after divorce they move between households on terms adults and courts set.
narrative_ontology:constraint_stakeholder(family_law_authority__muslim_shariat_reading, children_under_paternal_guardianship, payer,
    powerless, generational, trapped, national).

% Apply personal law under the 1937 Act, gave women judicial divorce grounds in 1939, ruled on maintenance in 1985, voided instant triple talaq in 2017, and saw it criminalized in 2019. They also administer the civil alternative under the Special Marriage Act. They are constrained by constitutional guarantees of religious freedom (Articles 25-26), electoral pressure, and the directive principle favoring a uniform civil code (Article 44).
narrative_ontology:constraint_stakeholder(family_law_authority__muslim_shariat_reading, state_family_courts, agenda_setter,
    institutional, generational, constrained, national).

% Petitioners and organizations arguing that women are excluded from interpreting and governing their own personal law. They litigate, draft model contracts, run shelters and counseling, and are refused seats in the Boards. They carry the arrangement's costs and are kept out of the room where its terms are set; their voice enters through courts more than through community institutions.
narrative_ontology:constraint_stakeholder(family_law_authority__muslim_shariat_reading, muslim_women_reform_movements, excluded,
    organized, biographical, constrained, national).

% Study the family_law_authority kernel across religious and secular readings, comparing how each authority structure distributes exit rights, property, and custody. They sit in no party's seat; their analysis informs courts, reformers, and other traditions.
narrative_ontology:constraint_stakeholder(family_law_authority__muslim_shariat_reading, comparative_family_law_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(family_law_authority__muslim_shariat_reading, husbands_holding_repudiation_rights).
narrative_ontology:fixing_cost_class(family_law_authority__muslim_shariat_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Fixes the legal-moral status of a marriage so that paternity, legitimacy, mutual maintenance, dower property, and inheritance shares are determinate, and gives a community without a single modern legislature a recognized procedure for forming and dissolving households.
% TRANSFER_FUNCTION: Moves mahr from husband to wife (prompt or deferred), maintenance from husband to wife and children during marriage and iddah, cooperation and obedience claims from wife to husband, guardianship authority over children from mother's custody toward the paternal line, and interpretive authority from the community to jurists and boards.
% ABSENT_VOICES: Women kept out of the boards and juristic bodies that define their own personal law; wives whose marriages were contracted by guardians; children whose custody is allocated without their voice. They would argue for equal dissolution access, consent requirements for polygyny, and shared custody; women's reform movements carry part of this voice into courtrooms but not into the boards' chambers.
% DISAPPEARANCE_RATIONALE: Muslim marriages, dower claims, inheritance shares, custody presumptions, and the authority of qazis and boards would all lose their legal footing; the community would reorganize around civil marriage, other schools of interpretation, or new institutions. The wife-owned mahr property and the inheritance shares are particularly load-bearing.
% FOUNDING_PROBLEM: How to regulate marriage, paternity, property transfer, and family obligation in a community of believers without a unified state, using revealed sources and prophetic practice as the constitution of family life.
% FOUNDING_PROBLEM_CORROBORATION: The juristic establishment attests the problem is live and that the revealed framework is its solution. Outside the beneficiary set, Indian courts (Shayara Bano, 2017), women's movements, and comparative scholars attest that the dissolution asymmetry's protective rationale is no longer tenable while the status and property functions remain live. No single source outside the benefiting parties attests the whole; the contest is over which parts are live.
narrative_ontology:disappearance_verdict(family_law_authority__muslim_shariat_reading, world_rearranges).
narrative_ontology:founding_problem_status(family_law_authority__muslim_shariat_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(family_law_authority__muslim_shariat_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(family_law_authority__muslim_shariat_reading, 'none', 1).
narrative_ontology:epsilon_provenance(family_law_authority__muslim_shariat_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(family_law_authority__muslim_shariat_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(family_law_authority__muslim_shariat_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(family_law_authority__muslim_shariat_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as what I believe is descriptively true of the arrangement's operation, independent of the claimed type. Extractiveness ends at 0.58: the arrangement transfers real property to wives (mahr, maintenance during marriage and iddah) while allocating dissolution authority asymmetrically by gender and permitting polygyny, so the asymmetry is substantial without being total. Suppression ends at 0.55: the forum is socially near-inescapable and has historically denied women exit, but civil marriage under the Special Marriage Act is a statutory alternative, courts have intervened (1939, 1985, 2001, 2017), and the Boards' authority is contested. Theater is 0.35: the 'contract' framing is partly performative where consent is mediated by guardians and where the Boards claim to speak for a community while excluding women from interpretation, yet the status, paternity, property, and inheritance functions are genuine. Accessibility collapse is 0.50: alternatives exist (civil marriage, reformist readings, other schools, forum-shopping) but each carries high social cost. Resistance is 0.55: litigant and movement pressure meets organized counter-pressure. The series share one grid (1937, 1950, 1970, 1986, 2001, 2017, 2019, 2024): the Shah Bano reversal (1986) appears as a local peak and the 2017 judgment and 2019 Act as a partial decline. The pattern is event-driven, not cyclical. Boltzmann: identity_coordination is declared because the dominant function is fixing legal-moral status (spouse, legitimacy, mahram relations, inheritance), whose failure would most directly dissolve the coordination problem; the type's complexity offset accommodates real interpretive complexity but does not excuse the asymmetric exit structure.
 *
 * PERSPECTIVAL GAP:
 *   The jurists' and Boards' seats see a divinely ordered coordination that protects women through dower and maintenance; the wives_without_delegated_divorce seat sees the same rules as a structure in which exit depends on the other party's consent or a court's discretionary grounds; the husband's seat experiences obligations (mahr, nafaqah) more than privileges, though it holds the unilateral exit. The engine computes per-seat types from power and exit options; the story-level claim does not adjudicate between these experiences.
 *
 * DIRECTIONALITY LOGIC:
 *   Husbands holding repudiation rights sit nearest the beneficiary end: they hold the unilateral exit, the polygyny option, and guardianship priority, though their mahr and maintenance obligations modulate rather than reverse that position. Wives and children sit near the target end: trapped exit plus high costs (returned mahr for khul', custody loss, maintenance loss) places wives_without_delegated_divorce nearer the full-target end than wives with negotiated clauses, whose constrained exit lowers their derived target position. Jurists and Boards are agenda setters whose position is near symmetric: they regulate but also depend on the community's continuing acceptance. State courts are mixed, enforcing personal law while also reforming it, so their position straddles the middle. Reform movements are excluded rather than coordinated; their costs are real but they are not in the derivation set.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two symmetric errors. Reading the mahr and maintenance flows alone would yield pure coordination: a property-transfer institution many women affirmatively rely on. Reading the exit asymmetry alone would yield pure extraction: coercion behind a religious cover. The tangled-rope claim records that both are true of the same structure, since coordination and extraction share the contract. The R5 mismatch rule reads founding_problem_status against disappearance_verdict: with status contested and verdict world_rearranges no capture or zombie flag fires. If evidence showed the founding problem dead for the dissolution rules while the arrangement persists, the flag would fire and be cross-checked against the theater/piton path, which the 0.35 theater ratio does not support.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the family_law_authority kernel: where is the disagreement with the sibling readings located, and what would a sibling reading change structurally?',
    'Compare the readings'' axioms and authority_grounding: the shared kernel is who holds authority over marriage formation and dissolution; the readings differ on its source (revealed text and juristic interpretation, ecclesiastical office, dharmic custom, Zoroastrian community law, or state legislation).',
    'Adopting the secular_contractual reading would shift authority_grounding from lineage to state legislation, relocate the victim set from wives inside religious forums to parties bound by default state rules, and change the epsilon referent from the shariat to the civil code.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-frame location of this reading within the family_law_authority kernel.').

omega_variable(
    triple_talaq_essential_or_contingent,
    'Is unilateral instant triple talaq essential to this reading, or a contingent Hanafi-Maliki doctrine that the tradition itself can and does contest?',
    'Compare madhhab positions and post-2019 Indian practice: Shafi''i and Hanbali jurists and many contemporary scholars treat three pronouncements in one sitting as one, or as a sinful innovation, while Hanafi and Maliki courts historically gave them effect.',
    'If contingent, part of the measured extraction belongs to a particular school rather than to the reading''s core, and a reformed reading''s epsilon would be lower.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(triple_talaq_essential_or_contingent, empirical, 'Whether the 2019 ban removed a core element or a school-specific one.').

omega_variable(
    mahr_protective_or_consideration,
    'Does mahr operate as the wife''s economic protection (a restraint on arbitrary repudiation, a property right) or as consideration that prices the marriage and is reclaimed through khul''?',
    'Study prompt versus deferred mahr, collection rates, amounts relative to household income, and the share returned in khul'' dissolutions.',
    'If protective and collected, the wives'' directionality moves toward symmetric and epsilon falls; if nominal and reclaimed, the wives'' seat is nearer a full target.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(mahr_protective_or_consideration, empirical, 'The structural meaning of the dower transfer.').

omega_variable(
    consent_under_guardianship,
    'How substantively real is the wife''s consent (rida) when a wali contracts the marriage, given the schools'' differences (Hanafi adult woman contracts herself; Shafi''i requires the wali)?',
    'Comparative legal analysis plus registration data on ages, proxies, and annulments for marriages contracted without the woman''s consent.',
    'If consent is nominal, the suppression measure understates the constraint and the wives'' seat shifts toward a more coercive classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consent_under_guardianship, empirical, 'Whether consent is substantive or formal.').

omega_variable(
    state_codification_capture,
    'Does state codification (the 1937 Shariat Application Act, the 2019 Act) express the shariat reading, or convert it into a different constraint (state legal pluralism) that the reading only legitimates?',
    'Trace enforcement: who prosecutes under the 2019 Act, how remedies are distributed, and whether the Boards'' authority rises or falls under state action.',
    'If the state is the real enforcement structure, the agenda_setter seat belongs to state institutions rather than jurists and the beneficiary set changes.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(state_codification_capture, conceptual, 'Whether the constraint is religious authority or state legal pluralism.').

omega_variable(
    suppression_internalized_or_structural,
    'Is the low exit rate for wives driven by structural barriers (court access, mahr return, custody) or by internalized norms (divorce stigma, family honor, religious obligation)?',
    'Post-reform trajectory: observe whether exit rates rise after the 2017-2019 changes once the structural barriers partly fall.',
    'If internalized, effective suppression is higher than the structural measure suggests and travels with the agent after legal exit becomes available.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_internalized_or_structural, empirical, 'Structural versus internalized suppression mechanism.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(family_law_authority__muslim_shariat_reading, 1937, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fla_muslim_shariat_tr_t1937, family_law_authority__muslim_shariat_reading, theater_ratio, 1937, 0.22).
narrative_ontology:measurement(fla_muslim_shariat_tr_t1950, family_law_authority__muslim_shariat_reading, theater_ratio, 1950, 0.22).
narrative_ontology:measurement(fla_muslim_shariat_tr_t1970, family_law_authority__muslim_shariat_reading, theater_ratio, 1970, 0.26).
narrative_ontology:measurement(fla_muslim_shariat_tr_t1986, family_law_authority__muslim_shariat_reading, theater_ratio, 1986, 0.34).
narrative_ontology:measurement(fla_muslim_shariat_tr_t2001, family_law_authority__muslim_shariat_reading, theater_ratio, 2001, 0.38).
narrative_ontology:measurement(fla_muslim_shariat_tr_t2017, family_law_authority__muslim_shariat_reading, theater_ratio, 2017, 0.4).
narrative_ontology:measurement(fla_muslim_shariat_tr_t2019, family_law_authority__muslim_shariat_reading, theater_ratio, 2019, 0.38).
narrative_ontology:measurement(fla_muslim_shariat_tr_t2024, family_law_authority__muslim_shariat_reading, theater_ratio, 2024, 0.35).

% Extraction over time
narrative_ontology:measurement(fla_muslim_shariat_be_t1937, family_law_authority__muslim_shariat_reading, base_extractiveness, 1937, 0.6).
narrative_ontology:measurement(fla_muslim_shariat_be_t1950, family_law_authority__muslim_shariat_reading, base_extractiveness, 1950, 0.59).
narrative_ontology:measurement(fla_muslim_shariat_be_t1970, family_law_authority__muslim_shariat_reading, base_extractiveness, 1970, 0.61).
narrative_ontology:measurement(fla_muslim_shariat_be_t1986, family_law_authority__muslim_shariat_reading, base_extractiveness, 1986, 0.68).
narrative_ontology:measurement(fla_muslim_shariat_be_t2001, family_law_authority__muslim_shariat_reading, base_extractiveness, 2001, 0.66).
narrative_ontology:measurement(fla_muslim_shariat_be_t2017, family_law_authority__muslim_shariat_reading, base_extractiveness, 2017, 0.63).
narrative_ontology:measurement(fla_muslim_shariat_be_t2019, family_law_authority__muslim_shariat_reading, base_extractiveness, 2019, 0.61).
narrative_ontology:measurement(fla_muslim_shariat_be_t2024, family_law_authority__muslim_shariat_reading, base_extractiveness, 2024, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(fla_muslim_shariat_su_t1937, family_law_authority__muslim_shariat_reading, suppression_requirement, 1937, 0.52).
narrative_ontology:measurement(fla_muslim_shariat_su_t1950, family_law_authority__muslim_shariat_reading, suppression_requirement, 1950, 0.54).
narrative_ontology:measurement(fla_muslim_shariat_su_t1970, family_law_authority__muslim_shariat_reading, suppression_requirement, 1970, 0.58).
narrative_ontology:measurement(fla_muslim_shariat_su_t1986, family_law_authority__muslim_shariat_reading, suppression_requirement, 1986, 0.68).
narrative_ontology:measurement(fla_muslim_shariat_su_t2001, family_law_authority__muslim_shariat_reading, suppression_requirement, 2001, 0.66).
narrative_ontology:measurement(fla_muslim_shariat_su_t2017, family_law_authority__muslim_shariat_reading, suppression_requirement, 2017, 0.64).
narrative_ontology:measurement(fla_muslim_shariat_su_t2019, family_law_authority__muslim_shariat_reading, suppression_requirement, 2019, 0.6).
narrative_ontology:measurement(fla_muslim_shariat_su_t2024, family_law_authority__muslim_shariat_reading, suppression_requirement, 2024, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(family_law_authority__muslim_shariat_reading, identity_coordination).
narrative_ontology:affects_constraint(family_law_authority__muslim_shariat_reading, family_law_authority__christian_canonical_reading).
narrative_ontology:affects_constraint(family_law_authority__muslim_shariat_reading, family_law_authority__hindu_dharmashastra_reading).
narrative_ontology:affects_constraint(family_law_authority__muslim_shariat_reading, family_law_authority__parsi_zoroastrian_reading).
narrative_ontology:affects_constraint(family_law_authority__muslim_shariat_reading, family_law_authority__secular_contractual_reading).

% DUAL FORMULATION NOTE:
% Constraint family for kernel family_law_authority: five readings of one kernel, decomposed per the epsilon-invariance principle. This reading (muslim_shariat) is contract-based under revealed law; its authority structure shapes the legitimacy conditions of the sibling readings in a plural legal order, especially the secular reading, whose constitutional limits are defined against religious personal law. Each reading carries its own epsilon, beneficiaries, and victims; they are linked, not averaged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
