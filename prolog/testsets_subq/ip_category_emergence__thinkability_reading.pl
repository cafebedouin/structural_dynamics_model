% ============================================================================
% CONSTRAINT STORY: ip_category_emergence__thinkability_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ip_category_emergence__thinkability_reading, []).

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
 *   constraint_id: ip_category_emergence__thinkability_reading
 *   human_readable: Statutory Copyright as Category Emergence (Thinkability Reading, 1710)
 *   domain: legal/intellectual_property/historical_jurisprudence
 *
 * SUMMARY:
 *   In 1710 the English Parliament enacted the Statute of Anne, the first
 *   general statute vesting the right to print and sell a work in its author
 *   for a limited term. Legal historians describe the event two ways: as the
 *   moment printed expression became a recognized kind of property, and as
 *   the moment the guild's private copy was relabeled. This file is the
 *   thinkability reading of the ip_category_emergence kernel: the claim is
 *   that 1710 marks a change in conceptual space, not merely in who held
 *   what. Before 1710, disputes over printing were conducted in the
 *   vocabulary of Stationers' copy, Crown patent, and licensing; afterwards,
 *   copy right was available as a distinct category that authors,
 *   booksellers, and courts could deploy against privilege. The sibling
 *   readings are first_holding_reading (the author entered the set of
 *   legitimate claimants) and synchronic_diachronic_seam (a test of whether
 *   the two descriptions are formally independent or a temporal-framing
 *   artifact). Following the epsilon-invariance principle, this file authors
 *   only the thinkability reading: the referent is the standing 1710
 *   arrangement, and the sibling readings are separate constraints, not
 *   parameters of this one.
 *
 * KEY AGENTS:
 *   - london_book_trade: primary beneficiary (organized/mobile) - captured the revenue stream the statute formalized
 *   - authors_of_works: named claimant and practical transferor (moderate/constrained)
 *   - provincial_and_scottish_printers: primary target of enforcement (organized/constrained)
 *   - reading_public: cost-bearer and eventual public-domain beneficiary (powerless/constrained)
 *   - english_courts_of_law_and_equity: interpretive authority (institutional/analytical)
 *   - parliament_and_crown: enacting authority (institutional/mobile)
 *   - unproperited_hack_writers: excluded from the definition (powerless/trapped)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ip_category_emergence__thinkability_reading, 0.52).
domain_priors:suppression_score(ip_category_emergence__thinkability_reading, 0.55).
domain_priors:theater_ratio(ip_category_emergence__thinkability_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ip_category_emergence__thinkability_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(ip_category_emergence__thinkability_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(ip_category_emergence__thinkability_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ip_category_emergence__thinkability_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(ip_category_emergence__thinkability_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ip_category_emergence__thinkability_reading, tangled_rope).
narrative_ontology:human_readable(ip_category_emergence__thinkability_reading, "Statutory Copyright as Category Emergence (Thinkability Reading, 1710)").
narrative_ontology:topic_domain(ip_category_emergence__thinkability_reading, "legal/intellectual_property/historical_jurisprudence").

domain_priors:requires_active_enforcement(ip_category_emergence__thinkability_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ip_category_emergence__thinkability_reading, 'f1d239a2-506f-4797-a3da-50a02acbd437').
narrative_ontology:cs_kernel_codification('f1d239a2-506f-4797-a3da-50a02acbd437', fixed_text).
narrative_ontology:cs_authority_grounding('f1d239a2-506f-4797-a3da-50a02acbd437', practice).
narrative_ontology:cs_interpretation_layer_present('f1d239a2-506f-4797-a3da-50a02acbd437').
narrative_ontology:cs_reading_relation('f1d239a2-506f-4797-a3da-50a02acbd437', ip_category_emergence__first_holding_reading, influences).
narrative_ontology:cs_reading_relation('f1d239a2-506f-4797-a3da-50a02acbd437', ip_category_emergence__synchronic_diachronic_seam, coexists_with).
narrative_ontology:cs_axiom('f1d239a2-506f-4797-a3da-50a02acbd437', foundational, category_emergence_precedes_claimant_occupancy).
narrative_ontology:cs_axiom_status(category_emergence_precedes_claimant_occupancy, holdable).
narrative_ontology:cs_axiom_grounding('f1d239a2-506f-4797-a3da-50a02acbd437', category_emergence_precedes_claimant_occupancy, empirically_contingent).
narrative_ontology:cs_axiom('f1d239a2-506f-4797-a3da-50a02acbd437', secondary, copy_right_distinct_from_guild_privilege).
narrative_ontology:cs_axiom_status(copy_right_distinct_from_guild_privilege, holdable).
narrative_ontology:cs_axiom_grounding('f1d239a2-506f-4797-a3da-50a02acbd437', copy_right_distinct_from_guild_privilege, conventional).
narrative_ontology:cs_reference_frame('f1d239a2-506f-4797-a3da-50a02acbd437', limited_term_statutory_bargain).
narrative_ontology:cs_drift_state('f1d239a2-506f-4797-a3da-50a02acbd437', contemporary_digital_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('f1d239a2-506f-4797-a3da-50a02acbd437', '').
narrative_ontology:cs_kernel_id(ip_category_emergence__thinkability_reading, ip_category_emergence).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ip_category_emergence__thinkability_reading, london_book_trade).
narrative_ontology:constraint_beneficiary(ip_category_emergence__thinkability_reading, authors_of_works).
narrative_ontology:constraint_victim(ip_category_emergence__thinkability_reading, provincial_and_scottish_printers).
narrative_ontology:constraint_victim(ip_category_emergence__thinkability_reading, reading_public).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(ip_category_emergence__thinkability_reading, reading_public).
narrative_ontology:constraint_victim(ip_category_emergence__thinkability_reading, authors_of_works).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The London booksellers and publishers who financed printing and, in practice, acquired the copies from authors. They petitioned for the 1710 Act, registered titles at Stationers' Hall, and then litigated in Chancery for a perpetual common-law copyright beyond the statute's term. The statutory category formalized a revenue stream they already controlled through guild copy, and let them defend it as property rather than as privilege.
narrative_ontology:constraint_stakeholder(ip_category_emergence__thinkability_reading, london_book_trade, beneficiary,
    organized, biographical, mobile, national).

% Writers and playwrights who were named in the statute as the original owners of the copy. Most sold their manuscripts outright to booksellers for a one-time payment and never exploited the term; a few with market leverage did. The category made them the legitimate claimant in law, while the economics of printing kept the value of the right with whoever financed the press.
narrative_ontology:constraint_stakeholder(ip_category_emergence__thinkability_reading, authors_of_works, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(ip_category_emergence__thinkability_reading, authors_of_works, payer).

% Printers in Edinburgh, Dublin, and English provincial towns who reprinted London titles after statutory terms lapsed or where they judged the Act not to bind them. They argued that the statute's term was the whole right and that a perpetual common-law copyright was a monopoly against the public interest. They bore the injunctions, seizures, and litigation the London trade brought against them; Alexander Donaldson's appeal to the House of Lords was their most visible exit attempt.
narrative_ontology:constraint_stakeholder(ip_category_emergence__thinkability_reading, provincial_and_scottish_printers, payer,
    organized, biographical, constrained, regional).

% Buyers of books, pamphlets, and plays who paid the prices the London trade set, and who eventually gained from the public domain after terms expired. They had no seat at the table when copy right was defined, though the statute recited their interest in learning as its purpose. Cheaper Scottish and Irish reprints were their main practical alternative, and the enforcement campaign was aimed at exactly those imports.
narrative_ontology:constraint_stakeholder(ip_category_emergence__thinkability_reading, reading_public, payer,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(ip_category_emergence__thinkability_reading, reading_public, beneficiary).

% The Court of Chancery, the King's Bench, and, on final appeal, the House of Lords interpreted what the 1710 Act created: a statutory right with a limited term, or a supplement to a pre-existing common-law property. Chancery granted injunctions against reprinters; the Lords divided over the question in 1774. Their interpretive practice is where the category's meaning was stabilized.
narrative_ontology:constraint_stakeholder(ip_category_emergence__thinkability_reading, english_courts_of_law_and_equity, agenda_setter,
    institutional, generational, analytical, national).

% The legislature that enacted the 1710 statute and the Crown whose licensing regime it partly displaced. Parliament set the term, the registration requirement, and the price controls, and could revise the arrangement at will. Its interest lay in encouraging learning, managing the press, and answering the book trade's petitions rather than in any single claimant's rents.
narrative_ontology:constraint_stakeholder(ip_category_emergence__thinkability_reading, parliament_and_crown, agenda_setter,
    institutional, generational, mobile, national).

% Writers who worked for the booksellers for small fees on compilations, translations, and serials, without the standing or capital to hold a copy or litigate one. The debate over copy right was conducted by the trade, the courts, and a few celebrated authors; the laboring writer whose work was the substance of the right was not a party to its definition.
narrative_ontology:constraint_stakeholder(ip_category_emergence__thinkability_reading, unproperited_hack_writers, excluded,
    powerless, immediate, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ip_category_emergence__thinkability_reading, london_book_trade).
narrative_ontology:fixing_cost_class(ip_category_emergence__thinkability_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Replaced the Stationers' Company's perpetual private copy and the Crown's licensing prerogative with a public, uniform, time-limited title in printed works, registered at Stationers' Hall and terminating in a public domain. This gave the book trade a stable basis for investment and gave readers and later authors a defined terminus to the exclusive right.
% TRANSFER_FUNCTION: Moves the exclusive right to print and sell a work from the guild collectively to the author in the first instance, and, through assignment, moves the revenue stream from that right from authors and readers to the London booksellers who financed publication; it also moves the cost of enforcement onto the public courts while the benefit accrues to the trade.
% ABSENT_VOICES: Laboring hack writers, who had no capital or standing to hold a copy, and the Scottish and Irish reading publics, who preferred cheap reprints but had no vote in Parliament. The statute's recited beneficiary, the encouragement of learned men, was largely absent from the room where term and enforcement were defined.
% DISAPPEARANCE_RATIONALE: If the category of ownable expression vanished overnight, the modern publishing, music, film, and software industries, together with their contracts, registries, and courts, would have to reorganize around some other basis for excluding copiers, such as patronage, secrecy, or guild privilege. The 1710 settlement is the ancestor of the arrangement under which expressive works are property.
% FOUNDING_PROBLEM: After the Licensing Act lapsed in 1695, London booksellers faced unregulated reprinting while their guild copies had no statutory foundation, and authors had no recognized economic claim in their works. The Statute of Anne was presented as the solution: secure a term-limited right to authors, register titles, and thereby encourage learning while suppressing piracy.
% FOUNDING_PROBLEM_CORROBORATION: The London book trade attests the problem as piracy and the solution as property. Scottish printers such as Alexander Donaldson and their counsel, together with the House of Lords' 1774 division and later legal historians, attest a different founding problem: the guild's monopoly seeking statutory reinforcement. Each attestation comes from outside the other party's interest; no neutral contemporary source fixes which problem the Act actually solved.
narrative_ontology:disappearance_verdict(ip_category_emergence__thinkability_reading, world_rearranges).
narrative_ontology:founding_problem_status(ip_category_emergence__thinkability_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ip_category_emergence__thinkability_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ip_category_emergence__thinkability_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ip_category_emergence__thinkability_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ip_category_emergence__thinkability_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ip_category_emergence__thinkability_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ip_category_emergence__thinkability_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim: tangled_rope. The 1710 settlement has a real coordination function - it replaced a perpetual private guild copy and a licensing prerogative with a public, uniform, registered, time-limited title and a defined public domain, which is why it survived and why later legal systems copied it. It also carried asymmetric extraction through the same structure: the London book trade that drafted the Act acquired the copies from authors and, for six decades, asserted a perpetual common-law right on top of the statute while enforcing it against provincial and Scottish reprinters. Metrics are authored as descriptive judgments, independent of the claim. Extractiveness 0.52: the rent is real but bounded by the term and by import competition. Suppression 0.55: enforcement ran through Chancery injunctions, customs seizures, and registration rather than physical force. Theater 0.28: the encouragement-of-learning recital is partly performative, but the public-domain terminus was real and was exercised after 1774. Accessibility collapse 0.62: the property frame became the default way to think about expression, though patronage, privilege, and common-law alternatives stayed live into the nineteenth century. Resistance 0.5: Scottish and Irish printers, some peers, and readers contested the perpetual claim. The measurement series uses one shared six-point grid so no metric is substituted at an unauthored time point; the post-1774 dip and the later rise track the public domain, then the long expansion of terms.
 *
 * PERSPECTIVAL GAP:
 *   From the London trade's seat the statute is a coordination achievement that protects investment against piracy. From the Scottish printer's seat it is an enforced monopoly whose term is the only limit on London's prices. From the author's seat it is a formal empowerment that pays once and transfers the stream. From the reader's seat it is a price-raising exclusion dressed as encouragement of learning. The engine computes these per-seat types from the structural data; this reading's claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are the London book trade and authors; declared victims are the provincial/Scottish printers and the reading public. The derivation gives the book trade a low d (beneficiary, mobile, able to work both the statutory and common-law forums), the printers and readers a high d (targets, constrained exit), and authors a low d because the statute names them the original owners. That last derivation is structurally wrong for the class: most authors assigned the copy for a one-off payment and never exploited the term, so their position is closer to symmetric than to beneficiary. The override (moderate -> 0.55) corrects it. Courts and Parliament sit outside the transfer as agenda-setters with analytical and mobile exit; their d is not overridden.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate was the 1710 bargain: a limited term for authors in exchange for a public domain. That mandate has drifted - terms extended from fourteen years to life-plus-seventy, registration was abolished, and the typical holder is now a corporate assignee rather than the author the statute named. The category itself is not atrophied (a piton claim would be wrong here) - it is more operative than ever - but the bargain's justifying function has outlived its original design. The classification question is not whether the constraint is theatrical, but whether the extraction measured at 0.52 is the residue of a coordination function that no longer matches the mandate. The R5 status is contested because the trade and modern rights-holders attest the founding problem (piracy, underinvestment) as still live while historians and user-side advocates attest it as solved and the arrangement as rent-preserving.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'Is the thinkability reading (category emergence) the correct description of the 1710 event, or does the first_holding reading (claimant-set occupancy change) describe the same evidence better?',
    'The synchronic_diachronic_seam''s M4/M5 collapse test: if the conceptual-vocabulary change and the claimant-set change cannot be independently dated or measured from the same records, the two readings are not formally independent.',
    'If the seam shows the readings collapse, the thinkability reading''s distinctive axiom (category precedes claimant) is a temporal-framing artifact and the kernel has one constraint, not two; if independent, both readings stand as separate constraints with separate epsilon.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Committer-axis under-determination: which reading of the kernel the 1710 evidence supports.').

omega_variable(
    ip_vocabulary_preexistence,
    'Did pre-1710 disputants really lack the vocabulary of intellectual property, or is the apparent gap an artifact of the surviving records?',
    'Archival survey of Stationers'' petitions, Chancery bills, and pamphlet disputes before 1710 for terms treating a work as the author''s property rather than the guild''s copy.',
    'If authorial-property language was already in use, the category-emergence claim weakens and the first-holding reading gains relative weight; if absent, the thinkability reading''s structural delta is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ip_vocabulary_preexistence, empirical, 'Whether the 1710 vocabulary shift is real or a records artifact.').

omega_variable(
    copy_right_privilege_boundary,
    'Did copy right after 1710 function as a genuinely new category, or did it continue the Stationers'' copy under a new name?',
    'Comparison of the parties and remedies before and after 1710: whether non-stationers could hold and enforce the right, and whether the term actually terminated in practice in the post-1774 reprint markets.',
    'If the practical incidents are continuous with guild copy, the thinkability reading''s claim is nominal and the constraint''s extraction is higher (a relabeled privilege); if discontinuous, the category emergence is real and the coordination component is larger.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(copy_right_privilege_boundary, empirical, 'Whether 1710 created a new category or renamed an old privilege.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ip_category_emergence__thinkability_reading, 0, 300).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ip_c_tr_t0, ip_category_emergence__thinkability_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(ip_c_tr_t60, ip_category_emergence__thinkability_reading, theater_ratio, 60, 0.4).
narrative_ontology:measurement(ip_c_tr_t120, ip_category_emergence__thinkability_reading, theater_ratio, 120, 0.25).
narrative_ontology:measurement(ip_c_tr_t180, ip_category_emergence__thinkability_reading, theater_ratio, 180, 0.2).
narrative_ontology:measurement(ip_c_tr_t240, ip_category_emergence__thinkability_reading, theater_ratio, 240, 0.3).
narrative_ontology:measurement(ip_c_tr_t300, ip_category_emergence__thinkability_reading, theater_ratio, 300, 0.28).

% Extraction over time
narrative_ontology:measurement(ip_c_be_t0, ip_category_emergence__thinkability_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(ip_c_be_t60, ip_category_emergence__thinkability_reading, base_extractiveness, 60, 0.55).
narrative_ontology:measurement(ip_c_be_t120, ip_category_emergence__thinkability_reading, base_extractiveness, 120, 0.44).
narrative_ontology:measurement(ip_c_be_t180, ip_category_emergence__thinkability_reading, base_extractiveness, 180, 0.48).
narrative_ontology:measurement(ip_c_be_t240, ip_category_emergence__thinkability_reading, base_extractiveness, 240, 0.5).
narrative_ontology:measurement(ip_c_be_t300, ip_category_emergence__thinkability_reading, base_extractiveness, 300, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(ip_c_su_t0, ip_category_emergence__thinkability_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(ip_c_su_t60, ip_category_emergence__thinkability_reading, suppression_requirement, 60, 0.65).
narrative_ontology:measurement(ip_c_su_t120, ip_category_emergence__thinkability_reading, suppression_requirement, 120, 0.45).
narrative_ontology:measurement(ip_c_su_t180, ip_category_emergence__thinkability_reading, suppression_requirement, 180, 0.55).
narrative_ontology:measurement(ip_c_su_t240, ip_category_emergence__thinkability_reading, suppression_requirement, 240, 0.6).
narrative_ontology:measurement(ip_c_su_t300, ip_category_emergence__thinkability_reading, suppression_requirement, 300, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ip_category_emergence__thinkability_reading, resource_allocation).
narrative_ontology:affects_constraint(ip_category_emergence__thinkability_reading, first_holding_reading).
narrative_ontology:affects_constraint(ip_category_emergence__thinkability_reading, synchronic_diachronic_seam).

% DUAL FORMULATION NOTE:
% The ip_category_emergence kernel is one event described by multiple constraints. thinkability_reading: the category became thinkable. first_holding_reading: the legitimate claimant set changed. synchronic_diachronic_seam: tests whether those two descriptions are independent or a temporal-framing artifact. They share the same referent (the standing 1710 arrangement) and are linked as a constraint family; their epsilons may differ because each reading attends to different structural features, and no story averages over the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(ip_category_emergence__thinkability_reading, moderate, 0.55).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
