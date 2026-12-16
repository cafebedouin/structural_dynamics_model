% ============================================================================
% CONSTRAINT STORY: statute_of_anne_ip_foundation__institutional_reallocation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_statute_of_anne_ip_foundation__institutional_reallocation_reading, []).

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
 *   constraint_id: statute_of_anne_ip_foundation__institutional_reallocation_reading
 *   human_readable: Statute of Anne Copy Reallocation (institutional reallocation reading)
 *   domain: legal_history/intellectual_property/institutional_economics
 *
 * SUMMARY:
 *   Eight Anne c. 19 (1710) moved the exclusive right to print a book out of
 *   the Stationers' Company's corporate copy and into the person of the
 *   author, 'for their own benefit', for a term of years. It followed the
 *   1695 lapse of the Licensing Act, which left the Company's copy without
 *   statutory footing while the Scottish and Irish presses reprinted London
 *   titles freely. The Act gave fourteen years for new works, renewable for
 *   fourteen more if the author survived; twenty-one years for books already
 *   printed; protection only on entry in the Company's Register Book; nine
 *   deposit copies for the libraries; and a price-complaint procedure. This
 *   reading treats the Act as an institutional reallocation rather than a
 *   conceptual founding: the copy was already an alienable, mortgageable,
 *   inheritable interest, and what changed was whose name held it. Authors
 *   entered the space the Company vacated, and the London booksellers bought
 *   the space from the authors by assignment while the Company kept the
 *   register and its fees. The next sixty-four years of litigation over
 *   whether a perpetual common-law copy survived the statute, ended by the
 *   House of Lords in 1774, are the working-out of that occupancy question.
 *
 * KEY AGENTS:
 *   - london_booksellers: Primary beneficiary (powerful/mobile) - collect the statutory term by assignment and finance its enforcement
 *   - authors_title_holders: Formal rightsholders, practical payers (moderate/constrained) - receive the vested title and sell it
 *   - stationers_company: Displaced monopoly holder (organized/constrained) - loses the estate, keeps the register
 *   - chancery_courts: Enforcement seat (institutional/analytical) - interpret and cut off the term
 *   - scottish_booksellers: Unauthorized reprinters subject to forfeiture (organized/constrained)
 *   - reading_public: Excluded seat (powerless/constrained) - nominally legislated for, procedurally absent
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(statute_of_anne_ip_foundation__institutional_reallocation_reading, 0.58).
domain_priors:suppression_score(statute_of_anne_ip_foundation__institutional_reallocation_reading, 0.48).
domain_priors:theater_ratio(statute_of_anne_ip_foundation__institutional_reallocation_reading, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(statute_of_anne_ip_foundation__institutional_reallocation_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(statute_of_anne_ip_foundation__institutional_reallocation_reading, suppression_requirement, 0.48).
narrative_ontology:constraint_metric(statute_of_anne_ip_foundation__institutional_reallocation_reading, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(statute_of_anne_ip_foundation__institutional_reallocation_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(statute_of_anne_ip_foundation__institutional_reallocation_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(statute_of_anne_ip_foundation__institutional_reallocation_reading, tangled_rope).
narrative_ontology:human_readable(statute_of_anne_ip_foundation__institutional_reallocation_reading, "Statute of Anne Copy Reallocation (institutional reallocation reading)").
narrative_ontology:topic_domain(statute_of_anne_ip_foundation__institutional_reallocation_reading, "legal_history/intellectual_property/institutional_economics").

domain_priors:requires_active_enforcement(statute_of_anne_ip_foundation__institutional_reallocation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(statute_of_anne_ip_foundation__institutional_reallocation_reading, 'e9f87fad-bbb0-4706-8af0-c7a72f668736').
narrative_ontology:cs_kernel_codification('e9f87fad-bbb0-4706-8af0-c7a72f668736', fixed_text).
narrative_ontology:cs_authority_grounding('e9f87fad-bbb0-4706-8af0-c7a72f668736', practice).
narrative_ontology:cs_interpretation_layer_present('e9f87fad-bbb0-4706-8af0-c7a72f668736').
narrative_ontology:cs_reading_relation('e9f87fad-bbb0-4706-8af0-c7a72f668736', statute_of_anne_ip_foundation__conceptual_emergence_reading, influences).
narrative_ontology:cs_reading_relation('e9f87fad-bbb0-4706-8af0-c7a72f668736', statute_of_anne_ip_foundation__entangled_event_reading, coexists_with).
narrative_ontology:cs_axiom('e9f87fad-bbb0-4706-8af0-c7a72f668736', foundational, statutory_vesting_reallocates_existing_copy).
narrative_ontology:cs_axiom_status(statutory_vesting_reallocates_existing_copy, holdable).
narrative_ontology:cs_axiom_grounding('e9f87fad-bbb0-4706-8af0-c7a72f668736', statutory_vesting_reallocates_existing_copy, empirically_contingent).
narrative_ontology:cs_axiom('e9f87fad-bbb0-4706-8af0-c7a72f668736', secondary, register_continuity_administers_the_reallocated_space).
narrative_ontology:cs_axiom_status(register_continuity_administers_the_reallocated_space, holdable).
narrative_ontology:cs_axiom_grounding('e9f87fad-bbb0-4706-8af0-c7a72f668736', register_continuity_administers_the_reallocated_space, conventional).
narrative_ontology:cs_reference_frame('e9f87fad-bbb0-4706-8af0-c7a72f668736', author_vested_statutory_title).
narrative_ontology:cs_drift_state('e9f87fad-bbb0-4706-8af0-c7a72f668736', contemporary_ip_doctrine, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('e9f87fad-bbb0-4706-8af0-c7a72f668736', '').
narrative_ontology:cs_kernel_id(statute_of_anne_ip_foundation__institutional_reallocation_reading, statute_of_anne_ip_foundation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(statute_of_anne_ip_foundation__institutional_reallocation_reading, london_booksellers).
narrative_ontology:constraint_beneficiary(statute_of_anne_ip_foundation__institutional_reallocation_reading, authors_title_holders).
narrative_ontology:constraint_victim(statute_of_anne_ip_foundation__institutional_reallocation_reading, stationers_company).
narrative_ontology:constraint_victim(statute_of_anne_ip_foundation__institutional_reallocation_reading, scottish_booksellers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(statute_of_anne_ip_foundation__institutional_reallocation_reading, authors_title_holders).
narrative_ontology:constraint_vindicates(statute_of_anne_ip_foundation__institutional_reallocation_reading, limited_term_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% London booksellers who buy the statutory copy from authors by assignment and hold it as a share in a stock of titles. They control wholesale and retail, hold the Company's livery, and finance the Chancery suits that make the copy enforceable. Registration fees, the retail price of books, and the value of the term all pass through their ledgers. Exit is easy for them: they can sell shares, shift between titles, or move into the reprint market if a term is cut off.
narrative_ontology:constraint_stakeholder(statute_of_anne_ip_foundation__institutional_reallocation_reading, london_booksellers, beneficiary,
    powerful, generational, mobile, national).

% The writers in whom the Act vests the copy 'for their own benefit' - from Locke's circle and Dryden's successors to Grub Street hacks. The statute gives them legal standing they did not have before 1710, but the money usually arrives as a single payment from a bookseller, who then holds the term. They can negotiate, dedicate, or self-publish, but the market for a manuscript is a small circle of purchasers. Exit is constrained: assignment is how the right becomes cash.
narrative_ontology:constraint_stakeholder(statute_of_anne_ip_foundation__institutional_reallocation_reading, authors_title_holders, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(statute_of_anne_ip_foundation__institutional_reallocation_reading, authors_title_holders, payer).

% The chartered corporation that held the copy as a guild monopoly and had administered the Register since 1557. The Act strips it of the ownership of copies but requires every claimant to enter the title in its Register Book, so it keeps fee income and a gatekeeping office while its members lose the estate. Individual members partly adapt by buying statutory copies. From where it sits the statute is an expropriation dressed as the encouragement of learning.
narrative_ontology:constraint_stakeholder(statute_of_anne_ip_foundation__institutional_reallocation_reading, stationers_company, payer,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(statute_of_anne_ip_foundation__institutional_reallocation_reading, stationers_company, agenda_setter).

% The Court of Chancery issues the injunctions that give the statutory term practical force; the King's Bench and the House of Lords later decide whether a common-law copy survives the statute. The judges read the Act's words, hear the booksellers' petitions, and in 1774 cut off perpetual copyright. They neither buy nor sell copies; they settle the terms on which the trade may hold them.
narrative_ontology:constraint_stakeholder(statute_of_anne_ip_foundation__institutional_reallocation_reading, chancery_courts, agenda_setter,
    institutional, generational, analytical, national).

% Edinburgh and Glasgow printers and booksellers who reprint London titles and sell them southward, as they have since the Licensing Act lapsed. The Act's forfeiture provisions give English rivals a cause of action against them, and their own courts are more skeptical of perpetual copy. They want an open trade in reprints; they carry the risk of seizure on every consignment shipped south.
narrative_ontology:constraint_stakeholder(statute_of_anne_ip_foundation__institutional_reallocation_reading, scottish_booksellers, payer,
    organized, biographical, constrained, regional).

% Buyers of books, for whom the preamble claims to legislate and whose price complaints the statute assigns to the Archbishop of Canterbury and the Chief Justices to hear. They gain nine deposit copies in libraries and a nominal price ceiling, but no seat in the trade's deliberations. They would argue that the encouragement of learning finances the enclosure of the commons; the Act gives them no procedure for saying so.
narrative_ontology:constraint_stakeholder(statute_of_anne_ip_foundation__institutional_reallocation_reading, reading_public, excluded,
    powerless, immediate, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(statute_of_anne_ip_foundation__institutional_reallocation_reading, london_booksellers).
narrative_ontology:fixing_cost_class(statute_of_anne_ip_foundation__institutional_reallocation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a workable public registry of title for printed works, a bounded term after which a work enters the commons, standardized deposit of copies in libraries, and a price-complaint mechanism - solving the problem of verifying who holds a right to a given book once the Licensing Act's monopoly had lapsed and the old guild copy had no statutory footing.
% TRANSFER_FUNCTION: Moves the exclusive right to print a work from corporate guild ownership to individual authorial title, and then by assignment from authors to London booksellers as copy-share property; registration fees move from the trade to the Stationers' Company; deposit copies move from the trade to the university and royal libraries.
% ABSENT_VOICES: The Scottish and Irish booksellers who reprint English titles without authorization and had no seat in the Westminster lobby; the reading public, on whose behalf the price controls were nominally enacted but who had no voice; and the journeymen printers whose labor was reorganized by the consolidation of the trade. They would argue that the encouragement of learning was a rent-collection preamble and that the commons was being enclosed.
% DISAPPEARANCE_RATIONALE: If the 1710 settlement vanished overnight, the London trade would fall back on a mixture of the lapsed licensing regime and common-law copy claims, the registry of title would lose its statutory anchor, the assignment market in copies would reprice, the deposit libraries would lose their acquisition channel, and the Scottish reprint trade would face no statutory forfeiture. The arrangement around which publishers, authors, libraries, and the Company organize would reorganize within a decade.
% FOUNDING_PROBLEM: The 1695 lapse of the Licensing Act left the Stationers' Company's monopoly without statutory foundation, while a profitable book trade needed some verifiable registry of title: the founding problem was how to secure the trade's capital in copies without restoring a censorship the Crown no longer needed and Parliament had refused.
% FOUNDING_PROBLEM_CORROBORATION: The Stationers' Company's petitions of 1709-10 attest the monopoly-protection problem from the losing seat; the booksellers' lobbying papers attest the piracy and insecure-title framing from the benefiting seat; Locke's 1690s memoranda against the Company attest, from outside both, that the public framing was a monopoly problem. No source outside the book trade attests that the settlement solved a public learning problem.
narrative_ontology:disappearance_verdict(statute_of_anne_ip_foundation__institutional_reallocation_reading, world_rearranges).
narrative_ontology:founding_problem_status(statute_of_anne_ip_foundation__institutional_reallocation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(statute_of_anne_ip_foundation__institutional_reallocation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(statute_of_anne_ip_foundation__institutional_reallocation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(statute_of_anne_ip_foundation__institutional_reallocation_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(statute_of_anne_ip_foundation__institutional_reallocation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(statute_of_anne_ip_foundation__institutional_reallocation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(statute_of_anne_ip_foundation__institutional_reallocation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.58: the term is bounded and works do enter the commons, so the arrangement is not a pure rent machine, but the assignment market concentrated the beneficial incidence in the London trade and copy-share prices capitalized the full statutory term. The temporal series rises from 0.46 at 1710 to a peak of 0.72 around the King's Bench's affirmation of perpetual common-law copyright in 1769 and falls to 0.58 after the Lords' 1774 decision, because what is being measured is not only the statutory term but the trade's attempt to hold the copy beyond it. Suppression is 0.48: enforcement is civil - Chancery injunctions, forfeiture of pirated sheets with a per-sheet penalty split between the Crown and the informer, customs seizure - not the pre-publication censorship that lapsed in 1695, though entry in the register still gated protection. Accessibility collapse is 0.45: Edinburgh, Dublin, and continental reprints remained available and the statutory term itself opened the commons on expiry, so alternatives never fully closed. Resistance is 0.60: the Scottish trade, price complaints, and the Lords' eventual cutoff. Theater ratio is 0.44: the 'encouragement of learning' preamble does real legitimating work above a trade-interest statute, rising as the booksellers shifted from statutory to natural-rights language and falling after 1774.
 *
 * PERSPECTIVAL GAP:
 *   From the bookseller's seat the Act is a rational property institution that rewards capital outlaid on presses and stock, and the assignment market is how that risk gets priced. From the Company's seat the same Act is statutory expropriation of a chartered monopoly dressed in a preamble about learning. From the author's seat the grant is real legal standing that converts immediately into a lump sum. From the public's seat the price clause is a promise nobody enforces. The engine should compute different directionalities for these seats from the same structural facts, and the divergence is the finding.
 *
 * DIRECTIONALITY LOGIC:
 *   london_booksellers sit near the beneficiary end: they collect the statutory term by assignment, have mobile exit across titles and markets, and finance enforcement. stationers_company and scottish_booksellers sit near the target end: the first lost ownership of copies while keeping administrative office, the second faces forfeiture whenever it ships a consignment south. The author seat is declared a beneficiary because the statute vests title in it, but a derivation from beneficiary status plus constrained exit would place it too near the beneficiary pole: assignment converts the right into a single payment, so the net position is roughly symmetric. An explicit override (moderate -> 0.5) records that judgment. The reading public holds no seat and no exit from the price it pays, but its stake is diffuse, and it is authored as excluded rather than as a beneficiary or victim group.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate of 1710 was to secure the trade's capital without restoring the censorship Parliament had refused, and to encourage learning by vesting copies in authors. Whether that mandate still had a function by 1769 is the classification question. Reading only the text gives a coordination story: a bounded term, a register, a deposit rule, a public domain. Reading only the assignment market gives extraction: the author is a conduit and the trade collects. The tangled-rope claim keeps both. The registry and the term limit are genuine coordination the trade could not have supplied itself, and the same machinery carries the rent. Calling it a pure extraction would erase the 1774 cutoff, which the rent structure did not want and could not prevent; calling it pure coordination would erase the assignment capture.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between the institutional-reallocation reading and its siblings located: in who held the pre-1710 copy, or in whether ''the author'' was a new legal subject rather than a new label for an existing guild privilege?',
    'Stationers'' Company registers and assignment ledgers 1700-1730; pre-1710 case law on the Company''s copy; the drafting papers of the booksellers'' bill.',
    'If pre-1710 copies were already alienable property-like interests held by booksellers, the reallocation reading is supported and the conceptual-emergence reading must explain the new vocabulary as legitimation rather than substance. If the 1710 text first constituted the author as a rights-bearing subject, the conceptual reading''s delta (a new class of rightsholders rather than a new occupant of an existing space) dominates.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, empirical, 'Locates the kernel disagreement: reallocation of an existing right versus emergence of a new conceptual space.').

omega_variable(
    assignment_beneficial_incidence,
    'Did the assignment market transfer the beneficial incidence of the statutory right to the booksellers so completely that author-vesting is formal only?',
    'Analysis of assignment contracts and copy-share sales 1710-1740, plus the distribution of the twenty-one-year existing-copy term against the fourteen-year new-copy term.',
    'If assignment was near-universal and prices tracked statutory term value, the beneficial seat is the booksellers and the reading''s beneficiary claim is structurally confirmed. If authors retained meaningful shares or negotiated ongoing interests, the author seat moves toward symmetric or beneficiary.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(assignment_beneficial_incidence, empirical, 'Whether author-vesting was formal and the booksellers captured the benefit.').

omega_variable(
    stationers_victim_or_adapting_beneficiary,
    'Is the Stationers'' Company properly a victim of the reallocation, or did its members adapt by purchasing statutory copies while the corporation kept the registration monopoly?',
    'Cohort tracking of Company members'' holdings in statutory copies against their pre-1710 stock, together with the Company''s fee income from the register.',
    'If the membership largely captured the statutory right as purchasers, the victim coordinate should be overridden downward and the ''victim is the Stationers'' monopoly'' delta holds for the corporate entity only, not for its members. If the membership''s share fell, the victim coordinate stands at full.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(stationers_victim_or_adapting_beneficiary, empirical, 'Corporate victim versus adapting membership.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(statute_of_anne_ip_foundation__institutional_reallocation_reading, 0, 64).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, statute_of_anne_ip_foundation__institutional_reallocation_reading, theater_ratio, 0, 0.26).
narrative_ontology:measurement(stat_tr_t8, statute_of_anne_ip_foundation__institutional_reallocation_reading, theater_ratio, 8, 0.29).
narrative_ontology:measurement(stat_tr_t16, statute_of_anne_ip_foundation__institutional_reallocation_reading, theater_ratio, 16, 0.32).
narrative_ontology:measurement(stat_tr_t24, statute_of_anne_ip_foundation__institutional_reallocation_reading, theater_ratio, 24, 0.35).
narrative_ontology:measurement(stat_tr_t32, statute_of_anne_ip_foundation__institutional_reallocation_reading, theater_ratio, 32, 0.38).
narrative_ontology:measurement(stat_tr_t40, statute_of_anne_ip_foundation__institutional_reallocation_reading, theater_ratio, 40, 0.4).
narrative_ontology:measurement(stat_tr_t48, statute_of_anne_ip_foundation__institutional_reallocation_reading, theater_ratio, 48, 0.43).
narrative_ontology:measurement(stat_tr_t59, statute_of_anne_ip_foundation__institutional_reallocation_reading, theater_ratio, 59, 0.52).
narrative_ontology:measurement(stat_tr_t64, statute_of_anne_ip_foundation__institutional_reallocation_reading, theater_ratio, 64, 0.44).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, statute_of_anne_ip_foundation__institutional_reallocation_reading, base_extractiveness, 0, 0.46).
narrative_ontology:measurement(stat_be_t8, statute_of_anne_ip_foundation__institutional_reallocation_reading, base_extractiveness, 8, 0.5).
narrative_ontology:measurement(stat_be_t16, statute_of_anne_ip_foundation__institutional_reallocation_reading, base_extractiveness, 16, 0.54).
narrative_ontology:measurement(stat_be_t24, statute_of_anne_ip_foundation__institutional_reallocation_reading, base_extractiveness, 24, 0.59).
narrative_ontology:measurement(stat_be_t32, statute_of_anne_ip_foundation__institutional_reallocation_reading, base_extractiveness, 32, 0.62).
narrative_ontology:measurement(stat_be_t40, statute_of_anne_ip_foundation__institutional_reallocation_reading, base_extractiveness, 40, 0.65).
narrative_ontology:measurement(stat_be_t48, statute_of_anne_ip_foundation__institutional_reallocation_reading, base_extractiveness, 48, 0.68).
narrative_ontology:measurement(stat_be_t59, statute_of_anne_ip_foundation__institutional_reallocation_reading, base_extractiveness, 59, 0.72).
narrative_ontology:measurement(stat_be_t64, statute_of_anne_ip_foundation__institutional_reallocation_reading, base_extractiveness, 64, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(stat_su_t0, statute_of_anne_ip_foundation__institutional_reallocation_reading, suppression_requirement, 0, 0.32).
narrative_ontology:measurement(stat_su_t8, statute_of_anne_ip_foundation__institutional_reallocation_reading, suppression_requirement, 8, 0.35).
narrative_ontology:measurement(stat_su_t16, statute_of_anne_ip_foundation__institutional_reallocation_reading, suppression_requirement, 16, 0.4).
narrative_ontology:measurement(stat_su_t24, statute_of_anne_ip_foundation__institutional_reallocation_reading, suppression_requirement, 24, 0.45).
narrative_ontology:measurement(stat_su_t32, statute_of_anne_ip_foundation__institutional_reallocation_reading, suppression_requirement, 32, 0.5).
narrative_ontology:measurement(stat_su_t40, statute_of_anne_ip_foundation__institutional_reallocation_reading, suppression_requirement, 40, 0.55).
narrative_ontology:measurement(stat_su_t48, statute_of_anne_ip_foundation__institutional_reallocation_reading, suppression_requirement, 48, 0.58).
narrative_ontology:measurement(stat_su_t59, statute_of_anne_ip_foundation__institutional_reallocation_reading, suppression_requirement, 59, 0.64).
narrative_ontology:measurement(stat_su_t64, statute_of_anne_ip_foundation__institutional_reallocation_reading, suppression_requirement, 64, 0.48).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(statute_of_anne_ip_foundation__institutional_reallocation_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(statute_of_anne_ip_foundation__institutional_reallocation_reading, statute_of_anne_ip_foundation__conceptual_emergence_reading).
narrative_ontology:affects_constraint(statute_of_anne_ip_foundation__institutional_reallocation_reading, statute_of_anne_ip_foundation__entangled_event_reading).

% DUAL FORMULATION NOTE:
% Family member of statute_of_anne_ip_foundation. The label 'the Statute of Anne' conflates structurally distinct claims with different epsilon: whether the statute created a concept, reallocated an existing right, or did both inseparably. Each reading is authored as its own constraint with its own beneficiaries and victims; this one is linked to its siblings because the same parliamentary event is the evidence for all of them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(statute_of_anne_ip_foundation__institutional_reallocation_reading, moderate, 0.5).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
