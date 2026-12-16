% ============================================================================
% CONSTRAINT STORY: statute_of_anne_ip_foundation__conceptual_emergence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_statute_of_anne_ip_foundation__conceptual_emergence_reading, []).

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
 *   constraint_id: statute_of_anne_ip_foundation__conceptual_emergence_reading
 *   human_readable: Statutory Copyright as a Limited Instrument for Learning (Statute of Anne, 1710)
 *   domain: legal/intellectual-property/institutional-economics
 *
 * SUMMARY:
 *   The Statute of Anne (8 Anne c. 19, 1710) ended the Stationers' Company's
 *   perpetual copy and replaced it with a time-limited statutory right vested
 *   in the author. This constraint is one reading of that kernel: the
 *   conceptual-emergence reading, which holds that the decisive change was
 *   the creation of a new legal category, copyright as a limited regulatory
 *   instrument for the encouragement of learning rather than as perpetual
 *   property in a text. On this reading the statute's beneficiaries are
 *   public learning and the author as a new legal subject, and the displaced
 *   victim is the perpetual copy holder. The reading does not deny that
 *   rights moved between institutions; it holds that the movement was made
 *   possible by, and is secondary to, the appearance of a new conceptual
 *   space.
 *
 * KEY AGENTS:
 *   - reading_public: primary beneficiary (powerless/constrained) - gains the public domain, deposit libraries and the price-control petition
 *   - authors: beneficiary (moderate/constrained) - made the legal origin of title, then typically assigns the copy
 *   - perpetual_copy_holders: primary target (organized/constrained) - hold pre-1710 copies under a twenty-one-year grandfather
 *   - london_booksellers: beneficiary (organized/constrained) - acquire statutory copies and capture the term
 *   - stationers_company: agenda setter and secondary beneficiary (institutional/constrained) - administers the statutory register
 *   - scottish_reprinters: excluded and secondary payer (moderate/mobile) - print outside the register and bear its penalties
 *   - english_courts: analytical observer (institutional/analytical) - interpret the statute, ending in the 1774 public-domain ruling
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(statute_of_anne_ip_foundation__conceptual_emergence_reading, 0.46).
domain_priors:suppression_score(statute_of_anne_ip_foundation__conceptual_emergence_reading, 0.3).
domain_priors:theater_ratio(statute_of_anne_ip_foundation__conceptual_emergence_reading, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(statute_of_anne_ip_foundation__conceptual_emergence_reading, extractiveness, 0.46).
narrative_ontology:constraint_metric(statute_of_anne_ip_foundation__conceptual_emergence_reading, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(statute_of_anne_ip_foundation__conceptual_emergence_reading, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(statute_of_anne_ip_foundation__conceptual_emergence_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(statute_of_anne_ip_foundation__conceptual_emergence_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(statute_of_anne_ip_foundation__conceptual_emergence_reading, tangled_rope).
narrative_ontology:human_readable(statute_of_anne_ip_foundation__conceptual_emergence_reading, "Statutory Copyright as a Limited Instrument for Learning (Statute of Anne, 1710)").
narrative_ontology:topic_domain(statute_of_anne_ip_foundation__conceptual_emergence_reading, "legal/intellectual-property/institutional-economics").

domain_priors:requires_active_enforcement(statute_of_anne_ip_foundation__conceptual_emergence_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(statute_of_anne_ip_foundation__conceptual_emergence_reading, '6c3bd951-c2f8-48d6-8c21-a160c669d0c7').
narrative_ontology:cs_kernel_codification('6c3bd951-c2f8-48d6-8c21-a160c669d0c7', fixed_text).
narrative_ontology:cs_authority_grounding('6c3bd951-c2f8-48d6-8c21-a160c669d0c7', lineage).
narrative_ontology:cs_interpretation_layer_present('6c3bd951-c2f8-48d6-8c21-a160c669d0c7').
narrative_ontology:cs_reading_relation('6c3bd951-c2f8-48d6-8c21-a160c669d0c7', statute_of_anne_ip_foundation__institutional_reallocation_reading, influences).
narrative_ontology:cs_reading_relation('6c3bd951-c2f8-48d6-8c21-a160c669d0c7', statute_of_anne_ip_foundation__entangled_event_reading, coexists_with).
narrative_ontology:cs_axiom('6c3bd951-c2f8-48d6-8c21-a160c669d0c7', foundational, copyright_is_a_distinct_statutory_category).
narrative_ontology:cs_axiom_status(copyright_is_a_distinct_statutory_category, holdable).
narrative_ontology:cs_axiom_grounding('6c3bd951-c2f8-48d6-8c21-a160c669d0c7', copyright_is_a_distinct_statutory_category, conventional).
narrative_ontology:cs_axiom('6c3bd951-c2f8-48d6-8c21-a160c669d0c7', foundational, term_limit_is_instrumental_to_learning).
narrative_ontology:cs_axiom_status(term_limit_is_instrumental_to_learning, holdable).
narrative_ontology:cs_axiom_grounding('6c3bd951-c2f8-48d6-8c21-a160c669d0c7', term_limit_is_instrumental_to_learning, instrumental).
narrative_ontology:cs_axiom('6c3bd951-c2f8-48d6-8c21-a160c669d0c7', secondary, perpetual_property_in_copies_is_superseded).
narrative_ontology:cs_axiom_status(perpetual_property_in_copies_is_superseded, overridden).
narrative_ontology:cs_axiom_grounding('6c3bd951-c2f8-48d6-8c21-a160c669d0c7', perpetual_property_in_copies_is_superseded, conventional).
narrative_ontology:cs_reference_frame('6c3bd951-c2f8-48d6-8c21-a160c669d0c7', limited_instrumental_copyright_for_learning).
narrative_ontology:cs_drift_state('6c3bd951-c2f8-48d6-8c21-a160c669d0c7', post_term_extension_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('6c3bd951-c2f8-48d6-8c21-a160c669d0c7', '').
narrative_ontology:cs_kernel_id(statute_of_anne_ip_foundation__conceptual_emergence_reading, statute_of_anne_ip_foundation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(statute_of_anne_ip_foundation__conceptual_emergence_reading, reading_public).
narrative_ontology:constraint_beneficiary(statute_of_anne_ip_foundation__conceptual_emergence_reading, authors).
narrative_ontology:constraint_victim(statute_of_anne_ip_foundation__conceptual_emergence_reading, perpetual_copy_holders).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(statute_of_anne_ip_foundation__conceptual_emergence_reading, london_booksellers).
narrative_ontology:constraint_beneficiary(statute_of_anne_ip_foundation__conceptual_emergence_reading, stationers_company).
narrative_ontology:constraint_victim(statute_of_anne_ip_foundation__conceptual_emergence_reading, reading_public).
narrative_ontology:constraint_victim(statute_of_anne_ip_foundation__conceptual_emergence_reading, authors).
narrative_ontology:constraint_victim(statute_of_anne_ip_foundation__conceptual_emergence_reading, scottish_reprinters).
narrative_ontology:constraint_vindicates(statute_of_anne_ip_foundation__conceptual_emergence_reading, author_as_origin_of_title).
narrative_ontology:constraint_vindicates(statute_of_anne_ip_foundation__conceptual_emergence_reading, encouragement_of_learning_justification).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Gains the statute's term limit, its public domain after expiry, the deposit copies placed in libraries, and the petition against over-pricing that any archbishop, chancellor, bishop or university vice-chancellor can bring. Pays the monopoly price for in-term books and has no organized voice at the drafting or in the litigation; its interest is asserted only by the statute's own title and preamble.
narrative_ontology:constraint_stakeholder(statute_of_anne_ip_foundation__conceptual_emergence_reading, reading_public, beneficiary,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(statute_of_anne_ip_foundation__conceptual_emergence_reading, reading_public, payer).

% Become, for the first time, the legal origin of the copy: the statute vests the right in the author or their assignee. In practice an author must sell the copy to a bookseller before it is printed, so the legal title passes through them quickly; their bargaining position against the trade is weak and their income from a successful book is a lump sum, not the term.
narrative_ontology:constraint_stakeholder(statute_of_anne_ip_foundation__conceptual_emergence_reading, authors, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(statute_of_anne_ip_foundation__conceptual_emergence_reading, authors, payer).

% Hold pre-1710 copies that the statute grandfathers for twenty-one years and then releases. Their property was customary and perpetual; after 1710 it is a wasting asset with a known end date. They fund decades of litigation to recover a perpetual common-law right, win briefly in 1769, and lose in 1774. Their exit is constrained because their capital is in the copies themselves.
narrative_ontology:constraint_stakeholder(statute_of_anne_ip_foundation__conceptual_emergence_reading, perpetual_copy_holders, payer,
    organized, generational, constrained, national).

% Acquire copies from authors by assignment and hold the statutory term, so the exclusive printing right and the rents it yields land with them rather than with the author. They are the seat that actually collects during the term, and the seat that lobbies for extension and litigates for perpetuity. Same firms as many of the perpetual copy holders; the position is different.
narrative_ontology:constraint_stakeholder(statute_of_anne_ip_foundation__conceptual_emergence_reading, london_booksellers, beneficiary,
    organized, biographical, constrained, national).

% Administers the register the statute makes mandatory, collects the registration fees, and houses the trade that prints and sells. Its licensing and search-and-seize power is gone after 1695, but the statute hands it back a central administrative role, so its monopoly survives in a subordinate form rather than disappearing.
narrative_ontology:constraint_stakeholder(statute_of_anne_ip_foundation__conceptual_emergence_reading, stationers_company, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(statute_of_anne_ip_foundation__conceptual_emergence_reading, stationers_company, beneficiary).

% Print cheap editions of London books outside the register and bear the forfeitures, customs seizures and injunctions aimed at them. They have no seat at the drafting and no voice in the Company; their argument that the term is limited and the work common reaches the House of Lords only through later litigation. Their mobility is real: they can shift to Edinburgh, to imports, or to works out of term.
narrative_ontology:constraint_stakeholder(statute_of_anne_ip_foundation__conceptual_emergence_reading, scottish_reprinters, excluded,
    moderate, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(statute_of_anne_ip_foundation__conceptual_emergence_reading, scottish_reprinters, payer).

% Interpret the statute and decide whether a common-law perpetual copyright survives beside it. They receive testimony from every other seat, issue the injunctions the booksellers depend on, and can convert the arrangement with a single judgment, which they do in 1774. They take no share of the copies themselves.
narrative_ontology:constraint_stakeholder(statute_of_anne_ip_foundation__conceptual_emergence_reading, english_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(statute_of_anne_ip_foundation__conceptual_emergence_reading, london_booksellers).
narrative_ontology:fixing_cost_class(statute_of_anne_ip_foundation__conceptual_emergence_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: After the licensing monopoly lapses, it establishes who may print a given book and for how long: a transferable, time-limited title with a public register, a public domain after expiry, and deposit copies for libraries. It secures a return to publishing without perpetual exclusive control, and without reviving press censorship.
% TRANSFER_FUNCTION: It moves the exclusive right to print from the Stationers' Company's perpetual copies to the author as legal origin of title, and thence by assignment to the bookseller. It moves monopoly rents from book buyers to copy owners for the term, then releases the work to any printer.
% ABSENT_VOICES: The reading public and the Scottish and provincial reprinters have no seat at the drafting. The public's interest appears only as the statute's own title and the price-control petition; the reprinters' interest in a public domain surfaces decades later, through Scottish litigation and the 1774 appeal. The author is nominally the statute's subject but is represented in the trade's own counsels by booksellers.
% DISAPPEARANCE_RATIONALE: If the statute vanished in 1710, the Company's perpetual copies would have survived the lapse of licensing, or a perpetual common-law copyright would have hardened (as Millar v. Taylor briefly held in 1769). No public domain would have been fixed, no statutory author's title, no deposit libraries. The London trade would have reorganized around perpetuity rather than around a term and a commons.
% FOUNDING_PROBLEM: After the Licensing Act lapsed in 1695, the London trade lost its statutory footing while keeping its customary copies. Scottish and provincial printers reprinted freely, authors had no legal title, and the Stationers' monopoly was politically untenable because it was a censorship apparatus. The problem: how to secure property in books and encourage learning without reviving press licensing.
% FOUNDING_PROBLEM_CORROBORATION: The Stationers' Company records and the 1695 parliamentary debates attest the trade's crisis from inside the trade, and the statute's preamble states the public justification. Independent historians of copyright (Rose, Feather, Deazley) and the House of Lords' 1774 division attest how much of the arrangement served learning and how much served the trade. No source stands wholly outside the dispute, which is why the status is contested rather than live or dead.
narrative_ontology:disappearance_verdict(statute_of_anne_ip_foundation__conceptual_emergence_reading, world_rearranges).
narrative_ontology:founding_problem_status(statute_of_anne_ip_foundation__conceptual_emergence_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(statute_of_anne_ip_foundation__conceptual_emergence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(statute_of_anne_ip_foundation__conceptual_emergence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(statute_of_anne_ip_foundation__conceptual_emergence_reading, 0.46, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(statute_of_anne_ip_foundation__conceptual_emergence_reading_tests).
:- end_tests(statute_of_anne_ip_foundation__conceptual_emergence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored for the statutory arrangement itself, never for the reading's preferred alternative. Extractiveness sits mid-range (0.46 at the interval end): the term grants a real exclusive that supports above-marginal-cost pricing and the booksellers captured most of it, but the term limit, the price-control clause and the eventual public domain bound it. Suppression is low-moderate (0.30): after 1695 there is no press licensing, only registration, forfeiture and customs seizure, and the Company's search-and-seize power declines. Theater is moderate (0.34): the encouragement-of-learning justification is genuine in the preamble and the deposit-copy provision, but a rising share of the machinery served the trade's pursuit of perpetual copies, which peaks at Millar v. Taylor (1769) and collapses at Donaldson v. Beckett (1774). All three series are authored on one shared grid (0, 10, 20, 30, 40, 50, 59, 64, corresponding to 1710 through 1774) so no metric is sampled at a time point another does not share.
 *
 * PERSPECTIVAL GAP:
 *   Two institutional seats with the same power atom diverge. The Stationers' Company administers the register the statute depends on and collects its fees, so it is constrained rather than analytical; the courts stand outside the flow of copies altogether (analytical exit) and can convert the whole arrangement with one judgment, as 1774 shows. Two organized seats diverge as well: perpetual copy holders hold a wasting asset, while the assignee booksellers hold a growing one. From the public's seat the statute is a subsidy to learning with a price; from the perpetual copy holders' seat it is expropriation; from the booksellers' seat it is a title to be extended.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary declarations place reading_public and authors at the beneficiary end: the term limit, the public domain, the deposit copies and the price-control petition accrue to them, and their exit is constrained rather than trapped because the public domain is a real alternative for older works. Perpetual copy holders are declared victims and sit near the target end: their pre-1710 copies are cut to a twenty-one-year grandfather and their perpetual property claim is ultimately defeated. The mapping is the reading's own: public learning is the beneficiary, perpetual monopoly the victim, and the named actor who embodies perpetual monopoly is the copy-holding bookseller. The assignee booksellers are a beneficiary seat of a different kind: they receive the term by assignment, which is why gain flow is authored to them rather than to the public.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading could mislabel in both directions. Reading the statute as pure coordination would take the Encouragement of Learning title at face value and miss the monopoly rents and the register chokepoint; reading it as pure extraction would miss the genuine public domain, the deposit libraries and the price petition, and could not explain why the public-domain rule survived 1774 while the perpetual term did not. The tangled-rope claim keeps both: a real coordination function (secure title, a commons after expiry) carrying a real asymmetric transfer (monopoly price to copy owners during the term).
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_priority,
    'Which dimension of the Statute of Anne''s change is primary: the emergence of a new conceptual category (this reading), the reallocation of existing rights between institutions, or an inseparable event carrying both?',
    'Historiographic separation test: can the statute''s conceptual vocabulary (author as origin of title, term limit, public domain) vary independently of its institutional reassignment (Company to author to assignee)? Compare the 1710 text with the extension statutes and with the 1774 judgment.',
    'If the conceptual reading holds, the key beneficiary is public learning and the key victim is perpetual monopoly; if the reallocation reading holds, the same actors swap positions and the author seat becomes a conduit rather than a beneficiary.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_priority, conceptual, 'Which dimension of the Statute of Anne''s change is primary.').

omega_variable(
    author_beneficiary_or_conduit,
    'Is the author a beneficiary of the statute or a conduit for the bookseller? The statute vests the copy in the author, but authors typically assigned the copy for a lump sum before printing.',
    'Assignment-price and author-income evidence from bookseller ledgers, compared with pre-1710 author payments.',
    'If the author is a conduit, the beneficiary set collapses toward the reading public and the assignee booksellers, and the author seat shifts from the beneficiary end toward the symmetric or target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(author_beneficiary_or_conduit, empirical, 'Whether the statutory author-title reached authors or passed through them.').

omega_variable(
    public_domain_share_of_learning_benefit,
    'How much of the statute''s claimed benefit to learning came from the public domain (post-term reprinting) rather than from the incentive of the term?',
    'Bibliographic counts of post-expiry editions and price series for reprinted titles, from 1731 for old books and 1724 for new ones.',
    'If most of the learning benefit came from the public domain, the monopoly term is a small share of the arrangement and the extractiveness estimate reads as rent mostly captured by the trade; if the term drove first publication, the incentive story carries more of the benefit.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(public_domain_share_of_learning_benefit, empirical, 'The split of learning benefit between incentive and public domain.').

omega_variable(
    registration_chokepoint,
    'Does mandatory registration at Stationers'' Hall preserve the Company''s extraction under a new name, or is it a neutral administrative necessity for a statutory title?',
    'Comparison of registration fee revenue and Company influence before and after 1710, plus the counterfactual from jurisdictions using public registry alternatives.',
    'If the register is a chokepoint, the Stationers'' Company belongs nearer the beneficiary end and the coordination story is partly cover; if neutral, the Company seat is administrative only.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(registration_chokepoint, conceptual, 'Whether the statutory register preserved guild extraction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(statute_of_anne_ip_foundation__conceptual_emergence_reading, 0, 64).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, statute_of_anne_ip_foundation__conceptual_emergence_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(stat_tr_t10, statute_of_anne_ip_foundation__conceptual_emergence_reading, theater_ratio, 10, 0.26).
narrative_ontology:measurement(stat_tr_t20, statute_of_anne_ip_foundation__conceptual_emergence_reading, theater_ratio, 20, 0.3).
narrative_ontology:measurement(stat_tr_t30, statute_of_anne_ip_foundation__conceptual_emergence_reading, theater_ratio, 30, 0.34).
narrative_ontology:measurement(stat_tr_t40, statute_of_anne_ip_foundation__conceptual_emergence_reading, theater_ratio, 40, 0.37).
narrative_ontology:measurement(stat_tr_t50, statute_of_anne_ip_foundation__conceptual_emergence_reading, theater_ratio, 50, 0.4).
narrative_ontology:measurement(stat_tr_t59, statute_of_anne_ip_foundation__conceptual_emergence_reading, theater_ratio, 59, 0.44).
narrative_ontology:measurement(stat_tr_t64, statute_of_anne_ip_foundation__conceptual_emergence_reading, theater_ratio, 64, 0.34).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, statute_of_anne_ip_foundation__conceptual_emergence_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(stat_be_t10, statute_of_anne_ip_foundation__conceptual_emergence_reading, base_extractiveness, 10, 0.44).
narrative_ontology:measurement(stat_be_t20, statute_of_anne_ip_foundation__conceptual_emergence_reading, base_extractiveness, 20, 0.47).
narrative_ontology:measurement(stat_be_t30, statute_of_anne_ip_foundation__conceptual_emergence_reading, base_extractiveness, 30, 0.5).
narrative_ontology:measurement(stat_be_t40, statute_of_anne_ip_foundation__conceptual_emergence_reading, base_extractiveness, 40, 0.52).
narrative_ontology:measurement(stat_be_t50, statute_of_anne_ip_foundation__conceptual_emergence_reading, base_extractiveness, 50, 0.54).
narrative_ontology:measurement(stat_be_t59, statute_of_anne_ip_foundation__conceptual_emergence_reading, base_extractiveness, 59, 0.58).
narrative_ontology:measurement(stat_be_t64, statute_of_anne_ip_foundation__conceptual_emergence_reading, base_extractiveness, 64, 0.46).

% Suppression requirement over time
narrative_ontology:measurement(stat_su_t0, statute_of_anne_ip_foundation__conceptual_emergence_reading, suppression_requirement, 0, 0.36).
narrative_ontology:measurement(stat_su_t10, statute_of_anne_ip_foundation__conceptual_emergence_reading, suppression_requirement, 10, 0.34).
narrative_ontology:measurement(stat_su_t20, statute_of_anne_ip_foundation__conceptual_emergence_reading, suppression_requirement, 20, 0.33).
narrative_ontology:measurement(stat_su_t30, statute_of_anne_ip_foundation__conceptual_emergence_reading, suppression_requirement, 30, 0.32).
narrative_ontology:measurement(stat_su_t40, statute_of_anne_ip_foundation__conceptual_emergence_reading, suppression_requirement, 40, 0.3).
narrative_ontology:measurement(stat_su_t50, statute_of_anne_ip_foundation__conceptual_emergence_reading, suppression_requirement, 50, 0.3).
narrative_ontology:measurement(stat_su_t59, statute_of_anne_ip_foundation__conceptual_emergence_reading, suppression_requirement, 59, 0.4).
narrative_ontology:measurement(stat_su_t64, statute_of_anne_ip_foundation__conceptual_emergence_reading, suppression_requirement, 64, 0.3).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(statute_of_anne_ip_foundation__conceptual_emergence_reading, resource_allocation).
narrative_ontology:affects_constraint(statute_of_anne_ip_foundation__conceptual_emergence_reading, statute_of_anne_ip_foundation__institutional_reallocation_reading).
narrative_ontology:affects_constraint(statute_of_anne_ip_foundation__conceptual_emergence_reading, statute_of_anne_ip_foundation__entangled_event_reading).

% DUAL FORMULATION NOTE:
% The Statute of Anne is a single kernel read three ways. This conceptual-emergence reading holds that the statute created a new legal category (limited, instrumental copyright for learning) and treats the institutional reassignment as downstream; the institutional-reallocation reading holds that the same rights moved between occupants; the entangled-event reading denies that the two dimensions can be separated. The readings share a referent (the 1710 statute) and differ in where they locate the change, so their epsilon values are authored separately rather than averaged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
