% ============================================================================
% CONSTRAINT STORY: gpl_reciprocity_obligation__copyleft_as_commons_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gpl_reciprocity_obligation__copyleft_as_commons_reading, []).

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
    narrative_ontology:cs_kernel_id/2,
    narrative_ontology:cs_reading_relation/3,
    narrative_ontology:cs_axiom/3,
    narrative_ontology:cs_axiom_status/2,
    narrative_ontology:cs_axiom_grounding/3,
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: gpl_reciprocity_obligation__copyleft_as_commons_reading
 *   human_readable: GPL Reciprocity Obligation (Copyleft-as-Commons Reading)
 *   domain: software licensing / intellectual property / open source governance
 *
 * SUMMARY:
 *   The GPL grants copyright permissions on condition of reciprocity: whoever
 *   distributes a derivative of GPL code must license that derivative under
 *   the same terms and make its source available. This story reads the
 *   condition as institutional technology for keeping a commons from being
 *   enclosed. Without it, the pooled code is a free input that can be taken
 *   private, improved privately, and never returned, and the pool shrinks as
 *   the proprietary fringe grows. This reading locates the protected object
 *   in the pooled institution rather than in individual users' liberties (the
 *   freedom reading) or in the burden on developers' business models (the
 *   restriction reading); it declares the commons as beneficiary and the
 *   exit-maximizing appropriator as the party that bears the cost. It is one
 *   reading of the gpl_reciprocity_obligation kernel, not a description of
 *   all three.
 *
 * KEY AGENTS:
 *   - - free_software_commons: primary beneficiary (organized/mobile) - the pooled code and its contributors receive every reciprocally released derivative.
 *   - - downstream_gpl_licensees: dual-positioned beneficiary/payer (moderate/constrained) - receive upstream code free, bound by reciprocity when they distribute.
 *   - - free_software_users: beneficiary (organized/mobile) - get inspectable, repairable software in principle.
 *   - - proprietary_integrators: payer (powerful/constrained) - the reciprocity term forbids the closed derivative they would prefer.
 *   - - embedded_firmware_vendors: payer (institutional/constrained) - ship GPL stacks they cannot practically replace and owe source disclosure.
 *   - - copyleft_copyright_holders: agenda setter (moderate/constrained) - hold enforcement rights but rarely the capacity to use them.
 *   - - gpl_license_steward: agenda setter (institutional/constrained) - publishes and interprets the text without enforcement power over most projects.
 *   - - individual_contributors_without_enforcement_capacity: excluded (powerless/trapped) - have standing in theory, no seat at the table in practice.
 *   - - license_law_scholars: analytical observer (analytical/analytical) - interpret what the terms legally require.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gpl_reciprocity_obligation__copyleft_as_commons_reading, 0.52).
domain_priors:suppression_score(gpl_reciprocity_obligation__copyleft_as_commons_reading, 0.4).
domain_priors:theater_ratio(gpl_reciprocity_obligation__copyleft_as_commons_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gpl_reciprocity_obligation__copyleft_as_commons_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(gpl_reciprocity_obligation__copyleft_as_commons_reading, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(gpl_reciprocity_obligation__copyleft_as_commons_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gpl_reciprocity_obligation__copyleft_as_commons_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(gpl_reciprocity_obligation__copyleft_as_commons_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gpl_reciprocity_obligation__copyleft_as_commons_reading, tangled_rope).
narrative_ontology:human_readable(gpl_reciprocity_obligation__copyleft_as_commons_reading, "GPL Reciprocity Obligation (Copyleft-as-Commons Reading)").
narrative_ontology:topic_domain(gpl_reciprocity_obligation__copyleft_as_commons_reading, "software licensing / intellectual property / open source governance").

domain_priors:requires_active_enforcement(gpl_reciprocity_obligation__copyleft_as_commons_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gpl_reciprocity_obligation__copyleft_as_commons_reading, 'ca5e32eb-05b6-4a90-8f1b-6eb071156339').
narrative_ontology:cs_kernel_codification('ca5e32eb-05b6-4a90-8f1b-6eb071156339', fixed_text).
narrative_ontology:cs_authority_grounding('ca5e32eb-05b6-4a90-8f1b-6eb071156339', distributed).
narrative_ontology:cs_reading_relation('ca5e32eb-05b6-4a90-8f1b-6eb071156339', gpl_reciprocity_obligation__copyleft_as_freedom_reading, coexists_with).
narrative_ontology:cs_reading_relation('ca5e32eb-05b6-4a90-8f1b-6eb071156339', gpl_reciprocity_obligation__copyleft_as_restriction_reading, coexists_with).
narrative_ontology:cs_axiom('ca5e32eb-05b6-4a90-8f1b-6eb071156339', foundational, mandatory_reciprocity_prevents_commons_enclosure).
narrative_ontology:cs_axiom_status(mandatory_reciprocity_prevents_commons_enclosure, holdable).
narrative_ontology:cs_axiom_grounding('ca5e32eb-05b6-4a90-8f1b-6eb071156339', mandatory_reciprocity_prevents_commons_enclosure, instrumental).
narrative_ontology:cs_axiom('ca5e32eb-05b6-4a90-8f1b-6eb071156339', foundational, commons_institution_outranks_exit_maximization).
narrative_ontology:cs_axiom_status(commons_institution_outranks_exit_maximization, holdable).
narrative_ontology:cs_axiom_grounding('ca5e32eb-05b6-4a90-8f1b-6eb071156339', commons_institution_outranks_exit_maximization, conventional).
narrative_ontology:cs_created_at('ca5e32eb-05b6-4a90-8f1b-6eb071156339', '').
narrative_ontology:cs_kernel_id(gpl_reciprocity_obligation__copyleft_as_commons_reading, gpl_reciprocity_obligation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gpl_reciprocity_obligation__copyleft_as_commons_reading, free_software_commons).
narrative_ontology:constraint_beneficiary(gpl_reciprocity_obligation__copyleft_as_commons_reading, downstream_gpl_licensees).
narrative_ontology:constraint_beneficiary(gpl_reciprocity_obligation__copyleft_as_commons_reading, free_software_users).
narrative_ontology:constraint_victim(gpl_reciprocity_obligation__copyleft_as_commons_reading, proprietary_integrators).
narrative_ontology:constraint_victim(gpl_reciprocity_obligation__copyleft_as_commons_reading, embedded_firmware_vendors).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(gpl_reciprocity_obligation__copyleft_as_commons_reading, downstream_gpl_licensees).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The pooled body of copyleft-licensed source code together with the contributors and users who hold it in common. Whenever a distributor releases a derivative under the GPL, the pool gains source it did not have to write: drivers, toolchains, fixes for devices it already owns. Any member can leave by contributing elsewhere or using other software, but the pool persists and grows by the terms of the license rather than by any single member's continued participation.
narrative_ontology:constraint_stakeholder(gpl_reciprocity_obligation__copyleft_as_commons_reading, free_software_commons, beneficiary,
    organized, generational, mobile, global).

% Companies and projects that incorporate GPL code into shipped products. They receive the upstream codebase at no charge, and in exchange must publish their modifications and license derivatives under the same terms whenever they distribute. Compliance means legal review, source disclosure of files they would rather keep private, and exposure to audit; internal use and network services sidestep the obligation entirely, so their position differs sharply between shipped and hosted software.
narrative_ontology:constraint_stakeholder(gpl_reciprocity_obligation__copyleft_as_commons_reading, downstream_gpl_licensees, beneficiary,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(gpl_reciprocity_obligation__copyleft_as_commons_reading, downstream_gpl_licensees, payer).

% People who use devices and services built on GPL software. They get the practical benefit of reciprocity: the code running on their devices is inspectable and repairable in principle, and improvements return to the pool instead of vanishing into a vendor build. They rarely take part in license disputes, and while switching software is easy, switching the hardware they already own is not.
narrative_ontology:constraint_stakeholder(gpl_reciprocity_obligation__copyleft_as_commons_reading, free_software_users, beneficiary,
    organized, biographical, mobile, global).

% Firms whose business model depends on keeping source closed while drawing on the open ecosystem. The reciprocity term bars them from combining GPL code with their own closed code in a single distributed product, so their options are to isolate the GPL component behind a boundary (engineering cost), release the derivative (business cost), buy or dual-license an alternative (price cost), or litigate. Their preferred outcome, a permissive license, is exactly what the obligation prevents, so they re-architect, lobby, and sometimes quietly violate.
narrative_ontology:constraint_stakeholder(gpl_reciprocity_obligation__copyleft_as_commons_reading, proprietary_integrators, payer,
    powerful, biographical, constrained, global).

% Hardware makers whose devices run GPL operating systems and toolchains. They could not practically rebuild the firmware stack from scratch, so they ship the code and owe source for the GPL parts of the image. Their compliance ranges from diligent to cosmetic: a source tarball on a support page, sometimes stale or partial. They bear disclosure costs and expose design choices they would rather keep private, and enforcement campaigns over television and router firmware target this seat directly.
narrative_ontology:constraint_stakeholder(gpl_reciprocity_obligation__copyleft_as_commons_reading, embedded_firmware_vendors, payer,
    institutional, generational, constrained, global).

% The thousands of contributors and employers who hold copyrights in GPL projects. They set terms only collectively and only through the license text; individually they can pursue compliance over their own contributions, but doing so costs money, time, and reputation, and a suit can chill the project they depend on. Most never enforce, and enforcement is delegated to nonprofit counsel or to large companies with in-house lawyers, which shapes whose reading of the license prevails.
narrative_ontology:constraint_stakeholder(gpl_reciprocity_obligation__copyleft_as_commons_reading, copyleft_copyright_holders, agenda_setter,
    moderate, biographical, constrained, global).

% The nonprofit steward that publishes the license text, issues interpretive guidance, and maintains the license's public meaning. It holds little copyright in the largest GPL projects, so its authority rests on normative legitimacy and voluntary adoption rather than enforcement power. Its donors, its mission, and community expectations bind it to the copyleft project; abandoning the license would dissolve the organization's reason to exist.
narrative_ontology:constraint_stakeholder(gpl_reciprocity_obligation__copyleft_as_commons_reading, gpl_license_steward, agenda_setter,
    institutional, generational, constrained, global).

% Individual developers whose code is embedded in large GPL projects but who lack the legal resources, practical standing, or institutional backing to pursue violations. They would object to silent non-compliance by vendors, but the compliance conversation runs between vendors, steward organizations, and counsel. Their practical exits are to stop contributing or to accept whatever reading the better-resourced parties settle on.
narrative_ontology:constraint_stakeholder(gpl_reciprocity_obligation__copyleft_as_commons_reading, individual_contributors_without_enforcement_capacity, excluded,
    powerless, biographical, trapped, global).

% Legal academics and the courts that read their work, interpreting what the reciprocal terms legally require: whether a given linkage creates a derivative work, whether disclosure covers build scripts, whether remedies reach profits. They neither collect from nor bear the obligation; their analysis shapes the environment in which the other seats' disputes are decided.
narrative_ontology:constraint_stakeholder(gpl_reciprocity_obligation__copyleft_as_commons_reading, license_law_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(gpl_reciprocity_obligation__copyleft_as_commons_reading, free_software_commons).
narrative_ontology:fixing_cost_class(gpl_reciprocity_obligation__copyleft_as_commons_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared pool of source code by conditioning distribution rights on reciprocity: any distributor of a derivative must return its source under the same terms. This solves the appropriation problem for a non-excludable good, since without the condition improvements can be taken private and contributors under-invest in what they expect to stay public.
% TRANSFER_FUNCTION: Moves source code, the rights to modify it, and the option to enclose it from downstream distributors back into the common pool, in exchange for the right to use the pool at all. A vendor that distributes gives up exclusivity over its derivative; the commons and all later users gain it.
% ABSENT_VOICES: Individual contributors whose code sits inside large projects but who cannot afford enforcement; purchasers of embedded devices who never receive the source they are legally entitled to; employees of vendors told to strip or isolate GPL code rather than comply. They would object to the gap between license text and enforcement, but the compliance conversation is conducted between vendors, steward organizations, and counsel.
% DISAPPEARANCE_RATIONALE: If the reciprocity obligation vanished overnight, every downstream distributor could close its derivative immediately: embedded firmware, the Linux-based device ecosystem, and much of the server and toolchain stack would be re-licensed, taken private, or forked into proprietary products. Contributors who rely on reciprocity would shift licenses or stop contributing, the compliance and enforcement ecosystem built around copyleft would disappear, and permissive projects would face much stronger enclosure pressure.
% FOUNDING_PROBLEM: By the late 1980s the Unix-based software ecosystem had enclosed: commonly shared source was being privatized, and improvements to freely shared code could be taken proprietary and never returned. The GPL was written to make a commons stable against appropriation by making distribution conditional on reciprocity.
% FOUNDING_PROBLEM_CORROBORATION: The license authors and the steward organization attest that enclosure pressures continue. Independent corroboration from outside the benefiting set: proprietary re-licensing of permissively licensed code, hardware vendors' resistance to source disclosure in enforcement disputes, the use of the distribution trigger to bypass reciprocity in network services, and legal scholarship treating copyleft as commons governance. Vendors who strip GPL code from firmware attest the problem by their conduct.
narrative_ontology:disappearance_verdict(gpl_reciprocity_obligation__copyleft_as_commons_reading, world_rearranges).
narrative_ontology:founding_problem_status(gpl_reciprocity_obligation__copyleft_as_commons_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gpl_reciprocity_obligation__copyleft_as_commons_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gpl_reciprocity_obligation__copyleft_as_commons_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gpl_reciprocity_obligation__copyleft_as_commons_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gpl_reciprocity_obligation__copyleft_as_commons_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(gpl_reciprocity_obligation__copyleft_as_commons_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(gpl_reciprocity_obligation__copyleft_as_commons_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as descriptively true of the obligation's operation, independent of the claimed type. Extractiveness 0.52: the obligation transfers something of real value, the source of derivatives and the option to enclose them, but only on distribution, so large volumes of use (internal deployment, network services) pass untouched. Suppression 0.40: the terms are take-it-or-leave-it and backed by copyright law, but the coercive apparatus is civil litigation rather than force, and alternatives exist. Accessibility collapse 0.40: a developer who dislikes the terms can use permissive code, write their own, or keep the software as a service; the alternatives are real but costlier for anyone who needs this specific codebase. Resistance 0.55: vendors re-architect around it, ban it internally, violate it quietly, and litigate it, and some developers refuse GPL projects for this reason. Theater 0.28: license notices and source tarballs are partly ritual, yet the obligation does change what code gets published. The shared temporal grid tracks a rising trajectory: as GPL code becomes infrastructure (embedded Linux, toolchains) it is harder to avoid, enforcement capacity concentrates in a few organizations, and compliance activity grows.
 *
 * PERSPECTIVAL GAP:
 *   From the commons seat the same terms look like maintenance of a shared asset; from the vendor seat they look like a disclosure requirement backed by litigation; from the excluded contributor seat they look like a promise no one with standing will enforce. The engine computes per-seat types from the structural data; the authored claim does not adjudicate among these.
 *
 * DIRECTIONALITY LOGIC:
 *   The commons, downstream licensees, and users sit near the beneficiary end: the obligation lowers their cost of obtaining source and protects what they hold. Proprietary integrators and embedded vendors sit near the target end: the same terms forbid the outcome they would choose and impose disclosure when they distribute. Downstream licensees are genuinely dual-positioned, receiving upstream code free and bound by reciprocity when they distribute themselves, which is why they carry a secondary payer role. The excluded individual contributor neither benefits nor is targeted in practice; the seat is listed because the enforcement asymmetry is part of the structure.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate is live: the enclosure problem the GPL was written for has not disappeared, and the obligation still returns code to the pool where distribution is visible. The honest complication is partial bypass rather than atrophy: the distribution trigger does not reach value delivered as a network service, so cloud providers build on the commons without reciprocating, and the enforcement that does occur concentrates in embedded hardware where the code is shipped. This is why the constraint is classified neither as pure coordination on the strength of its stated purpose nor as pure extraction on the strength of vendor complaints: it coordinates a commons and imposes a real cost on a subset, and both facts come from the same terms. If the service bypass were total, the reading would degrade toward theater; if distribution were universal, it would move toward pure coordination.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Is the GPL''s protected object the commons as an institution, the freedom of individual users, or the business models of proprietary developers? This story instantiates the copyleft_as_commons_reading of kernel gpl_reciprocity_obligation; siblings are copyleft_as_freedom_reading and copyleft_as_restriction_reading.',
    'Compare the three readings'' beneficiary and victim sets: if the protected object changes who is declared beneficiary and who is declared payer, the readings are structurally distinct constraints; if the sets coincide, they are framings of one constraint.',
    'Under the freedom reading the beneficiary is the individual user and the constrained party is the proprietary capturer; under the restriction reading the burden falls on developers'' business models; under this commons reading the beneficiary is the pooled institution and the constrained party is the individual exit-maximizer. Classification and directionality values differ accordingly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-axis: which object the reciprocal terms protect, and therefore which agents sit on the beneficiary and payer sides.').

omega_variable(
    exit_maximizer_victim_status,
    'Is the proprietary integrator a genuine target of the reciprocity obligation, or a voluntary non-participant who can simply forgo the commons?',
    'Determine whether integrators use GPL code by choice (because it is cheaper than building) or by necessity (no viable alternative exists in the stack, as with embedded Linux). Track the share of GPL code in shipped products that could be replaced by permissive or in-house components at reasonable cost.',
    'If participation is voluntary and replaceable, the constraint is closer to pure coordination and the payer seat is mis-modeled; if the code is structurally unavoidable, the reciprocity obligation is a real constraint on the payer and the hybrid classification is warranted.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exit_maximizer_victim_status, empirical, 'Whether the constrained distributor is coerced by circumstance or merely choosing among options.').

omega_variable(
    saas_loophole_bypass,
    'Does the reciprocity obligation actually prevent enclosure when the dominant mode of software distribution is a network service rather than a shipped binary?',
    'Compare code-return rates for network services under GPLv2, GPLv3, and AGPL, and measure how much of the value derived from GPL code is delivered as a service without source obligations.',
    'If the loophole dominates, effective extractiveness is lower than proponents claim and the theater ratio higher: the commons is maintained where distribution is visible (embedded devices) and bypassed where value concentrates (cloud).',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(saas_loophole_bypass, empirical, 'Distribution-triggered reciprocity versus service-delivered value.').

omega_variable(
    receipt_of_released_source,
    'Who actually receives the gains when a violator releases source: the commons broadly, the steward organizations, or the well-resourced enforcers and compliance industry?',
    'Track settlement terms, compliance revenue, and who obtains and uses the released code in enforcement actions.',
    'If gains concentrate in well-resourced enforcers rather than the commons, this reading''s beneficiary declaration is partly cover and gain_flow should name the enforcer seat instead.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(receipt_of_released_source, empirical, 'Whether released source accrues to the commons or to the enforcers.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gpl_reciprocity_obligation__copyleft_as_commons_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gpl__tr_t0, gpl_reciprocity_obligation__copyleft_as_commons_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(gpl__tr_t6, gpl_reciprocity_obligation__copyleft_as_commons_reading, theater_ratio, 6, 0.15).
narrative_ontology:measurement(gpl__tr_t12, gpl_reciprocity_obligation__copyleft_as_commons_reading, theater_ratio, 12, 0.18).
narrative_ontology:measurement(gpl__tr_t18, gpl_reciprocity_obligation__copyleft_as_commons_reading, theater_ratio, 18, 0.22).
narrative_ontology:measurement(gpl__tr_t24, gpl_reciprocity_obligation__copyleft_as_commons_reading, theater_ratio, 24, 0.25).
narrative_ontology:measurement(gpl__tr_t30, gpl_reciprocity_obligation__copyleft_as_commons_reading, theater_ratio, 30, 0.28).

% Extraction over time
narrative_ontology:measurement(gpl__be_t0, gpl_reciprocity_obligation__copyleft_as_commons_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(gpl__be_t6, gpl_reciprocity_obligation__copyleft_as_commons_reading, base_extractiveness, 6, 0.41).
narrative_ontology:measurement(gpl__be_t12, gpl_reciprocity_obligation__copyleft_as_commons_reading, base_extractiveness, 12, 0.44).
narrative_ontology:measurement(gpl__be_t18, gpl_reciprocity_obligation__copyleft_as_commons_reading, base_extractiveness, 18, 0.47).
narrative_ontology:measurement(gpl__be_t24, gpl_reciprocity_obligation__copyleft_as_commons_reading, base_extractiveness, 24, 0.5).
narrative_ontology:measurement(gpl__be_t30, gpl_reciprocity_obligation__copyleft_as_commons_reading, base_extractiveness, 30, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(gpl__su_t0, gpl_reciprocity_obligation__copyleft_as_commons_reading, suppression_requirement, 0, 0.24).
narrative_ontology:measurement(gpl__su_t6, gpl_reciprocity_obligation__copyleft_as_commons_reading, suppression_requirement, 6, 0.27).
narrative_ontology:measurement(gpl__su_t12, gpl_reciprocity_obligation__copyleft_as_commons_reading, suppression_requirement, 12, 0.31).
narrative_ontology:measurement(gpl__su_t18, gpl_reciprocity_obligation__copyleft_as_commons_reading, suppression_requirement, 18, 0.35).
narrative_ontology:measurement(gpl__su_t24, gpl_reciprocity_obligation__copyleft_as_commons_reading, suppression_requirement, 24, 0.38).
narrative_ontology:measurement(gpl__su_t30, gpl_reciprocity_obligation__copyleft_as_commons_reading, suppression_requirement, 30, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gpl_reciprocity_obligation__copyleft_as_commons_reading, information_standard).
narrative_ontology:affects_constraint(gpl_reciprocity_obligation__copyleft_as_commons_reading, copyleft_as_freedom_reading).
narrative_ontology:affects_constraint(gpl_reciprocity_obligation__copyleft_as_commons_reading, copyleft_as_restriction_reading).

% DUAL FORMULATION NOTE:
% The gpl_reciprocity_obligation kernel decomposes into three readings that share one license text but locate the protected object differently: the commons reading protects the pooled institution, the freedom reading protects individual users' liberties, and the restriction reading describes the burden on proprietary business models. Per the invariance principle the readings are separate stories linked by this edge rather than one story with a framing parameter; each authors its own beneficiary and victim sets and its own extractiveness from its own seat.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
