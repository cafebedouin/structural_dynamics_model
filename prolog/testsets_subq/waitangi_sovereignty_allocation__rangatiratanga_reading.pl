% ============================================================================
% CONSTRAINT STORY: waitangi_sovereignty_allocation__rangatiratanga_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_waitangi_sovereignty_allocation__rangatiratanga_reading, []).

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
 *   constraint_id: waitangi_sovereignty_allocation__rangatiratanga_reading
 *   human_readable: Treaty of Waitangi Sovereignty Allocation (Rangatiratanga Reading of the MÄori Text)
 *   domain: constitutional/indigenous_rights/post_colonial_governance
 *
 * SUMMARY:
 *   Te Tiriti o Waitangi was signed in 1840 in two texts with materially
 *   different meanings. In the MÄori text, Article II promises the chiefs te
 *   tino rangatiratanga over their lands, villages, and all their taonga,
 *   while the Crown is granted kÄwanatanga, governorship. Nearly all
 *   rangatira who signed signed the MÄori text. This constraint is the
 *   rangatiratanga reading of that allocation: hapÅ« and iwi retain inherent
 *   authority over their territories, resources, and treasures, and Crown
 *   jurisdiction is a bounded governorship. The story measures the standing
 *   arrangement under contest (Crown asserted unitary sovereignty, enforced
 *   through courts, parliament, and the settlement process) from this
 *   reading's seat. The arrangement does real coordination work in a shared
 *   polity and also transfers authority and resources away from the parties
 *   the Treaty names as holders. It is claimed as tangled rope, and the
 *   metrics are authored independently of that claim.
 *
 * KEY AGENTS:
 *   - the_crown: agenda setter and beneficiary (institutional/generational) â exercises asserted sovereignty and defines Treaty meaning
 *   - maori_hapu_and_iwi: primary payer (organized/generational) â hold rangatiratanga per the MÄori text and bear the authority and land loss
 *   - pakeha_settler_polity: beneficiary (organized/generational) â settler majority holding political power and most land
 *   - crown_land_grantees: beneficiary (moderate/biographical) â private holders of Crown-granted land
 *   - maori_land_holders: payer (moderate/biographical) â MÄori freehold owners administered under Crown frameworks
 *   - post_settlement_governance_entities: agenda setter and beneficiary (organized/generational, identity-locked) â statutory iwi bodies holding redress and co-governance roles
 *   - waitangi_tribunal: analytical observer (institutional/generational) â statutory claims commission
 *   - nz_parliament_and_courts: agenda setter (institutional/generational) â the interpretive apparatus of the Treaty
 *   - urban_maori: excluded seat (moderate/biographical) â MÄori outside iwi settlement structures
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(waitangi_sovereignty_allocation__rangatiratanga_reading, 0.71).
domain_priors:suppression_score(waitangi_sovereignty_allocation__rangatiratanga_reading, 0.45).
domain_priors:theater_ratio(waitangi_sovereignty_allocation__rangatiratanga_reading, 0.52).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(waitangi_sovereignty_allocation__rangatiratanga_reading, extractiveness, 0.71).
narrative_ontology:constraint_metric(waitangi_sovereignty_allocation__rangatiratanga_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(waitangi_sovereignty_allocation__rangatiratanga_reading, theater_ratio, 0.52).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(waitangi_sovereignty_allocation__rangatiratanga_reading, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(waitangi_sovereignty_allocation__rangatiratanga_reading, resistance, 0.66).

% --- Constraint claim ---
narrative_ontology:constraint_claim(waitangi_sovereignty_allocation__rangatiratanga_reading, tangled_rope).
narrative_ontology:human_readable(waitangi_sovereignty_allocation__rangatiratanga_reading, "Treaty of Waitangi Sovereignty Allocation (Rangatiratanga Reading of the MÄori Text)").
narrative_ontology:topic_domain(waitangi_sovereignty_allocation__rangatiratanga_reading, "constitutional/indigenous_rights/post_colonial_governance").

domain_priors:requires_active_enforcement(waitangi_sovereignty_allocation__rangatiratanga_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(waitangi_sovereignty_allocation__rangatiratanga_reading, 'a4c57273-16fa-4524-bd9e-4b015ec8f6e5').
narrative_ontology:cs_kernel_codification('a4c57273-16fa-4524-bd9e-4b015ec8f6e5', fixed_text).
narrative_ontology:cs_authority_grounding('a4c57273-16fa-4524-bd9e-4b015ec8f6e5', extraction).
narrative_ontology:cs_interpretation_layer_present('a4c57273-16fa-4524-bd9e-4b015ec8f6e5').
narrative_ontology:cs_reading_relation('a4c57273-16fa-4524-bd9e-4b015ec8f6e5', waitangi_sovereignty_allocation__crown_sovereignty_reading, forecloses).
narrative_ontology:cs_reading_relation('a4c57273-16fa-4524-bd9e-4b015ec8f6e5', waitangi_sovereignty_allocation__partnership_reading, influences).
narrative_ontology:cs_axiom('a4c57273-16fa-4524-bd9e-4b015ec8f6e5', foundational, maori_text_is_the_authoritative_expression).
narrative_ontology:cs_axiom_status(maori_text_is_the_authoritative_expression, holdable).
narrative_ontology:cs_axiom_grounding('a4c57273-16fa-4524-bd9e-4b015ec8f6e5', maori_text_is_the_authoritative_expression, conventional).
narrative_ontology:cs_axiom('a4c57273-16fa-4524-bd9e-4b015ec8f6e5', foundational, rangatiratanga_inheres_in_hapu_and_iwi_undelegated).
narrative_ontology:cs_axiom_status(rangatiratanga_inheres_in_hapu_and_iwi_undelegated, holdable).
narrative_ontology:cs_axiom_grounding('a4c57273-16fa-4524-bd9e-4b015ec8f6e5', rangatiratanga_inheres_in_hapu_and_iwi_undelegated, deontological).
narrative_ontology:cs_axiom('a4c57273-16fa-4524-bd9e-4b015ec8f6e5', secondary, kawanatanga_bounded_by_rangatiratanga).
narrative_ontology:cs_axiom_status(kawanatanga_bounded_by_rangatiratanga, holdable).
narrative_ontology:cs_axiom_grounding('a4c57273-16fa-4524-bd9e-4b015ec8f6e5', kawanatanga_bounded_by_rangatiratanga, conventional).
narrative_ontology:cs_reference_frame('a4c57273-16fa-4524-bd9e-4b015ec8f6e5', article_two_rangatiratanga_retained).
narrative_ontology:cs_drift_state('a4c57273-16fa-4524-bd9e-4b015ec8f6e5', contemporary_post_settlement_era, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('a4c57273-16fa-4524-bd9e-4b015ec8f6e5', '').
narrative_ontology:cs_kernel_id(waitangi_sovereignty_allocation__rangatiratanga_reading, waitangi_sovereignty_allocation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(waitangi_sovereignty_allocation__rangatiratanga_reading, the_crown).
narrative_ontology:constraint_beneficiary(waitangi_sovereignty_allocation__rangatiratanga_reading, pakeha_settler_polity).
narrative_ontology:constraint_beneficiary(waitangi_sovereignty_allocation__rangatiratanga_reading, crown_land_grantees).
narrative_ontology:constraint_victim(waitangi_sovereignty_allocation__rangatiratanga_reading, maori_hapu_and_iwi).
narrative_ontology:constraint_victim(waitangi_sovereignty_allocation__rangatiratanga_reading, maori_land_holders).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(waitangi_sovereignty_allocation__rangatiratanga_reading, post_settlement_governance_entities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Exercises the governing authority that this reading says was never ceded, and supplies the interpretation it then enforces: parliament defines Treaty principles by statute, courts apply them, and the settlement process sets the bounds of redress. It administers the arrangement and collects the authority that flows through it. Its exit is easy because it can reinterpret the framework it owns.
narrative_ontology:constraint_stakeholder(waitangi_sovereignty_allocation__rangatiratanga_reading, the_crown, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(waitangi_sovereignty_allocation__rangatiratanga_reading, the_crown, beneficiary).

% The hapÅ« and iwi whose rangatira signed the MÄori text. They lost most land, resource authority, and governing power between the 1840s and the twentieth century, and now pursue recovery through treaty settlements, statutory co-governance, litigation, and protest. Every route to relief runs through the party that holds the authority in dispute, so exit from the process is exit from the only available redress.
narrative_ontology:constraint_stakeholder(waitangi_sovereignty_allocation__rangatiratanga_reading, maori_hapu_and_iwi, payer,
    organized, generational, constrained, national).

% The settler majority that owns and occupies most of the land and holds the electoral majority. It receives secure titles and undisputed political authority from the arrangement, largely without having to attend to it. Individual members can move, emigrate, or ignore the question entirely; the collectivity simply continues to hold what the arrangement secured.
narrative_ontology:constraint_stakeholder(waitangi_sovereignty_allocation__rangatiratanga_reading, pakeha_settler_polity, beneficiary,
    organized, generational, mobile, national).

% Private owners, farming interests, and corporations holding land originally granted by the Crown, much of it alienated from MÄori. They benefit from the finality of Crown-derived title. They can sell their holdings, but they cannot leave the legal order that secures them, and a rearrangement of the underlying authority would reach them whether or not they participated in the original transfer.
narrative_ontology:constraint_stakeholder(waitangi_sovereignty_allocation__rangatiratanga_reading, crown_land_grantees, beneficiary,
    moderate, biographical, constrained, national).

% MÄori freehold landowners whose remaining customary-derived land is administered through the MÄori Land Court, with multiply owned titles, fragmentation, and statutory limits on dealing with the land. They hold land but not the authority over it that this reading claims; their most local and concrete holdings are the ones most wrapped in Crown procedure.
narrative_ontology:constraint_stakeholder(waitangi_sovereignty_allocation__rangatiratanga_reading, maori_land_holders, payer,
    moderate, biographical, constrained, local).

% Iwi organizations incorporated under settlement legislation, holding returned assets, statutory roles, and remaining claims. They receive money and seats while the underlying authority stays with the Crown. They are created by the same statutes they would need to challenge, and their leaders' mandate derives from Crown-recognized processes, which makes the framework part of their own constitution rather than an external obstacle.
narrative_ontology:constraint_stakeholder(waitangi_sovereignty_allocation__rangatiratanga_reading, post_settlement_governance_entities, agenda_setter,
    organized, generational, identity_locked, regional).
narrative_ontology:stakeholder_secondary_role(waitangi_sovereignty_allocation__rangatiratanga_reading, post_settlement_governance_entities, beneficiary).

% A statutory commission that hears claims of Treaty breach and publishes findings. It has found that the Crown's sovereignty assumptions are inconsistent with the MÄori text, but it is created and funded by the Crown, its recommendations are non-binding, and its jurisdiction is set by the party it reports on. Its institutional survival depends on continuing to be useful to that party.
narrative_ontology:constraint_stakeholder(waitangi_sovereignty_allocation__rangatiratanga_reading, waitangi_tribunal, observer,
    institutional, generational, analytical, national).

% The interpretive apparatus: courts moved from declaring the Treaty a nullity (1877) to recognizing Treaty principles, while parliament retains and has exercised the power to define those principles by statute. Parliamentarians face electoral constraints and the institutions have an interest in a coherent legal order. Their practical authority over the meaning of the text is the most direct operational form of the allocation.
narrative_ontology:constraint_stakeholder(waitangi_sovereignty_allocation__rangatiratanga_reading, nz_parliament_and_courts, agenda_setter,
    institutional, generational, constrained, national).

% MÄori living away from their traditional rohe, many unaffiliated with the iwi entities that receive settlements. They would argue that rangatiratanga as hapÅ« and whÄnau authority is being converted into corporate iwi authority under Crown frameworks, and that pan-MÄori and urban claimants are left outside both. They are heard mainly as claimants contesting the process rather than as parties to it.
narrative_ontology:constraint_stakeholder(waitangi_sovereignty_allocation__rangatiratanga_reading, urban_maori, excluded,
    moderate, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(waitangi_sovereignty_allocation__rangatiratanga_reading, the_crown).
narrative_ontology:fixing_cost_class(waitangi_sovereignty_allocation__rangatiratanga_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a single shared legal and political order over Aotearoa New Zealand so that two peoples with separate authorities live under adjudicable rules: it allocates who governs whom, provides courts and dispute resolution, and underwrites the property titles on which the economy runs.
% TRANSFER_FUNCTION: Moves land, resources, and governing authority from hapÅ« and iwi to the Crown and thence to private grantees and the settler majority; moves money, limited statutory authority, and symbolic recognition back through settlements, Tribunal findings, and co-governance arrangements as partial redress.
% ABSENT_VOICES: HapÅ« and whÄnau outside the iwi settlement structure, urban MÄori, and MÄori women, who were excluded from nineteenth-century land court processes. They would argue that the settlement framework converts rangatiratanga into a transferred, extinguishable, and statutorily administered bundle. They appear in the record chiefly as claimants contesting settlements, not as parties to them.
% DISAPPEARANCE_RATIONALE: If the Crown's asserted sovereignty over MÄori lands, resources, and authority vanished overnight, the property titles of settlers and grantees, the legislative framework, the settlement process, and the statutory co-governance bodies would all lose their foundational justification. Titles would need renegotiation, hapÅ« and iwi would resume authority over resources, and the economic order would be disrupted. Even from the Crown's seat, the arrangement is maintained rather than natural.
% FOUNDING_PROBLEM: British colonial settlement of a populated land required a legal basis: securing land access and a governing order for settlers while acknowledging an existing MÄori polity that already exercised authority over the territory and its people.
% FOUNDING_PROBLEM_CORROBORATION: The rangatira who signed the MÄori text, and the Waitangi Tribunal's Te Paparahi o Te Raki findings, attest that the problem was meant to be solved by a split authority with rangatiratanga retained. The Crown and the courts attest that sovereignty was transferred and the problem is settled by parliamentary supremacy. Historians working outside the beneficiary set (e.g. Orange's account of the texts, Kawharu's translation) corroborate that the MÄori text was the one signed and that Crown officials understood it differently from what they intended. No party asserts the problem is simply dead.
narrative_ontology:disappearance_verdict(waitangi_sovereignty_allocation__rangatiratanga_reading, world_rearranges).
narrative_ontology:founding_problem_status(waitangi_sovereignty_allocation__rangatiratanga_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(waitangi_sovereignty_allocation__rangatiratanga_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(waitangi_sovereignty_allocation__rangatiratanga_reading, 'none', 1).
narrative_ontology:epsilon_provenance(waitangi_sovereignty_allocation__rangatiratanga_reading, 0.71, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(waitangi_sovereignty_allocation__rangatiratanga_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(waitangi_sovereignty_allocation__rangatiratanga_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(waitangi_sovereignty_allocation__rangatiratanga_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.71 at the interval end. From this reading's seat the core transfer is the subsumption of MÄori governing authority into Crown authority, plus the alienation of nearly all customary land. It has fallen from a 1900 peak of 0.86 because settlements, Tribunal findings, and statutory co-governance return some resources and recognition, but the constitutional allocation itself has not moved. Suppression is 0.45 today, down from a 1900 peak of 0.90 during confiscations, Native Land Court operations, suppression of the KÄ«ngitanga, and the Wi Parata declaration that the Treaty was a nullity: coercion is now mostly structural and legal rather than armed, but the framework remains Crown-set. Theater ratio rises to 0.52 as consultation processes, settlement rituals, and symbolic recognition occupy a growing share of Treaty activity while authority transfer stays bounded by Crown-controlled statutes. Accessibility collapse (0.58) is moderate because exits exist (litigation, the Tribunal, international indigenous-rights advocacy, protest) but each runs through the Crown's own system. Resistance (0.66) is high and continuous from the 1840s to the present. All temporal values sit on one shared grid, so no metric's end-state leaks into an earlier time point.
 *
 * PERSPECTIVAL GAP:
 *   The Crown seat sees a working bicultural constitutional order that it built and maintains, in which it grants recognition and redress. The hapÅ« and iwi seat sees an arrangement that defines the scope of its own authority and can extinguish its claims, where every remedy is bounded by the party that caused the harm. The grantee seat barely perceives the constraint at all: for it the Treaty is background and its title is simply property. The Tribunal seat sits between, institutionally Crown-created but analytically committed to the MÄori text. The engine computes these seat differences from role, power, and exit data; this prose does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The declared beneficiaries (the_crown, pakeha_settler_polity, crown_land_grantees) receive authority, land, or finality from the arrangement; the_crown also administers it, so it carries agenda_setter with beneficiary standing. The declared victims (maori_hapu_and_iwi, maori_land_holders) bear the transfer and are authored as payers. Their constrained exit options push d toward the full-target end under the derivation. post_settlement_governance_entities are dual-positioned: they receive settlement assets on the beneficiary side yet are constituted by the statutes they would have to challenge, which is identity-lock on the target side, so their d should land in the middle rather than at either extreme. urban_maori are excluded rather than beneficiaries or victims and are not declared in either array.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is coordination (rope), extraction (snare), or both (tangled rope). A pure rope reading would say the shared legal order with courts and a democratic state serves everyone. A pure snare reading would say the coordination story is cover: the Crown's order exists to transfer MÄori resources and authority, and consultation machinery suppresses exits. The authored claim is tangled rope because both are demonstrably true at once: the order resolves genuine collective-action problems (property records, adjudication, a functioning polity), and the same structure concentrates costs on the parties whose authority it displaces while its beneficiaries collect. Mandatrophy resolves toward the tangled reading only insofar as the founding problem (a shared governing order) remains live; this reading denies that parliamentary supremacy is the settled answer to it, which is why founding_problem_status is contested rather than dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'What would the sibling readings of the waitangi_sovereignty_allocation kernel change in this constraint''s structural data?',
    'Author and compare the sibling constraints as separate stories; each carries its own Îµ, beneficiary set, and stakeholder surface, and the family links through network.affects_constraints.',
    'Under crown_sovereignty_reading the beneficiary/victim structure inverts, with the Crown coordinating and MÄori claims bounded as concessions; under partnership_reading the extraction is intermediate and shared authority is the premise. The Îµ authored here is indexed to this reading''s seat and is not an average over the three.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Reading-indexed location of this constraint inside the sovereignty-allocation kernel.').

omega_variable(
    text_authority_maori_vs_english,
    'Which text governs: the MÄori text signed by rangatira, or the English text?',
    'Treaty-interpretation doctrine (contra proferentem), the signing record, statutory references to the Treaty, and Waitangi Tribunal findings such as Te Paparahi o Te Raki (2014).',
    'If the MÄori text governs, rangatiratanga is retained and kÄwanatanga limited; if the English text governs, sovereignty was ceded and the measured extraction falls sharply. This is the kernel''s central structural element.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(text_authority_maori_vs_english, conceptual, 'Which of the two Treaty texts carries authority.').

omega_variable(
    kawanatanga_scope,
    'Does kÄwanatanga mean governorship over the Crown''s own subjects only, or a general government that may bind MÄori as well?',
    'Philological and historical analysis of the missionary translation, the rangatira debates recorded at signing, and Tribunal interpretation.',
    'If settler-only, the Crown''s entire jurisdiction over MÄori is extraction and Îµ rises; if general, MÄori retained internal self-government only and Îµ is lower. The victim set is stable either way; the magnitude of the transfer is not.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kawanatanga_scope, conceptual, 'Scope of the Crown''s Article I/III governorship.').

omega_variable(
    taonga_scope,
    'What does ''taonga katoa'' cover: tangible treasures only, or language, water, airwaves, flora and fauna, data, and intellectual property?',
    'Case law (for example the MÄori language and radio spectrum claims), Tribunal findings, and settlement instruments.',
    'Wider scope enlarges the authority retained by hapÅ« and iwi and raises measured extractiveness of the Crown arrangement; narrower scope confines the claim to land and chattels.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(taonga_scope, conceptual, 'Semantic scope of taonga in Article II.').

omega_variable(
    settlement_finality,
    'Do treaty settlements restore rangatiratanga or extinguish it by converting claims into statutory redress with finality clauses?',
    'Close reading of settlement acts'' finality provisions against this reading''s criterion, plus how iwi governance entities are constituted and constrained by statute.',
    'If settlements are extinguishment they belong to the extraction rather than the remedy and Îµ stays high; if they are restoration, Îµ declines. This determines whether the falling extractiveness series is real or theatrical.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(settlement_finality, preference, 'Whether redress is restoration or extinguishment.').

omega_variable(
    coordination_vs_extraction,
    'Is the shared legal order a genuine, mutual coordination function or a cover story for the Crown''s transfer of MÄori authority and resources?',
    'Counterfactual comparison of MÄori welfare under the present order against independent governance arrangements, and examination of whether MÄori participation is voluntary or constrained.',
    'If coordination is genuine and mutual the constraint sits nearer rope and the suppression measure overstates coercion; if it is cover, nearer snare. The authored claim is tangled rope; this omega names the open boundary.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_vs_extraction, conceptual, 'Genuine coordination versus extraction cover.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(waitangi_sovereignty_allocation__rangatiratanga_reading, 0, 180).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(wait_tr_t0, waitangi_sovereignty_allocation__rangatiratanga_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(wait_tr_t30, waitangi_sovereignty_allocation__rangatiratanga_reading, theater_ratio, 30, 0.15).
narrative_ontology:measurement(wait_tr_t60, waitangi_sovereignty_allocation__rangatiratanga_reading, theater_ratio, 60, 0.28).
narrative_ontology:measurement(wait_tr_t90, waitangi_sovereignty_allocation__rangatiratanga_reading, theater_ratio, 90, 0.36).
narrative_ontology:measurement(wait_tr_t120, waitangi_sovereignty_allocation__rangatiratanga_reading, theater_ratio, 120, 0.42).
narrative_ontology:measurement(wait_tr_t150, waitangi_sovereignty_allocation__rangatiratanga_reading, theater_ratio, 150, 0.48).
narrative_ontology:measurement(wait_tr_t180, waitangi_sovereignty_allocation__rangatiratanga_reading, theater_ratio, 180, 0.52).

% Extraction over time
narrative_ontology:measurement(wait_be_t0, waitangi_sovereignty_allocation__rangatiratanga_reading, base_extractiveness, 0, 0.52).
narrative_ontology:measurement(wait_be_t30, waitangi_sovereignty_allocation__rangatiratanga_reading, base_extractiveness, 30, 0.68).
narrative_ontology:measurement(wait_be_t60, waitangi_sovereignty_allocation__rangatiratanga_reading, base_extractiveness, 60, 0.86).
narrative_ontology:measurement(wait_be_t90, waitangi_sovereignty_allocation__rangatiratanga_reading, base_extractiveness, 90, 0.83).
narrative_ontology:measurement(wait_be_t120, waitangi_sovereignty_allocation__rangatiratanga_reading, base_extractiveness, 120, 0.78).
narrative_ontology:measurement(wait_be_t150, waitangi_sovereignty_allocation__rangatiratanga_reading, base_extractiveness, 150, 0.73).
narrative_ontology:measurement(wait_be_t180, waitangi_sovereignty_allocation__rangatiratanga_reading, base_extractiveness, 180, 0.71).

% Suppression requirement over time
narrative_ontology:measurement(wait_su_t0, waitangi_sovereignty_allocation__rangatiratanga_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(wait_su_t30, waitangi_sovereignty_allocation__rangatiratanga_reading, suppression_requirement, 30, 0.62).
narrative_ontology:measurement(wait_su_t60, waitangi_sovereignty_allocation__rangatiratanga_reading, suppression_requirement, 60, 0.9).
narrative_ontology:measurement(wait_su_t90, waitangi_sovereignty_allocation__rangatiratanga_reading, suppression_requirement, 90, 0.82).
narrative_ontology:measurement(wait_su_t120, waitangi_sovereignty_allocation__rangatiratanga_reading, suppression_requirement, 120, 0.66).
narrative_ontology:measurement(wait_su_t150, waitangi_sovereignty_allocation__rangatiratanga_reading, suppression_requirement, 150, 0.5).
narrative_ontology:measurement(wait_su_t180, waitangi_sovereignty_allocation__rangatiratanga_reading, suppression_requirement, 180, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(waitangi_sovereignty_allocation__rangatiratanga_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(waitangi_sovereignty_allocation__rangatiratanga_reading, crown_sovereignty_reading).
narrative_ontology:affects_constraint(waitangi_sovereignty_allocation__rangatiratanga_reading, partnership_reading).

% DUAL FORMULATION NOTE:
% Three readings of the waitangi_sovereignty_allocation kernel, authored as separate constraints because their Îµ values differ by a wide margin over the same text. crown_sovereignty_reading takes the English text's cession and Westminster supremacy; partnership_reading takes the courts' and Tribunal's middle construction of Treaty principles; rangatiratanga_reading takes the MÄori text's retained authority and bounded kÄwanatanga. Each is cited against the others in the same disputes, so the family is linked: the standing arrangement's own justification, the interpretive compromise, and the text-based counter-claim.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
