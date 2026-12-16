% ============================================================================
% CONSTRAINT STORY: eternal_marriage_covenant__immutable_commandment_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-10
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_eternal_marriage_covenant__immutable_commandment_reading, []).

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
 *   constraint_id: eternal_marriage_covenant__immutable_commandment_reading
 *   human_readable: Eternal Marriage Covenant as Immutable Commandment (D&C 132)
 *   domain: religious/legal/theological
 *
 * SUMMARY:
 *   This constraint is the eternal marriage covenant read as an immutable
 *   commandment: D&C 132, recorded in 1843, declares the 'new and everlasting
 *   covenant' of marriage eternal, ties the highest degree of glory to
 *   sealing by authorized priesthood, and treats plural marriage as part of
 *   the covenant's fullness. Read this way, no later authority can repeal it.
 *   The constraint binds people through temple sealing administered by a
 *   hierarchy, an exaltation requirement that reaches beyond death, and a
 *   practice announced publicly in 1852 and then met by federal prosecution,
 *   property seizure, and church disincorporation. Under this reading that
 *   pressure produces a martyrdom constraint: complying with the law of the
 *   land means abandoning a requirement of exaltation, so the 1890 suspension
 *   is apostasy or at best a temporary suspension, never a legitimate
 *   revision. The arrangement persists after the practice ends through
 *   sealing ritual, asymmetric rules for men's and women's sealings, and a
 *   worthiness economy, and it continues in fundamentalist communities that
 *   kept the practice. Assumptions: the constraint is the sealing arrangement
 *   and its administration rather than the abstract doctrine alone;
 *   extraction and coordination are assessed over the whole 1843-2026
 *   interval; historical metric values are retrospective judgments, not
 *   archived measurements.
 *
 * KEY AGENTS:
 *   - lds_priesthood_hierarchy: agenda setter (institutional / arbitrage) - administers the covenant and keeps the authority and offerings it generates
 *   - sealed_husbands: beneficiary (moderate / mobile) - collects the household gains of plural sealing
 *   - sealed_plural_wives: target (powerless / constrained) - bears the household costs with no authority over the terms
 *   - fundamentalist_leadership: beneficiary (organized / mobile) - continues the covenant after the main institution ended it
 *   - fundamentalist_women: target (powerless / trapped) - bears the costs of the continuation
 *   - federal_anti_bigamy_authorities: external coercer (institutional / arbitrage) - enforces the legal prohibition without being a party to the covenant
 *   - dissenting_saints: excluded (powerless / constrained) - the voices the covenant cannot hear
 *   - temple_sealed_members: payer (moderate / constrained) - modern access costs and sealing asymmetries
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(eternal_marriage_covenant__immutable_commandment_reading, 0.52).
domain_priors:suppression_score(eternal_marriage_covenant__immutable_commandment_reading, 0.55).
domain_priors:theater_ratio(eternal_marriage_covenant__immutable_commandment_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(eternal_marriage_covenant__immutable_commandment_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(eternal_marriage_covenant__immutable_commandment_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(eternal_marriage_covenant__immutable_commandment_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(eternal_marriage_covenant__immutable_commandment_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(eternal_marriage_covenant__immutable_commandment_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(eternal_marriage_covenant__immutable_commandment_reading, tangled_rope).
narrative_ontology:human_readable(eternal_marriage_covenant__immutable_commandment_reading, "Eternal Marriage Covenant as Immutable Commandment (D&C 132)").
narrative_ontology:topic_domain(eternal_marriage_covenant__immutable_commandment_reading, "religious/legal/theological").

domain_priors:requires_active_enforcement(eternal_marriage_covenant__immutable_commandment_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(eternal_marriage_covenant__immutable_commandment_reading, '7ac2e445-83ba-4e20-b0c8-4db48dbd45ec').
narrative_ontology:cs_kernel_codification('7ac2e445-83ba-4e20-b0c8-4db48dbd45ec', fixed_text).
narrative_ontology:cs_authority_grounding('7ac2e445-83ba-4e20-b0c8-4db48dbd45ec', lineage).
narrative_ontology:cs_interpretation_layer_present('7ac2e445-83ba-4e20-b0c8-4db48dbd45ec').
narrative_ontology:cs_reading_relation('7ac2e445-83ba-4e20-b0c8-4db48dbd45ec', eternal_marriage_covenant__prophetic_override_reading, forecloses).
narrative_ontology:cs_reading_relation('7ac2e445-83ba-4e20-b0c8-4db48dbd45ec', eternal_marriage_covenant__temporal_accommodation_reading, coexists_with).
narrative_ontology:cs_axiom('7ac2e445-83ba-4e20-b0c8-4db48dbd45ec', foundational, eternal_covenant_not_revisable_by_prophetic_authority).
narrative_ontology:cs_axiom_status(eternal_covenant_not_revisable_by_prophetic_authority, holdable).
narrative_ontology:cs_axiom_grounding('7ac2e445-83ba-4e20-b0c8-4db48dbd45ec', eternal_covenant_not_revisable_by_prophetic_authority, theological).
narrative_ontology:cs_axiom('7ac2e445-83ba-4e20-b0c8-4db48dbd45ec', secondary, civil_prohibition_does_not_suspend_exaltation_requirement).
narrative_ontology:cs_axiom_status(civil_prohibition_does_not_suspend_exaltation_requirement, holdable).
narrative_ontology:cs_axiom_grounding('7ac2e445-83ba-4e20-b0c8-4db48dbd45ec', civil_prohibition_does_not_suspend_exaltation_requirement, deontological).
narrative_ontology:cs_reference_frame('7ac2e445-83ba-4e20-b0c8-4db48dbd45ec', eternal_covenant_unmodified).
narrative_ontology:cs_drift_state('7ac2e445-83ba-4e20-b0c8-4db48dbd45ec', post_manifesto_institutional_order, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('7ac2e445-83ba-4e20-b0c8-4db48dbd45ec', '').
narrative_ontology:cs_kernel_id(eternal_marriage_covenant__immutable_commandment_reading, eternal_marriage_covenant).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(eternal_marriage_covenant__immutable_commandment_reading, lds_priesthood_hierarchy).
narrative_ontology:constraint_beneficiary(eternal_marriage_covenant__immutable_commandment_reading, sealed_husbands).
narrative_ontology:constraint_beneficiary(eternal_marriage_covenant__immutable_commandment_reading, fundamentalist_leadership).
narrative_ontology:constraint_victim(eternal_marriage_covenant__immutable_commandment_reading, sealed_plural_wives).
narrative_ontology:constraint_victim(eternal_marriage_covenant__immutable_commandment_reading, dissenting_saints).
narrative_ontology:constraint_victim(eternal_marriage_covenant__immutable_commandment_reading, fundamentalist_women).
narrative_ontology:constraint_victim(eternal_marriage_covenant__immutable_commandment_reading, temple_sealed_members).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(eternal_marriage_covenant__immutable_commandment_reading, temple_sealed_members).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds and delegates sealing authority, decides who may enter temples, defines worthiness through interviews that ask about tithing, sexual conduct, and obedience, and authorizes or refuses sealings. It may seal a widower to a second wife while a widow needs a cancellation to be sealed to a second husband. It teaches that the doctrine remains in force while the practice is suspended. The cost of changing course falls mostly on others, while the institution keeps the offerings, loyalty, and authority the covenant generates.
narrative_ontology:constraint_stakeholder(eternal_marriage_covenant__immutable_commandment_reading, lds_priesthood_hierarchy, agenda_setter,
    institutional, generational, arbitrage, global).

% Takes additional wives through sealing and with them gains a larger household, more labor, more heirs, alliances with other families, and a doctrine promising a higher degree of glory. He can leave the community or stop taking wives at comparatively low cost, and the daily burdens of the expanded household fall largely on the women who share it.
narrative_ontology:constraint_stakeholder(eternal_marriage_covenant__immutable_commandment_reading, sealed_husbands, beneficiary,
    moderate, biographical, mobile, regional).

% Is sealed to a husband who may already have several wives, often young, sometimes an immigrant convert with no independent means. Shares household resources, carries pregnancies and child care, and has little control over the terms: cancellation of a sealing was rare and controlled by the same men who performed it. Leaving means losing family ties, support, and the promise of salvation. Many accepted it as the highest calling; others petitioned, fled, or were set aside.
narrative_ontology:constraint_stakeholder(eternal_marriage_covenant__immutable_commandment_reading, sealed_plural_wives, payer,
    powerless, biographical, constrained, regional).

% Passes and enforces anti-bigamy and anti-cohabitation statutes, seizes church property, dissolves the church corporation, imprisons husbands, and demands oaths of compliance. Enforcement rises and falls with political conditions. It stands outside the covenant: it neither administers the sealing nor bears its costs, but it decides whether the practice can be carried on openly.
narrative_ontology:constraint_stakeholder(eternal_marriage_covenant__immutable_commandment_reading, federal_anti_bigamy_authorities, agenda_setter,
    institutional, generational, arbitrage, national).

% Objects to plural marriage, sometimes as a first wife asked to accept a co-wife, sometimes as a man or woman who refuses the doctrine. Faces church discipline or excommunication and loses community and livelihood, or leaves carrying those losses. Their objections never enter the covenant's administration, which cannot hear them without changing what it is.
narrative_ontology:constraint_stakeholder(eternal_marriage_covenant__immutable_commandment_reading, dissenting_saints, excluded,
    powerless, biographical, constrained, regional).

% Lives in a community that continued the practice after the main institution ended it. Bears large families, limited schooling and outside employment, and internal discipline; her labor sustains the community and the leaders' households. Leaving would cost her family relationships and, by her own belief, her eternal standing, and outside prosecution periodically reshapes the community's life.
narrative_ontology:constraint_stakeholder(eternal_marriage_covenant__immutable_commandment_reading, fundamentalist_women, payer,
    powerless, generational, trapped, local).

% Administers the continuing covenant in independent communities, controls marriages, property, and sometimes welfare distribution, and claims prophetic authority over members. Faces occasional criminal prosecution but keeps internal authority; the authority and much of the material gain concentrate here while the costs fall on the women's households.
narrative_ontology:constraint_stakeholder(eternal_marriage_covenant__immutable_commandment_reading, fundamentalist_leadership, beneficiary,
    organized, generational, mobile, local).

% Pays tithing, submits to worthiness interviews, and receives sealing ordinances in the modern church. Receives assurance of eternal family continuity and a community that surrounds birth, marriage, and death; bears the financial and behavioral demands attached to temple access, and women meet sealing rules that treat their marriages as singular in a way men's are not. Leaving costs family and community ties.
narrative_ontology:constraint_stakeholder(eternal_marriage_covenant__immutable_commandment_reading, temple_sealed_members, payer,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(eternal_marriage_covenant__immutable_commandment_reading, temple_sealed_members, beneficiary).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(eternal_marriage_covenant__immutable_commandment_reading, lds_priesthood_hierarchy).
narrative_ontology:fixing_cost_class(eternal_marriage_covenant__immutable_commandment_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Creates a transgenerational kinship order: it seals spouses and children into households with assigned obligations of support and care, legitimates sexual and reproductive life, integrates converts into families, organizes inheritance and ritual status, and gives death-spanning continuity to obligations that would otherwise end at death.
% TRANSFER_FUNCTION: Moves reproductive and household labor, property, obedience, and tithing from women and ordinary members toward senior men and the priesthood institution, and distributes in return the assurance of exaltation, community standing, and eternal family continuity.
% ABSENT_VOICES: Women who refused or were sealed against their preference, first wives displaced by later sealings, men without marriage prospects where polygyny concentrated wives, members excommunicated for objecting, and women in fundamentalist communities who cannot leave. In the modern institution, women affected by the sealing asymmetry are not in the room where the policy is set.
% DISAPPEARANCE_RATIONALE: If the covenant and its exaltation requirement vanished overnight, temple practice, tithing and worthiness systems, household inheritance, and the kinship order of millions of members would have to be rebuilt on other grounds; fundamentalist communities would lose their organizing principle; and two centuries of marriage practice would lose their theological justification.
% FOUNDING_PROBLEM: How to make family bonds, offspring, and religious standing survive death, and how to authorize sexual and dynastic continuity for a community of converts under a prophet's keys.
% FOUNDING_PROBLEM_CORROBORATION: The administering institution attests that the family-continuity problem is live but denies that plural marriage is required; fundamentalist groups attest that both are live; the Community of Christ, which never canonized D&C 132, and documentary historians of the Nauvoo period read the revelation as dynastic and political as well as theological. Primary sources outside the current beneficiary set (the 1843 text, Nauvoo sealing records, women's diaries and divorce petitions) attest the problem's shape rather than the institution's account of it.
narrative_ontology:disappearance_verdict(eternal_marriage_covenant__immutable_commandment_reading, world_rearranges).
narrative_ontology:founding_problem_status(eternal_marriage_covenant__immutable_commandment_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(eternal_marriage_covenant__immutable_commandment_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(eternal_marriage_covenant__immutable_commandment_reading, 'none', 1).
narrative_ontology:epsilon_provenance(eternal_marriage_covenant__immutable_commandment_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(eternal_marriage_covenant__immutable_commandment_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(eternal_marriage_covenant__immutable_commandment_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(eternal_marriage_covenant__immutable_commandment_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. Extractiveness follows a hump: it rises with the practice's expansion and the federal siege (0.40 in 1843 to 0.68 in 1887) and declines as the practice is suspended and re-administered (0.62 in 1890, 0.58 in 1904, 0.52 in 2026) while the sealing system persists. Theater rises after 1890 because public account and continuing practice diverged: post-Manifesto sealings continued until the Second Manifesto, and the modern asymmetry between men's and women's sealings is retained while the institution teaches that no doctrine changed. Suppression tracks enforcement capacity: low in the theocratic 1850s, peaking with the Edmunds-Tucker seizures, continuing at a lower level through modern worthiness discipline and the policing of fundamentalist communities. All three series share one time grid, so no value is imputed at a point where it was not authored. The receipt surface names the administering hierarchy as the seat to which the arrangement's gains demonstrably accrue across the interval, while household gains also flow to sealed husbands.
 *
 * PERSPECTIVAL GAP:
 *   The same covenant computes differently by seat. The hierarchy sits near the beneficiary end: it administers the rules, can reinterpret or suspend them, and keeps the offerings and loyalty. Sealed wives sit near the full-target end: they bear the household costs with no authority over the terms. Husbands sit near the beneficiary end with mobile exit. Fundamentalist women sit at the extreme target end: trapped, generational, outside legal protection. Federal authorities stand outside the covenant and are not targets of its extraction; their coercion constrains the administrators without making them pay. The gap between the believer's seat, where the covenant appears unchangeable and saving, and the payer's seat, where it appears as a demand backed by eternal penalties, is what the classification has to hold without adjudicating.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries (lds_priesthood_hierarchy, sealed_husbands, fundamentalist_leadership) derive d near 0, a subsidy relative to the constraint. Declared victims (sealed_plural_wives, dissenting_saints, fundamentalist_women, temple_sealed_members) derive d near 1, a target position. Exit options modulate: arbitrage and mobile exits pull the beneficiaries further down, while constrained and trapped exits push the victims up, since leaving costs family, livelihood, or eternal standing. The federal authorities have no beneficiary or victim relation to the covenant and fall back on their power atom's default; they are the external coercer, not a party.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification problem is that the modern institution alone could be read as a vestige (the plural-marriage mandate atrophied while the forms are maintained) or as a voluntary family ordinance with real benefits. The structural data distinguishes these from a hybrid: there is a concentrated beneficiary (the hierarchy, sealed husbands, fundamentalist leadership), active enforcement (worthiness discipline, sealing rules), and victims who bear costs without authority. That pattern is not a vestige: the extraction did not end when the practice ended, because the asymmetric sealing rules and the worthiness economy persisted. Nor is it pure extraction, because participants receive genuine coordination (family continuity, mutual obligation, community). The immutable reading's own claim, that no revision is legitimate, is what makes the 1890 suspension look like apostasy rather than adaptation; the classification records the structure that persists across the dispute instead of settling it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its sibling readings located, and what would a sibling reading change structurally?',
    'Compare the three readings as separate constraints over the same kernel: immutable (no revision path), prophetic override (living prophet can supersede), temporal accommodation (suspension without renunciation). The decisive evidence is the institutional record of 1890-1904 and later sealing-policy changes, and how each reading justifies them.',
    'If legitimate revision occurred, this reading''s core claim is false and the post-1890 institution is a continuation rather than an apostasy; if not, the post-1890 institution stands outside its own scripture and the extraction continues under a suspended mandate.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint is one reading of the eternal_marriage_covenant kernel; siblings are prophetic_override_reading and temporal_accommodation_reading.').

omega_variable(
    divine_law_vs_institutional_administration,
    'Is the constraint the eternal law itself, or the institution''s administration of it?',
    'Compare what the doctrine says cannot change with what the institution has actually changed (public practice in 1890, the Second Manifesto in 1904, sealing policies and temple questions since). If administration changes while doctrine is declared unchanged, decide whether that is interpretation or revision.',
    'Framed as divine law, the constraint looks unchangeable and its costs are the price of exaltation; framed as administration, it is a governed institution with beneficiaries and costs, and the persistence of asymmetric sealing rules after the practice ended becomes the central object. The classification of the modern seats changes accordingly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(divine_law_vs_institutional_administration, conceptual, 'Framing under-determination between the law and its administration.').

omega_variable(
    plural_marriage_requirement_for_exaltation,
    'Does D&C 132 require plural marriage for exaltation, or only eternal marriage?',
    'Exegesis of 132:1-4 and 61-65 against the institution''s later authoritative teaching that exaltation requires eternal marriage but not plural marriage, plus the fundamentalist exegesis that keeps the stricter reading.',
    'If only eternal marriage is required, the 1890 suspension is no apostasy and the extraction continues in the monogamous sealing asymmetry; if plural marriage is required, the modern institution stands outside its own scripture and the immutable reading is vindicated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(plural_marriage_requirement_for_exaltation, conceptual, 'The scope of the exaltation requirement in D&C 132.').

omega_variable(
    consent_and_coercion_in_plural_sealing,
    'How voluntary were nineteenth-century plural sealings, given age gaps, immigrant dependency, and family pressure?',
    'Archival study of sealing ages and prior status, women''s diaries and petitions, divorce and cancellation records, and rates of refusal or flight.',
    'If substantially coerced, the arrangement moves toward pure extraction and the victims'' directionality toward the full-target end; if substantially chosen under real alternatives, the coordination component is larger and the extraction lower.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consent_and_coercion_in_plural_sealing, empirical, 'The degree of consent in plural sealings.').

omega_variable(
    internalized_vs_external_suppression,
    'Is the suppression maintaining the covenant structural or internalized?',
    'Observe what happens after external barriers fall: women who leave fundamentalist communities or the mainstream church and still carry fear of losing exaltation, family, or identity indicate internalized suppression; a clean drop in distress after exit indicates structural.',
    'If internalized, effective suppression is higher than the structural measure shows and persists after exit, changing the accessibility-collapse estimate for the payer seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(internalized_vs_external_suppression, empirical, 'Structural versus internalized suppression in covenant adherence.').

omega_variable(
    sealing_asymmetry_persistence,
    'Why does the sealing asymmetry (a man may be sealed to several women; a woman ordinarily only to one man) persist after plural marriage ended?',
    'Trace the policy''s justifications across decades and compare current practice with the doctrine''s stated basis; examine whether the asymmetry is required by the 132 text or is an administrative inheritance.',
    'If it is an administrative inheritance rather than a doctrinal requirement, the modern constraint extracts from women for reasons unrelated to the founding problem; if it is required by the text, the immutable reading is descriptively closer to the institution than the institution admits.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sealing_asymmetry_persistence, conceptual, 'Why the gendered sealing asymmetry survives the end of plural marriage.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(eternal_marriage_covenant__immutable_commandment_reading, 1843, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(eter_tr_t1843, eternal_marriage_covenant__immutable_commandment_reading, theater_ratio, 1843, 0.2).
narrative_ontology:measurement(eter_tr_t1852, eternal_marriage_covenant__immutable_commandment_reading, theater_ratio, 1852, 0.25).
narrative_ontology:measurement(eter_tr_t1879, eternal_marriage_covenant__immutable_commandment_reading, theater_ratio, 1879, 0.35).
narrative_ontology:measurement(eter_tr_t1887, eternal_marriage_covenant__immutable_commandment_reading, theater_ratio, 1887, 0.4).
narrative_ontology:measurement(eter_tr_t1890, eternal_marriage_covenant__immutable_commandment_reading, theater_ratio, 1890, 0.55).
narrative_ontology:measurement(eter_tr_t1904, eternal_marriage_covenant__immutable_commandment_reading, theater_ratio, 1904, 0.62).
narrative_ontology:measurement(eter_tr_t2026, eternal_marriage_covenant__immutable_commandment_reading, theater_ratio, 2026, 0.55).

% Extraction over time
narrative_ontology:measurement(eter_be_t1843, eternal_marriage_covenant__immutable_commandment_reading, base_extractiveness, 1843, 0.4).
narrative_ontology:measurement(eter_be_t1852, eternal_marriage_covenant__immutable_commandment_reading, base_extractiveness, 1852, 0.52).
narrative_ontology:measurement(eter_be_t1879, eternal_marriage_covenant__immutable_commandment_reading, base_extractiveness, 1879, 0.62).
narrative_ontology:measurement(eter_be_t1887, eternal_marriage_covenant__immutable_commandment_reading, base_extractiveness, 1887, 0.68).
narrative_ontology:measurement(eter_be_t1890, eternal_marriage_covenant__immutable_commandment_reading, base_extractiveness, 1890, 0.62).
narrative_ontology:measurement(eter_be_t1904, eternal_marriage_covenant__immutable_commandment_reading, base_extractiveness, 1904, 0.58).
narrative_ontology:measurement(eter_be_t2026, eternal_marriage_covenant__immutable_commandment_reading, base_extractiveness, 2026, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(eter_su_t1843, eternal_marriage_covenant__immutable_commandment_reading, suppression_requirement, 1843, 0.4).
narrative_ontology:measurement(eter_su_t1852, eternal_marriage_covenant__immutable_commandment_reading, suppression_requirement, 1852, 0.32).
narrative_ontology:measurement(eter_su_t1879, eternal_marriage_covenant__immutable_commandment_reading, suppression_requirement, 1879, 0.55).
narrative_ontology:measurement(eter_su_t1887, eternal_marriage_covenant__immutable_commandment_reading, suppression_requirement, 1887, 0.82).
narrative_ontology:measurement(eter_su_t1890, eternal_marriage_covenant__immutable_commandment_reading, suppression_requirement, 1890, 0.76).
narrative_ontology:measurement(eter_su_t1904, eternal_marriage_covenant__immutable_commandment_reading, suppression_requirement, 1904, 0.7).
narrative_ontology:measurement(eter_su_t2026, eternal_marriage_covenant__immutable_commandment_reading, suppression_requirement, 2026, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(eternal_marriage_covenant__immutable_commandment_reading, attachment_coordination).
narrative_ontology:affects_constraint(eternal_marriage_covenant__immutable_commandment_reading, eternal_marriage_covenant__prophetic_override_reading).
narrative_ontology:affects_constraint(eternal_marriage_covenant__immutable_commandment_reading, eternal_marriage_covenant__temporal_accommodation_reading).

% DUAL FORMULATION NOTE:
% One kernel, three readings, three constraints. The immutable reading asserts epsilon over the sealing arrangement as it appears when no revision is legitimate; the prophetic-override and temporal-accommodation readings address the same arrangement but locate legitimate revision differently, which changes who counts as beneficiary and target after 1890. The family is linked so contamination analysis can propagate: if the immutable reading's suppression estimate falls (federal pressure ends), the accommodation reading's extraction estimate rises.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
