% ============================================================================
% CONSTRAINT STORY: family_law_authority__parsi_zoroastrian_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_family_law_authority__parsi_zoroastrian_reading, []).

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
 *   constraint_id: family_law_authority__parsi_zoroastrian_reading
 *   human_readable: Parsi Zoroastrian Marriage Law and Community Membership
 *   domain: legal/religious/social
 *
 * SUMMARY:
 *   The Indian Parsi Zoroastrians are a small minority whose family life is
 *   governed at once by Zoroastrian religious law administered by a
 *   hereditary priesthood, by a statutory marriage code (the Parsi Marriage
 *   and Divorce Act, 1936, amended since), and by charitable trusts that hold
 *   fire temples, housing colonies and funds. Marriage is the hinge: ritual
 *   validity, community membership, inheritance and access to trust benefits
 *   are reproduced together through it. Endogamy is the central rule, and it
 *   is applied unevenly - most harshly against women who marry outside, more
 *   leniently against men, and against the children of both. The
 *   administration presents the arrangement as the preservation of a fragile
 *   tradition; intermarried families experience it as the confiscation of an
 *   inherited world. The claimed type is the author's structural judgment,
 *   authored independently of the metric values.
 *
 * KEY AGENTS:
 *   - parsi_priesthood: agenda setter and beneficiary (institutional / constrained) - rules on ritual validity and initiation
 *   - bombay_parsi_punchayet: beneficiary and co-agenda-setter (institutional / constrained) - allocates housing, charity and boundary determinations
 *   - indian_state_legal_frame: agenda setter (institutional / constrained) - statutory codification and judicial review
 *   - parsi_women_marrying_out: primary target (powerless / identity-locked) - bears status and material loss
 *   - parsi_men_marrying_out: target under a lighter application (powerless / constrained)
 *   - children_of_mixed_marriages: trapped target (powerless / trapped) - object of the dispute, not a party
 *   - non_parsi_spouses: excluded (powerless / constrained) - admitted to the marriage, barred from the institutions
 *   - reformist_and_conversionist_zoroastrians: excluded (moderate / constrained) - accept converts and mixed children
 *   - endogamous_parsi_households: beneficiary (organized / mobile) - receive housing, charity, ritual services and the franchise
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(family_law_authority__parsi_zoroastrian_reading, 0.52).
domain_priors:suppression_score(family_law_authority__parsi_zoroastrian_reading, 0.6).
domain_priors:theater_ratio(family_law_authority__parsi_zoroastrian_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(family_law_authority__parsi_zoroastrian_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(family_law_authority__parsi_zoroastrian_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(family_law_authority__parsi_zoroastrian_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(family_law_authority__parsi_zoroastrian_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(family_law_authority__parsi_zoroastrian_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(family_law_authority__parsi_zoroastrian_reading, tangled_rope).
narrative_ontology:human_readable(family_law_authority__parsi_zoroastrian_reading, "Parsi Zoroastrian Marriage Law and Community Membership").
narrative_ontology:topic_domain(family_law_authority__parsi_zoroastrian_reading, "legal/religious/social").

domain_priors:requires_active_enforcement(family_law_authority__parsi_zoroastrian_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(family_law_authority__parsi_zoroastrian_reading, 'cfc7c595-3ad7-4650-8bfd-d02970a3071c').
narrative_ontology:cs_kernel_codification('cfc7c595-3ad7-4650-8bfd-d02970a3071c', formalized).
narrative_ontology:cs_authority_grounding('cfc7c595-3ad7-4650-8bfd-d02970a3071c', lineage).
narrative_ontology:cs_interpretation_layer_present('cfc7c595-3ad7-4650-8bfd-d02970a3071c').
narrative_ontology:cs_reading_relation('cfc7c595-3ad7-4650-8bfd-d02970a3071c', family_law_authority__hindu_dharmashastra_reading, coexists_with).
narrative_ontology:cs_reading_relation('cfc7c595-3ad7-4650-8bfd-d02970a3071c', family_law_authority__muslim_shariat_reading, coexists_with).
narrative_ontology:cs_reading_relation('cfc7c595-3ad7-4650-8bfd-d02970a3071c', family_law_authority__christian_canonical_reading, coexists_with).
narrative_ontology:cs_reading_relation('cfc7c595-3ad7-4650-8bfd-d02970a3071c', family_law_authority__secular_contractual_reading, influences).
narrative_ontology:cs_axiom('cfc7c595-3ad7-4650-8bfd-d02970a3071c', foundational, priestly_solemnisation_constitutes_zoroastrian_marriage).
narrative_ontology:cs_axiom_status(priestly_solemnisation_constitutes_zoroastrian_marriage, holdable).
narrative_ontology:cs_axiom_grounding('cfc7c595-3ad7-4650-8bfd-d02970a3071c', priestly_solemnisation_constitutes_zoroastrian_marriage, theological).
narrative_ontology:cs_axiom('cfc7c595-3ad7-4650-8bfd-d02970a3071c', foundational, endogamous_descent_defines_community_membership).
narrative_ontology:cs_axiom_status(endogamous_descent_defines_community_membership, holdable).
narrative_ontology:cs_axiom_grounding('cfc7c595-3ad7-4650-8bfd-d02970a3071c', endogamous_descent_defines_community_membership, conventional).
narrative_ontology:cs_axiom('cfc7c595-3ad7-4650-8bfd-d02970a3071c', secondary, intermarriage_forfeits_ritual_eligibility).
narrative_ontology:cs_axiom_status(intermarriage_forfeits_ritual_eligibility, holdable).
narrative_ontology:cs_axiom_grounding('cfc7c595-3ad7-4650-8bfd-d02970a3071c', intermarriage_forfeits_ritual_eligibility, conventional).
narrative_ontology:cs_reference_frame('cfc7c595-3ad7-4650-8bfd-d02970a3071c', endogamous_priestly_guardianship).
narrative_ontology:cs_drift_state('cfc7c595-3ad7-4650-8bfd-d02970a3071c', contemporary_litigation_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('cfc7c595-3ad7-4650-8bfd-d02970a3071c', '').
narrative_ontology:cs_kernel_id(family_law_authority__parsi_zoroastrian_reading, family_law_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(family_law_authority__parsi_zoroastrian_reading, parsi_priesthood).
narrative_ontology:constraint_beneficiary(family_law_authority__parsi_zoroastrian_reading, bombay_parsi_punchayet).
narrative_ontology:constraint_beneficiary(family_law_authority__parsi_zoroastrian_reading, endogamous_parsi_households).
narrative_ontology:constraint_victim(family_law_authority__parsi_zoroastrian_reading, parsi_women_marrying_out).
narrative_ontology:constraint_victim(family_law_authority__parsi_zoroastrian_reading, parsi_men_marrying_out).
narrative_ontology:constraint_victim(family_law_authority__parsi_zoroastrian_reading, children_of_mixed_marriages).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hereditary mobeds and dasturs perform the marriage liturgy, rule on who may be initiated in the navjote, and issue the ritual determinations that the community trusts, the statute and the courts treat as authoritative. Priests who officiate for converts or for children of mixed marriages have been disciplined or barred, so the office carries spiritual authority together with a material stake in the boundary; priestly families also draw on trust funds, ritual fees and community housing.
narrative_ontology:constraint_stakeholder(family_law_authority__parsi_zoroastrian_reading, parsi_priesthood, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(family_law_authority__parsi_zoroastrian_reading, parsi_priesthood, beneficiary).

% Elected trustees administer fire temples, housing colonies and charitable funds. They control the queue for subsidised housing and decide which applicants count as Parsi, so boundary determinations translate directly into property and welfare allocations. Trustees are elected by Parsi voters and their decisions have been challenged in court for decades; the trust's charitable purpose depends on a defined beneficiary class, which makes redefining 'Parsi' an existential question for the institution.
narrative_ontology:constraint_stakeholder(family_law_authority__parsi_zoroastrian_reading, bombay_parsi_punchayet, beneficiary,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(family_law_authority__parsi_zoroastrian_reading, bombay_parsi_punchayet, agenda_setter).

% Parliament codified Parsi marriage in the Parsi Marriage and Divorce Act, and courts enforce the requirement of priestly solemnisation, superintend trust administration, and hear fundamental-rights claims from intermarried members. The state is constitutionally committed both to protecting religious denominations and to reform and equality, which is why it mostly defers to community law while occasionally intervening; it could amend the statute but pays a legitimacy cost for doing so.
narrative_ontology:constraint_stakeholder(family_law_authority__parsi_zoroastrian_reading, indian_state_legal_frame, agenda_setter,
    institutional, generational, constrained, national).

% A Parsi woman who marries a non-Parsi is treated by the orthodox institutions as having left the faith. She may be denied fire-temple entry, trust housing and charity, and her children are commonly refused initiation. Her family ties, ritual life and sense of self are bound up with the community she can no longer fully access; exit is not a change of address but a loss of inherited identity, which is why litigation has been brought by women in exactly this position.
narrative_ontology:constraint_stakeholder(family_law_authority__parsi_zoroastrian_reading, parsi_women_marrying_out, payer,
    powerless, biographical, identity_locked, national).

% A Parsi man who marries a non-Parsi faces a lighter application of the same boundary: children of such marriages have more often been admitted to initiation and housing under a patrilineal presumption, and the man is less often treated as having changed religion. He still risks exclusion from ritual life and trust benefits, and the unevenness he benefits from relative to women is itself contested.
narrative_ontology:constraint_stakeholder(family_law_authority__parsi_zoroastrian_reading, parsi_men_marrying_out, payer,
    powerless, biographical, constrained, national).

% Born to one Parsi parent, they are the object of the dispute rather than participants in it. Orthodox determination denies them the navjote and therefore full ritual identity, while reformist congregations elsewhere admit them. Their status, marriage prospects and access to family charitable assets turn on rulings made by bodies they have no standing to address.
narrative_ontology:constraint_stakeholder(family_law_authority__parsi_zoroastrian_reading, children_of_mixed_marriages, payer,
    powerless, biographical, trapped, national).

% They married into a community whose institutions are closed to them: no fire-temple entry, no ritual role, and often no say in how their children are classified. Their presence is what the boundary responds to, yet they appear in proceedings mainly as evidence of a violation rather than as parties with standing.
narrative_ontology:constraint_stakeholder(family_law_authority__parsi_zoroastrian_reading, non_parsi_spouses, excluded,
    powerless, biographical, constrained, national).

% They hold that Zoroastrianism is a universal faith open to converts and to the children of mixed marriages, and some priests serve them. They are barred from many fire temples and from trust benefits, and priests who serve them risk defrocking; diaspora congregations give them partial shelter, but they have no vote in the Indian institutions that define membership.
narrative_ontology:constraint_stakeholder(family_law_authority__parsi_zoroastrian_reading, reformist_and_conversionist_zoroastrians, excluded,
    moderate, biographical, constrained, national).

% They marry within the community, qualify for housing and charity, and vote for trustees. The boundary maintains their access to a shrinking pool of communal assets and to ritual services they regard as constitutive of their religion. Many experience the rules as protective rather than extractive, and some of them support reform.
narrative_ontology:constraint_stakeholder(family_law_authority__parsi_zoroastrian_reading, endogamous_parsi_households, beneficiary,
    organized, generational, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(family_law_authority__parsi_zoroastrian_reading, bombay_parsi_punchayet).
narrative_ontology:fixing_cost_class(family_law_authority__parsi_zoroastrian_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a small, dispersed minority with shared rules for who counts as a member, which marriages are ritually and legally valid, how marital property and dependants are handled, and how communal charitable assets are allocated - problems that would otherwise be solved piecemeal or not at all.
% TRANSFER_FUNCTION: Moves marital status, ritual access, trust housing and charity, and religious authority from intermarried families - above all women and their children - toward the endogamous community and its priestly and trust institutions.
% ABSENT_VOICES: Intermarried women, children of mixed marriages, converts, non-Parsi spouses and reformist priests are largely outside the priestly and trustee bodies that decide membership; diaspora congregations that accept them have no vote in the Indian institutions. They would object that the preservation rationale is not falsifiable and that the boundary's costs fall on people who never chose it.
% DISAPPEARANCE_RATIONALE: Marriage validity, inheritance, fire-temple access, trust housing and priestly authority would all have to be re-founded on something else; intermarried families would immediately enter the institutions and the trust assets would have to be repurposed, which is why the administrators treat the question as existential.
% FOUNDING_PROBLEM: Keeping a small, dispersed, historically vulnerable minority's identity, ritual continuity and welfare institutions intact when its members can and do marry outside.
% FOUNDING_PROBLEM_CORROBORATION: The priesthood and the trust attest that the problem is live, pointing to assimilation and demographic decline. Outside the beneficiary set, critics and demographers note that the population has kept falling while endogamy was enforced, and litigants argue the rule itself shrinks the pool of eligible spouses; the census is the shared evidence both sides cite.
narrative_ontology:disappearance_verdict(family_law_authority__parsi_zoroastrian_reading, world_rearranges).
narrative_ontology:founding_problem_status(family_law_authority__parsi_zoroastrian_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(family_law_authority__parsi_zoroastrian_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(family_law_authority__parsi_zoroastrian_reading, 'none', 1).
narrative_ontology:epsilon_provenance(family_law_authority__parsi_zoroastrian_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(family_law_authority__parsi_zoroastrian_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(family_law_authority__parsi_zoroastrian_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(family_law_authority__parsi_zoroastrian_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The metrics describe an arrangement that is moderately extractive and moderately suppressive: there is real coordination (valid marriage, ritual services, welfare, community continuity) and real extraction (status and benefits denied on ascriptive grounds, with a gender gradient). Extractiveness (0.52) sits where it does because the rule delivers substantial benefits to most governed agents while stripping a minority - the extraction is structural but not total. Suppression (0.60) reflects enforcement that is social, ritual and administrative rather than physical, but whose denial of fire-temple entry and housing is serious coercion. Theater (0.30) reflects genuine ritual work alongside a rising share of boundary-maintenance rhetoric, especially the preservation rationale, asserted while the population falls. Accessibility collapse (0.45) and resistance (0.45) reflect that civil marriage and diaspora life are real alternatives and that litigation and reform movements are active. The measurement grid uses one shared set of time points for all three metrics - five-year periods from the 1936 codification (t=0) to the present (t=18) - and every value at t=18 equals the corresponding base_properties score. The suppression series is authored because this story tracks an enforcement shift from informal social sanction toward bureaucratic and litigated administration.
 *
 * PERSPECTIVAL GAP:
 *   From the priesthood and trust seats the arrangement appears as protective coordination: a tiny community maintaining a ritual tradition and a welfare commons. From the intermarried woman's seat the same arrangement appears as a trap: her marriage triggers the loss of a whole inherited world, and the rules that strip her were made without her. From the state's seat it appears as a religious-freedom accommodation that occasionally requires judicial correction, and from the endogamous household's seat as a fair return on communal loyalty. The engine computes these divergences from the structural data; this story does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The three beneficiaries sit near the beneficiary end: the priesthood controls ritual validity and collects fees and housing, the trust controls material allocation, and endogamous households receive both plus the franchise. The victims sit near the target end: women who marry out face ritual exclusion and material denial and are identity-locked, so their d is highest; men who marry out carry the same formal status but retain more recognition, so their exit is constrained rather than locked; children of mixed marriages are trapped by a status they cannot alter. Excluded seats (non-Parsi spouses, reformists) stand outside the conversation rather than inside the transfer, so no benefit flows to them.
 *
 * MANDATROPHY ANALYSIS:
 *   The preservation mandate is doing at least some real work: the community maintains temples, charities and ritual continuity. But the demographic record undercuts the claim that endogamy is what preserves it - the population has kept shrinking while the rule was enforced, and critics argue the rule itself shrinks the pool of eligible spouses. If the preservation function is failing while the boundary continues to be policed, the residue is a boundary that maintains a shrinking set of beneficiaries' access to a fixed stock of trust assets: the pattern of a mandate that has outlived its stated function but is maintained by those who hold the assets. The story records founding_problem_status as contested rather than dead because the underlying need for some membership rule is real even if this one's stated rationale is failing; the R5 mismatch consumer can read that against the disappearance verdict.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_provenance,
    'This constraint is one reading of the contested kernel family_law_authority; which structural features does it share with the sibling readings, and which are specific to the Parsi Zoroastrian reading?',
    'Compare this story''s stakeholder roles, authority_grounding and axioms against the hindu_dharmashastra, muslim_shariat, christian_canonical and secular_contractual readings of the same kernel.',
    'If the shared feature is delegation of marital status to a religious authority, the relevant contrast is with the secular reading; if the shared feature is descent-defined membership, the Parsi reading is distinguished from all four by the trust-conditioned welfare boundary.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_provenance, conceptual, 'Committer frame: this is the parsi_zoroastrian_reading of family_law_authority.').

omega_variable(
    kernel_disagreement_locus,
    'Where do the readings of family_law_authority actually disagree: in the source of marital authority (text, lineage, contract), in the membership boundary (descent versus consent), or in the gender asymmetry?',
    'Cross-reading comparison of beneficiary/victim declarations and cs_structure axioms; check whether readings that agree on authority also agree on membership.',
    'If the disagreement is located in the membership boundary, the secular reading is the sharpest comparator; if it is the gender asymmetry, the differential treatment of women is the feature that separates the four religious readings from the formally gender-neutral one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_disagreement_locus, conceptual, 'Where the sibling readings structurally diverge.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression in this constraint structural (trust conditions, denial of ritual services, legal barriers) or internalised (the member believes intermarriage is pollution or apostasy and polices herself)?',
    'Post-exit suppression trajectory: for intermarried Parsis who have left community institutions, does the sense of forfeited status persist after the material denial is removed?',
    'If internalised, effective suppression is higher than the structural measure suggests, because the target carries the boundary with her after exit, and the payer seats'' directionality sits nearer the full-target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural vs internalised suppression in the endogamy regime.').

omega_variable(
    endogamy_demographic_effect,
    'Does enforced endogamy preserve the community or accelerate its demographic decline by shrinking the marriage pool?',
    'Compare census Zoroastrian population trajectories with intermarriage rates in India and in diaspora congregations that admit mixed families.',
    'If endogamy accelerates decline, the stated coordination function fails on its own terms and the preservation rationale reads as cover for boundary-maintained benefits; if it slows decline, the coordination reading is supported.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(endogamy_demographic_effect, empirical, 'Whether community-preservation logic actually preserves.').

omega_variable(
    gender_asymmetry_doctrinal_status,
    'Is the harsher treatment of Parsi women who marry out a doctrinal entailment of Zoroastrian law or an accretion of patriarchal practice codified by the trusts?',
    'Compare the scriptural bases invoked by the priesthood with the trust deeds and statutory definitions, and with the treatment of Parsi men who marry out.',
    'If an accretion, the gender asymmetry is not load-bearing for the religious reading and could be removed without dissolving it; if doctrinal, the reading''s identity commitment includes it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gender_asymmetry_doctrinal_status, conceptual, 'Whether the gender asymmetry is doctrinal or institutional.').

omega_variable(
    trust_benefit_religious_or_proprietary,
    'Is denying housing and charity to intermarried families a religious determination of membership or an administrative property decision by a charitable trust?',
    'Examination of the trust deeds, the statutory definition of ''Parsi'', and the constitutional limits on religious denominations administering public charity.',
    'If proprietary, the extraction is an ordinary property-allocation dispute wearing religious clothing; if religious, state deference to doctrine constrains the remedies available.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(trust_benefit_religious_or_proprietary, empirical, 'Whether trust conditionality is doctrine or property administration.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(family_law_authority__parsi_zoroastrian_reading, 0, 18).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fami_tr_t0, family_law_authority__parsi_zoroastrian_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(fami_tr_t3, family_law_authority__parsi_zoroastrian_reading, theater_ratio, 3, 0.14).
narrative_ontology:measurement(fami_tr_t6, family_law_authority__parsi_zoroastrian_reading, theater_ratio, 6, 0.16).
narrative_ontology:measurement(fami_tr_t9, family_law_authority__parsi_zoroastrian_reading, theater_ratio, 9, 0.19).
narrative_ontology:measurement(fami_tr_t12, family_law_authority__parsi_zoroastrian_reading, theater_ratio, 12, 0.22).
narrative_ontology:measurement(fami_tr_t15, family_law_authority__parsi_zoroastrian_reading, theater_ratio, 15, 0.26).
narrative_ontology:measurement(fami_tr_t18, family_law_authority__parsi_zoroastrian_reading, theater_ratio, 18, 0.3).

% Extraction over time
narrative_ontology:measurement(fami_be_t0, family_law_authority__parsi_zoroastrian_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(fami_be_t3, family_law_authority__parsi_zoroastrian_reading, base_extractiveness, 3, 0.41).
narrative_ontology:measurement(fami_be_t6, family_law_authority__parsi_zoroastrian_reading, base_extractiveness, 6, 0.43).
narrative_ontology:measurement(fami_be_t9, family_law_authority__parsi_zoroastrian_reading, base_extractiveness, 9, 0.45).
narrative_ontology:measurement(fami_be_t12, family_law_authority__parsi_zoroastrian_reading, base_extractiveness, 12, 0.47).
narrative_ontology:measurement(fami_be_t15, family_law_authority__parsi_zoroastrian_reading, base_extractiveness, 15, 0.5).
narrative_ontology:measurement(fami_be_t18, family_law_authority__parsi_zoroastrian_reading, base_extractiveness, 18, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(fami_su_t0, family_law_authority__parsi_zoroastrian_reading, suppression_requirement, 0, 0.45).
narrative_ontology:measurement(fami_su_t3, family_law_authority__parsi_zoroastrian_reading, suppression_requirement, 3, 0.47).
narrative_ontology:measurement(fami_su_t6, family_law_authority__parsi_zoroastrian_reading, suppression_requirement, 6, 0.5).
narrative_ontology:measurement(fami_su_t9, family_law_authority__parsi_zoroastrian_reading, suppression_requirement, 9, 0.52).
narrative_ontology:measurement(fami_su_t12, family_law_authority__parsi_zoroastrian_reading, suppression_requirement, 12, 0.55).
narrative_ontology:measurement(fami_su_t15, family_law_authority__parsi_zoroastrian_reading, suppression_requirement, 15, 0.58).
narrative_ontology:measurement(fami_su_t18, family_law_authority__parsi_zoroastrian_reading, suppression_requirement, 18, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(family_law_authority__parsi_zoroastrian_reading, identity_coordination).
narrative_ontology:affects_constraint(family_law_authority__parsi_zoroastrian_reading, family_law_authority__hindu_dharmashastra_reading).
narrative_ontology:affects_constraint(family_law_authority__parsi_zoroastrian_reading, family_law_authority__muslim_shariat_reading).
narrative_ontology:affects_constraint(family_law_authority__parsi_zoroastrian_reading, family_law_authority__christian_canonical_reading).
narrative_ontology:affects_constraint(family_law_authority__parsi_zoroastrian_reading, family_law_authority__secular_contractual_reading).

% DUAL FORMULATION NOTE:
% The five stories are co-readings of the family_law_authority kernel rather than separable mechanisms: each instantiates a different account of who holds authority over marriage and membership. They are linked so that comparison and contamination analyses see the family as a unit; the Parsi reading's litigation over trust benefits is the most likely to influence the others' operating environment.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
