:- initialization(main).
main :- getenv('LEG',L), ( sub_atom(L,0,_,_,'/') -> P=L ; P=L ),
  retractall(config:param(corpus_path,_)), assertz(config:param(corpus_path,P)),
  corpus_loader:load_all_testsets,
  findall(C, corpus_loader:corpus_constraint(C), Cs), length(Cs,N),
  findall(S, (member(C,Cs), once(signature_detection:constraint_signature(C,S))), Ss), msort(Ss,M), clumped(M,H),
  aggregate_all(count,(member(C,Cs),signature_detection:has_viable_alternatives(C,V),V\==unknown),NA),
  findall(C-E-B1-B2,(member(C,Cs), once(boltzmann_compliance:epistemic_access_check(C,E)),
     (boltzmann_compliance:epistemic_access_check(C,true)->B1=y;B1=n),(boltzmann_compliance:epistemic_access_check(C,false)->B2=y;B2=n)),Es),
  findall(E-B1-B2,member(_-E-B1-B2,Es),E2), msort(E2,E3), clumped(E3,EH),
  findall(C-S2,(member(C,Cs), once(signature_detection:constraint_signature(C,S2))),CS), term_hash(CS,HS),
  findall(C-PU,(member(C,Cs), catch(signature_detection:structural_purity(C,PU),_,PU=err)),PUs), term_hash(PUs,HP),
  findall(C-R,(member(C,Cs), catch(once(boltzmann_compliance:boltzmann_invariant_mountain(C,R)),_,R=err)),Rs), term_hash(Rs,HR),
  ( current_predicate(signature_detection:natural_law_signature/1) ->
    aggregate_all(count,(member(C,Cs),signature_detection:get_constraint_profile(C,Pr),signature_detection:natural_law_signature(Pr)),NL),
    aggregate_all(count,(member(C,Cs),signature_detection:get_constraint_profile(C,Pr),signature_detection:coordination_scaffold_signature(Pr)),CO) ; NL=retired,CO=retired),
  format('RES ~w n=~w nl=~w cs=~w alt_known=~w sig=~w access=~w h_sig=~w h_pur=~w h_inv=~w~n',[L,N,NL,CO,NA,H,EH,HS,HP,HR]), halt.
