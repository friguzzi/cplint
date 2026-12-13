:- module(pita,[
  prob/2,
  prob/3,
  prob_meta/2,
  prob_meta/3,
  abd_prob/3,
  bdd_dot_file/3,
  bdd_dot_string/3,
  dt_bdd_json_file/1,
  abd_bdd_dot_string/4,
  abd_bdd_dot_string/6,
  map_bdd_dot_string/6,
  map/3,
  set_pita/2,setting_pita/2,
  get_var_n/6,get_abd_var_n/6,
  get_dec_var_n/6,
  load/1,load_file/1,
  dt_solve/2,
  dt_solve_sp/2,
  parse/2,
  op(600,xfy,'::'),
  op(600,xfx,'=>'),
  op(1150,fx,action),
  op(1200,fy,map_query),
  op(1200,fy,abducible),
  msw/4,
  msw/5,
  get_probs/2
    ]).
/** <module> pita

This module performs reasoning over Logic Programs with Annotated
Disjunctions and CP-Logic programs.
It reads probabilistic program and computes the probability of queries.

See https://friguzzi.github.io/cplint/ for
details.

Reexports [cplint_util](https://friguzzi.github.io/cplint/pldoc/cplint_util.html) and [bddem](https://friguzzi.github.io/bddem/)

@author Fabrizio Riguzzi
@license Artistic License 2.0 https://opensource.org/licenses/Artistic-2.0
@copyright Fabrizio Riguzzi
*/
:- reexport(library(cplint_util)).
:- reexport(library(bddem)).

% :- prolog_debug(chk_secure).

:-meta_predicate abd_prob(:,-,-).
:-meta_predicate prob(:,-).
:-meta_predicate prob(:,:,-).
:-meta_predicate prob(:,:,-,+).
:-meta_predicate prob_meta(:,-).
:-meta_predicate prob_meta(:,:,+).
:-meta_predicate dt_bdd_json_file(:).
:-meta_predicate bdd_dot_file(:,+,-).
:-meta_predicate bdd_dot_string(:,-,-).
:-meta_predicate abd_bdd_dot_string(:,-,-,-).
:-meta_predicate abd_bdd_dot_string(:,-,-,-,-,-).
:-meta_predicate map(:,-,-).
:-meta_predicate map_bdd_dot_string(:,-,-,-,-,-).
:-meta_predicate msw(:,-,-,-).
:-meta_predicate msw(:,-,-,-,-).
:-meta_predicate get_p(:,+,-).
:-meta_predicate get_cond_p(:,:,+,-).
:-meta_predicate get_node(:,+,-).
:-meta_predicate get_cond_node(:,:,+,-,-).
:-meta_predicate set_pita(:,+).
:-meta_predicate setting_pita(:,-).
:-meta_predicate set_sw(:,+).
:-meta_predicate dt_solve(:,-).
:-meta_predicate dt_solve_sp(:,-).

% :- dynamic utility/2.

:-use_module(library(lists)).
:-use_module(library(apply)).
:-use_module(library(assoc)).

:- style_check(-discontiguous).

:- thread_local rule_n/1,goal_n/1,pita_input_mod/1,local_pita_setting/2.




default_setting_pita(epsilon_parsing, 1e-5).
/* on, off */

default_setting_pita(bagof,false).
/* values: false, intermediate, all, extra */

default_setting_pita(compiling,off).

:-set_prolog_flag(unknown,warning).

default_setting_pita(depth_bound,false).  %if true, it limits the derivation of the example to the value of 'depth'
default_setting_pita(depth,5).
default_setting_pita(single_var,false). %false:1 variable for every grounding of a rule; true: 1 variable for rule (even if a rule has more groundings),simpler.

default_setting_pita(tabling,auto).
/* values:
  auto
  explicit
*/
default_setting_pita(prism_memoization,false). %false: original prism semantics, true: semantics with memoization
/**
 * load(++File:atom) is det
 *
 * Loads File.lpad if it exists, otherwise loads File.cpl if it exists.
 */
load(File):-
  must_be(atom,File),
  atomic_concat(File,'.lpad',FileLPAD),
  (exists_file(FileLPAD)->
    load_file(FileLPAD)
  ;
    atomic_concat(File,'.cpl',FileCPL),
    (exists_file(FileCPL)->
      load_file(FileCPL)
    )
  ).




/**
 * load_file(++FileWithExtension:atom) is det
 *
 * Loads FileWithExtension.
 */
load_file(File):-
  must_be(atom,File),
  begin_lpad_pred,
  user:consult(File),
  end_lpad_pred.

/**
 * parse(++FileIn:atom,++FileOut:atom) is det
 * 
 * applies the pita transformation to FileIn and writes the result to FileOut
 */
parse(FileIn,FileOut):-
  prolog_load_context(module, M),
  assert(M:pita_on),
  initialize_pita,
  open(FileIn,read,SI),
	read_clauses(SI,C),
	close(SI),
	process_clauses(C,[],C1),
  findall(LZ,M:zero_clauses(LZ),L0),
  retractall(M:zero_clauses(_)),
  retractall(M:tabled(_)),
  append(C1,L0,Cl0),
	open(FileOut,write,SO),
  divide_tab_dyn_dir(Cl0,T,Dyn,Cl),
  writeln(SO,':- use_module(library(pita)).'),
  writeln(SO,':- style_check(-discontiguous).'),
  writeln(SO,':- pita.'),  
  write_clauses([(:- dynamic query_rule/4)|Dyn],SO),
	write_tab_dir(T,SO),
	write_clauses(Cl,SO),
	close(SO).

divide_tab_dyn_dir([],[],[],[]).

divide_tab_dyn_dir([(:- table A)|T],[(:- table A)|TT],Dyn,Cl):-!,
  divide_tab_dyn_dir(T,TT,Dyn,Cl).

divide_tab_dyn_dir([(:- dynamic A)|T],Tab,[(:- dynamic A)|Dyn],Cl):-!,
  divide_tab_dyn_dir(T,Tab,Dyn,Cl).

divide_tab_dyn_dir([H|T],TT,Dyn,[H|Cl]):-
  divide_tab_dyn_dir(T,TT,Dyn,Cl).

/* output predicates */
write_tab_dir([],S):-
	nl(S).

write_tab_dir([H|T],S):-
	format(S,"~q.",[H]),
	nl(S),
	write_tab_dir(T,S).


write_clauses([],_).

write_clauses([:- use_module(library(pita))|T],S):-!,
  write_clauses(T,S).

write_clauses([:- pita|T],S):-!,
  write_clauses(T,S).

write_clauses([H|T],S):-
  copy_term(H,H1),
  numbervars(H1,0,_),
	format(S,"~q.",[H1]),
	nl(S),
	write_clauses(T,S).

read_clauses(S,[Cl|Out]):-
        read_term(S,Cl,[]),
	(Cl=end_of_file->
		Out=[]
	;
		read_clauses(S,Out)
	).
/* clause processing */
process_clauses([end_of_file],C,C):-!.

process_clauses([H|T],C0,C1):-
	(pita_expansion(H,H1)->
		true
	;
		H1=H
	),
	(is_list(H1)->
		append(C0,H1,C2)
	;
		append(C0,[H1],C2)
	),
	process_clauses(T,C2,C1).

initialize_pita:-
  prolog_load_context(module, M),
  retractall(M:local_pita_setting(_,_)),
  findall(local_pita_setting(P,V),default_setting_pita(P,V),L),
  assert_all(L,M,_),
  assert(pita_input_mod(M)),
  retractall(M:rule_n(_)),
  retractall(M:goal_n(_)),
  assert(M:rule_n(0)),
  assert(M:goal_n(0)),
  (dynamic M:v/3, M:av/3, M:rule_by_num/4, M:dec/3,  
    M:zero_clauses/1, M:pita_on/0, M:if_on/0, M:tabled/1),
  retractall(M:query_rule(_,_,_,_)).

/**
 * dt_solve(-Strategy:list,-OptExpUtility:float) is det
 *
 * The predicate computes the best solution for the decision theory
 * problem. It returns the best strategy in Strategy and its expected utility
 * in OptExpUtility. Complete solution with pruning.
 */

dt_solve_sp(M:Strategy,OptExpUtility):-
  must_be(var,Strategy),
  must_be(var,OptExpUtility),
  abolish_all_tables,
  retractall(M:v(_,_,_)),
  retractall(M:av(_,_,_)),
  retractall(M:dec(_,_,_)),
  init(Env),
  statistics(walltime,[Start|_]),
  findall([U,BDD],
          (
            get_node_dt(M:utility(_,U),Env,Out),
            Out=(_,BDD),
            number(U)
          ),
          UtilBdds),
  %write('UtilBdds: '), writeln(UtilBdds),
  parse_bdds_and_utils(M,Env,UtilBdds,BddList,UtilList),
  compute_optimal_strategy_sp(Env,BddList,UtilList,St_indexes,OptExpUtility),
  %write('St_indexes: '), writeln(St_indexes),
  statistics(walltime,[Stop|_]),
  end(Env),
  Runtime is Stop - Start,
  format('Runtime: ~w~n',[Runtime]),
  choices_to_strategy(M,St_indexes,Strategy).

/**
 * dt_solve(-Strategy:list,-OptExpUtility:float) is det
 *
 * The predicate computes the best solution for the decision theory
 * problem. It returns the best strategy in Strategy and its expected utility
 * in OptExpUtility. Complete solution without pruning.
 */

dt_solve(M:Strategy,OptExpUtility):-
  must_be(var,Strategy),
  must_be(var,OptExpUtility),
  abolish_all_tables,
  retractall(M:v(_,_,_)),
  retractall(M:av(_,_,_)),
  retractall(M:dec(_,_,_)),
  init(Env),
  statistics(walltime,[Start|_]),
  findall([U,BDD],
          (
            get_node_dt(M:utility(_,U),Env,Out),
            Out=(_,BDD),
            number(U)
          ),
          UtilBdds),
  %write('UtilBdds: '), writeln(UtilBdds),
  generate_solution(Env,M,UtilBdds,[],St_indexes,OptExpUtility),
  %write('St_indexes: '), writeln(St_indexes),
  statistics(walltime,[Stop|_]),
  end(Env),
  Runtime is Stop - Start,
  format('Runtime: ~w~n',[Runtime]),
  choices_to_strategy(M,St_indexes,Strategy).

choices_to_strategy(M, Choices, Strategy) :-
  maplist(choice_head(M), Choices, NestedHeads),
  append(NestedHeads, Strategy).

choice_head(M, V-Val, HeadOut) :-
  M:dec(R, S, V),
  M:rule_by_num(R, Head0, _, VC),
  copy_term((Head0, VC), (Heads, S)),
  ( Heads = [H] ->
      ( Val =:= 0 -> HeadOut = [H] 
      ; Val =:= 1 -> HeadOut = []
      ; throw(error(domain_error(decision_choice_index, V-Val), choice_head/3)) )
  ; length(Heads, Len),
    ( nth0(Val, Heads, H) ->
        HeadOut = [H]
    ; Val =:= Len ->
        % Disjunctive decisions have an implicit null option at index Len.
        HeadOut = []
    ;
        throw(error(domain_error(decision_choice_index, V-Val), choice_head/3))
    )
  ).

parse_bdds_and_utils(_,_,[],[],[]):- !.
parse_bdds_and_utils(M,Env,[[U,BDD]|Tail],[BDD|BDDTail],[U|UTail]):-
  parse_bdds_and_utils(M,Env,Tail,BDDTail,UTail).

% compute the solution for dt problem
% generate_solution/6
% generate_solution(Env,M,GoalUtilityBDDList,CurrentAdd,Solution,OptExpUtility)
% output SolutionIndex, OptExpUtility
generate_solution(Env,_,[],Add,Solution,OptExpUtility):- !,
  %create_dot(Env,Add,"final.dot"),
  ret_strategy(Env,Add,Solution,OptExpUtility).

generate_solution(Env,M,[[U,BDD]|TC],CurrentAdd,Solution,OptExpUtility):-
  probability_dd(Env,BDD,AddConv),
  add_prod(Env,AddConv,U,AddScaled),
  (CurrentAdd = [] ->
    AddOut = AddScaled ;
    add_sum(Env,CurrentAdd,AddScaled,AddOut)
  ),
  generate_solution(Env,M,TC,AddOut,Solution,OptExpUtility).


/**
 * prob_meta(:Query:conjunction_of_literals,-Probability:float) is nondet
 *
 * To be used in place of prob/2 for meta calls (doesn't abolish tables)
 */
prob_meta(M:Goal,P):-
  must_be(nonvar,Goal),
  must_be(var,P),
  term_variables(Goal,VG),
  get_next_goal_number(M,GN),
  atomic_concat('$goal',GN,NewGoal),
  Goal1=..[NewGoal|VG],
  list2and(GoalL,Goal),
  ( M:local_pita_setting(depth_bound,true) *->
      ( process_body_db(GoalL,BDD,BDDAnd,DB,[],_Vars,BodyList2,Env,M),
        add_bdd_arg_db(Goal1,Env,BDDAnd,DB,M,Head1)
      )
    ;
      ( process_body(GoalL,BDD,BDDAnd,[],_Vars,BodyList2,Env,M),
        add_bdd_arg(Goal1,Env,BDDAnd,M,Head1)
      )
  ),
  append([onec(Env,BDD)],BodyList2,BodyList3),
  list2and(BodyList3,Body2),
  M:(asserta((Head1 :- Body2),Ref)),
  init(Env),
  findall((Goal,P),get_p(M:Goal1,Env,P),L),
  end(Env),
  erase(Ref),
  member((Goal,P),L).

/**
 * abd_prob(:Query:conjunction_of_literals,-Probability:float,-Delta:list) is nondet
 *
 * The predicate computes the most probable abductive explanation of the ground query Query.
 * It returns the explanation in Delta together with its Probability
 */
abd_prob(M:Goal,P,Delta):-
  must_be(nonvar,Goal),
  must_be(var,P),
  must_be(var,Delta),
  abolish_all_tables,
  term_variables(Goal,VG),
  get_next_goal_number(M,GN),
  atomic_concat('$goal',GN,NewGoal),
  Goal1=..[NewGoal|VG],
  list2and(GoalL,Goal),
  process_body(GoalL,BDD,BDDAnd,[],_Vars,BodyList2,Env,M),
  append([onec(Env,BDD)],BodyList2,BodyList3),
  list2and(BodyList3,Body2),
  add_bdd_arg(Goal1,Env,BDDAnd,M,Head1),
  M:(asserta((Head1 :- Body2),Ref)),
  init(Env),
  findall((Goal,P,Exp),get_abd_p(M:Goal1,M:'$constraints',Env,P,Exp),L),
  end(Env),
  erase(Ref),
  member((Goal,P,Exp),L),
  maplist(from_assign_to_exp(M),Exp,DeltaAll),
  simplify_delta(DeltaAll,Delta).

subset_([], []).
subset_([E|Tail], [E|NTail]):-
  subset_(Tail, NTail).
subset_([_|Tail], NTail):-
  subset_(Tail, NTail).

mycompare(<,L1,L2) :- length(L1,A1), length(L2,A2), A1 < A2.
mycompare(>, _, _).

sub([A],[A]).
sub([H|T],[V|R]):-
  findall(X,(subset_(H,X), member(X,T)),LX),
  (   LX = [] ->
    V = H,
    sub(T,R) ;
    sub(T,[V|R]) 
  ).

simplify_delta([],[]):- !.
simplify_delta(Din,Delta):-
  predsort(mycompare,Din,LS),
  reverse(LS,LNR),
  sub(LNR,Delta), !.



from_assign_to_exp(_M,[],[]):- !.
from_assign_to_exp(M,[Var-Val|TA],[Abd|TDelta]):-
  M:av(R,S,Var),
  M:abd(R,S,H),
  (Val=1->
    Abd=H
  ;
    Abd= \+(H)
    % Abd= []
  ),
  from_assign_to_exp(M,TA,TDelta).

/**
 * dt_bdd_json_file(+FileName:text) is det
 *
 * Builds the decision-theoretic BDD JSON to file FileName.
 */
dt_bdd_json_file(M:File):-
  must_be(string,File),
  retractall(M:v(_,_,_)),
  retractall(M:av(_,_,_)),
  retractall(M:dec(_,_,_)),
  abolish_all_tables,
  init(Env),
  findall([U,BDD],
          (
            get_node_dt(M:utility(_,U),Env,Out),
            Out=(_,BDD),
            number(U)
          ),
          UtilBdds),
  parse_bdds_and_utils(M,Env,UtilBdds,BddList,UtilList),
  findall([V,Heads],
    ( M:dec(R,S,V),
      M:rule_by_num(R,Head0,_,VC),
      copy_term((Head0,VC), (Heads, S))
    ),
    DecNames),
  create_json_util(Env,BddList,UtilList,DecNames,File),
  end(Env).

/**
 * bdd_dot_file(:Query:atom,+FileName:string,-LV:list) is det
 *
 * The predicate builds the BDD for Query and writes its dot representation
 * to file FileName and a list in LV with the association of variables to rules.
 * LV is a list of list, each sublist has three elements:
 * the multivalued variable number,
 * the rule number and the grounding substitution.
 */
bdd_dot_file(M:Goal,File,LV):-
  must_be(nonvar,Goal),
  must_be(string,File),
  must_be(var,LV),
  abolish_all_tables,
  init(Env),
  get_node(M:Goal,Env,Out),
  Out=(_,BDD),!,
  findall([V,R,S],M:v(R,S,V),LV),
  create_dot(Env,BDD,File),
  end(Env).

/**
 * bdd_dot_string(:Query:atom,-DotString:string,-LV:list) is det
 *
 * The predicate builds the BDD for Query and returns its dot representation
 * in DotString and a list in LV with the association of variables to rules.
 * LV is a list of list, each sublist has three elements:
 * the multivalued variable number,
 * the rule number and the grounding substitution.
 */
bdd_dot_string(M:Goal,DotString,LV):-
  must_be(nonvar,Goal),
  must_be(var,DotString),
  must_be(var,LV),
  DotString=dot(Dot),
  abolish_all_tables,
  init(Env),
  get_node(M:Goal,Env,Out),
  Out=(_,BDD),!,
  findall([V,R,S],M:v(R,S,V),LV),
  create_dot_string(Env,BDD,Dot),
  end(Env).

/**
 * abd_bdd_dot_string(:Query:atom,-DotString:string,-LV:list,-LAV:list) is det
 *
 * The predicate builds the BDD for the abductive explanations for Query
 * and returns its dot representation
 * in DotString and lists LV and LAV, the association of variables to rules
 * and to abductive variables to rules respectively.
 * LV and LAV are lists of list, each sublist has three elements:
 * the multivalued variable number,
 * the rule number and the grounding substitution.
 */
abd_bdd_dot_string(M:Goal,DotString,LV,LAV):-
  must_be(nonvar,Goal),
  must_be(var,DotString),
  must_be(var,LV),
  must_be(var,LAV),
  abd_bdd_dot_string(M:Goal,DotString,LV,LAV,_P,_Delta).

/**
 * abd_bdd_dot_string(:Query:atom,-DotString:string,-LV:list,-LAV:list,-Probability:float,-Delta:list) is det
 *
 * The predicate builds the BDD for the abductive explanations for Query
 * It returns the explanation in Delta together with its Probability.
 * The predicate builds the BDD for Query and returns its dot representation
 * in DotString and lists LV and LAV, the association of variables to rules
 * and to abductive variables to rules respectively.
 * LV and LAV are lists of list, each sublist has three elements:
 * the multivalued variable number,
 * the rule number and the grounding substitution.
 */
abd_bdd_dot_string(M:Goal,DotString,LV,LAV,P,Delta):-
  must_be(nonvar,Goal),
  must_be(var,DotString),
  must_be(var,LV),
  must_be(var,LAV),
  must_be(var,P),
  must_be(var,Delta),
  DotString=dot(Dot),
  abolish_all_tables,
  init(Env),
  get_cond_node(M:Goal,M:'$constraints',Env,Out,_),
  Out=(_,BDD), !,
  ret_abd_prob(Env,BDD,P,Exp),
  create_dot_string(Env,BDD,Dot),
  end(Env),
  maplist(from_assign_to_exp(M),Exp,Delta),
  findall([V,R,S],M:v(R,S,V),LV),
  findall([V,R,S],M:av(R,S,V),LAV).

/**
 * map(:Query:atom,-Probability:float,-Delta:list) is nondet
 *
 * The predicate computes the explanation of the ground query Query
 * with Maximum A Posteriori (MAP) probability.
 * It returns the explanation in Delta together with its Probability
 */
map(M:Goal,P,MAP):-
  must_be(nonvar,Goal),
  must_be(var,P),
  must_be(var,MAP),
  map_int(Goal,M,_LV,_LAV,P,MAP,Env,_BDD),
  end(Env).

/**
 * map_bdd_dot_string(:Query:atom,-DotString:string,-LV:list,-LAV:list,-Probability:float,-Delta:list) is nondet
 *
 * The predicate computes the explanation of the ground query Query
 * with Maximum A Posteriori (MAP) probability.
 * It returns the explanation in Delta together with its Probability
 * The predicate builds the BDD for Query and returns its dot representation
 * in DotString and lists LV and LAV, the association of variables to rules
 * and of query variables to rules respectively.
 * LV and LAV are lists of list, each sublist has three elements:
 * the multivalued variable number,
 * the rule number and the grounding substitution.
 */
map_bdd_dot_string(M:Goal,DotString,LV,LAV,P,MAP):-
  must_be(nonvar,Goal),
  must_be(var,DotString),
  must_be(var,LV),
  must_be(var,LAV),
  must_be(var,P),
  must_be(var,MAP),
  DotString=dot(Dot),
  map_int(Goal,M,LV,LAV,P,MAP,Env,BDD),
  create_dot_string(Env,BDD,Dot),
  end(Env).


map_int(Goal,M,LV,LAV,P,MAP,Env,BDD):-
  abolish_all_tables,
  init(Env),
  get_node(M:Goal,Env,Out),
  (Out=(_,BDD0)),!,
  findall([V,R,S],M:v(R,S,V),LV),
  one(Env,One),
  make_query_vars(LV,M,Env,One,Cons,LAV),
  and(Env,BDD0,Cons,BDD),
  ret_map_prob(Env,BDD,P,Exp0),
  reverse(Exp0,Exp),
  from_assign_to_map(Exp,M,MAP).


make_query_vars([],_M,_Env,C,C,[]).

make_query_vars([[V,R,S]|T],M,Env,Cons0,Cons,[[V,R,S]|TV]):-
  M:query_rule(R,_,_,_),!,
  make_query_var(Env,V,B),
  and(Env,Cons0,B,Cons1),
  make_query_vars(T,M,Env,Cons1,Cons,TV).

make_query_vars([_H|T],M,Env,Cons0,Cons,LV):-
  make_query_vars(T,M,Env,Cons0,Cons,LV).

from_assign_to_map([],_M,[]).

from_assign_to_map([Var-Val|TA],M,[rule(R,Head,HeadList,Body)|TDelta]):-
  M:v(R,S,Var),
  M:query_rule(R,HeadList,Body,S),
  nth1(Val,HeadList,Head:_),
  from_assign_to_map(TA,M,TDelta).

/**
 * prob(:Query:atom,-Probability:float) is nondet
 *
 * The predicate computes the probability of Query
 * If Query is not ground, it returns in backtracking all ground
 * instantiations of
 * Query together with their probabilities
 */
prob(M:Goal,P):-
  must_be(nonvar,Goal),
  abolish_all_tables,
  prob_meta(M:Goal,P).


/**
 * prob(:Query:conjunction_of_literals,:Evidence:conjunction_of_literals,-Probability:float) is nondet
 *
 * Equivalent to prob/4 with an empty option list.
 */
prob(M:Goal,M:Evidence,P):-
  must_be(nonvar,Goal),
  must_be(nonvar,Evidence),
  must_be(var,P),
  abolish_all_tables,
  prob_meta(M:Goal,M:Evidence,P).

/**
 * prob_meta(:Query:conjunction_of_literals,:Evidence:conjunction_of_literals,-Probability:float) is nondet
 *
 * To be used in place of prob/3 for meta calls (doesn't abolish tables)
 */
prob_meta(M:Goal,M:Evidence,P):-
  must_be(nonvar,Goal),
  must_be(nonvar,Evidence),
  must_be(var,P),
  get_next_goal_number(M,GN),
  atomic_concat('$ev',GN,NewEv),
  deal_with_ev(Evidence,M,NewEv,EvNoAct,UpdatedClausesRefs,ClausesToReAdd),
  term_variables(Goal,VG),
  atomic_concat('$goal',GN,NewGoal),
  Goal1=..[NewGoal|VG],
  list2and(GoalL,Goal),
  process_body(GoalL,BDD,BDDAnd,[],_Vars,BodyList2,Env,M),
  append([onec(Env,BDD)],BodyList2,BodyList3),
  list2and(BodyList3,Body2),
  add_bdd_arg(Goal1,Env,BDDAnd,M,Head1),
  M:(asserta((Head1 :- Body2),Ref)),
  init(Env),
  (EvNoAct=true->
    findall((Goal,P),get_p(M:Goal1,Env,P),L)
  ;
    findall((Goal,P),get_cond_p(M:Goal1,M:EvNoAct,Env,P),L)
  ),
  end(Env),
  retractall(M:NewEv),
  maplist(erase,UpdatedClausesRefs),
  erase(Ref),
  maplist(M:assertz,ClausesToReAdd),
  member((Goal,P),L).


/**
 * prob(:Query:conjunction_of_literals,:Evidence:conjunction_of_literals,-Probability:float,+Options:list) is nondet
 *
 * The predicate computes the probability of Query given
 * Evidence
 * If Query/Evidence are not ground, it returns in backtracking all
 * ground instantiations of
 * Query/Evidence together with their probabilities
 * Options is a list of options, the following are recognised by mc_prob/3:
 * * bar(-BarChart:dict)
 *   BarChart is a dict for rendering with c3 as a bar chart with a bar for the
 *   probability of success and a bar for the probability of failure.
 */
prob(M:Goal,M:Evidence,P,Options):-
  must_be(nonvar,Goal),
  must_be(nonvar,Evidence),
  must_be(var,P),
  must_be(nonvar,Options),
  prob(M:Goal,M:Evidence,P),
  option(bar(Chart),Options,no),
  (nonvar(Chart)->
    true
  ;
    bar(P,Chart)
  ).


deal_with_ev(Ev,M,NewEv,EvGoal,UC,CA):-
  list2and(EvL,Ev),
  partition(ac,EvL,ActL,EvNoActL),
  deal_with_actions(ActL,M,UC0,CA),
  (EvNoActL=[]->
    EvGoal=true,
    UC=UC0
  ;
    process_body(EvNoActL,BDD,BDDAnd,[],_Vars,BodyList2,Env,M),
    append([onec(Env,BDD)],BodyList2,BodyList3),
    list2and(BodyList3,Body2),
    add_bdd_arg(NewEv,Env,BDDAnd,M,Head1),
    M:(asserta((Head1 :- Body2),Ref)),
    UC=[Ref|UC0],
    EvGoal=NewEv
  ).

deal_with_actions(ActL,M,UC,CA):-
  empty_assoc(AP0),
  foldl(get_pred_const,ActL,AP0,AP),
  assoc_to_list(AP,LP),
  maplist(update_clauses(M),LP,UCL,CAL),
  partition(nac,ActL,_NActL,PActL),
  maplist(assert_actions(M),PActL,ActRefs),
  append([ActRefs|UCL],UC),
  append(CAL,CA).

zero_clauses_actions(M,do(\+ A),Ref):-
  A=..[P|Args],
  append(Args,[Env,BDD],Args1),
  A1=..[P|Args1],
  M:assertz((A1:-zeroc(Env,BDD)),Ref).

assert_actions(M,do(A),Ref):-
  A=..[P|Args],
  append(Args,[Env,BDD],Args1),
  A1=..[P|Args1],
  M:assertz((A1:-onec(Env,BDD)),Ref).

update_clauses(M,P/0- _,[RefZ],[(H:-zeroc(Env,BDD))|LCA]):-!,
  functor(G1,P,2),
  findall(Ref,M:clause(G1,_B,Ref),UC),
  findall((G1:-B),M:clause(G1,B),LCA),
  H=..[P,Env,BDD],
  maplist(erase,UC),
  M:assertz((H:-zeroc(Env,BDD)),RefZ).

update_clauses(M,P/A-Constants,UC,CA):-
  functor(G,P,A),
  A1 is A+2,
  functor(G1,P,A1),
  G=..[_|Args],
  G1=..[_|Args1],
  append(Args,[_,_],Args1),
  findall((G1,B,Ref),M:clause(G1,B,Ref),LC),
  maplist(get_const(Args),Constants,ConstraintsL),
  list2and(ConstraintsL,Constraints),
  maplist(add_cons(G1,Constraints,M),LC,UC,CA).

add_cons(_G,_C,M,(H,zeroc(Env,Zero),Ref),Ref1,(H:-zeroc(Env,Zero))):-!,
  erase(Ref),
  M:assertz((H:-zeroc(Env,Zero)),Ref1).

add_cons(G,C,M,(H,B,Ref),Ref1,(H:-B)):-
  copy_term((G,C),(G1,C1)),
  G1=H,
  erase(Ref),
  M:assertz((H:-(C1,B)),Ref1).


get_const(Args,Constants,Constraint):-
  maplist(constr,Args,Constants,ConstraintL),
  list2and(ConstraintL,Constraint).

constr(V,C,dif(V,C)).

get_pred_const(do(Do0),AP0,AP):-
  (Do0= (\+ Do)->
    true
  ;
    Do=Do0
  ),
  functor(Do,F,A),
  Do=..[_|Args],
  (get_assoc(F/A,AP0,V)->
    put_assoc(F/A,AP0,[Args|V],AP)
  ;
    put_assoc(F/A,AP0,[Args],AP)
  ).


ac(do(_)).
nac(do(\+ _)).


get_p(M:Goal,Env,P):-
  get_node(M:Goal,Env,BDD),
  ret_probc(Env,BDD,P).


get_abd_p(M:Goal,M:Evidence,Env,P,Exp):-
  % get_node_no_rec(M:Evidence,Env,OutIC),
  get_cond_node(M:Goal,M:Evidence,Env,Out,_),
  % get_node(M:Evidence,Env,OutIC),
  Out=(_,BDD),
  % OutIC = (_,BDDIC),
  ret_abd_prob(Env,BDD,P,Exp).

get_cond_p(M:Goal,M:Evidence,Env,P):-
  get_cond_node(M:Goal,M:Evidence,Env,BDDGE,BDDE),
  ret_probc(Env,BDDE,PE),
  ret_probc(Env,BDDGE,PGE),
  ( PE =:= 0 -> 
      writeln("Undefined: probability of evidence 0.") ;
      P is PGE/PE
  ).

get_node_dt(M:Goal,Env,BDD):-
  M:local_pita_setting(depth_bound,true),!,
  M:local_pita_setting(depth,DB),
  add_bdd_arg_db(Goal,Env,BDD,DB,M,Goal1),%DB=depth bound
  (M:Goal1*->
    true
  ;
    zeroc(Env,BDD)
  ).

get_node_dt(M:Goal,Env,BDD):- %with DB=false
  add_bdd_arg(Goal,Env,BDD,M,Goal1),
  (M:Goal1*->
    true
  ;
    zeroc(Env,BDD)
    %format("-------------------------Failed goal: ~w ~n",[M:Goal])
  ).

get_node(M:Goal,Env,BDD):-
  M:local_pita_setting(depth_bound,true),!,
  M:local_pita_setting(depth,DB),
  retractall(M:v(_,_,_)),
  retractall(M:av(_,_,_)),
  retractall(M:dec(_,_,_)),
  add_bdd_arg_db(Goal,Env,BDD,DB,M,Goal1),%DB=depth bound
  (M:Goal1*->
    true
  ;
    zeroc(Env,BDD)
  ).

get_node(M:Goal,Env,BDD):- %with DB=false
  retractall(M:v(_,_,_)),
  retractall(M:av(_,_,_)),
  retractall(M:dec(_,_,_)),
  add_bdd_arg(Goal,Env,BDD,M,Goal1),
  (M:Goal1*->
    true
  ;
    zeroc(Env,BDD)
    % format("-------------------------Failed goal: ~w ~n",[M:Goal])
  ).

get_node_no_rec(M:Goal,Env,BDD):- %with DB=false
  retractall(M:v(_,_,_)),
  retractall(M:av(_,_,_)),
  retractall(M:dec(_,_,_)),
  add_bdd_arg(Goal,Env,BDD,M,Goal1),
  (M:Goal1*->
    true
  ;
    zeroc(Env,BDD)
    % format("-------------------------Failed goal: ~w ~n",[M:Goal])
  ).

get_cond_node(M:Goal,M:Ev,Env,BGE,BDDE):-
  M:local_pita_setting(depth_bound,true),!,
  M:local_pita_setting(depth,DB),
  retractall(M:v(_,_,_)),
  retractall(M:av(_,_,_)),
  retractall(M:dec(_,_,_)),
  add_bdd_arg_db(Goal,Env,BDD,DB,M,Goal1),%DB=depth bound
  (M:Goal1*->
    true
  ;
    zeroc(Env,BDD)
  ),
  add_bdd_arg_db(Ev,Env,BDDE,DB,M,Ev1),%DB=depth bound
  (M:Ev1*->
    true
  ;
    zeroc(Env,BDDE)
  ),
  andcnf(Env,BDD,BDDE,BGE).



get_cond_node(M:Goal,M:Ev,Env,BGE,BDDE):- %with DB=false
  retractall(M:v(_,_,_)),
  retractall(M:av(_,_,_)),
  retractall(M:dec(_,_,_)),
  add_bdd_arg(Goal,Env,BDD,M,Goal1),
  (M:Goal1*->
    true
  ;
    zeroc(Env,BDD)
  ),
  add_bdd_arg(Ev,Env,BDDE,M,Ev1),
  (M:Ev1*->
    true
  ;
    zeroc(Env,BDDE)
  ),
  andcnf(Env,BDD,BDDE,BGE).


get_next_goal_number(PName,R):-
  retract(PName:goal_n(R)),
  R1 is R+1,
  assert(PName:goal_n(R1)).


get_next_rule_number(PName,R):-
  retract(PName:rule_n(R)),
  R1 is R+1,
  assert(PName:rule_n(R1)).


assert_all([],_M,[]).

assert_all([H|T],M,[HRef|TRef]):-
  assertz(M:H,HRef),
  assert_all(T,M,TRef).


retract_all([]):-!.

retract_all([H|T]):-
  erase(H),
  retract_all(T).

/**
 * get_var_n(++M:atomic,++Environment:int,++Rule:int,++Substitution:term,++Probabilities:list,-Variable:int) is det
 *
 * Returns the index Variable of the random variable associated to rule with
 * index Rule, grounding substitution Substitution and head distribution
 * Probabilities in environment Environment.
 */
get_var_n(M,Env,R,S,Probs0,V):-
  M:query_rule(R,_H,_B,_S),!,
  (ground(Probs0)->
    maplist(is,Probs,Probs0),
    (M:v(R,S,V)->
      true
    ;
      add_query_var(Env,Probs,R,V),
      assert(M:v(R,S,V))
    )
  ;
    throw(error('Non ground probabilities not instantiated by the body'))
  ).

get_var_n(M,Env,R,S,Probs0,V):-
  (ground(Probs0)->
    maplist(is,Probs,Probs0),
    (M:v(R,S,V)->
      true
    ;
      % format("P: ~w ~w ~n",[Probs,R]),
      add_var(Env,Probs,R,V),
      assert(M:v(R,S,V))
    )
  ;
    throw(error('Non ground probabilities not instantiated by the body'))
  ).

/**
 * get_dec_var_n(++M:atomic,++Environment:int,++Rule:int,++Substitution:term,++Arity:int,-Variable:int) is det
 *
 * Returns the index Variable of the decision variable associated to rule Rule
 * in environment Env. Arity is the number of mutually exclusive decision heads.
 */
get_dec_var_n(M,Env,R,S,Arity,V):-
  ( integer(Arity), Arity >= 2 ->
      true
  ;
      throw(error('Decision arity must be an integer >= 2'))
  ),
  ( M:dec(R,S,V) ->
      true
  ;
      add_decision_var(Env,R,Arity,V),
      asserta(M:dec(R,S,V))
  ).

/**
 * get_abd_var_n(++M:atomic,++Environment:int,++Rule:int,++Substitution:term,++Probabilities:list,-Variable:int) is det
 *
 * Returns the index Variable of the random variable associated to rule with
 * index Rule, grounding substitution Substitution and head distribution
 * Probabilities in environment Environment.
 */
get_abd_var_n(M,Env,R,S,Probs0,V):-
  (ground(Probs0)->
    maplist(is,Probs,Probs0),
    (M:av(R,S,V)->
      true
    ;
      add_abd_var(Env,Probs,R,V),
      assert(M:av(R,S,V))
    )
  ;
    throw(error('Non ground probabilities not instantiated by the body'))
  ).

/**
 * msw(:Var:term,?Value:term,++Environment:int,--BDD:int) is det
 *
 * Returns a BDD representing Var=Value.
 * This is a predicate for programs in the PRISM syntax
 */
msw(M:A,B,Env,BDD):-
  msw_int(M,A,B,Env,BDD).

/**
 * msw(:Var:term,?Value:term,++Environment:int,--BDD:int,?DB:int) is det
 *
 * Returns a BDD representing Var=Value when there is a depth bound on
 * derivations.
 * This is a predicate for programs in the PRISM syntax
 */
msw(M:A,B,Env,BDD,_DB):-
  msw_int(M,A,B,Env,BDD).

msw_int(M,A,B,Env,BDD):-
  M:values(A,Values),
  M:sw(R,A,Probs0),
  (ground(Probs0)->
    maplist(is,Probs,Probs0),
    ((M:local_pita_setting(prism_memoization,true),M:v(R,A,V))->
      true
    ;
      add_var(Env,Probs,R,V)
    ),
    (M:local_pita_setting(prism_memoization,true)->
      assert(M:v(R,A,V))
    ;
      true
    ),
    nth0(N,Values,B),
    equalityc(Env,V,N,BDD)
  ;
    throw(error('Non ground probabilities not instantiated by the body'))
  ).


combine(V,P,V:P).

add_bdd_arg(M:A,Env,BDD,M:A1):-
  A=..[P|Args],
  append(Args,[Env,BDD],Args1),
  A1=..[P|Args1].


add_bdd_arg_db(M:A,Env,BDD,DB,M:A1):-
  A=..[P|Args],
  append(Args,[Env,DB,BDD],Args1),
  A1=..[P|Args1].


add_bdd_arg(A,Env,BDD,_Module,A1):-
  A=..[P|Args],
  append(Args,[Env,BDD],Args1),
  A1=..[P|Args1].


add_bdd_arg_db(A,Env,BDD,DB,_Module,A1):-
  A=..[P|Args],
  append(Args,[Env,DB,BDD],Args1),
  A1=..[P|Args1].

add_mod_arg(A,_Module,A1):-
  A=..[P|Args],
  A1=..[P|Args].


generate_rules_fact([],_Env,_VC,_R,_Probs,_N,[],_Module).

generate_rules_fact([Head:_P1,'':_P2],Env,VC,R,Probs,N,[Clause],Module):-!,
  add_bdd_arg(Head,Env,BDD,Module,Head1),
  Clause=(Head1:-(get_var_n(Module,Env,R,VC,Probs,V),equalityc(Env,V,N,BDD))).

generate_rules_fact([Head:_P|T],Env,VC,R,Probs,N,[Clause|Clauses],Module):-
  add_bdd_arg(Head,Env,BDD,Module,Head1),
  Clause=(Head1:-(get_var_n(Module,Env,R,VC,Probs,V),equalityc(Env,V,N,BDD))),
  N1 is N+1,
  generate_rules_fact(T,Env,VC,R,Probs,N1,Clauses,Module).


generate_rules_fact_vars([],_Env,_R,_Probs,_N,[],_Module).

generate_rules_fact_vars([Head:_P1,'':_P2],Env,R,Probs,N,[Clause],Module):-!,
  term_variables([Head],VC),
  add_bdd_arg(Head,Env,BDD,Module,Head1),
  Clause=(Head1:-(get_var_n(Module,Env,R,VC,Probs,V),equalityc(Env,V,N,BDD))).

generate_rules_fact_vars([Head:_P|T],Env,R,Probs,N,[Clause|Clauses],Module):-
  term_variables([Head],VC),
  add_bdd_arg(Head,Env,BDD,Module,Head1),
  Clause=(Head1:-(get_var_n(Module,Env,R,VC,Probs,V),equalityc(Env,V,N,BDD))),
  N1 is N+1,
  generate_rules_fact_vars(T,Env,R,Probs,N1,Clauses,Module).


generate_rules_fact_db([],_Env,_VC,_R,_Probs,_N,[],_Module).

generate_rules_fact_db([Head:_P1,'':_P2],Env,VC,R,Probs,N,[Clause],Module):-!,
  add_bdd_arg_db(Head,Env,BDD,_DB,Module,Head1),
  Clause=(Head1:-(get_var_n(Module,Env,R,VC,Probs,V),equalityc(Env,V,N,BDD))).

generate_rules_fact_db([Head:_P|T],Env,VC,R,Probs,N,[Clause|Clauses],Module):-
  add_bdd_arg_db(Head,Env,BDD,_DB,Module,Head1),
  Clause=(Head1:-(get_var_n(Module,Env,R,VC,Probs,V),equalityc(Env,V,N,BDD))),
  N1 is N+1,
  generate_rules_fact_db(T,Env,VC,R,Probs,N1,Clauses,Module).


generate_clause(Head,Env,Body,VC,R,Probs,BDDAnd,N,Clause,Module):-
  add_bdd_arg(Head,Env,BDD,Module,Head1),
  Clause=(Head1:-(Body,get_var_n(Module,Env,R,VC,Probs,V),equalityc(Env,V,N,B),andc(Env,BDDAnd,B,BDD))).


generate_clause_db(Head,Env,Body,VC,R,Probs,DB,BDDAnd,N,Clause,Module):-
  add_bdd_arg_db(Head,Env,BDD,DBH,Module,Head1),
  Clause=(Head1:-(DBH>=1,DB is DBH-1,Body,get_var_n(Module,Env,R,VC,Probs,V),equalityc(Env,V,N,B),andc(Env,BDDAnd,B,BDD))).


generate_rules([],_Env,_Body,_VC,_R,_Probs,_BDDAnd,_N,[],_Module).

generate_rules([Head:_P1,'':_P2],Env,Body,VC,R,Probs,BDDAnd,N,[Clause],Module):-!,
  generate_clause(Head,Env,Body,VC,R,Probs,BDDAnd,N,Clause,Module).

generate_rules([Head:_P|T],Env,Body,VC,R,Probs,BDDAnd,N,[Clause|Clauses],Module):-
  generate_clause(Head,Env,Body,VC,R,Probs,BDDAnd,N,Clause,Module),
  N1 is N+1,
  generate_rules(T,Env,Body,VC,R,Probs,BDDAnd,N1,Clauses,Module).


generate_rules_db([],_Env,_Body,_VC,_R,_Probs,_DB,_BDDAnd,_N,[],_Module):-!.

generate_rules_db([Head:_P1,'':_P2],Env,Body,VC,R,Probs,DB,BDDAnd,N,[Clause],Module):-!,
  generate_clause_db(Head,Env,Body,VC,R,Probs,DB,BDDAnd,N,Clause,Module).

generate_rules_db([Head:_P|T],Env,Body,VC,R,Probs,DB,BDDAnd,N,[Clause|Clauses],Module):-
  generate_clause_db(Head,Env,Body,VC,R,Probs,DB,BDDAnd,N,Clause,Module),!,%agg.cut
  N1 is N+1,
  generate_rules_db(T,Env,Body,VC,R,Probs,DB,BDDAnd,N1,Clauses,Module).



process_body([],BDD,BDD,Vars,Vars,[],_Env,_Module).

process_body([\+ H|T],BDD,BDD1,Vars,Vars1,[\+ H|Rest],Env,Module):-
  builtin(H),!,
  process_body(T,BDD,BDD1,Vars,Vars1,Rest,Env,Module).

process_body([\+ db(H)|T],BDD,BDD1,Vars,Vars1,[\+ H|Rest],Env,Module):-
  !,
  process_body(T,BDD,BDD1,Vars,Vars1,Rest,Env,Module).

process_body([\+ H|T],BDD,BDD1,Vars,[BDDH,BDDN,BDD2|Vars1],
[H1,bdd_notc(Env,BDDH,BDDN),
  andc(Env,BDD,BDDN,BDD2)|Rest],Env,Module):-!,
  add_bdd_arg(H,Env,BDDH,Module,H1),
  process_body(T,BDD2,BDD1,Vars,Vars1,Rest,Env,Module).

process_body([H|T],BDD,BDD1,Vars,Vars1,[H1|Rest],Env,Module):-
  transform(H,H1),!,
  process_body(T,BDD,BDD1,Vars,Vars1,Rest,Env,Module).

process_body([H|T],BDD,BDD1,Vars,Vars1,[H|Rest],Env,Module):-
  builtin(H),!,
  process_body(T,BDD,BDD1,Vars,Vars1,Rest,Env,Module).

process_body([db(H)|T],BDD,BDD1,Vars,Vars1,[H|Rest],Env,Module):-
  !,
  process_body(T,BDD,BDD1,Vars,Vars1,Rest,Env,Module).

process_body([H|T],BDD,BDD1,Vars,[BDDH,BDD2|Vars1],
[H1,andc(Env,BDD,BDDH,BDD2)|Rest],Env,Module):-
  add_bdd_arg(H,Env,BDDH,Module,H1),
  process_body(T,BDD2,BDD1,Vars,Vars1,Rest,Env,Module).

process_body_db([],BDD,BDD,_DB,Vars,Vars,[],_Env,_Module):-!.

process_body_db([\+ H|T],BDD,BDD1,DB,Vars,Vars1,[\+ H|Rest],Env,Module):-
  builtin(H),!,
  process_body_db(T,BDD,BDD1,DB,Vars,Vars1,Rest,Env,Module).

process_body_db([\+ db(H)|T],BDD,BDD1,DB,Vars,Vars1,[\+ H|Rest],Env,Module):-
  !,
  process_body_db(T,BDD,BDD1,DB,Vars,Vars1,Rest,Env,Module).

process_body_db([\+ H|T],BDD,BDD1,DB,Vars,[BDDH,BDDN,BDD2|Vars1],
[H1,bdd_notc(Env,BDDH,BDDN),
  andc(Env,BDD,BDDN,BDD2)|Rest],Env,Module):-!,
  add_bdd_arg_db(H,Env,BDDH,DB,Module,H1),
  process_body_db(T,BDD2,BDD1,DB,Vars,Vars1,Rest,Env,Module).

process_body_db([H|T],BDD,BDD1,DB,Vars,Vars1,[H1|Rest],Env,Module):-
  transform(H,H1),!,
  process_body_db(T,BDD,BDD1,DB,Vars,Vars1,Rest,Env,Module).

process_body_db([H|T],BDD,BDD1,DB,Vars,Vars1,[H|Rest],Env,Module):-
  builtin(H),!,
  process_body_db(T,BDD,BDD1,DB,Vars,Vars1,Rest,Env,Module).

process_body_db([db(H)|T],BDD,BDD1,DB,Vars,Vars1,[H|Rest],Env,Module):-
  !,
  process_body_db(T,BDD,BDD1,DB,Vars,Vars1,Rest,Env,Module).

process_body_db([H|T],BDD,BDD1,DB,Vars,[BDDH,BDD2|Vars1],
[H1,andc(Env,BDD,BDDH,BDD2)|Rest],Env,Module):-!, %agg. cut
  add_bdd_arg_db(H,Env,BDDH,DB,Module,H1),
  process_body_db(T,BDD2,BDD1,DB,Vars,Vars1,Rest,Env,Module).


process_head(HeadList, GroundHeadList1) :-
  ground_prob(HeadList), !,
  process_head_ground(HeadList, 0.0, GroundHeadList),
  ( GroundHeadList = [V:P] -> 
      P1 is 1.0 - P, 
      GroundHeadList1 = [V:P,'':P1] ; 
      GroundHeadList1 = GroundHeadList
  ).

process_head(HeadList0, HeadList):-
  get_probs(HeadList0,PL),
  foldl(minus,PL,1.0,PNull),
  append(HeadList0,['':PNull],HeadList).

minus(A,B,B-A).

prob_ann(_:P0,P):-!, to_float(P0,P).
prob_ann(P0::_,P):- to_float(P0, P).

to_float(P0, P) :-
  ground(P0), !,
  P is float(P0).
to_float(P, P).

gen_head(H,P,VH,V,V1,H1:P):-copy_term((H,VH,V),(H1,VH,V1)).
gen_head_disc(H,VH,V,V1:P,H1:P1):-copy_term((H,VH,V),(H1,VH,V1)),P1 is float(P).


/* process_head_ground([Head:ProbHead], Prob, [Head:ProbHead|Null])
 * ----------------------------------------------------------------
 */
process_head_ground([H], Prob, [Head:ProbHead1|Null]) :-
  (H=Head:ProbHead;H=ProbHead::Head),!,
  ProbHead1 is float(ProbHead),
  ProbLast is 1.0 - Prob - ProbHead1,
  prolog_load_context(module, M),pita_input_mod(M),
  M:local_pita_setting(epsilon_parsing, Eps),
  EpsNeg is - Eps,
  ProbLast > EpsNeg,
  (ProbLast > Eps ->
    Null = ['':ProbLast]
  ;
    Null = []
  ).

process_head_ground([H|Tail], Prob, [Head:ProbHead1|Next]) :-
  (H=Head:ProbHead;H=ProbHead::Head),
  ProbHead1 is float(ProbHead),
  ProbNext is Prob + ProbHead1,
  process_head_ground(Tail, ProbNext, Next).


ground_prob([]).

ground_prob([_Head:ProbHead|Tail]) :-!,
  ground(ProbHead), % Succeeds if there are no free variables in the term ProbHead.
  ground_prob(Tail).

ground_prob([ProbHead::_Head|Tail]) :-
  ground(ProbHead), % Succeeds if there are no free variables in the term ProbHead.
  ground_prob(Tail).


get_probs(Head, PL):-
  maplist(prob_ann,Head,PL).

/*get_probs([], []).

get_probs([_H:P|T], [P1|T1]) :-
  P1 is P,
  get_probs(T, T1).
*/



/**
 * set_pita(:Parameter:atom,+Value:term) is det
 *
 * The predicate sets the value of a parameter
 * For a list of parameters see
 * https://friguzzi.github.io/cplint/
 *
 */
set_pita(M:Parameter,Value):-
  must_be(atom,Parameter),
  must_be(nonvar,Value),
  retract(M:local_pita_setting(Parameter,_)),
  assert(M:local_pita_setting(Parameter,Value)).

/**
 * setting_pita(:Parameter:atom,?Value:term) is det
 *
 * The predicate returns the value of a parameter
 * For a list of parameters see
 * https://friguzzi.github.io/cplint/
 */
setting_pita(M:P,V):-
  must_be(atom,P),
  M:local_pita_setting(P,V).

delete_equal([],_,[]).

delete_equal([H|T],E,T):-
  H == E,!.

delete_equal([H|T],E,[H|T1]):-
  delete_equal(T,E,T1).

set_sw(M:A,B):-
  get_next_rule_number(M,R),
  assert(M:sw(R,A,B)).

act(M,A/B):-
  (M:local_pita_setting(depth_bound,true)->
    B1 is B + 3
  ;
    B1 is B + 2
  ),
  M:(dynamic A/B1).

tab(M,A/B,P):-
  length(Args0,B),
  (M:local_pita_setting(depth_bound,true)->
    ExtraArgs=[_,_,lattice(orc/3)]
  ;
    ExtraArgs=[_,lattice(orc/3)]
  ),
  append(Args0,ExtraArgs,Args),
  P=..[A|Args],
  PT=..[A|Args0],
  assert(M:tabled(PT)).

zero_clause(M,A/B,(H:-maplist(nonvar,Args0),zeroc(Env,BDD))):-
  length(Args0,B),
  (M:local_pita_setting(depth_bound,true)->
    ExtraArgs=[Env,_,BDD]
  ;
    ExtraArgs=[Env,BDD]
  ),
  append(Args0,ExtraArgs,Args),
  H=..[A|Args].

to_table(M,Heads,[],Heads):-
  M:local_pita_setting(tabling,explicit),!.

to_table(M,Heads,TabDir,Heads1):-
  maplist(tab_dir(M),Heads,TabDirList,Heads1L),
  append(TabDirList,TabDir),
%  maplist(system:term_expansion,TabDir,ProcTabDirL),
%  append(ProcTabDirL,ProcTabDir),
  append(Heads1L,Heads1).

tab_dir(_M,'':_,[],[]):-!.

% tab dir for decision variables
% merge with the previous one?
% the predicates are equal except
% (?)::H and H:P
tab_dir(M,D::H,[],[H]):-
  (D == ? ; D == (?)),
  M:tabled(H),!.
% tab dir for decision variables
% merge with the previous one?
% the predicates are equal except
% (?)::H and '$util'(A,B)
tab_dir(M,H,[],[H]):-
  H=..[F|_],
  F = utility,
  M:tabled(H),!.

tab_dir(M,H:P,[],[H:P]):-
  M:tabled(H),!.

tab_dir(M,P::H,[],[H:P]):-
  P \== ?,
  M:tabled(H),!.



% tab dir for decision variables
% merge with the previous one?
% the predicates are equal
% except variable n 2 and 4.
tab_dir(M,P::H,[(:- table HT)],[H1]):-
  (P== ?;P == (?)),!,
  functor(H,F,A0),
  functor(PT,F,A0),
  PT=..[F|Args0],
  (M:local_pita_setting(depth_bound,true)->
    ExtraArgs=[_,_,lattice(orc/3)]
  ;
    ExtraArgs=[_,lattice(orc/3)]
  ),
  append(Args0,ExtraArgs,Args),
  HT=..[F|Args],
  H=..[_|ArgsH],
  H1=..[F|ArgsH],
  assert(M:tabled(PT)),
  zero_clause(M,F/A0,LZ),
  assert(M:zero_clauses(LZ)).

% tab dir for utility variables
% merge with the previous one?
% the predicates are equal
% except variable n 2 and 4.
tab_dir(M,H,[(:- table HT)],[H1]):-
  H=..[F|_],
  F = utility,!,
  functor(H,F,A0),
  functor(PT,F,A0),
  PT=..[F|Args0],
  (M:local_pita_setting(depth_bound,true)->
    ExtraArgs=[_,_,lattice(orc/3)]
  ;
    ExtraArgs=[_,lattice(orc/3)]
  ),
  append(Args0,ExtraArgs,Args),
  HT=..[F|Args],
  H=..[_|ArgsH],
  H1=..[F|ArgsH],
  assert(M:tabled(PT)),
  zero_clause(M,F/A0,LZ),
  assert(M:zero_clauses(LZ)).


tab_dir(M,Head,[(:- table HT)],[H1:P]):-
  (Head=H:P;Head=P::H),!,
  functor(H,F,A0),
  functor(PT,F,A0),
  PT=..[F|Args0],
  (M:local_pita_setting(depth_bound,true)->
    ExtraArgs=[_,_,lattice(orc/3)]
  ;
    ExtraArgs=[_,lattice(orc/3)]
  ),
  append(Args0,ExtraArgs,Args),
  HT=..[F|Args],
  H=..[_|ArgsH],
  H1=..[F|ArgsH],
  assert(M:tabled(PT)),
  zero_clause(M,F/A0,LZ),
  assert(M:zero_clauses(LZ)).


pita_expansion(begin_of_file,_):-
  !,
  fail.

pita_expansion((:- action Conj), []) :-!,
  prolog_load_context(module, M),
  pita_input_mod(M),!,
  list2and(L,Conj),
  maplist(act(M),L).

pita_expansion((:- begin_plp), []) :-
  prolog_load_context(module, M),
  pita_input_mod(M),!,
  assert(M:pita_on).

pita_expansion((:- end_plp), []) :-
  prolog_load_context(module, M),
  pita_input_mod(M),!,
  retractall(M:pita_on).

pita_expansion((:- begin_lpad), []) :-
  prolog_load_context(module, M),
  pita_input_mod(M),!,
  assert(M:pita_on).

pita_expansion((:- end_lpad), []) :-
  prolog_load_context(module, M),
  pita_input_mod(M),!,
  retractall(M:pita_on).

pita_expansion(values(A,B), values(A,B)) :-
  prolog_load_context(module, M),
  pita_input_mod(M),M:pita_on,!.

pita_expansion((:- Constraint), Clauses) :-
  % constraint for abduction
  prolog_load_context(module, M),
  pita_input_mod(M),
  M:pita_on,
  Constraint\= (table _),
  Constraint\=(multifile _),
  Constraint\=set_sw(_,_),!,
  Constraint\= (use_module(_)),
  Constraint\= (pita),
  Constraint\= (set_pita(_,_)),
  Constraint\= (if(_)),
  Constraint\= (endif),
  Constraint\= (use_rendering(_)),
  list2and(BodyList, Constraint),
  process_body(BodyList,BDD,BDDAnd,[],_Vars,BodyList2,Env,M),
  append([onec(Env,BDD)],BodyList2,BodyList3),
  list2and(BodyList3,Body2),
  to_table(M,['$cons':_],TabDir,[Head1:_]),
  add_bdd_arg(Head1,Env,BDDAnd,M,Head2),
  append(TabDir,[(Head2 :- Body2)],Clauses).

pita_expansion((Prob:- Constraint), Clauses) :-
  % probabilistic constraint for abduction
  prolog_load_context(module, M),
  pita_input_mod(M),
  M:pita_on,
  float(Prob),
  Constraint\= (table _),
  Constraint\=(multifile _),
  Constraint\=set_sw(_,_),!,
  list2or(HeadListOr, '$cons':Prob),
  process_head(HeadListOr, HeadList),
  list2and(BodyList, Constraint),
  process_body(BodyList,BDD,BDDAnd,[],_Vars,BodyList2,Env,M),
  append([onec(Env,BDD)],BodyList2,BodyList3),
  list2and(BodyList3,Body2),
  append(HeadList,BodyList,List),
  term_variables(List,VC),
  get_next_rule_number(M,R),
  get_probs(HeadList,Probs),%***test single_vars
  (M:local_pita_setting(single_var,true)->
    VC1 = []
  ;
    VC1 = VC
  ),
  to_table(M,HeadList,TabDir,[H1:_]),
  generate_clause(H1,Env,Body2,VC1,R,Probs,BDDAnd,0,Clauses0,M),
  append(TabDir,[Clauses0],Clauses).



pita_expansion(map_query(Clause),[query_rule(R,HeadList,Body,VC)|Clauses]):-
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,!,
  M:rule_n(R),
  pita_expansion(Clause, Clauses0),
  (Clause=(Head:-Body)->
    true
  ;
    Head=Clause,
    Body=true
  ),
  (is_list(Clauses0)->
    Clauses=Clauses0
  ;
    Clauses=[Clauses0]
  ),
  term_variables(Clause,VC),
  list2or(HeadListOr, Head),
  process_head(HeadListOr, HeadList).

pita_expansion(abducible(Head),[Clause,abd(R,S,H)]) :-
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,!,
  ((Head=(H:P);Head=(P::H))->
    P1 is P,
    P0 is 1.0-P,
    Probs=[P1,P0]
  ;
    H=Head,
    Probs=[1.0,1.0]
  ),
  term_variables([H],VC),
  get_next_rule_number(M,R),
  add_bdd_arg(H,Env,BDD,M,Head1), %***test single_var
  (M:local_pita_setting(single_var,true)->
    S=[]
  ;
    S=VC
  ),
  Clause=(Head1:-(get_abd_var_n(M,Env,R,S,Probs,V),equalityc(Env,V,0,BDD))).

decision_head_term((?) :: H, H).
decision_head_term(decision(H), H).

decision_terms_from_or((A ; B), Terms) :-
  !,
  decision_terms_from_or(A, TermsA),
  decision_terms_from_or(B, TermsB),
  append(TermsA, TermsB, Terms).
decision_terms_from_or(Term, [Term]) :-
  decision_head_term(Term, _).

build_decision_rules([], _Idx, _K, _Env, _M, _R, _VC, _Body1, _BDDAnd, []).
build_decision_rules([Head|Tail], Idx, K, Env, M, R, VC, Body1, BDDAnd, [Clause|Clauses]) :-
  add_bdd_arg(Head,Env,BDDH,M,Head1),
  Clause = (Head1:-(Body1,get_dec_var_n(M,Env,R,VC,K,V),equalityc(Env,V,Idx,B),andc(Env,BDDAnd,B,BDDH))),
  Idx1 is Idx + 1,
  build_decision_rules(Tail, Idx1, K, Env, M, R, VC, Body1, BDDAnd, Clauses).

build_decision_facts([], _Idx, _K, _Env, _M, _R, _VC, []).
build_decision_facts([Head|Tail], Idx, K, Env, M, R, VC, [Clause|Clauses]) :-
  add_bdd_arg(Head,Env,BDD,M,Head1),
  Clause = (Head1:-(get_dec_var_n(M,Env,R,VC,K,V),equalityc(Env,V,Idx,BDD))),
  Idx1 is Idx + 1,
  build_decision_facts(Tail, Idx1, K, Env, M, R, VC, Clauses).

% decision disjunctive rules
pita_expansion(Head:-Body,[rule_by_num(R,HeadList,BodyList,VC),TabDir|Clauses]) :-
  prolog_load_context(module, M),
  pita_input_mod(M),
  M:pita_on,
  ((Head:- Body) \= ((pita_expansion(_,_)) :- _ )),
  (Head \= ((pita_expansion(_,_)) :- _ )),
  decision_terms_from_or(Head, DecTerms),
  maplist(decision_head_term, DecTerms, HeadList),
  length(HeadList, K0),
  K0 > 1, !,
  K is K0 + 1,
  list2and(BodyList, Body),
  process_body(BodyList,BDD,BDDAnd,[],_Vars,BodyList1,Env,M),
  append([onec(Env,BDD)],BodyList1,BodyList2),
  list2and(BodyList2,Body1),
  append(HeadList,BodyList,List),
  term_variables(List,VC),
  get_next_rule_number(M,R),
  to_table(M,DecTerms,TabDir,HeadList1),
  build_decision_rules(HeadList1,0,K,Env,M,R,VC,Body1,BDDAnd,Clauses).

% decision disjunctive facts (must be ground)
pita_expansion(Head,[rule_by_num(R,HeadList,[],VC),TabDir|Clauses]) :-
  prolog_load_context(module, M),
  pita_input_mod(M),
  M:pita_on,
  (Head \= ((pita_expansion(_,_)) :- _ )),
  decision_terms_from_or(Head, DecTerms),
  maplist(decision_head_term, DecTerms, HeadList),
  length(HeadList, K0),
  K0 > 1,
  K is K0 + 1,
  ( maplist(ground, HeadList) -> true ; throw(error("Expected grounded decision fact")) ), !,
  term_variables(HeadList,VC),
  get_next_rule_number(M,R),
  to_table(M,DecTerms,TabDir,HeadList1),
  build_decision_facts(HeadList1,0,K,_Env,M,R,VC,Clauses).

% decision rules
pita_expansion(Head:-Body,[Clause,rule_by_num(R,[H],BodyList,VC),TabDir]) :-
  prolog_load_context(module, M),
  pita_input_mod(M),
  M:pita_on,
  ((Head:- Body) \= ((pita_expansion(_,_)) :- _ )),
  (Head \= ((pita_expansion(_,_)) :- _ )),
  (Head = ((?) :: H) ; Head = decision(H)),!,
  list2and(BodyList, Body),
  process_body(BodyList,BDD,BDDAnd,[],_Vars,BodyList1,Env,M),
  append([onec(Env,BDD)],BodyList1,BodyList2),
  list2and(BodyList2,Body1),
  append([Head],BodyList,List),
  term_variables(List,VC),
  get_next_rule_number(M,R),
  to_table(M,[Head],TabDir,HeadList),
  HeadList = [H1],
  add_bdd_arg(H1,Env,BDDH,M,Head1),
  Clause = (Head1:-(Body1,get_dec_var_n(M,Env,R,VC,2,V),equalityc(Env,V,0,B),andc(Env,BDDAnd,B,BDDH))).

% decision facts (must be ground)
pita_expansion(Head,[Clause,rule_by_num(R,[H],[],VC),TabDir]) :-
  prolog_load_context(module, M),
  pita_input_mod(M),
  M:pita_on,
  (Head \= ((pita_expansion(_,_)) :- _ )),
  (Head = ((?) :: H) ; Head = decision(H)),
  ( ground(H) -> true ; throw(error("Expected a grounded decision fact"))),!,
  term_variables([Head],VC),
  get_next_rule_number(M,R),
  to_table(M,[Head],TabDir,HeadList),
  HeadList = [H1],
  add_bdd_arg(H1,Env,BDD,M,Head1),
  Clause = (Head1:-(get_dec_var_n(M,Env,R,VC,2,V),equalityc(Env,V,0,BDD))).

% utility rules
pita_expansion(Head:-Body,[Clause,rule_by_num(R,[Head],[H|BodyList],VC),TabDir]) :-
  prolog_load_context(module, M),
  pita_input_mod(M),
  M:pita_on,
  ((Head:- Body) \= ((pita_expansion(_,_)) :- _ )),
  (Head = utility(H,_)),(H \= (\+ _)),!, % positive utility literal
  list2and(BodyList, Body),
  process_body(BodyList,BDD,BDDAnd,[],_Vars,BodyList1,Env,M),
  append([onec(Env,BDD)],BodyList1,BodyList2),
  list2and(BodyList2,Body1),
  append([Head],BodyList,List),
  term_variables(List,VC),
  get_next_rule_number(M,R),
  to_table(M,[Head],TabDir,HeadList),
  HeadList = [H1],
  add_bdd_arg(H1,Env,BDD1,M,Head1),
  add_bdd_arg(H,Env,BDD2,M,Body2),
  Clause = (Head1:-(Body1,Body2,andc(Env,BDDAnd,BDD2,BDD1))).

pita_expansion(Head:-Body,[Clause,rule_by_num(R,[Head],[H|BodyList],VC),TabDir]) :-
  prolog_load_context(module, M),
  pita_input_mod(M),
  M:pita_on,
  ((Head:- Body) \= ((pita_expansion(_,_)) :- _ )),
  (Head = utility(H,_)),(H = (\+ HP)),!, % negative utility literal
  list2and(BodyList, Body),
  process_body(BodyList,BDD,BDDAnd,[],_Vars,BodyList1,Env,M),
  append([onec(Env,BDD)],BodyList1,BodyList2),
  list2and(BodyList2,Body1),
  append([Head],BodyList,List),
  term_variables(List,VC),
  get_next_rule_number(M,R),
  to_table(M,[Head],TabDir,HeadList),
  HeadList = [H1],
  add_bdd_arg(H1,Env,BDD1,M,Head1),
  add_bdd_arg(HP,Env,BDDH,M,Body2),
  Clause = (Head1:-(Body1,Body2,bdd_notc(Env,BDDH,BDDN),andc(Env,BDDAnd,BDDN,BDD1))).

% utility facts
pita_expansion(Head,[Clause,rule_by_num(R,[Head],[H],VC),TabDir]) :-
  prolog_load_context(module, M),
  pita_input_mod(M),
  M:pita_on,
  (Head \= ((pita_expansion(_,_)) :- _ )),
  (Head = utility(H,_)),(H \= (\+ _)),!, % positive utility literal
  term_variables([Head],VC),
  get_next_rule_number(M,R),
  to_table(M,[Head],TabDir,HeadList),
  HeadList = [H1],
  add_bdd_arg(H1,Env,BDD,M,Head1),
  add_bdd_arg(H,Env,BDD,M,Body1),
  Clause = (Head1:-(Body1)).

pita_expansion(Head,[Clause,rule_by_num(R,[Head],[H],VC),TabDir]) :-
  prolog_load_context(module, M),
  pita_input_mod(M),
  M:pita_on,
  (Head \= ((pita_expansion(_,_)) :- _ )),
  (Head = utility(H,_)),(H = (\+ HP)),!, % negative utility literal
  term_variables([Head],VC),
  get_next_rule_number(M,R),
  to_table(M,[Head],TabDir,HeadList),
  HeadList = [H1],
  add_bdd_arg(H1,Env,BDD,M,Head1),
  add_bdd_arg(HP,Env,BDDH,M,Body1),
  Clause = (Head1:-(Body1,bdd_notc(Env,BDDH,BDD))).

pita_expansion(Head:-Body,[rule_by_num(R,HeadList,BodyList,VC1)|Clauses]) :-
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
% disjunctive clause with ground uniform distr with depth bound
  M:local_pita_setting(depth_bound,true),
  (Head \= ((pita_expansion(_,_)) :- _ )),
  Head = (_:P),
  nonvar(P),
  Head=(H:uniform(Var,D0)),
  ground(D0),!,
  length(D0,Len),
  Prob is 1.0/Len,
  term_variables([H],VH),
  delete_equal(VH,Var,VH1),
  maplist(gen_head(H,Prob,VH1,Var),D0,HeadList),
  get_next_rule_number(M,R),
  get_probs(HeadList,Probs), %**** test single_var
  list2and(BodyList, Body),
  process_body_db(BodyList,BDD,BDDAnd,DB,[],_Vars,BodyList1,Env,M),
  append([onec(Env,BDD)],BodyList1,BodyList2),
  list2and(BodyList2,Body1),
  append(HeadList,BodyList,List),
  term_variables(List,VC),
  (M:local_pita_setting(single_var,true)->
    VC1 = []
  ;
    VC1 = VC
  ),
  to_table(M,HeadList,TabDir,HeadList1),
  generate_rules_db(HeadList1,Env,Body1,VC1,R,Probs,DB,BDDAnd,0,Clauses0,M),
  append(TabDir,Clauses0,Clauses).

pita_expansion(Head:-Body,Clauses) :-
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
% disjunctive clause with nonground uniform distr with depth bound
  M:local_pita_setting(depth_bound,true),
  (Head \= ((pita_expansion(_,_)) :- _ )),
  Head = (_:P),
  nonvar(P),
  Head=(H:uniform(Var,D0)),!,
  get_next_rule_number(M,R),
  list2and(BodyList, Body),
  process_body_db(BodyList,BDD,BDDAnd,DB,[],_Vars,BodyList1,Env,M),
  append([onec(Env,BDD)],BodyList1,BodyList2),
  list2and(BodyList2,Body1),
  term_variables((Head:-Body),VC),
  delete_equal(VC,Var,VC0),
  (M:local_pita_setting(single_var,true)->
    VC1 = []
  ;
    VC1 = VC0
  ),
  add_bdd_arg_db(H,Env,BDDH,DBH,M,Head1),
  Clause=(Head1:-(
    DBH>=1,
    DB is DBH-1,
    Body1,
    length(D0,Len),
    Prob is 1.0/Len,
    length(Probs,Len),
    maplist(=(Prob),Probs),
    nth0(N,D0,Var),
    get_var_n(M,Env,R,VC1,Probs,V),
    equalityc(Env,V,N,BDD1),
    andc(Env,BDDAnd,BDD1,BDDH))),
  to_table(M,[Head],TabDir,_),
  append(TabDir,[Clause],Clauses).

pita_expansion(Head:-Body,[rule_by_num(R,HeadList,BodyList,VC1)|Clauses]) :-
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
% disjunctive clause with ground uniform distr without depth bound
  (Head \= ((pita_expansion(_,_)) :- _ )),
  Head = (_:P),
  nonvar(P),
  Head=(H:uniform(Var,D0)),
  ground(D0),!,
  length(D0,Len),
  Prob is 1.0/Len,
  term_variables([H],VH),
  delete_equal(VH,Var,VH1),
  maplist(gen_head(H,Prob,VH1,Var),D0,HeadList),
  get_next_rule_number(M,R),
  get_probs(HeadList,Probs), %**** test single_var
  list2and(BodyList, Body),
  process_body(BodyList,BDD,BDDAnd,[],_Vars,BodyList1,Env,M),
  append([onec(Env,BDD)],BodyList1,BodyList2),
  list2and(BodyList2,Body1),
  append(HeadList,BodyList,List),
  term_variables(List,VC),
  (M:local_pita_setting(single_var,true)->
    VC1 = []
  ;
    VC1 = VC
  ),
  to_table(M,HeadList,TabDir,HeadList1),
  generate_rules(HeadList1,Env,Body1,VC1,R,Probs,BDDAnd,0,Clauses0,M),
  append(TabDir,Clauses0,Clauses).

pita_expansion(Head:-Body,Clauses) :-
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
% disjunctive clause with nonground uniform distr without depth bound
  (Head \= ((pita_expansion(_,_)) :- _ )),
  Head = (_:P),
  nonvar(P),
  Head=(H:uniform(Var,D0)),!,
  get_next_rule_number(M,R),
  list2and(BodyList, Body),
  process_body(BodyList,BDD,BDDAnd,[],_Vars,BodyList1,Env,M),
  append([onec(Env,BDD)],BodyList1,BodyList2),
  list2and(BodyList2,Body1),
  term_variables((Head:-Body),VC),
  delete_equal(VC,Var,VC0),
  (M:local_pita_setting(single_var,true)->
    VC1 = []
  ;
    VC1 = VC0
  ),
  add_bdd_arg(H,Env,BDDH,M,Head1),
  Clause=(Head1:-(
    Body1,
    length(D0,Len),
    Prob is 1.0/Len,
    length(Probs,Len),
    maplist(=(Prob),Probs),
    nth0(N,D0,Var),
    get_var_n(M,Env,R,VC1,Probs,V),
    equalityc(Env,V,N,BDD1),
    andc(Env,BDDAnd,BDD1,BDDH))),
  to_table(M,[Head],TabDir,_),
  append(TabDir,[Clause],Clauses).

pita_expansion(Head:- Body,Clauses) :-
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
% disjunctive rule with discrete head and depth bound
  M:local_pita_setting(depth_bound,true),
  (Head \= ((pita_expansion(_,_)) :- _ )),
  Head = (_:P),
  nonvar(P),
  (Head=(H:discrete(Var,D));Head=(H:finite(Var,D))),!,
  term_variables((Head:-Body),VC),
  delete_equal(VC,Var,VC0),
  get_next_rule_number(M,R),
  add_bdd_arg_db(H,Env,BDDH,DBH,M,Head1),
  list2and(BodyList, Body),
  process_body_db(BodyList,BDD,BDDAnd,DBH,[],_Vars,BodyList1,Env,M),
  append([onec(Env,BDD)],BodyList1,BodyList2),
  list2and(BodyList2,Body1),  
  (M:local_pita_setting(single_var,true)->
    VC1 = []
  ;
    VC1 = VC0
  ),
  Clause=(Head1:-(
    Body1,
    get_probs(D,Probs),
    nth0(N,D,Var:_),
    get_var_n(M,Env,R,VC1,Probs,V),
    equalityc(Env,V,N,BDD1),
    andc(Env,BDDAnd,BDD1,BDDH))),
  to_table(M,[Head],TabDir,_),
  append(TabDir,[Clause],Clauses).

pita_expansion(Head:- Body,Clauses) :-
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
% disjunctive rule with discrete head without depth bound
  (Head \= ((pita_expansion(_,_)) :- _ )),
  Head = (_:P),
  nonvar(P),
  (Head=(H:discrete(Var,D));Head=(H:finite(Var,D))),!,
  term_variables((Head:-Body),VC),
  delete_equal(VC,Var,VC0),
  get_next_rule_number(M,R),
  add_bdd_arg(H,Env,BDDH,M,Head1),
  list2and(BodyList, Body),
  process_body(BodyList,BDD,BDDAnd,[],_Vars,BodyList1,Env,M),
  append([onec(Env,BDD)],BodyList1,BodyList2),
  list2and(BodyList2,Body1),  
  (M:local_pita_setting(single_var,true)->
    VC1 = []
  ;
    VC1 = VC0
  ),
  Clause=(Head1:-(
    Body1,
    get_probs(D,Probs),
    nth0(N,D,Var:_),
    get_var_n(M,Env,R,VC1,Probs,V),
    equalityc(Env,V,N,BDD1),
    andc(Env,BDDAnd,BDD1,BDDH))),
  to_table(M,[Head],TabDir,_),
  append(TabDir,[Clause],Clauses).

pita_expansion((Head :- Body),
  [rule_by_num(R,HeadList,BodyList,VC1)|Clauses]):-
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
  M:local_pita_setting(depth_bound,true),
% disjunctive clause with more than one head atom and depth bound
  Head = (_;_), !,
  list2or(HeadListOr, Head),
  process_head(HeadListOr, HeadList),
  list2and(BodyList, Body),
  process_body_db(BodyList,BDD,BDDAnd, DB,[],_Vars,BodyList1,Env,M),
  append([onec(Env,BDD)],BodyList1,BodyList2),
  list2and(BodyList2,Body1),
  append(HeadList,BodyList,List),
  term_variables(List,VC),
  get_next_rule_number(M,R),
  get_probs(HeadList,Probs),
  (M:local_pita_setting(single_var,true)->
    VC1 = []
  ;
    VC1 = VC
  ),
  to_table(M,HeadList,TabDir,HeadList1),
  generate_rules_db(HeadList1,Env,Body1,VC1,R,Probs,DB,BDDAnd,0,Clauses0,M),
  append(TabDir,Clauses0,Clauses).


pita_expansion((Head :- Body),
  [rule_by_num(R,HeadList,BodyList,VC1)|Clauses]):-
	  %trace,
    ((Head:- Body) \= ((pita_expansion(_,_)) :- _ )),
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
% disjunctive clause with more than one head atom without depth bound
  Head = (_;_), !,
  list2or(HeadListOr, Head),
  process_head(HeadListOr, HeadList),
  list2and(BodyList, Body),
  process_body(BodyList,BDD,BDDAnd,[],_Vars,BodyList1,Env,M),
  append([onec(Env,BDD)],BodyList1,BodyList2),
  list2and(BodyList2,Body1),
  append(HeadList,BodyList,List),
  term_variables(List,VC),
  get_next_rule_number(M,R),
  get_probs(HeadList,Probs),
  (M:local_pita_setting(single_var,true)->
    VC1 = []
  ;
    VC1 = VC
  ),
  to_table(M,HeadList,TabDir,HeadList1),
  generate_rules(HeadList1,Env,Body1,VC1,R,Probs,BDDAnd,0,Clauses0,M),
  append(TabDir,Clauses0,Clauses).



pita_expansion((Head :- Body), []) :-
% disjunctive clause with a single head atom with prob. 0 without depth bound
% the rule is not loaded into the theory and is not counted in NR
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
  ((Head:-Body) \= ((pita_expansion(_,_) ):- _ )),
  (Head = (_:P);Head=(P::_)),
  ground(P),
  P=:=0.0, !.

pita_expansion((Head :- Body), Clauses) :-
% disjunctive clause with a single head atom and depth bound
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
  M:local_pita_setting(depth_bound,true),
  ((Head:-Body) \= ((pita_expansion(_,_) ):- _ )),
  list2or(HeadListOr, Head),
  process_head(HeadListOr, HeadList),
  HeadList=[_H:_],!,
  list2and(BodyList, Body),
  process_body_db(BodyList,BDD,BDDAnd,DB,[],_Vars,BodyList2,Env,M),
  append([onec(Env,BDD)],BodyList2,BodyList3),
  list2and([DBH>=1,DB is DBH -1|BodyList3],Body1),
  to_table(M,HeadList,TabDir,[H1:_]),
  add_bdd_arg_db(H1,Env,BDDAnd,DBH,M,Head1),
  append(TabDir,[(Head1 :- Body1)],Clauses).

pita_expansion((Head :- Body), Clauses) :-
% disjunctive clause with a single head atom without depth_bound with prob =1
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
  ((Head:-Body) \= ((pita_expansion(_,_) ):- _ )),
  list2or(HeadListOr, Head),
  process_head(HeadListOr, HeadList),
  HeadList=[_H:P|_],P =:= 1.0,!,
  list2and(BodyList, Body),
  process_body(BodyList,BDD,BDDAnd,[],_Vars,BodyList2,Env,M),
  append([onec(Env,BDD)],BodyList2,BodyList3),
  list2and(BodyList3,Body1),
  to_table(M,HeadList,TabDir,[H1:_]),
  add_bdd_arg(H1,Env,BDDAnd,M,Head1),
  append(TabDir,[(Head1 :- Body1)],Clauses).

pita_expansion((Head :- Body), Clauses) :-
% disjunctive clause with a single head atom and depth bound, with prob. different from 1
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
  M:local_pita_setting(depth_bound,true),
  ((Head:-Body) \= ((pita_expansion(_,_) ):- _ )),
  (Head = (_H:_);Head=(_::_H)), !,
  list2or(HeadListOr, Head),
  process_head(HeadListOr, HeadList),
  list2and(BodyList, Body),
  process_body_db(BodyList,BDD,BDDAnd,DB,[],_Vars,BodyList2,Env,M),
  append([onec(Env,BDD)],BodyList2,BodyList3),
  list2and(BodyList3,Body2),
  append(HeadList,BodyList,List),
  term_variables(List,VC),
  get_next_rule_number(M,R),
  get_probs(HeadList,Probs),%***test single_var
  (M:local_pita_setting(single_var,true)->
    VC1 = []
  ;
    VC1 = VC
  ),
  to_table(M,HeadList,TabDir,[H1:_]),
  generate_clause_db(H1,Env,Body2,VC1,R,Probs,DB,BDDAnd,0,Clauses0,M),
  append(TabDir,[Clauses0],Clauses).

pita_expansion((Head :- Body), [rule_by_num(R,HeadList,BodyList,VC1)|Clauses]) :-
% disjunctive clause with a single head atom without depth bound, with prob. different from 1
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
  ((Head:-Body) \= ((pita_expansion(_,_) ):- _ )),
  (Head = (_H:_);Head = (_::_H)), !,
  list2or(HeadListOr, Head),
  process_head(HeadListOr, HeadList),
  list2and(BodyList, Body),
  process_body(BodyList,BDD,BDDAnd,[],_Vars,BodyList2,Env,M),
  append([onec(Env,BDD)],BodyList2,BodyList3),
  list2and(BodyList3,Body2),
  append(HeadList,BodyList,List),
  term_variables(List,VC),
  get_next_rule_number(M,R),
  get_probs(HeadList,Probs),%***test single_vars
  (M:local_pita_setting(single_var,true)->
    VC1 = []
  ;
    VC1 = VC
  ),
  to_table(M,HeadList,TabDir,[H1:_]),
  generate_clause(H1,Env,Body2,VC1,R,Probs,BDDAnd,0,Clauses0,M),
  append(TabDir,[Clauses0],Clauses).

/*pita_expansion((Head :- Body),Clauses) :-
% definite clause for db facts
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
  ((Head:-Body) \= ((pita_expansion(_,_)) :- _ )),
  Head=db(Head1),!,
  Clauses=(Head1 :- Body).
*/
pita_expansion((Head :- Body),Clauses) :-
% definite clause with depth bound
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
  M:local_pita_setting(depth_bound,true),
  ((Head:-Body) \= ((pita_expansion(_,_)) :- _ )),!,
  list2and(BodyList, Body),
  process_body_db(BodyList,BDD,BDDAnd,DB,[],_Vars,BodyList2,Env,M),
  append([onec(Env,BDD)],BodyList2,BodyList3),
  list2and([DBH>=1,DB is DBH-1|BodyList3],Body1),
  to_table(M,[Head:_],TabDir,[Head1:_]),
  add_bdd_arg_db(Head1,Env,BDDAnd,DBH,M,Head2),
  append(TabDir,[(Head2 :- Body1)],Clauses).

pita_expansion((Head :- Body),Clauses) :-
% definite clause without depth bound
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
  ((Head:-Body) \= ((pita_expansion(_,_)) :- _ )),!,
  list2and(BodyList, Body),
  process_body(BodyList,BDD,BDDAnd,[],_Vars,BodyList2,Env,M),
  append([onec(Env,BDD)],BodyList2,BodyList3),
  list2and(BodyList3,Body2),
  to_table(M,[Head:_],TabDir,[Head1:_]),
  add_bdd_arg(Head1,Env,BDDAnd,M,Head2),
  append(TabDir,[(Head2 :- Body2)],Clauses).

pita_expansion(Head,
  [rule_by_num(R,HeadList,[],VC1)|Clauses]) :-
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
  M:local_pita_setting(depth_bound,true),
% disjunctive fact with more than one head atom and depth bound
  Head=(_;_), !,
  list2or(HeadListOr, Head),
  process_head(HeadListOr, HeadList),
  term_variables(HeadList,VC),
  get_next_rule_number(M,R),
  get_probs(HeadList,Probs),
  (M:local_pita_setting(single_var,true)->
    VC1 = []
  ;
    VC1 = VC
  ),
  to_table(M,HeadList,TabDir,HeadList1),
  generate_rules_fact_db(HeadList1,_Env,VC1,R,Probs,0,Clauses0,M),
  append(TabDir,Clauses0,Clauses).

pita_expansion(Head,[rule_by_num(R,HeadList,[],VC1)|Clauses]) :-
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
% disjunctive fact with more than one head atom without depth bound
  Head=(_;_), !,
  list2or(HeadListOr, Head),
  process_head(HeadListOr, HeadList),
  term_variables(HeadList,VC),
  get_next_rule_number(M,R),
  get_probs(HeadList,Probs), %**** test single_var
  (M:local_pita_setting(single_var,true)->
    VC1 = []
  ;
    VC1 = VC
  ),
  to_table(M,HeadList,TabDir,HeadList1),
  generate_rules_fact(HeadList1,_Env,VC1,R,Probs,0,Clauses0,M),
  append(TabDir,Clauses0,Clauses).

pita_expansion(Head,[rule_by_num(R,HeadList,[],VC1)|Clauses]) :-
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
% disjunctive clause with ground uniform distr with depth bound
  M:local_pita_setting(depth_bound,true),
  (Head \= ((pita_expansion(_,_)) :- _ )),
  Head = (_:P),
  nonvar(P),
  Head=(H:uniform(Var,D0)),
  ground(D0),!,
  length(D0,Len),
  Prob is 1.0/Len,
  term_variables([H],VH),
  delete_equal(VH,Var,VH1),
  maplist(gen_head(H,Prob,VH1,Var),D0,HeadList),
  get_next_rule_number(M,R),
  get_probs(HeadList,Probs), %**** test single_var
  term_variables(Head,VC0),
  delete_equal(VC0,Var,VC),
  (M:local_pita_setting(single_var,true)->
    VC1 = []
  ;
    VC1 = VC
  ),
  to_table(M,HeadList,TabDir,HeadList1),
  generate_rules_fact_db(HeadList1,_Env,VC1,R,Probs,0,Clauses0,M),
  append(TabDir,Clauses0,Clauses).

pita_expansion(Head,Clauses) :-
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
% disjunctive clause with nonground uniform distr with depth bound
  M:local_pita_setting(depth_bound,true),
  (Head \= ((pita_expansion(_,_)) :- _ )),
  Head = (_:P),
  nonvar(P),
  Head=(H:uniform(Var,D0)),!,
  get_next_rule_number(M,R),
  term_variables(Head,VC),
  delete_equal(VC,Var,VC0),
  (M:local_pita_setting(single_var,true)->
    VC1 = []
  ;
    VC1 = VC0
  ),
  add_bdd_arg_db(H,Env,BDDH,_,M,Head1),
  Clause=(Head1:-(
    length(D0,Len),
    Prob is 1.0/Len,
    length(Probs,Len),
    maplist(=(Prob),Probs),
    nth0(N,D0,Var),
    get_var_n(M,Env,R,VC1,Probs,V),
    equalityc(Env,V,N,BDDH))),
  to_table(M,[Head],TabDir,_),
  append(TabDir,[Clause],Clauses).

pita_expansion(Head,[rule_by_num(R,HeadList,[],VC1)|Clauses]) :-
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
% disjunctive clause with ground uniform distr without depth bound
  (Head \= ((pita_expansion(_,_)) :- _ )),
  Head = (_:P),
  nonvar(P),
  Head=(H:uniform(Var,D0)),
  ground(D0),!,
  length(D0,Len),
  Prob is 1.0/Len,
  term_variables(Head,VC0),
  delete_equal(VC0,Var,VC),
  maplist(gen_head(H,Prob,VC,Var),D0,HeadList),
  get_next_rule_number(M,R),
  get_probs(HeadList,Probs), %**** test single_var
  (M:local_pita_setting(single_var,true)->
    VC1 = []
  ;
    VC1 = VC
  ),
  to_table(M,HeadList,TabDir,HeadList1),
  generate_rules_fact(HeadList1,_Env,VC1,R,Probs,0,Clauses0,M),
  append(TabDir,Clauses0,Clauses).

pita_expansion(Head,Clauses) :-
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
% disjunctive clause with nonground uniform distr without depth bound
  (Head \= ((pita_expansion(_,_)) :- _ )),
  Head = (_:P),
  nonvar(P),
  Head=(H:uniform(Var,D0)),!,
  get_next_rule_number(M,R),
  term_variables(Head,VC),
  delete_equal(VC,Var,VC0),
  (M:local_pita_setting(single_var,true)->
    VC1 = []
  ;
    VC1 = VC0
  ),
  add_bdd_arg(H,Env,BDDH,M,Head1),
  Clause=(Head1:-(
    length(D0,Len),
    Prob is 1.0/Len,
    length(Probs,Len),
    maplist(=(Prob),Probs),
    nth0(N,D0,Var),
    get_var_n(M,Env,R,VC1,Probs,V),
    equalityc(Env,V,N,BDDH))),
  to_table(M,[Head],TabDir,_),
  append(TabDir,[Clause],Clauses).

pita_expansion(Head,Clauses) :-
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
% disjunctive fact with discrete distribution
  (Head \= ((pita_expansion(_,_)) :- _ )),
  Head = (_:P),
  nonvar(P),
  (Head=(H:discrete(Var,D));Head=(H:finite(Var,D))),!,
  term_variables([H],VC),
  get_next_rule_number(M,R),
  add_bdd_arg(H,Env,BDD,M,Head1),
  (M:local_pita_setting(single_var,true)->
    Clause=(Head1:-(
      get_probs(D,Probs),
      nth0(N,D,Var:_),
      get_var_n(M,Env,R,[],Probs,V),
      equalityc(Env,V,N,BDD)))
  ;
    Clause=(Head1:-(
      get_probs(D,Probs),
      nth0(N,D,Var:_),
      get_var_n(M,Env,R,VC,Probs,V),
      equalityc(Env,V,N,BDD)))
    ),
  to_table(M,[Head],TabDir,_),
  append(TabDir,[Clause],Clauses).


pita_expansion(Head,[]) :-
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
% disjunctive fact with a single head atom with prob. 0
  (Head \= ((pita_expansion(_,_)) :- _ )),
  (Head = (_:P); Head = (P::_)),
  ground(P),
  P=:=0.0, !.

pita_expansion(Head,Clauses) :-
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
  M:local_pita_setting(depth_bound,true),
% disjunctive fact with a single head atom with prob. 1 and depth bound
  (Head \= ((pita_expansion(_,_)) :- _ )),
  (Head = (_H:P); Head = (P::_H)),
  ground(P),
  P=:=1.0, !,
  list2and([onec(Env,BDD)],Body1),
  to_table(M,[Head:_],TabDir,[H1:_]),
  add_bdd_arg_db(H1,Env,BDD,_DB,M,Head1),
  append(TabDir,[(Head1 :- Body1)],Clauses).

pita_expansion(Head,Clauses) :-
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
% disjunctive fact with a single head atom with prob. 1, without depth bound
  (Head \= ((pita_expansion(_,_)) :- _ )),
  (Head = (_H:P);Head =(P::_H)),
  ground(P),
  P=:=1.0, !,
  list2and([onec(Env,BDD)],Body1),
  to_table(M,[Head:_],TabDir,[H1:_]),
  add_bdd_arg(H1,Env,BDD,M,Head1),
  append(TabDir,[(Head1 :- Body1)],Clauses).

pita_expansion(Head,[rule_by_num(R,HeadList,[],VC1)|Clauses]) :-
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
  M:local_pita_setting(depth_bound,true),
% disjunctive fact with a single head atom and general prob. with depth bound
  (Head \= ((pita_expansion(_,_)) :- _ )),
  (Head=(_H:_);Head=(_::_H)), !,
  list2or(HeadListOr, Head),
  process_head(HeadListOr, HeadList),
  term_variables(HeadList,VC),
  get_next_rule_number(M,R),
  get_probs(HeadList,Probs),
  to_table(M,HeadList,TabDir,[H1:_]),
  add_bdd_arg_db(H1,Env,BDD,_DB,M,Head1),
  (M:local_pita_setting(single_var,true)->
    VC1 = []
  ;
    VC1 = VC
  ),
  Clauses0=[(Head1:-(get_var_n(M,Env,R,VC1,Probs,V),equalityc(Env,V,0,BDD)))],
  append(TabDir,Clauses0,Clauses).

pita_expansion(Head,[rule_by_num(R,HeadList,[],VC1)|Clauses]) :-
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
% disjunctive fact with a single head atom and general prob. without depth bound
  (Head \= ((pita_expansion(_,_)) :- _ )),
  (Head=(_H:_);Head=(_::_H)), !,
  list2or(HeadListOr, Head),
  process_head(HeadListOr, HeadList),
  term_variables(HeadList,VC),
  get_next_rule_number(M,R),
  get_probs(HeadList,Probs),
  to_table(M,HeadList,TabDir,[H1:_]),
  add_bdd_arg(H1,Env,BDD,M,Head1),%***test single_var
  (M:local_pita_setting(single_var,true)->
    VC1 = []
  ;
    VC1 = VC
  ),
  Clauses0=[(Head1:-(get_var_n(M,Env,R,VC1,Probs,V),equalityc(Env,V,0,BDD)))],
  append(TabDir,Clauses0,Clauses).

pita_expansion((:- set_sw(A,B)), []) :-!,
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
  set_sw(M:A,B).


pita_expansion(Head, Clauses) :-
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
  M:local_pita_setting(depth_bound,true),
% definite fact with depth bound
  (Head \= ((pita_expansion(_,_) ):- _ )),
  (Head\= end_of_file),!,
  to_table(M,[Head:_],TabDir,[Head1:_]),
  add_bdd_arg_db(Head1,Env,One,_DB,M,Head2),
  append(TabDir,[(Head2:-onec(Env,One))],Clauses).

pita_expansion(Head, Clauses) :-
  prolog_load_context(module, M),pita_input_mod(M),M:pita_on,
% definite fact without depth bound
  (Head \= ((pita_expansion(_,_) ):- _ )),
  (Head\= end_of_file),
  to_table(M,[Head:_],TabDir,[Head1:_]),
  add_bdd_arg(Head1,Env,One,M,Head2),
  append(TabDir,[(Head2:-onec(Env,One))],Clauses).


/**
 * begin_lpad_pred is det
 *
 * Initializes LPAD loading.
 */
begin_lpad_pred:-
  assert(pita_input_mod(user)),
  assert(user:pita_on).

/**
 * end_lpad_pred is det
 *
 * Terminates the cplint inference module.
 */
end_lpad_pred:-
  retractall(pita_input_mod(_)),
  retractall(user:pita_on).

list2or([],true):-!.

list2or([X],X):-
    X\=;(_,_),!.

list2or([H|T],(H ; Ta)):-!,
    list2or(T,Ta).


list2and([],true):-!.

list2and([X],X):-
    X\=(_,_),!.

list2and([H|T],(H,Ta)):-!,
    list2and(T,Ta).

transform(H,H1):-
  H=..[prob|Args],
  H1=..[prob_meta|Args].

builtin(average(_L,_Av)) :- !.
builtin(G) :-
  swi_builtin(G).


:- multifile sandbox:safe_meta/2.

sandbox:safe_meta(pita:s(_,_), []).
sandbox:safe_meta(pita:prob(_,_), []).
sandbox:safe_meta(pita:prob(_,_,_), []).
sandbox:safe_meta(pita:prob(_,_,_,_), []).
sandbox:safe_meta(pita:prob_meta(_,_), []).
sandbox:safe_meta(pita:prob_meta(_,_,_), []).
sandbox:safe_meta(pita:abd_prob(_,_,_), []).
sandbox:safe_meta(pita:bdd_dot_file(_,_,_), []).
sandbox:safe_meta(pita:bdd_dot_string(_,_,_), []).
sandbox:safe_meta(pita:dt_bdd_json_file(_), []).
sandbox:safe_meta(pita:abd_bdd_dot_string(_,_,_,_), []).
sandbox:safe_meta(pita:abd_bdd_dot_string(_,_,_,_,_,_), []).
sandbox:safe_meta(pita:map(_,_,_), []).
sandbox:safe_meta(pita:map_bdd_dot_string(_,_,_,_,_,_), []).
sandbox:safe_meta(pita:msw(_,_,_,_), []).
sandbox:safe_meta(pita:msw(_,_,_,_,_), []).
sandbox:safe_meta(pita:set_pita(_,_),[]).
sandbox:safe_meta(pita:setting_pita(_,_),[]).
sandbox:safe_meta(pita:dt_solve(_,_),[]).
sandbox:safe_meta(pita:dt_solve_sp(_,_),[]).




:- license(artisticv2).

:- thread_local pita_file/1.

user:term_expansion(:-pita, Clauses) :-!,
  prolog_load_context(source, Source),
  asserta(pita_file(Source)),
  prolog_load_context(module, M),
  retractall(M:local_pita_setting(_,_)),
  findall(local_pita_setting(P,V),default_setting_pita(P,V),L),
  assert_all(L,M,_),
  assert(pita_input_mod(M)),
  retractall(M:rule_n(_)),
  retractall(M:goal_n(_)),
  assert(M:rule_n(0)),
  assert(M:goal_n(0)),
  M:(dynamic v/3, av/3, query_rule/4, rule_by_num/4, dec/3,
    zero_clauses/1, pita_on/0, tabled/1, '$cons'/2),
  retractall(M:query_rule(_,_,_,_)),
  style_check(-discontiguous),
  process_body([\+ '$cons'],BDD,BDDAnd,[],_Vars,BodyList2,Env,M),
  append([onec(Env,BDD)],BodyList2,BodyList3),
  list2and(BodyList3,Body2),
  to_table(M,['$constraints':_],TabDir,[Head1:_]),
  to_table(M,['$cons':_],TabDirCons,_),
  add_bdd_arg(Head1,Env,BDDAnd,M,Head2),
  append([TabDir,TabDirCons,[(Head2 :- Body2)]],Clauses).

user:term_expansion(end_of_file, C) :-
  pita_file(Source),
  prolog_load_context(source, Source),
  retractall(pita_file(Source)),
  prolog_load_context(module, M),
  pita_input_mod(M),!,
  retractall(pita_input_mod(M)),
  findall(LZ,M:zero_clauses(LZ),L),
  retractall(M:zero_clauses(_)),
  retractall(M:tabled(_)),
  append(L,[(:- style_check(+discontiguous)),end_of_file],C).

user:term_expansion(In, Out) :-
   \+ current_prolog_flag(xref, true),
   pita_file(Source),
   prolog_load_context(source, Source),
   pita_expansion(In, Out).


