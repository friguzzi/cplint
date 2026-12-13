:- use_module(library(pitaind)).

:- pitaind.
:- set_pitaind(or,exc).
:- begin_lpad.

type(x41,leaf).
distribution(x41, [0:0.8, 1:0.19999999999999996]).

type(x31,leaf).
distribution(x31, [0:0.25, 1:0.75]).

type(x21,leaf).
distribution(x21, [0:0.3, 1:0.7]).

type(x22,leaf).
distribution(x22, [0:0.2, 1:0.8]).

type(sA1,sum).
children(sA1, [x21:0.6,x22:0.4]).

type(x11,leaf).
distribution(x11, [0:0.4, 1:0.6]).

type(x12,leaf).
distribution(x12, [0:0.1, 1:0.9]).

type(sA2,sum).
children(sA2, [x11:0.4,x12:0.6]).

type(pA,product).
children(pA, [sA1, sA2]).

type(sB1,sum).
children(sB1, [x21:0.3,x22:0.7]).

type(sB2,sum).
children(sB2, [x11:0.4,x12:0.6]).

type(pB,product).
children(pB, [sB1, sB2]).

type(s12,sum).
children(s12, [pA:0.3,pB:0.7]).

type(pC,product).
children(pC, [x31, s12]).

type(x32,leaf).
distribution(x32, [0:0.6, 1:0.4]).

type(s21,sum).
children(s21, [pA:0.7,pB:0.3]).

type(pD,product).
children(pD, [x32, s21]).

type(s1,sum).
children(s1, [pC:0.25,pD:0.75]).

type(pE,product).
children(pE, [x41, s1]).

type(x42,leaf).
distribution(x42, [0:0.3, 1:0.7]).

type(s2,sum).
children(s2, [pC:0.05,pD:0.95]).

type(pF,product).
children(pF, [x42, s2]).

type(s,sum).
children(s, [pE:0.9,pF:0.1]).

leaf(X,Value):discrete(Value,D):-
  type(X,leaf),
  distribution(X,D).

node(X,[Value]):-
  leaf(X,Value).

node(X,Value):-
  type(X,product),
  children(X,Children),
  product_children(Children,Values),
  append(Values,Value).

product_children([],[]).
product_children([Child|Rest],[ChildValue|RestValues]):-
  node(Child,ChildValue),
  product_children(Rest,RestValues).

node(X,Value):-
  sum_child(X,Node),
  node(Node,Value).

sum_child(X,Value):discrete(Value,Children):-
  type(X,sum),
  children(X,Children).

:- end_lpad.
