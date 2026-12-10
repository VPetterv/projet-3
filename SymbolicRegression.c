#include <stdio.h>
#include <stdlib.h>
#include <math.h>

#include "SymbolicRegression.h"
#include "Random.h"

// To be completed
SRParams srDefaultParams(void){

}

double srMSE(Expr *e, Dataset *ds){

}

int srTournament(double *fitness, int n, int k){

}

Expr *srCrossover(Expr *p1, Expr *p2){

}

Expr *srMutation(Expr *p, char **varNames, int nbVars, char **ops, int nbOps){
    
}

Expr *srPerturbation(Expr *p){

}

Expr **srInitPopulation(char **varNames, int nbVars, char **ops, int nbOps,
                        SRParams *params){

}

Expr *srChild(Expr **pop, double *fitness, char **varNames, int nbVars,
              char **ops, int nbOps, SRParams *params){

}

Expr *srRun(Dataset *ds, char **ops, int nbOps, SRParams p){

}

