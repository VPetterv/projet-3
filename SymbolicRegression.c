#include <stdio.h>
#include <stdlib.h>
#include <math.h>

#include "SymbolicRegression.h"
#include "Random.h"

SRParams srDefaultParams(void){
    SRParams params;

    params.populationSize = 1000;
    params.nbGenerations = 100;
    params.initialDepth = 4;
    params.maxSize = 40;
    params.tournamentSize = 5;
    params.crossoverRate = 0.7;
    params.mutationRate = 0.2;
    params.parsimony = 0.001;
    
    return params;
}

double srMSE(Expr *e, Dataset *ds){
    double mean = 0;
    int nbSamples = dsNbSamples(ds);
    for(int i = 0; i < nbSamples; i++){
        double diff = exprEval(e, dsInputs(ds, i)) - dsOutput(ds, i);
        diff *= diff;
        mean += diff;
    }
    return mean/nbSamples;
}


static double srFitness(Expr *e, Dataset *ds, double variance, SRParams p){
    double MSE = srMSE(e, ds);
    double lambda = p.parsimony;
    int nbNodes = exprSize(e);

    return (MSE/variance) + lambda * nbNodes;
}


int srTournament(double *fitness, int n, int k){
    //fitness: tableau de n individus et leurs fitness
    // où fitness[i] est le fitness de l'individu i.
    // k individus des n sont pris au hasard et celui avec
    // le fitness le plus petit est return

    int indices = (int) malloc(n*sizeof(int))
    for(int i = 0; i < n; i++)
        indices[i] = i;

    int winner = randInt(n);
    for(int i = 0; i < k; i++){     //selecting k indices
        int j = i + randInt(n - i);

        int temp = indices[i];      //swapping the random indices to place i in indices
        indices[i] = indices[j];    //to have the k first elements be the selected individuals
        indices[j] = temp;

        if(i == 0)
            winner = indices[i];
        else{
            if(fitness[indices[i]] < fitness[winner])
                winner = indices[i];
        }
    }
    free(indices);
    return winner;
}


Expr *srCrossover(Expr *p1, Expr *p2){
    int p1size = exprSize(p1);
    int p2size = exprSize(p2);

    // id number of subtree of 2 to copy over
    int k2 = randInt(p2size);
    // id number of subtree of 1 to override
    int k1 = randInt(p1size);

    Expr* p1copy  = exprSubtree(p1, 0);
    Expr* subp2   = exprSubtree(p2, k2);
          p1copy  = exprReplace(p1copy, k1, subp2);

    return p1copy;
}

Expr *srMutation(Expr *p, char **varNames, int nbVars, char **ops, int nbOps){
    if(!p) return NULL;
    Expr* newSub = exprRandom(2, varNames, nbVars, ops, nbOps);
    // NULL is also a mutation, yk? 

    int sizeP = exprSize(p);
    int kp = randInt(sizeP);
    Expr* pCopy = exprReplace(exprSubtree(p,0), kp, newSub);

    return pCopy;
}

Expr *srPerturbation(Expr *p){
/* Returns a copy of p in which a random value drawn from a normal
* distribution of mean 0 and standard deviation sigma is added to each
* constant, sigma being drawn at random among 1, 0.1, 0.01 and 0.001. */

    // copy of p
    Expr* pCopy  = exprSubtree(p, 0);  //-r: Could've used exprCopy(p)

    // random from 1 to 0.001
    double sigma = pow(10, -1*randInt(4)); // 10^0, 10^-1, 10^-2, 10^-3
    
    // standard deviation sigma is added to each constant
    exprPerturbConstants(pCopy, sigma);

    return pCopy;
}

Expr **srInitPopulation(char **varNames, int nbVars, char **ops, int nbOps,
                        SRParams *params){

    int popSize = params->populationSize;
    int pDepth = params->initialDepth;
    if(!pDepth) pDepth++;

    Expr **population = (Expr**) malloc(popSize*sizeof(Expr*));
    if(!population){
        fprintf(stderr, "srInitPopulation: Unable to allocate memory\n");
        return NULL;
    }
    
    for(int i = 0; i < popSize; i++){
        int iDepth = 1 + (i % pDepth);
        population[i] = exprRandom(iDepth, varNames, nbVars, ops, nbOps);
    }

    return population;

}

static void popFree(Expr** population, int popSize){
    if(!population) return;
    for(int i = 0; i < popSize; i++){
        exprFree(population[i]);
    }
    free(population);
}

// to be used in a switch 
static int randOutcome(double weights[],int n){
    // *weights: array of % probabilities of size n;
    // sum of weights <= 1
    
    double r = randUniform(); // random number in [0,1[
    double cumulative = 0.0;

    for (int i = 0; i < n; i++) {
        cumulative += weights[i];
        if (r < cumulative) return i;
    }
    
    return n;
}


Expr *srChild(Expr **pop, double *fitness, char **varNames, int nbVars,
              char **ops, int nbOps, SRParams *params){
    
    double coRate  = params->crossoverRate;
    double mutRate = params->mutationRate;
    int popSize = params->populationSize;
    int tSize = params->tournamentSize;

    int winningPop = srTournament(fitness, popSize, tSize);
    Expr* elite = pop[winningPop];
    // don't need to copy because we just use it as a template

    // fitness remove winningPop
    double amateurFitness[popSize - 1];
    for(int i = 0, i_copy = 0; i < popSize; i++){
        if(i == winningPop) continue;
        amateurFitness[i_copy++] = fitness[i];
    }


    Expr* Kinder = NULL;
    switch(randOutcome((double[]){coRate, mutRate}, 2)){
        case 0:{  // crossover
            int iPapa = srTournament(amateurFitness, popSize-1, tSize);
            if(iPapa >= winningPop) iPapa++;
            Expr* Papa = pop[iPapa];
            Kinder =  srCrossover(elite, Papa);
            break; }
        case 1:  // mutation
            Kinder = srMutation(elite, varNames, nbVars, ops, nbOps);
            break; 
        default: // perturb 
            Kinder = srPerturbation(elite);
            break;
    }
    if(!Kinder){
        return exprCopy(elite);
    }

    if(exprSize(Kinder) > params->maxSize){
        exprFree(Kinder);
        return exprCopy(elite);
    }
    return Kinder;
}

Expr *srRun(Dataset *ds, char **ops, int nbOps, SRParams p){
    char** varNames = dsInputNames(ds);
    int nbVars = dsNbInputs(ds);

    // variance
    int N = dsNbSamples(ds);
    
    double y_avg = 0.0;
    double var = 0.0;

    //find y_avg
    for(int i = 0; i < N; i++){
        y_avg += dsOutput(ds, i);
    }
    y_avg /= N;

    //find variance
    for(int i = 0; i < N; i++){
        double diff = dsOutput(ds, i) - y_avg;
        var += diff * diff;
    }
    var /= N;

    Expr** population = srInitPopulation(varNames, nbVars, ops, nbOps, &p);
    if (!population) {
        fprintf(stderr, "srRun: Population initialization failed\n");
        return NULL;
    }

    int popSize = p.populationSize;
    int G = p.nbGenerations;

    double fitness[popSize];
    int fittest = 0;
    for(int gNow = 0; gNow < G; gNow++){
        for(int i = 0; i < popSize; i++){           
            fitness[i] = srFitness(population[i], ds, var, p);
            if(fitness[fittest] > fitness[i])
                fittest = i;
        }
        Expr** newGens = (Expr**) malloc(popSize*sizeof(Expr*));
        if(!newGens){
           fprintf(stderr, "srRun: Unable to allocate auxiliary memory\n");
           popFree(population, popSize);
            return NULL;
        }
        newGens[0] = exprCopy(population[fittest]);
        for(int nG = 1; nG < popSize; nG++)
            newGens[nG] = srChild(population, fitness, varNames, nbVars, ops, nbOps, &p);
        
        popFree(population, popSize);
        population = newGens;
        fittest = 0;
    }
    // when gNow == G
    
    for(int i = 0; i < popSize; i++){           
        fitness[i] = srFitness(population[i], ds, p);
        if(fitness[fittest] > fitness[i])
            fittest = i;
    }

    Expr* bestBoy = exprCopy(population[fittest]);
    popFree(population, popSize);
    return bestBoy;

}

