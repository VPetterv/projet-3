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


static double srFitness(Expr *e, Dataset *ds, SRParams p){
    double MSE = srMSE(e, ds);
    double lambda = p.parsimony;
    int nbNodes = exprSize(e);
    int N = dsNbSamples(ds);
    
    double y_avg = 0.0;
    double Variance = 0.0;

    //find y_avg
    for(int i = 0; i < N; i++){
        y_avg += dsOutput(ds, i);
    }
    y_avg /= N;

    //find Variance
    for(int i = 0; i < N; i++){
        Variance += pow(dsOutput(ds, i) - y_avg, 2);
    }
    Variance /= N;
    if(!Variance) Variance = 1;

    return (MSE/Variance) + lambda * nbNodes;
}


int srTournament(double *fitness, int n, int k){
    //fitness: tableau de n individus et leurs fitness
    // où fitness[i] est le fitness de l'individu i.
    // k individus des n sont pris au hasard et celui avec
    // le fitness le plus petit est return

    double semi_finals[n];
    double aux_semi_finals[n];
    // pour un n suffisamment grand on peut ne plus
    // avoir de mémoire

    for(int i = 0; i < n; i++){      //making a copy of fitness
        semi_finals[i] = fitness[i];
        aux_semi_finals[i] = fitness[i];
    }
    
    for(int i = 0; i < n-k; i++){       //removing the indices that "lost" the tournament (the n-k indices)
        int index_lost = randInt(n - i);
        for(int j = 0, aux_j = 0; j < n-i; j++){
            if(j == index_lost)
                continue;
            semi_finals[aux_j++] = aux_semi_finals[j];
        }
        semi_finals[n-i] = 0;
        aux_semi_finals[n-i] =0;
    }                           //semi_finals comes out with the k winners

    double final = semi_finals[0];         //the finalist is the one with the smallest fitness score out of k
    int final_id = 0;

    for(int i = 1; i < k; i++){
        if(final > semi_finals[i]){
            final = semi_finals[i];
            final_id = i;
        }
    }
    return final_id; // retourne l'indice gagnant de fitness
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
    
    double r = randUniform(); // random number in [0,1[
    double cumulative = 0.0;

    for (int i = 0; i < n; i++) {
        cumulative += weights[i];
        if (r < cumulative) return i;
    }
    
    return n - 1;
}


Expr *srChild(Expr **pop, double *fitness, char **varNames, int nbVars,
              char **ops, int nbOps, SRParams *params){
    
    double coRate  = params->crossoverRate;
    double mutRate = params->mutationRate;
    int popSize = params->populationSize;

    int winningPop = srTournament(fitness, popSize, popSize);
    Expr* elite = pop[winningPop];
    // don't need to copy because we just use it as a template

    // fitness remove winningPop
    double amateurFitness[popSize - 1];
    for(int i = 0, i_copy = 0; i < popSize; i++){
        if(i == winningPop) continue;
        amateurFitness[i_copy++] = fitness[i];
    }


    Expr* Kinder = NULL;
    double Rate[] = {coRate, mutRate};
    switch(randOutcome(Rate, 2)){
        case 0:  // crossover
            int iPapa = srTournament(amateurFitness, popSize-1, randInt(popSize-2) + 1);
            if(iPapa < winningPop)
                Expr* Papa = pop[iPapa];
            else
                Expr* Papa = pop[iPapa - 1];
            Kinder =  srCrossover(elite, Papa);
            break; 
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
            fitness[i] = srFitness(population[i], ds, p);
            if(fitness[fittest] > fitness[i])
                fittest = i;
        }
        Expr** newGens = (Expr**) malloc(popSize*sizeof(Expr*));
        if(!newGens){
           fprintf(stderr, "srRun: Unable to allocate auxiliary memory\n");
            return NULL;
        }
        newGens[0] = exprCopy(population[fittest]);
        for(int nG = 1; nG < popSize; nG++)
            newGens[nG] = srChild(population, fitness, varNames, nbVars, ops, nbOps, &p);
        
        popFree(population, popSize);
        population = newGens;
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

