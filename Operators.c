#include <stdio.h>
#include <stdlib.h>
#include <math.h>

#include "Operators.h"
#include "Dict.h"

// Operator functions
    static double opPlus(double a, double b){
    return a+b;
    }
    static double opMinus(double a, double b){
        return a-b;
    }
    static double opMulti(double a, double b){
        return a*b;
    }
    static double opDiv(double a, double b){
        if(!b)
            return 1;
        return a/b;
    }
    static double opSin(double a, double b){
        (void) b;
        return sin(a);
    }
    static double opCos(double a, double b){
        (void) b;
        return cos(a);
    }
    static double opExp(double a, double b){
        (void) b;
        return exp(fmin(a,50));
    }
    static double opSqrt(double a, double b){
        (void) b;
        return sqrt(fabs(a));
}

typedef struct{
    int arity;
    double (*function)(double, double);
} op_t;

static Dict* opTable = (Dict*) NULL;


void opInit(void){
    opTable = dictCreate(8); //global dictionary

    opRegister("+", 2, opPlus);
    opRegister("-", 2, opMinus);
    opRegister("*", 2, opMulti);
    opRegister("/", 2, opDiv);
    opRegister("sin", 1, opSin);
    opRegister("cos", 1, opCos);
    opRegister("exp", 1, opExp);
    opRegister("sqrt", 1, opSqrt);
}

void opFree(void){
    dictFreeAll(opTable, free);
}

int opExists(const char *name){
    return dictContains(opTable, name);
}

int opArity(const char *name){
    op_t* AuPaire = dictSearch(opTable, name);
    return AuPaire->arity;
}

double opApply(const char *name, double a, double b){
    op_t* AuPaire = dictSearch(opTable, name);
    return AuPaire->function(a,b);
} 

void opRegister(const char *name, int arity, double (*eval)(double, double)){
    op_t* AuPaire = malloc(sizeof(op_t));
    
    AuPaire->arity = arity;
    AuPaire->function = eval;
    
    dictInsert(opTable, name, AuPaire);
}

