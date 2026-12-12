#include <stdio.h>
#include <stdlib.h>
#include <math.h>

#include "Expr.h"
#include "Random.h"

typedef enum {
    CONSTANT,
    VARIABLE,
    OPERATOR
} NodeType;

typedef union {
    double constant;
    const char* name;
} content_t;

struct Expr_t{ // Type Opaque
    NodeType type;    
    content_t c;
    // const: double
    // var: char*
    // operator: char*
    
    //Node Number (0 to exprSize(e) - 1)
    int number;
    
    //parent
    Expr* parent;
    
//  A leaf is a constant or a variable, 
//  an internal node is an operator 
  
    //childL
    Expr* left;
    //childR
    Expr* right;
    
};

// To be completed
Expr *exprConst(double value){
    Expr* e = (Expr*) malloc(sizeof(Expr));
    if(!e){
        fprintf(stderr, "exprConst: Unable to allocate memory\n");
        return NULL;
    }
    e->type = CONSTANT;
    e->c.constant = value;
    
    e->number = 0; // assign in Subtree
    e->parent = NULL;
    e->left = NULL;
    e->right = NULL;

    return e;
}

// top one makes node use a constant
// bot one makes node use a variable
// mutually exclusive

Expr *exprVar(const char *name){
    Expr* e = (Expr*) malloc(sizeof(Expr));
    if(!e){
        fprintf(stderr, "exprVar: Unable to allocate memory\n");
        return NULL;
    }
    e->type = VARIABLE;
    e->c.name = name;

    e->number = 0; // assign in Subtree
    e->parent = NULL;
    e->left = NULL;
    e->right = NULL;
    
    return e;
}

Expr *exprOp(const char *op, Expr *left, Expr *right){
    if(!opExists(op)) return NULL;

    Expr* e = (Expr*) malloc(sizeof(Expr));
    if(!e){
        fprintf(stderr, "exprOp: Unable to allocate memory\n");
        return NULL;
    }
    e->type = OPERATOR;
    e->c.name = op;

    e->number = left->number + 1;
    e->parent = NULL;
    e->left = left;
    e->left->parent = e;
    e->right = NULL;
    
    if(opArity(op) == 2){
        e->right = right;
        e->right->parent = e;
    }

    return e;
}

void exprFree(Expr *e){
    if(e){
        exprFree(e->left);
        exprFree(e->right);
        free(e);
    }
    //one malloc, one free
}

// copies nodes contents withouth links;
static Expr* Copy(Expr* e){
    if(!e)  return NULL;
    Expr* copy = (Expr*) malloc(sizeof(Expr));
    if(!copy){
        fprintf(stderr, "Copy: Unable to allocate memory\n");
        return NULL;
    }

    copy->type = e->type;
    if(copy->type == CONSTANT)
            copy->c.constant = e->c.constant;
    else // OPERATOR or VARIABLE
        copy->c.name = e->c.name;

    copy->number = e->number;
    
    return copy;
}
// pastes links of a node;
static Expr* CopyRec(Expr *e, Expr *parent){
    if(!e)  return NULL;
    Expr* copy = Copy(e);
    copy->parent = parent;
    if(e->left){
        copy->left = CopyRec(e->left, copy);
        if(!copy->left)
            goto error;
    }
    if(e->right){
        copy->right = CopyRec(e->right, copy);
        if(!copy->right)
            goto error;
    }
    return copy;

error:
    free(copy);
    return NULL;    
}

Expr *exprCopy(Expr *e){
    // e is root
    Expr* copy = copyRec(e, e->parent);
    if(!copy){
        fprintf(stderr, "Copy: Unable to allocate memory\n");
        return NULL;
    }
    return copy;
}


// if you want we can parcours right side (left side otherwise)
// to get biggest number
// lwk might be more efficient;
int exprSize(Expr *e){
    if(!e) return 0;
    // the recursive algorithm requires the node to exist to be entered
    // we can only enter a NULL pointer if first call is a NULL

    if(e->right)
        return exprSize(e->right);

    if(e->left)
        return exprSize(e->left);
    
    // if no right go left
    // if no left return number
    // basically reverse prefix order
    
    // we start counting at 0 so off by 1
    return e->number + 1;
}

static int exprSizeSlow(Expr *e){
    if(!e)  return 0;
    // we can return 0
    // because in normal operation 
    // a node has to exist to be entered

    if(!e->left)    // left MUST exist before right 
        return 1; // leaf
    
    int size = exprSizeSlow(e->left);
    if(e->right) 
        size += exprSizeSlow(e->right);

    return size;

}

void exprPrint(Expr *e, FILE *fp){
    if (!e || !fp) return;

    switch(e->type){
        case OPERATOR:
            if(opArity(e->c.name)-1){ // arity 2
                fprintf(fp, "(");
                exprPrint(e->left, fp);
                fprintf(fp, "%s", e->c.name);           
                exprPrint(e->right, fp);
                fprintf(fp, ")");
            }
            else{ // arity 1 cause 1-1= 0
                fprintf(fp, "%s", e->c.name);           
                fprintf(fp, "(");
                exprPrint(e->left, fp);
                fprintf(fp, ")");
            }
            break;
        case VARIABLE:
                fprintf(fp, "%s", e->c.name);
            break;
        case CONSTANT:
            fprintf(fp, "%.2f", e->c.constant);
    }
}

double exprEval(Expr *e, Dict *values){
    if(!e) return 0.0;
    switch(e->type){
        case VARIABLE:
            return *(double*)dictSearch(values, e->c.name);

        case OPERATOR:
            return opApply(e->c.name, 
                    exprEval(e->left, values), exprEval(e->right, values)
                    );
            
        case CONSTANT:
            return e->c.constant;
        default:
            return 0.0;
    }
}

Expr *exprRandom(int maxDepth, char **varNames, int nbVars, char **ops, int nbOps){
    //max depth = chaine de op la plus grande
    // **varNames un tableau donnée de longeur nbVars (idem pr ops)
    
    if(maxDepth == 0)
        goto leaf;
    if(randUniform() < 0.3)
        goto leaf;
// else operator;
    char* chosenOP = ops[randInt(nbOps)];
    Expr* left = exprRandom(maxDepth - 1, varNames, nbVars, ops, nbOps);
    Expr* right = NULL;
    if(opArity(chosenOP) - 1){ // if arity 2
        right = exprRandom(maxDepth - 1, varNames, nbVars, ops, nbOps);
    } 

    Expr* e = exprOp(chosenOP, left, right);    
    return e;
leaf:
    if(randUniform() < 0.6)
        return exprVar(varNames[randInt(nbVars)]);
    //else constant
    if(randInt(2)) // 0 or 1
        int val = randInt(11) - 5; // integer from -5 to 5 included
        return exprConst(val);
    double value = randUniform()*5 - 5 // double in -5 to 5 excluded
    return exprConst(value);
}

// finds e with Node Number K
static Expr* findK(Expr* e, int k){
    if(!e || k < e->number) 
        return NULL;

    if(k == e->number)
        return e;
    if(e->right && k >= e->right->number)
        return findK(e->right, k);
    if(e->number != k)
        return findK(e->left, k);

    return NULL; // failsafe
}

static int AssignRec(Expr* e, int n){
    e->number = n;
    if(e->left)
        n = AssignRec(e->left, ++n);
    if(e->right)
        n = AssignRec(e->right, ++n);
    return n;
}
static void numberAssignment(Expr* e){
    if(!e) return;
    int size = 0;
    if(!e->parent)
        size = AssignRec(e, 0);
    else
        size = AssignRec(e, e->parent->number + 1);    
    
    // if this is the case then I goofed up
    if(size + 1 != exprSize(e)){
        puts("Bad Assignment\n");
        exit(EXIT_FAILURE);
    }   
    return;
}

Expr *exprSubtree(Expr *e, int k){
    if(!e)  return NULL;
    Expr* subRoot = findK(e, k);
    return CopyRec(subRoot, NULL);
}

Expr *exprReplace(Expr *e, int k, Expr *sub){
    if(!e)   return NULL;
    if(!sub) return e;   // nothing to change
    if(!k){              // everything to change
        exprFree(e);
        e = exprCopy(sub);
        goto end;
    }
    Expr* subRoot = findK(e, k);
    Expr* parent = subRoot->parent;
    if(subRoot == parent->left)
        parent->left = sub;
    else if(subRoot == parent->right)
        parent->right = sub;

end:        
    numberAssignment(e);
    exprFree(subRoot);
    return e; // root of tree    
}

void exprPerturbConstants(Expr *e, double sigma){
    if(!e) return;
    switch(e->type){
        case OPERATOR:
            exprPerturbConstants(e->left,  sigma);
            exprPerturbConstants(e->right, sigma);
            break;
        case CONSTANT:
            e->c.constant += sigma * randNormal();
        default:
            return;
    }
}

Expr *exprSimplify(Expr *e){
    if(!e)  return NULL;
    return e;
}
