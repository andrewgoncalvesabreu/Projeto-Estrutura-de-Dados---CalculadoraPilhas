#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include <ctype.h>
#include "expressao.h"

#ifndef M_PI
#define M_PI 3.14159265358979323846
#endif

/* ============================================================
   PILHA PARA VALORES (float)
   ============================================================ */
typedef struct PilhaFloat {
    float valor;
    struct PilhaFloat *prox;
} PilhaFloat;

void pushValor(PilhaFloat **topo, float v) {
    PilhaFloat *novo = malloc(sizeof(PilhaFloat));
    novo->valor = v;
    novo->prox  = *topo;
    *topo = novo;
}

float popValor(PilhaFloat **topo) {
    if (*topo == NULL) return NAN;

    PilhaFloat *temp = *topo;
    float v = temp->valor;
    *topo = temp->prox;
    free(temp);
    return v;
}

void limparPilhaFloat(PilhaFloat **topo) {
    while (*topo != NULL)
        popValor(topo);
}

/* ============================================================
   PILHA PARA EXPRESSÕES (strings)
   ============================================================ */
typedef struct PilhaExpr {
    char *expr;
    int precedencia;
    struct PilhaExpr *prox;
} PilhaExpr;

void pushExpr(PilhaExpr **topo, char *texto, int prec) {
    PilhaExpr *novo = malloc(sizeof(PilhaExpr));
    novo->expr = texto;
    novo->precedencia = prec;
    novo->prox = *topo;
    *topo = novo;
}

PilhaExpr* popExpr(PilhaExpr **topo) {
    if (*topo == NULL) return NULL;
    PilhaExpr *temp = *topo;
    *topo = temp->prox;
    return temp;
}

void limparPilhaExpr(PilhaExpr **topo) {
    while (*topo) {
        PilhaExpr *n = popExpr(topo);
        free(n->expr);
        free(n);
    }
}

/* ============================================================
   FUNÇÕES AUXILIARES
   ============================================================ */

int ehOperador(char c) {
    return (c=='+' || c=='-' || c=='*' || c=='/' || c=='%' || c=='^');
}

int ehFuncao(const char *s) {
    return (
        strcmp(s, "raiz")==0 ||
        strcmp(s, "log")==0  ||
        strcmp(s, "sen")==0  ||
        strcmp(s, "cos")==0  ||
        strcmp(s, "tg")==0
    );
}

int precedenciaOperador(char op) {
    if (op=='+' || op=='-') return 1;
    if (op=='*' || op=='/' || op=='%') return 2;
    if (op=='^') return 3;
    return 0;
}

/* ============================================================
   AVALIAR EXPRESSÃO PÓS-FIXA
   ============================================================ */

float getValorPosFixa(char *posfixa) {
    if (!posfixa) return NAN;

    PilhaFloat *pilha = NULL;
    char *copia = strdup(posfixa);
    char *token = strtok(copia, " ");

    while (token != NULL) {

        /* É um número ? */
        char *fim;
        double valor = strtod(token, &fim);

        if (fim != token && *fim == '\0') {
            pushValor(&pilha, (float)valor);
        }
        else if (strlen(token)==1 && ehOperador(token[0])) {
            /* operador binário */
            float b = popValor(&pilha);
            float a = popValor(&pilha);

            if (isnan(a) || isnan(b)) {
                free(copia);
                limparPilhaFloat(&pilha);
                return NAN;
            }

            float r = NAN;
            char op = token[0];

            switch(op) {
                case '+': r = a + b; break;
                case '-': r = a - b; break;
                case '*': r = a * b; break;
                case '/': if (b==0) r=NAN; else r = a / b; break;
                case '%': if (b==0) r=NAN; else r = fmod(a,b); break;
                case '^': r = pow(a,b); break;
            }

            pushValor(&pilha, r);
        }
        else if (ehFuncao(token)) {
            float a = popValor(&pilha);
            if (isnan(a)) {
                free(copia);
                limparPilhaFloat(&pilha);
                return NAN;
            }

            float r = NAN;

            if (strcmp(token,"raiz")==0) {
                if (a < 0) r = NAN;
                else r = sqrt(a);
            }
            else if (strcmp(token,"log")==0) {
                if (a <= 0) r = NAN;
                else r = log10(a);
            }
            else {
                float rad = a * (M_PI/180.0);
                if (strcmp(token,"sen")==0) r = sin(rad);
                if (strcmp(token,"cos")==0) r = cos(rad);
                if (strcmp(token,"tg")==0)  r = tan(rad);
            }

            pushValor(&pilha, r);
        }
        else {
            /* token inválido */
            free(copia);
            limparPilhaFloat(&pilha);
            return NAN;
        }

        token = strtok(NULL, " ");
    }

    float resultado = popValor(&pilha);
    limparPilhaFloat(&pilha);
    free(copia);
    return resultado;
}

/* ============================================================
   CONVERTER PÓS-FIXA → INFIXA
   ============================================================ */

char *getFormaInFixa(char *posfixa) {
    if (!posfixa) return NULL;

    PilhaExpr *pilha = NULL;
    char *copia = strdup(posfixa);
    char *token = strtok(copia, " ");

    while (token != NULL) {

        /* número */
        char *fim;
        strtod(token, &fim);

        if (fim != token && *fim=='\0') {
            char *num = strdup(token);
            pushExpr(&pilha, num, 4);
        }
        else if (ehFuncao(token)) {
            PilhaExpr *op1 = popExpr(&pilha);
            if (!op1) { free(copia); limparPilhaExpr(&pilha); return NULL; }

            size_t tam = strlen(token) + strlen(op1->expr) + 3;
            char *res = malloc(tam);
            sprintf(res, "%s(%s)", token, op1->expr);

            free(op1->expr);
            free(op1);

            pushExpr(&pilha, res, 4);
        }
        else if (strlen(token)==1 && ehOperador(token[0])) {
            char op = token[0];

            PilhaExpr *dir = popExpr(&pilha);
            PilhaExpr *esq = popExpr(&pilha);

            if (!esq || !dir) {
                if (esq) { free(esq->expr); free(esq); }
                if (dir) { free(dir->expr); free(dir); }
                free(copia); limparPilhaExpr(&pilha);
                return NULL;
            }

            int p = precedenciaOperador(op);

            int precisaParentesesEsq = (esq->precedencia < p);
            int precisaParentesesDir = (dir->precedencia < p);

            size_t tam = strlen(esq->expr) + strlen(dir->expr) + 5;
            char *res = malloc(tam);

            sprintf(res,
                "%s%c%s",
                precisaParentesesEsq ? (char[512]){sprintf((char[512]){0},"(%s)",esq->expr),0} : esq->expr,
                op,
                precisaParentesesDir ? (char[512]){sprintf((char[512]){0},"(%s)",dir->expr),0} : dir->expr
            );

            free(esq->expr); free(esq);
            free(dir->expr); free(dir);

            pushExpr(&pilha, strdup(res), p);
            free(res);
        }
        else {
            free(copia);
            limparPilhaExpr(&pilha);
            return NULL;
        }

        token = strtok(NULL, " ");
    }

    PilhaExpr *final = popExpr(&pilha);
    free(copia);

    if (!final || pilha != NULL) {
        if (final) { free(final->expr); free(final); }
        limparPilhaExpr(&pilha);
        return NULL;
    }

    char *resultado = final->expr;
    free(final);
    return resultado;
}

/* ============================================================
   CONVERTER INFIXA → PÓS-FIXA (Shunting Yard)
   ============================================================ */

char *getFormaPosFixa(char *infixa) {
    if (!infixa) return NULL;

    PilhaExpr *pilha = NULL; // Pilha para operadores e funções
    char *saida = calloc(1024, sizeof(char)); // Buffer de saída aumentado para segurança
    int pos = 0;
    int i = 0;

    while (infixa[i] != '\0') {
        char c = infixa[i];

        // 1. Ignorar espaços
        if (c == ' ') {
            i++;
            continue;
        }

        // 2. Se for Dígito ou Ponto (Número)
        if (isdigit(c) || c == '.') {
            while (isdigit(infixa[i]) || infixa[i] == '.') {
                saida[pos++] = infixa[i++];
            }
            saida[pos++] = ' '; // Adiciona espaço após o número
            continue; // Já incrementamos o i no loop interno
        }

        // 3. Se for Letra (Função: log, sen, cos...)
        else if (isalpha(c)) {
            char func[10];
            int k = 0;
            while (isalpha(infixa[i])) {
                func[k++] = infixa[i++];
            }
            func[k] = '\0';
            // Empilha a função com precedência alta (tratei como 5 para garantir)
            pushExpr(&pilha, strdup(func), 5);
            continue;
        }

        // 4. Abre Parênteses
        else if (c == '(') {
            char *p = malloc(2); p[0]='('; p[1]='\0';
            pushExpr(&pilha, p, 0); // Precedência 0 para não ser desempilhado por operadores
            i++;
        }

        // 5. Fecha Parênteses
        else if (c == ')') {
            // Desempilha até achar '('
            while (pilha != NULL && strcmp(pilha->expr, "(") != 0) {
                PilhaExpr *temp = popExpr(&pilha);
                int len = strlen(temp->expr);
                strcpy(&saida[pos], temp->expr);
                pos += len;
                saida[pos++] = ' ';
                free(temp->expr);
                free(temp);
            }
            
            // Remove o '(' da pilha
            if (pilha != NULL && strcmp(pilha->expr, "(") == 0) {
                PilhaExpr *abre = popExpr(&pilha);
                free(abre->expr);
                free(abre);
            }

            // Se houver uma função no topo logo após o parenteses (ex: sen( ... )), desempilha ela agora
            if (pilha != NULL && ehFuncao(pilha->expr)) {
                PilhaExpr *func = popExpr(&pilha);
                int len = strlen(func->expr);
                strcpy(&saida[pos], func->expr);
                pos += len;
                saida[pos++] = ' ';
                free(func->expr);
                free(func);
            }
            i++;
        }

        // 6. Operadores (+, -, *, /, ^)
        else if (ehOperador(c)) {
            int precCurr = precedenciaOperador(c);
            
            // Enquanto houver operadores na pilha com precedência MAIOR ou IGUAL
            // (Exceto se for '^' que é associativo à direita, mas simplifiquei aqui conforme padrão comum)
            while (pilha != NULL && pilha->precedencia >= precCurr) {
                PilhaExpr *temp = popExpr(&pilha);
                int len = strlen(temp->expr);
                strcpy(&saida[pos], temp->expr);
                pos += len;
                saida[pos++] = ' ';
                free(temp->expr);
                free(temp);
            }

            char *opStr = malloc(2);
            opStr[0] = c; opStr[1] = '\0';
            pushExpr(&pilha, opStr, precCurr);
            i++;
        }
        else {
            // Caractere inválido
            i++;
        }
    }

    // Desempilha o restante
    while (pilha != NULL) {
        PilhaExpr *temp = popExpr(&pilha);
        // Se sobrou parenteses, a expressão estava mal formada, mas vamos seguir
        if (strcmp(temp->expr, "(") != 0 && strcmp(temp->expr, ")") != 0) {
            int len = strlen(temp->expr);
            strcpy(&saida[pos], temp->expr);
            pos += len;
            saida[pos++] = ' ';
        }
        free(temp->expr);
        free(temp);
    }

    // Finaliza string
    if (pos > 0 && saida[pos-1] == ' ') pos--; // Remove último espaço
    saida[pos] = '\0';

    return saida;
}
