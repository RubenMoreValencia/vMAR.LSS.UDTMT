#include "vmar_lss_udtmt/udtmt.h"
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <stdint.h>
#include <stdio.h>

static const char *s(const char *p){return p?p:"";}
static int eq(const char *a,const char *b){return !strcmp(s(a),s(b));}
static int in(const char *v,const char *list){
 v=s(v);size_t n=strlen(v);
 while(*list){const char *e=strchr(list,'|');size_t k=e?(size_t)(e-list):strlen(list);
  if(k==n&&!memcmp(v,list,n))return 1;
  if(!e)break;
  list=e+1;
 }return 0;
}
static int contains(const char *v,const char *list){
 v=s(v);while(*list){const char *e=strchr(list,'|');size_t n=e?(size_t)(e-list):strlen(list);
  for(const char *p=v;*p;p++){size_t k=0;while(k<n&&p[k]&&tolower((unsigned char)p[k])==(unsigned char)list[k])k++;if(k==n)return 1;}
  if(!e)break;
  list=e+1;
 }return 0;
}
static int prefix(const char *v,const char *p){return !strncmp(s(v),p,strlen(p));}
static int connector(const lss_lex_result *v){
 return in(v->normalized,"despues|antes|durante|luego|posterior|previamente|con|sin|por|para|hacia|desde|en|entre|sobre|bajo|de|del|la|el|las|los|un|una|unos|unas|y|o|pero|aunque|porque|debido|mediante|segun|que|se|al|coma|ademas|ello|tanto|embargo")||
  in(v->role,"marcador_referencial|operador_adicion|operador_causal|operador_contraste|inversor_semantico")||
  in(v->category,"articulo|preposicion|conector|pronombre|determinante");
}
static int op(const lss_lex_result *v){
 return in(v->role,"marcador_referencial|operador_adicion|operador_causal|operador_contraste|inversor_semantico")||
 in(v->category,"articulo|preposicion|conector|pronombre|determinante");
}
static int flowrel(const lss_lex_result *v){
 return prefix(v->role,"flujo")||in(v->role,"accion|flujo_transformacion|flujo_textual|flujo_estado|flujo_afectivo|flujo_evidencial")||
 eq(v->semantic_type,"accion")||eq(v->category,"verbo")||
 in(v->normalized,"disminuye|disminuir|baja|reduce|mejora|mejorar|cambia|transforma|ajusta|activa|brota|nace|conserva|guarda|muestra|sostiene|respalda|aprende|fluye|aumenta|crece|emerge|alimenta|mueve|organiza|altera|persiste|confirma|deriva|calma|falla|era|indica|explica");
}
static const char *relation_type(const lss_lex_result *v){
 const char *patterns[]={"despues|antes|durante|luego|era","porque|causa|debido|por","pero|aunque|sin embargo|contraste",
 "muestra|evidencia|sostiene|respalda|conserva|guarda|confirma|indica|explica","activa|brota|nace|enciende|alimenta|mueve",
 "disminuye|mejora|cambia|transforma|ajusta|reduce|aumenta|altera|organiza|deriva|calma|flujo_transformacion|transformacion","contexto|naturaleza|espacio"};
 const char *types[]={"secuencia_temporal","causa_apoya","contrasta","sostiene","activa","transforma","contextualiza"};
 for(size_t i=0;i<7;i++)if(contains(v->normalized,patterns[i])||contains(v->semantic_type,patterns[i])||contains(v->role,patterns[i]))return types[i];
 return "relacion_semantica";
}
static int sentence_break(const char *text,size_t a,size_t b){
 for(size_t i=a;i<b;i++){
  if(strchr("!?;",text[i]))return 1;
  if(text[i]=='.'&&!(i>0&&isalnum((unsigned char)text[i-1])&&isalnum((unsigned char)text[i+1])))return 1;
 }return 0;
}
static int seen(const lss_pln_analysis *p,const lss_udtmt_token *t,size_t i,unsigned flag){
 for(size_t j=0;j<i;j++)if((t[j].flags&flag)&&eq(p->lexical->items[j].normalized,p->lexical->items[i].normalized))return 1;
 return 0;
}
static void group(char *out,const char *label,const lss_pln_analysis *p,const lss_udtmt_token *t,unsigned flag,int empty){
 int first=1;
 for(size_t i=0;i<p->lexical->count;i++)if((t[i].flags&flag)&&!seen(p,t,i,flag)){
  strcat(out,first?label:", ");strcat(out,p->lexical->items[i].normalized);first=0;
 }
 if(first)strcat(out,"no identificado");
 (void)empty;
}
static int hasflag(const lss_udtmt_unit *u,unsigned flag){
 for(size_t i=0;i<u->token_count;i++)if(u->tokens[i].flags&flag)return 1;
 return 0;
}
static void listflag(char *out,const lss_udtmt_unit *u,unsigned flag){
 if(!hasflag(u,flag)){strcat(out,"no identificado");return;}
 group(out,"",u->pln,u->tokens,flag,0);
}
static char *reading(const lss_udtmt_unit *u,int response){
 const lss_pln_analysis *p=u->pln;size_t cap=8192;
 for(size_t i=0;i<p->lexical->count;i++){
  size_t n=strlen(s(p->lexical->items[i].normalized));
  if(n>(SIZE_MAX-cap-128)/24)return NULL;
  cap+=24*(n+16);
 }
 char *out=malloc(cap);if(!out)return NULL;out[0]=0;
 if(!response){
  if(!u->token_count){strcpy(out,"No se registran componentes para refinar.");return out;}
  if(hasflag(u,UDT_INITIAL))group(out,"estado o condicion inicial: ",p,u->tokens,UDT_INITIAL,0);
  else strcpy(out,"estado o condicion inicial no identificado");
  const unsigned f[]={UDT_TRANSFORM,UDT_CONTEXT,UDT_SIGNAL};
  const char *labels[]={" | flujos de transformacion: "," | contexto limpio: "," | senales dinamicas: "};
  const char *missing[]={" | flujos de transformacion no identificados"," | contexto limpio no identificado"," | senales dinamicas no identificadas"};
  for(size_t i=0;i<3;i++)if(hasflag(u,f[i]))group(out,labels[i],p,u->tokens,f[i],0);else strcat(out,missing[i]);
  if(hasflag(u,UDT_CHANGE))group(out," | cambio final sugerido: ",p,u->tokens,UDT_CHANGE,0);
  else strcat(out," | cambio final no identificado");
  return out;
 }
 unsigned f=UDT_REFINED_EVIDENCE;
 const char *intent=p->intent;
 if(eq(intent,"transformacion")){
  strcpy(out,"El texto puede leerse como una trayectoria de transformacion. ");
  if(hasflag(u,UDT_TRANSFORM))group(out,"El flujo principal de cambio se expresa en: ",p,u->tokens,UDT_TRANSFORM,0);
  else strcat(out,"No se identifica un flujo principal de cambio.");
  if(hasflag(u,UDT_TRANSFORM))strcat(out,".");
  strcat(out," ");
  if(hasflag(u,UDT_SIGNAL))group(out,"Las senales dinamicas que sostienen la lectura son: ",p,u->tokens,UDT_SIGNAL,0);
  else strcat(out,"No se identifican senales dinamicas suficientes.");
  if(hasflag(u,UDT_SIGNAL))strcat(out,".");
  strcat(out," ");
  if(hasflag(u,UDT_CONTEXT))group(out,"El contexto limpio aparece en: ",p,u->tokens,UDT_CONTEXT,0);
  else strcat(out,"No se identifica un contexto externo dominante; la lectura se concentra en el proceso dinamico interno.");
  if(hasflag(u,UDT_CONTEXT))strcat(out,".");
  strcat(out," ");
  if(hasflag(u,UDT_CHANGE))group(out,"El cambio final se refuerza con: ",p,u->tokens,UDT_CHANGE,0);
  else strcat(out,"El cambio final queda pendiente de interpretacion.");
  if(hasflag(u,UDT_CHANGE))strcat(out,".");
  return out;
 }
 const char *label="La evidencia textual refinada principal es: ";
 if(eq(intent,"contexto")||eq(intent,"naturaleza")){
  f=UDT_CONTEXT;label=eq(intent,"contexto")?"El contexto textual limpio se sostiene en: ":"Los elementos de naturaleza o contexto limpio relevantes son: ";
 }else if(eq(intent,"senales_dinamicas")||eq(intent,"causalidad")){
  f=UDT_SIGNAL;label=eq(intent,"causalidad")?"La posible relacion causal o de apoyo se revisa desde: ":"Las senales dinamicas principales son: ";
 }else if(eq(intent,"emocion")||eq(intent,"memoria")||eq(intent,"dsneuralrnas")){
  f=UDT_INITIAL;label=eq(intent,"emocion")?"La lectura afectiva se sostiene en: ":"La memoria textual se sostiene en: ";
 }else if(eq(intent,"contraste"))label="El posible contraste textual se sostiene en: ";
 if(!hasflag(u,f))f=UDT_REFINED_EVIDENCE;
 if(!hasflag(u,f))f=UDT_GENERAL_EVIDENCE;
 if(eq(intent,"trayectoria")){
  strcpy(out,"La trayectoria textual se interpreta asi: ");
  char *r=reading(u,0);if(!r){free(out);return NULL;}
  strcat(out,r);free(r);strcat(out,".");return out;
 }
 strcpy(out,label);listflag(out,u,f);strcat(out,".");
 if(eq(intent,"dsneuralrnas")){
  if(hasflag(u,UDT_TRANSFORM))group(out," Los flujos que activan o transforman la trayectoria son: ",p,u->tokens,UDT_TRANSFORM,0);
  else strcat(out," No se registran flujos de transformacion dominantes");
  strcat(out,".");
 }
 return out;
}
static int relation_exists(const lss_udtmt_unit *u,size_t o,size_t v,size_t d){
 const lss_lex_result *t=u->pln->lexical->items;
 for(size_t j=0;j<u->relation_count;j++){
  const lss_udtmt_relation *r=&u->relations[j];
  if(r->origin==o&&r->operator_index==v&&r->destination==d)return 1;
  if(r->destination!=LSS_UDTMT_NONE&&d!=LSS_UDTMT_NONE&&
   eq(t[r->origin].normalized,t[o].normalized)&&eq(t[r->operator_index].normalized,t[v].normalized)&&eq(t[r->destination].normalized,t[d].normalized))return 1;
 }
 return 0;
}
static void add_relation(lss_udtmt_unit *u,size_t o,size_t v,size_t d,const char *type,const char *rule){
 if(o==LSS_UDTMT_NONE||o==d||relation_exists(u,o,v,d))return;
 const lss_lex_result *t=u->pln->lexical->items;
 if(d!=LSS_UDTMT_NONE&&eq(t[o].normalized,t[d].normalized))return;
 lss_udtmt_relation *r=&u->relations[u->relation_count++];
 r->origin=o;r->operator_index=v;r->destination=d;r->type=type;r->rule=rule;
 r->synthetic_destination=NULL;
 if(d==LSS_UDTMT_NONE){
  const char *names[]={"falla","persiste","emerge","mejora","aumenta","disminuye","calma"};
  const char *labels[]={"estado_falla","estado_persiste","estado_emerge","estado_mejora","estado_aumenta","estado_disminuye","estado_calma"};
  for(size_t i=0;i<7;i++)if(eq(t[v].normalized,names[i]))r->synthetic_destination=labels[i];
 }
 r->start=t[o].start;r->end=t[v].end;
 if(t[v].start<r->start)r->start=t[v].start;
 if(t[v].end>r->end)r->end=t[v].end;
 if(d!=LSS_UDTMT_NONE){if(t[d].start<r->start)r->start=t[d].start;if(t[d].end>r->end)r->end=t[d].end;}
}
static void relations(lss_udtmt_unit *u,const char *text){
 const lss_lex_result *t=u->pln->lexical->items;size_t n=u->token_count;
 for(size_t i=0;i<n;i++){
  int verbal=eq(t[i].category,"verbo")||eq(t[i].category,"verbal");
  int comparison=verbal&&in(t[i].normalized,"supera|superan|excede|exceden|sobrepasa|sobrepasan|iguala|igualan");
  if(!flowrel(&t[i])&&!comparison)continue;
  if(op(&t[i])&&!comparison)continue;
  if(in(t[i].normalized,"mejora|calma|control|muestra")&&i&&in(t[i-1].normalized,"el|la|los|las|un|una|unos|unas"))continue;
  size_t o=LSS_UDTMT_NONE,d=LSS_UDTMT_NONE;
  for(size_t j=i;j>0;){j--;if(sentence_break(text,t[j].end,t[i].start))break;
   if(connector(&t[j])||op(&t[j]))continue;
   if(comparison&&!in(t[j].category,"sustantivo|nombre"))continue;
   if(flowrel(&t[j])&&!in(t[j].category,"sustantivo|nombre"))break;
   if(in(t[j].category,"adjetivo|adverbio"))continue;
   o=j;break;
  }
  for(size_t j=i+1;j<n;j++){
   if(sentence_break(text,t[i].end,t[j].start))break;
   if(flowrel(&t[j])&&!in(t[j].category,"sustantivo|nombre"))break;
   if(connector(&t[j])||op(&t[j])||in(t[j].category,"adjetivo|adverbio"))continue;
   if(comparison&&!in(t[j].category,"sustantivo|nombre"))continue;
   d=j;break;
  }
  if(d==LSS_UDTMT_NONE&&!in(t[i].normalized,"falla|persiste|emerge|mejora|aumenta|disminuye|calma"))continue;
  add_relation(u,o,i,d,comparison?"contrasta":relation_type(&t[i]),"udt_local_flow_v1");
 }
 size_t main_count=u->relation_count;
 for(size_t k=0;k<main_count;k++){
  size_t o=u->relations[k].destination;if(o==LSS_UDTMT_NONE)continue;
  for(size_t j=o+1;j<n;j++){
   if(sentence_break(text,t[o].end,t[j].start)||flowrel(&t[j]))break;
   if(connector(&t[j])||op(&t[j]))break;
   if(in(t[j].category,"adjetivo|adverbio")||in(t[j].role,"modulador|modulador_dinamico|modulador_intensidad|modulador_afectivo"))
    add_relation(u,o,j,j,"modula","udt_modifier_local_v1");
   break;
  }
 }
}
lss_udtmt_status lss_udtmt_create(const char *text,const lss_pln_analysis *p,lss_udtmt_unit **out){
 if(!out)return LSS_UDTMT_ARGUMENT;
 *out=NULL;if(!text||!p||!p->lexical||!p->annotations)return LSS_UDTMT_ARGUMENT;
 size_t n=p->lexical->count,len=strlen(text);
 if(n>SIZE_MAX/(2*sizeof(lss_udtmt_relation))||n>SIZE_MAX/sizeof(lss_udtmt_token))return LSS_UDTMT_MEMORY;
 for(size_t i=0;i<n;i++)if(p->lexical->items[i].start>p->lexical->items[i].end||p->lexical->items[i].end>len)return LSS_UDTMT_ARGUMENT;
 lss_udtmt_unit *u=calloc(1,sizeof(*u));if(!u)return LSS_UDTMT_MEMORY;
 u->pln=p;u->token_count=n;
 u->tokens=calloc(n?n:1,sizeof(*u->tokens));u->relations=calloc(n?2*n:1,sizeof(*u->relations));
 if(!u->tokens||!u->relations){lss_udtmt_free(u);return LSS_UDTMT_MEMORY;}
 const lss_lex_result *v=p->lexical->items;
 for(size_t i=0;i<n;i++){
  unsigned f=0;const char *r=v[i].role,*d=v[i].dynamic_type,*t=v[i].semantic_type,*c=v[i].category;
  if(p->annotations[i].flags&LSS_PLN_INITIAL)f|=UDT_INITIAL;
  if(v[i].evidence)f|=UDT_GENERAL_EVIDENCE;
  if(v[i].registered&&(prefix(r,"stock_")||in(r,"contexto|evidencia")||in(d,"stock_informativo|componente_textual")||v[i].evidence)){f|=UDT_STOCK;u->stock_count++;}
  if(v[i].registered&&(prefix(r,"flujo_")||prefix(r,"transicion_")||prefix(r,"operador_")||in(r,"control|perturbacion|marcador_referencial")||in(d,"flujo_textual|operador_textual")||in(c,"verbo|conector|adverbio|preposicion"))){f|=UDT_FLOW;u->flow_count++;}
  if(op(&v[i])||eq(r,"transicion_temporal"))f|=UDT_OPERATOR;
  if(!in(r,"marcador_referencial|operador_adicion|operador_causal|operador_contraste|inversor_semantico|transicion_temporal")&&!in(c,"articulo|preposicion|conector|pronombre|determinante")){
   if(in(r,"contexto|stock_contexto")||in(t,"naturaleza|espacio|relacion_social|memoria|estado|emocion")){
    if(!in(t,"aprendizaje|transformacion|accion|control|regimen"))f|=UDT_CONTEXT;
   }
   if(in(t,"aprendizaje|regimen|control|transformacion|accion")||in(v[i].domain,"aprendizaje|dinamico")||
    in(r,"evidencia|stock_evidencia|flujo_transformacion|flujo_accion|control|regimen|stock_contexto"))f|=UDT_SIGNAL;
   if(prefix(r,"flujo")||eq(r,"transicion_temporal")||in(t,"accion|transformacion"))f|=UDT_TRANSFORM;
   if(v[i].evidence){f|=UDT_REFINED_EVIDENCE;u->evidence_count++;}
  }
  u->tokens[i].flags=f;
 }
 double factor=u->flow_count>=5?1.0:(double)u->flow_count/5.0;
 for(size_t i=0;i<n;i++)if(u->tokens[i].flags&UDT_STOCK){
  double b=eq(v[i].semantic_weight,"alto")?1.0:eq(v[i].semantic_weight,"medio")?0.6:0.3;
  double a=b+0.2*factor;if(a>1)a=1;
  u->tokens[i].activation_initial=b;u->tokens[i].activation_updated=a;
  u->tokens[i].activation_label=a>=0.8?"stock_relevante":a>=0.5?"stock_medio":"stock_debil";
 }
 size_t last=LSS_UDTMT_NONE,previous=LSS_UDTMT_NONE;
 for(size_t i=0;i<n;i++)if((u->tokens[i].flags&UDT_TRANSFORM)&&!seen(p,u->tokens,i,UDT_TRANSFORM)){previous=last;last=i;}
 if(last!=LSS_UDTMT_NONE)u->tokens[last].flags|=UDT_CHANGE;
 if(previous!=LSS_UDTMT_NONE)u->tokens[previous].flags|=UDT_CHANGE;
 if(last==LSS_UDTMT_NONE)for(size_t i=0;i<n;i++)if(p->annotations[i].flags&LSS_PLN_CHANGE){
  u->tokens[i].flags|=UDT_CHANGE;
 }
 relations(u,text);u->trajectory_reading=reading(u,0);u->response=reading(u,1);
 if(!u->trajectory_reading||!u->response){lss_udtmt_free(u);return LSS_UDTMT_MEMORY;}
 *out=u;return LSS_UDTMT_OK;
}
void lss_udtmt_free(lss_udtmt_unit *u){if(u){free(u->tokens);free(u->relations);free(u->trajectory_reading);free(u->response);free(u);}}
