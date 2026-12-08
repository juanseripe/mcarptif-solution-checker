# Run from solution_checker/: Rscript tests/test_checker.R
source('sol_checker.R')
work <- tempfile('mcarptif-tests-'); dir.create(work)
checks <- 0L
expect <- function(ok, label) {
  if (!isTRUE(ok)) stop(paste('FAILED:', label), call.=FALSE)
  checks <<- checks + 1L
}
instance_text <- 'NAME : test
NODES : 6
VEHICLES : 2
CAPACITY : 10
MAX_TRIP : 100
DUMPING_COST : 0
LIST_REQ_EDGES :
(1,2) serv_cost 2 trav_cost 1 demand 1
LIST_NOREQ_EDGES :
(0,1) trav_cost 0
(2,3) trav_cost 0
(4,5) trav_cost 1
LIST_REQ_ARCS :
LIST_NOREQ_ARCS :
DEPOT : 0
DUMPING_SITES : 3'
instfile <- file.path(work,'instance.txt'); writeLines(instance_text,instfile)
inst <- read_instance(instfile)
base <- list(x=setNames(list(1), '(1, 1, (1, 2))'),
 y=setNames(as.list(rep(1,5)), c('(1, 1, (0, 1))','(1, 1, (2, 3))','(1, 2, (3, 2))','(1, 2, (2, 1))','(1, 2, (1, 0))')))
run <- function(s=base, instance=inst, ...) {
 path<-file.path(work,'solution.json');jsonlite::write_json(s,path,auto_unbox=TRUE,digits=15)
 evaluate_solution(path,instance=instance,...)
}
status <- function(s, expected, label, instance=inst, ...) expect(run(s,instance,...)$status==expected,label)
r<-run(); expect(r$status=='Feasible' && r$finalCost==3, 'valid legacy solution and cost')
expect(nrow(r$Routes[[1]])==6, 'all traversals preserved')
for (val in list(.5,-1,2,TRUE,'1',NULL)) {
 s<-base;s$x[1]<-list(val);status(s,'Invalid input',paste('invalid service value',val))
}
for (val in c(-1,.5)) {s<-base;s$y[[1]]<-val;status(s,'Invalid input','invalid deadhead value')}
s<-base;s$x[[1]]<-0;status(s,'Infeasible','zero service is absent, not a service')
s<-base;s$x[['(1, 2, (2, 1))']]<-1;status(s,'Infeasible','duplicate service in opposite orientation')
s<-base;s$y[['(1, 3, (1, 2))']]<-200;s$y[['(1, 3, (2, 1))']]<-200
status(s,'Infeasible','cannot discard expensive short paths')
s<-base;s$y[['(1, 1, (4, 5))']]<-1;s$y[['(1, 1, (5, 4))']]<-1
status(s,'Infeasible','disconnected balanced cycle')
s<-base;s$y[['(2, 1, (0, 1))']]<-1;s$y[['(2, 1, (1, 0))']]<-1
status(s,'Infeasible','deadhead-only routes cannot disappear')
s<-base;s$y[['(1, 1, (1, 2))']]<-2;s$y[['(1, 1, (2, 1))']]<-2
r<-run(s);expect(r$status=='Feasible' && r$finalCost==7 && nrow(r$Routes[[1]])==10, 'repeated deadhead counts and cycle splicing')
for (field in c('Q','L','vehicles')) {
 other<-inst;other[[field]]<-switch(field,Q=.5,L=2,vehicles=0)
 status(base,'Infeasible',paste('enforce',field),other)
}
s<-base;names(s$x)<-sub('^\\(1,','(7,',names(s$x));names(s$y)<-sub('^\\(1,','(7,',names(s$y))
expect(run(s)$status=='Feasible' && identical(names(run(s)$Routes),'7'),'sparse route labels')
short_text<-sub('(0,1) trav_cost 0','(0,2) trav_cost 0',instance_text,fixed=TRUE)
writeLines(short_text,instfile);shortinst<-read_instance(instfile)
short<-list(x=setNames(list(1),'(1, 1, (2, 1))'), y=setNames(as.list(rep(1,5)),
 c('(1, 1, (0, 2))','(1, 1, (1, 2))','(1, 1, (2, 3))','(1, 2, (3, 2))','(1, 2, (2, 0))')))
status(short,'Feasible','valid two-traversal final return',shortinst)
s<-base;s$x<-setNames(list(1),'(1, 2, (2, 1))');s$y[['(1, 2, (2, 1))']]<-NULL;s$y[['(1, 1, (1, 2))']]<-1
status(s,'Infeasible','service after last IF is forbidden')
s<-base;s$y[['(1, 1, (2, 5))']]<-1;status(s,'Infeasible','nonexistent directed traversal')
s<-base;names(s$y)<-sub('(1, 2,','(1, 12,',names(s$y),fixed=TRUE)
for(p in 2:11) for(a in list(c(3,2),c(2,1),c(1,2),c(2,3)))s$y[[sprintf('(1, %d, (%d, %d))',p,a[1],a[2])]]<-1
r<-run(s);expect(r$status=='Feasible' && r$finalCost==23,'numeric segment ordering above nine')
# Nonzero unloading costs are included once per actual IF entry.
other<-inst;other$dumping_cost<-5
expect(run(instance=other)$finalCost==8,'unloading charge')
# Directed-only graph parsing, legal service direction and forbidden reversal.
arc_text <- sub('LIST_REQ_ARCS :\n','',instance_text)
arc_text <- sub('LIST_NOREQ_ARCS :\n','',arc_text)
arc_text <- gsub('LIST_REQ_EDGES :','LIST_REQ_ARCS :',arc_text,fixed=TRUE)
arc_text <- gsub('LIST_NOREQ_EDGES :','LIST_NOREQ_ARCS :',arc_text,fixed=TRUE)
arc_text <- sub('DEPOT : 0','(1,0) trav_cost 0\n(3,2) trav_cost 0\n(5,4) trav_cost 1\n(2,1) trav_cost 1\nDEPOT : 0',arc_text,fixed=TRUE)
writeLines(arc_text,instfile)
arcinst<-read_instance(instfile)
status(base,'Feasible','required directed arc',arcinst)
s<-base;s$x<-setNames(list(1),'(1, 1, (2, 1))');status(s,'Infeasible','cannot reverse a required directed arc',arcinst)
writeLines('NODES : nope',instfile)
expect(inherits(tryCatch(read_instance(instfile),error=identity),'checker_error'),'malformed instance diagnostic')
# BnP single service, reverse service order, IF pseudo-services and deadhead multiset.
bnp<-list(instance='test',objective=3,routes=list(list(name='ini_1_2',lambda=1,cost=3,
 serviced=list(c(1,2)),deadhead=list(c(0,1),c(2,3),c(3,2),c(2,1),c(1,0)))))
status(bnp,'Feasible','BnP seed route')
for (val in c(.5,-1)) {s<-bnp;s$routes[[1]]$lambda<-val;status(s,'Invalid input','BnP lambda must be nonnegative integral')}
s<-bnp;s$routes[[1]]$lambda<-2;status(s,'Infeasible','BnP multiplicity counts coverage')
s<-bnp;s$routes[[1]]$cost<-4;status(s,'Invalid input','recomputed route cost mismatch')
s<-bnp;s$objective<-4;status(s,'Invalid input','recomputed objective mismatch')
s<-bnp;s$routes[[1]]$deadhead<-c(s$routes[[1]]$deadhead,list(c(4,5),c(5,4)));s$routes[[1]]$cost<-5;s$objective<-5
status(s,'Infeasible','BnP disconnected balanced deadheads')
status(bnp,'Not verified','search limits are not infeasibility',max_states=1)
pseudo_text<-sub('CAPACITY : 10','CAPACITY : 1',instance_text,fixed=TRUE)
pseudo_text<-sub('LIST_NOREQ_EDGES :','(2,4) serv_cost 2 trav_cost 1 demand 1\nLIST_NOREQ_EDGES :',pseudo_text,fixed=TRUE)
writeLines(pseudo_text,instfile);pinst<-read_instance(instfile)
pseudo<-list(routes=list(list(name='col_1',lambda=1,cost=6,
 serviced=list(c(2,4),c(2,3),c(1,2)),
 deadhead=list(c(0,1),c(3,2),c(4,2),c(2,3),c(3,2),c(2,1),c(1,0)))))
r<-run(pseudo,pinst);expect(r$status=='Feasible' && r$summary$IF_visits==2 && r$summary$Maximum_load==1,'BnP reverse order and IF reset')
s<-pseudo;s$routes[[1]]$serviced<-s$routes[[1]]$serviced[c(1,3)];s$routes[[1]]$deadhead<-s$routes[[1]]$deadhead[-2]
status(s,'Infeasible','BnP missing intermediate reset',pinst)
# Unrecognized schema and malformed JSON must not turn into an empty feasible solution.
status(list(hello='world'),'Invalid input','unsupported schema')
f<-file.path(work,'bad.json');writeLines('{',f)
expect(evaluate_solution(f,instance=inst)$status=='Invalid input','malformed JSON')
text <- generate_route_text(run()$Routes, inst$IFs)
expect(identical(text, 'Route 1:\n  0-1=2-|3|-2-1-0'), 'compact route notation and IF markers')
text <- generate_route_text(run(pseudo,pinst)$Routes, pinst$IFs)
expect(lengths(regmatches(text,gregexpr('\\|3\\|',text)))==2, 'repeated IF visits remain visible')
cat(checks,'checker regression assertions passed.\n')
unlink(work,recursive=TRUE)
