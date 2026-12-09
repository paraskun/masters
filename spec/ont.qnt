/**
 * @brief Ontology for the asynchronous ONT state machine.
 */
module ont {
    type State =
        | Active
        | Inactive
        | Destroyed

    type Request = {
        id: int,
        desiredState: State,
    }

    type Result =
        | Cancelled
        | Succeeded
        | Failed
    
    type Completion = {
        req: Request,
        res: Result,
    }
    
    type Option[a] =
        | Some(a)
        | None

    var pendingRequest: Option[Request]
    var activeRequest: Option[Request]
    var owedCompletions: Set[Completion]
    var nextRequestId: int
    var terminated: bool

    def hasPending(state: Option[State]): bool = match pendingRequest {
        | None => false
        | Some(r) => match (state) {
            | Some(s) => r.desiredState == s
            | None => true
        }
    }

    def hasActive(state: Option[State]): bool = match activeRequest {
        | None => false
        | Some(r) => match (state) {
            | Some(s) => r.desiredState == s
            | None => true
        }
    }

    def isDestructionRequested = or {
        hasPending(Some(Destroyed)),
        hasActive(Some(Destroyed)),
    }

    def finalObligation(req: Request): Set[Completion] =
        if (owedCompletions != Set())
            Set()
        else
            Set({ req: req, res: Succeeded })

    pure def cancellationObligation(req: Option[Request]): Set[Completion] = {
        match req {
            | None => Set()
            | Some(r) => Set({ req: r, res: Cancelled })
        }
    }

    val activeCompletions =
        match activeRequest {
            | None => Set()
            | Some(r) =>
                if (r.desiredState == Destroyed)
                    finalObligation(r)
                else
                    Set(
                        { req: r, res: Succeeded },
                        { req: r, res: Failed },
                    )
        }

    val allowedCompletions =
        owedCompletions.union(activeCompletions)

    action init = all {
        pendingRequest' = None,
        activeRequest' = None,
        owedCompletions' = Set(),
        nextRequestId' = 0,
        terminated' = false
    }

    action activate = request(Active)
    action deactivate = request(Inactive)
    action destroy = request(Destroyed) 

    action request(desiredState: State): bool = {
        val req: Request = {
            id: nextRequestId,
            desiredState: desiredState,
        }

        all {
            not(terminated),

            nextRequestId' = nextRequestId + 1,
            terminated' = terminated,

            if (isDestructionRequested) all {
                pendingRequest' = pendingRequest,
                activeRequest' = activeRequest,

                owedCompletions' = owedCompletions.union(
                    Set({ req: req, res: Failed })
                ),
            } else all {
                if (hasActive(None)) all {
                    pendingRequest' = Some(req),
                    activeRequest' = activeRequest,

                    owedCompletions' = owedCompletions.union(
                        cancellationObligation(pendingRequest)
                    )
                } else all {
                    pendingRequest' = None,
                    activeRequest' = Some(req),
                    owedCompletions' = owedCompletions,
                },
            }
        }
    }

    action completed(completion: Completion): bool = all {
        allowedCompletions.contains(completion),

        nextRequestId' = nextRequestId,
        terminated' = completion.req.desiredState == Destroyed,

        if (owedCompletions.contains(completion))
            all {
                pendingRequest' = pendingRequest,
                activeRequest' = activeRequest,
                owedCompletions' = owedCompletions.exclude(Set(completion)),
            }
        else
            all {
                pendingRequest' = None,
                activeRequest' = pendingRequest,
                owedCompletions' = owedCompletions,
            }
    }

    action completeRequest(id: int): bool = {
        val candidates = allowedCompletions.filter(c => c.req.id == id)

        all {
            candidates != Set(),

            {
                nondet completion = candidates.oneOf()
                completed(completion)
            }
        }
    }

    action input = any {
        activate,
        deactivate,
        destroy,
    }

    action output = all {
        allowedCompletions != Set(),

        {
            nondet ind = allowedCompletions.oneOf()
            completed(ind)
        }
    }

    action step = any {
        input,
        output,
    }

    val pendingRequiresActive =
        hasPending(None).implies(hasActive(None))

    val distinctRequests =
        match activeRequest {
            | None => true
            | Some(a) => match pendingRequest {
                | None => true
                | Some(p) => a.id != p.id
            }
        }

    val validOwedResults =
        owedCompletions.forall(c =>
            c.res != Succeeded
        )

    val destructionCannotBeCancelled =
        owedCompletions.forall(c =>
            (c.req.desiredState == Destroyed)
                .implies(c.res != Cancelled)
        )

    val destructionHasPriority =
        isDestructionRequested.implies(
            not(hasPending(None)) or
            hasPending(Some(Destroyed))
        )

    val terminatedIsEmpty =
        terminated.implies(and {
            pendingRequest == None,
            activeRequest == None,
            owedCompletions == Set(),
        })

    val structuralSafety = all {
        pendingRequiresActive,
        distinctRequests,
        validOwedResults,
        destructionCannotBeCancelled,
        destructionHasPriority,
        terminatedIsEmpty,
    }

    run supersessionTest =
        init
            .then(activate)
            .then(deactivate)
            .then(activate)
            .expect(and {
                activeRequest == Some({
                    id: 0,
                    desiredState: Active,
                }),

                pendingRequest == Some({
                    id: 2,
                    desiredState: Active,
                }),

                owedCompletions == Set({
                    req: {
                        id: 1,
                        desiredState: Inactive,
                    },
                    res: Cancelled,
                })
            })

    run promotionTest =
        init
            .then(activate)
            .then(deactivate)
            .then(completed({
                req: {
                    id: 0,
                    desiredState: Active,
                },
                res: Succeeded,
            }))
            .expect(all {
                activeRequest == Some({
                    id: 1,
                    desiredState: Inactive,
                }),

                pendingRequest == None,
                owedCompletions == Set(),
            })

}
