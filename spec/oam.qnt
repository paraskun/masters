/**
 * @brief Ontology for the asynchronous ONT request system.
 */
module oam {
    import basicSpells.* from "./basicSpells"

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

    // --- Behavioral state ---

    var pendingRequest: Option[Request]
    var activeRequest: Option[Request]
    var owedCompletions: Set[Completion]
    var nextRequestId: int
    var terminated: bool

    // --- Verification state (auxiliary history) ---

    var issuedRequests: Set[Request]
    var reportedCompletions: List[Completion]

    // --- Supporting definitions ---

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

    // --- Derived behavioral state ---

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

    // --- Observable actions ---

    action init = all {
        pendingRequest' = None,
        activeRequest' = None,
        owedCompletions' = Set(),
        nextRequestId' = 0,
        terminated' = false,

        // aux
        issuedRequests' = Set(),
        reportedCompletions' = List(),
    }

    action keep = all {
        pendingRequest' = pendingRequest,
        activeRequest' = activeRequest,
        owedCompletions' = owedCompletions,
        nextRequestId' = nextRequestId,
        terminated' = terminated,

        // aux
        issuedRequests' = issuedRequests,
        reportedCompletions' = reportedCompletions,
    }

    action activate = makeRequest(Active)
    action deactivate = makeRequest(Inactive)
    action destroy = makeRequest(Destroyed) 

    action makeRequest(desiredState: State): bool = {
        val req: Request = {
            id: nextRequestId,
            desiredState: desiredState,
        }

        all {
            not(terminated),

            nextRequestId' = nextRequestId + 1,
            terminated' = terminated,

            request(req),

            // Aux
            issuedRequests' = issuedRequests.union(Set(req)),
            reportedCompletions' = reportedCompletions,
        }
    }

    action request(req: Request): bool =
        if (isDestructionRequested)
            all {
                pendingRequest' = pendingRequest,
                activeRequest' = activeRequest,

                owedCompletions' = owedCompletions.union(
                    Set({ req: req, res: Failed })
                ),
            }
        else
            if (hasActive(None))
                all {
                    pendingRequest' = Some(req),
                    activeRequest' = activeRequest,

                    owedCompletions' = owedCompletions.union(
                        cancellationObligation(pendingRequest)
                    )
                }
            else
                all {
                    pendingRequest' = None,
                    activeRequest' = Some(req),
                    owedCompletions' = owedCompletions,
                }

    action completed(completion: Completion): bool = all {
        allowedCompletions.contains(completion),

        nextRequestId' = nextRequestId,

        terminated' = and {
            completion.req.desiredState == Destroyed,
            completion.res == Succeeded,
        },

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
            },

        // Aux
        issuedRequests' = issuedRequests,
        reportedCompletions' = reportedCompletions.append(completion)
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

    // --- Structural Verification ---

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

    val terminatedIfEmpty =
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
        terminatedIfEmpty,
    }

    // --- Conservation Verification ---

    pure def requestSet(req: Option[Request]): Set[Request] =
        match req {
            | None => Set()
            | Some(r) => Set(r)
        }

    val activeRequests = requestSet(activeRequest)

    val pendingRequests = requestSet(pendingRequest)

    val owedRequests =
        owedCompletions.map(c => c.req)

    val reportedRequests =
        reportedCompletions.foldl(Set(),
            (acc, c) => acc.union(Set(c.req))
        )

    val outstandingRequests =
        activeRequests
            .union(pendingRequests)
            .union(owedRequests)

    val requestConservation =
        issuedRequests == outstandingRequests.union(reportedRequests)

    val uniqueRequestIds =
        issuedRequests.map(r => r.id).size() == issuedRequests.size()

    val conservationSafety = and {
        requestConservation,
        uniqueRequestIds,
    }

    // --- Temporal Verification ---

    pure val MAX_REQ = 6

    pure val REQ_IDS =
        0.to(MAX_REQ - 1)

    val issuedIds =
        issuedRequests.map(r => r.id)

    val reportedIds =
        reportedRequests.map(r => r.id)

    val requestIdEven =
        nextRequestId % 2 == 0

    action boundedStep = any {
        all {
            nextRequestId < MAX_REQ,
            input,
        },
        output
    }

    temporal eventuallyNoRequests = or {
        eventually(always(requestIdEven)),
        eventually(always(not(requestIdEven))),
    }

    temporal oamCooperation =
        always(
            isDestructionRequested.implies(
                eventuallyNoRequests
            )
        )

    temporal completionFairness = REQ_IDS.forall(id =>
        completeRequest(id)
            .weakFair(Set(reportedCompletions))
    )

    temporal eventualCompletion = REQ_IDS.forall(id =>
        always(
            issuedIds.contains(id).implies(
                eventually(reportedIds.contains(id))
            )
        )
    )

    temporal eventualDestruction =
        always(
            isDestructionRequested.implies(
                eventually(terminated)
            )
        )

    temporal liveness =
        and {
            oamCooperation,
            completionFairness,
        }.implies(
            and {
                eventualCompletion,
                eventualDestruction,
            }
        )

    // --- Transition Verification ---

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

    // --- Safery Verification ---

    val safety = and {
        structuralSafety,
        conservationSafety,
    }
}