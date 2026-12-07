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
                if (r.desiredState == Destroyed) {
                    Set({ req: r, res: Succeeded })
                } else {
                    Set(
                        { req: r, res: Succeeded },
                        { req: r, res: Failed },
                    )
                }
        }

    val allowedCompletions =
        owedCompletions.union(activeCompletions)

    action init = all {
        pendingRequest' = None,
        activeRequest' = None,
        owedCompletions' = Set(),
        nextRequestId' = 0,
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
            nextRequestId' = nextRequestId + 1,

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
}
