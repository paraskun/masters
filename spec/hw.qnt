/**
 * @brief Ontology for the asynchronous ONT hardware state machine.
 */
module hw {
    import basicSpells.* from "./basicSpells"

    type State =
        | Active
        | Inactive

    type Request = {
        id: int,
        desiredState: State,
    }

    type AdmissionResult =
        | Accepted
        | Rejected

    type AdmissionResponse = {
        req: Request,
        res: AdmissionResult,
    }

    type Indication =
        | Activated
        | ActivationFailed
        | Deactivated

    // --- Behavioral state (observable) ---

    var state: State
    var nextRequestId: int
    var activeRequest: Option[Request]
    var owedResponses: List[AdmissionResponse]
    var owedIndications: List[Indication]

    var reportedResponses: List[AdmissionResponse]
    var notifiedIndications: List[Indication]

    // --- Verification state (auxiliary history) ---

    var issuedRequests: List[Request]
    var acceptedRequests: List[Request]
    var completedRequests: List[Request]

    // --- Supporting definitions ---

    def hasActive(state: State): bool = match activeRequest {
        | None => false
        | Some(r) => r.desiredState == state
    }

    // --- Derived behavioral state ---

    val busy = activeRequest != None

    val activeRequestResponded =
        match activeRequest {
            | None => false
            | Some(r) =>
                reportedResponses.listContains({
                    req: r,
                    res: Accepted,
                })
        }

    // --- Observable actions ---

    action init = all {
        state' = Inactive,
        nextRequestId' = 0,
        activeRequest' = None,
        owedResponses' = List(),
        owedIndications' = List(),
        reportedResponses' = List(),
        notifiedIndications' = List(),
        issuedRequests' = List(),
        acceptedRequests' = List(),
        completedRequests' = List(),
    }

    action activate = request(Active)
    action deactivate = request(Inactive)

    action request(desiredState: State): bool = {
        val req: Request = {
            id: nextRequestId,
            desiredState: desiredState,
        }

        all {
            state' = state,
            nextRequestId' = nextRequestId + 1,

            owedIndications' = owedIndications,
            reportedResponses' = reportedResponses,
            notifiedIndications' = notifiedIndications,

            if (busy)
                all {
                    activeRequest' = activeRequest,

                    owedResponses' = owedResponses.append({
                        req: req,
                        res: Rejected,
                    }),

                    acceptedRequests' = acceptedRequests,
                }
            else
                all {
                    activeRequest' = Some(req),

                    owedResponses' = owedResponses.append({
                        req: req,
                        res: Accepted,
                    }),

                    acceptedRequests' = acceptedRequests.append(req),
                },

            // aux
            issuedRequests' = issuedRequests.append(req),
            completedRequests' = completedRequests,
        }
    }

    action respond = all {
        owedResponses.length() != 0,

        state' = state,
        nextRequestId' = nextRequestId,
        activeRequest' = activeRequest,
        owedResponses' = owedResponses.tail(),
        owedIndications' = owedIndications,
        reportedResponses' = reportedResponses.append(owedResponses.head()),
        notifiedIndications' = notifiedIndications,

        // aux
        issuedRequests' = issuedRequests,
        acceptedRequests' = acceptedRequests,
        completedRequests' = completedRequests,
    }

    action respondToRequest(id: int): bool = all {
        owedResponses.length() != 0,
        head(owedResponses).req.id == id,

        respond
    }

    action activationSucceeded = all {
        hasActive(Active),
        activeRequestResponded,

        state' = Active,
        nextRequestId' = nextRequestId,
        activeRequest' = None,
        owedResponses' = owedResponses,
        owedIndications' = owedIndications.append(Activated),
        reportedResponses' = reportedResponses,
        notifiedIndications' = notifiedIndications,

        // aux
        issuedRequests' = issuedRequests,
        acceptedRequests' = acceptedRequests,
        completedRequests' = completedRequests.append(activeRequest.unwrap()),
    }

    action activationFailed = all {
        hasActive(Active),
        activeRequestResponded,

        state' = state,
        nextRequestId' = nextRequestId,
        activeRequest' = None,
        owedResponses' = owedResponses,
        owedIndications' = owedIndications.append(ActivationFailed),
        reportedResponses' = reportedResponses,
        notifiedIndications' = notifiedIndications,

        // aux
        issuedRequests' = issuedRequests,
        acceptedRequests' = acceptedRequests,
        completedRequests' = completedRequests.append(activeRequest.unwrap()),
    }

    action deactivationSucceeded = all {
        hasActive(Inactive),
        activeRequestResponded,

        state' = Inactive,
        nextRequestId' = nextRequestId,
        activeRequest' = None,
        owedResponses' = owedResponses,
        owedIndications' = owedIndications.append(Deactivated),
        reportedResponses' = reportedResponses,
        notifiedIndications' = notifiedIndications,

        // aux
        issuedRequests' = issuedRequests,
        acceptedRequests' = acceptedRequests,
        completedRequests' = completedRequests.append(activeRequest.unwrap()),
    }

    action deactivated = all {
        activeRequest == None,
        state == Active,

        state' = Inactive,
        nextRequestId' = nextRequestId,
        activeRequest' = activeRequest,
        owedResponses' = owedResponses,
        owedIndications' = owedIndications.append(Deactivated),
        reportedResponses' = reportedResponses,
        notifiedIndications' = notifiedIndications,

        // aux
        issuedRequests' = issuedRequests,
        acceptedRequests' = acceptedRequests,
        completedRequests' = completedRequests,
    }

    action complete = any {
        activationSucceeded,
        activationFailed,
        deactivationSucceeded,
    }

    action completeRequest(id: int): bool = all {
        match activeRequest {
            | None => false
            | Some(r) => r.id == id
        },

        complete
    }

    action progress = any {
        complete,
        deactivated,
    }

    action notify = all {
        owedIndications.length() != 0,

        state' = state,
        nextRequestId' = nextRequestId,
        activeRequest' = activeRequest,
        owedResponses' = owedResponses,
        owedIndications' = owedIndications.tail(),
        reportedResponses' = reportedResponses,
        notifiedIndications' =
            notifiedIndications.append(head(owedIndications)),

        // aux
        issuedRequests' = issuedRequests,
        acceptedRequests' = acceptedRequests,
        completedRequests' = completedRequests,
    }

    action input = any {
        activate,
        deactivate,
    }

    action output = any {
        respond,
        progress,
        notify,
    }

    action step = any {
        input,
        output,
    }

    // --- Temporal Verification ---

    pure val MAX_REQ = 6

    pure val REQ_IDS =
        0.to(MAX_REQ - 1)

    val issuedIds =
        issuedRequests.listMap(r => r.id)

    val reportedIds =
        reportedResponses.listMap(r => r.req.id)

    val acceptedIds =
        acceptedRequests.listMap(r => r.id)

    val completedIds =
        completedRequests.listMap(r => r.id)

    action boundedStep = any {
        all {
            nextRequestId < MAX_REQ,
            input,
        },
        output
    }

    temporal admissionFairness = REQ_IDS.forall(id =>
        respondToRequest(id)
            .weakFair(Set(reportedResponses))
    )

    temporal eventualAdmission = REQ_IDS.forall(id =>
        always(
            issuedIds.listContains(id).implies(
                eventually(reportedIds.listContains(id))
            )
        )
    )

    temporal completionFairness = REQ_IDS.forall(id =>
        completeRequest(id)
            .weakFair(Set(completedRequests))
    )

    temporal eventualCompletion = REQ_IDS.forall(id =>
        always(
            acceptedIds.listContains(id).implies(
                eventually(completedIds.listContains(id))
            )
        )
    )

    temporal liveness =
        and {
            admissionFairness,
            completionFairness,
        }.implies(
            and {
                eventualAdmission,
                eventualCompletion,
            }
        )

    // --- Transition Verification ---

    run acceptanceTest =
        init
            .then(activate)
            .expect(and {
                activeRequest == Some({
                    id: 0,
                    desiredState: Active,
                }),

                owedResponses == List({
                    req: {
                        id: 0,
                        desiredState: Active,
                    },
                    res: Accepted,
                }),
            })

    run rejectionTest =
        init
            .then(activate)
            .then(deactivate)
            .expect(and {
                activeRequest == Some({
                    id: 0,
                    desiredState: Active,
                }),

                owedResponses == List(
                    {
                        req: {
                            id: 0,
                            desiredState: Active,
                        },
                        res: Accepted,
                    },
                    {
                        req: {
                            id: 1,
                            desiredState: Inactive,
                        },
                        res: Rejected,
                    },
                ),
            })
}
