/**
 * @brief Ontology for the asynchronous ONT state machine.
 */
module ont {
    import basicSpells.* from "./basicSpells"

    import oam as OAM from "./oam"
    import hw as HW from "./hw"

    type State =
        | Active
        | Inactive
        | Destroyed

    // --- Behavioral state (observable) ---

    var state: State
    var processing: bool

    var processedAdmission: int
    var processedIndication: int

    // --- Supporting definitions ---

    pure def toOAM(state: State): OAM::State = {
        match state {
            | Active => OAM::Active
            | Inactive => OAM::Inactive
            | Destroyed => OAM::Destroyed
        }
    }

    // --- Observable actions ---

    action init = all {
        state' = Inactive,
        processing' = false,
        processedAdmission' = 0,
        processedIndication' = 0,
    }

    action processRequest = all {
        OAM::hasActive(None),
        not(processing),

        {
            val request = OAM::activeRequest.unwrap()

            if (state.toOAM() == request.desiredState)
                all {
                    OAM::completed({
                        req: request,
                        res: OAM::Succeeded,
                    }),

                    processing' = false,
                }
            else
                all {
                    match request.desiredState {
                        | Active =>
                            all {
                                true
                            }
                        | Inactive =>
                            all {
                                true
                            }
                        | Destroyed =>
                            all {
                                true
                            }
                    },

                    OAM::keep,

                    processing' = true,
                }
        },

        state' = state,
        processedAdmission' = processedAdmission,
        processedIndication' = processedIndication,
    }

    action processHwResponse = all {
        HW::reportedResponses.length() > processedAdmission,

        {
            val res = HW::reportedResponses[processedAdmission]

            all {
                assert(res.res == HW::Accepted)
            }
        },

        state' = state,
        processing' = processing,
        processedAdmission' = processedAdmission + 1,
        processedIndication' = processedIndication,

        OAM::keep,
    }

    action processHwIndication = all {
        HW::notifiedIndications.length() > processedIndication,

        {
            val ind = HW::notifiedIndications[processedIndication]

            match ind {
                | Activated =>
                    all {
                        state' = Active,
                    }
                | ActivationFailed =>
                    all {
                        state' = Inactive,
                    }
                | Deactivated =>
                    all {
                        state' = Inactive,
                    }
            }
        },

        processing' = processing,
        processedAdmission' = processedAdmission,
        processedIndication' = processedIndication + 1,

        OAM::keep,
    }

    action step = any {
        processRequest,
        processHwResponse,
        processHwIndication,
    }
}