/**
 * @brief Ontology for the asynchronous ONT state machine.
 */
module ont {
    type State =
        | Active
        | Inactive
        | Destroyed

    // OAM-facing actions.
    //
    // These actions are asynchronous and may be cancelled, fail or succeed.
    // Each scheduled action will eventually result in one of the OAM-facing
    // observable outputs below.
    //
    // Actions execution order is guaranteed to be sequential, i.e. the next action
    // will not be executed until the previous one has completed and notified.
    // 
    // Requests are enqueued on receipt. When processed, a request replaces any
    // delayed task, which is cancelled. Scheduled tasks cannot be cancelled.
    // A delayed task can be scheduled only after the current task has completed,
    // notified, and the execution slot has rotated.
    //
    // The destroy action cannot be cancelled and is guaranteed to be completed
    // successfully. Once its request is processed, subsequent requests will
    // result in an error output and will not affect the destruction process.

    action activate
    action deactivate
    action destroy

    // Hardware indications.
    //
    // There is no guarantee on hardware indications order. Hardware behavior is
    // defined by uncertainties and specific hardware assumptions.

    action hwActivated
    action hwDeactivated
    action hwError

    // Hardware state synchronization indication. Reported state is guaranteed
    // to be valid only at the time of receiving the indication. By the time the
    // indication is processed, the hardware state may have changed and
    // corresponding indications are in order to be processed.
    action hwSynced

    action input = any {
        activate,
        deactivate,
        destroy,
        hwActivated,
        hwDeactivated,
        hwError,
    }

    // OAM-facing indications (IOTS outputs).
    //
    // There are several cases where the system could produce
    // an observable output:
    //   1. An ongoing action has been completed successfully.
    //   2. An ongoing action has been cancelled by the OAM.
    //   3. An ongoing action has failed due to an error.
    //   4. Hardware has produced an indication that is not related to any
    //      ongoing action (e.g. ONT deactivation due to failure).
    //
    // It's guaranteed that before notification of an error, occurred during
    // state transition, the system will be moved in the stable state, both
    // observed and physical. In the absence of scheduled OAM requests, the
    // system produces no further outputs.

    action completed
    action deactivated

    action output = any {
        completed,
        deactivated,
        hwActivate,
        hwDeactivate,
    }
}
