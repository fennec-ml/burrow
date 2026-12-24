let names =
  [ (1, "InternalError"); (2, "BadValue"); (4, "NoSuchKey"); (5, "GraphContainsCycle"); (6, "HostUnreachable"); (7, "HostNotFound"); (8, "UnknownError");
    (9, "FailedToParse"); (11, "UserNotFound"); (12, "UnsupportedFormat"); (13, "Unauthorized"); (14, "TypeMismatch"); (15, "Overflow"); (16, "InvalidLength");
    (17, "ProtocolError"); (18, "AuthenticationFailed"); (20, "IllegalOperation"); (22, "InvalidBSON"); (23, "AlreadyInitialized"); (24, "LockTimeout");
    (26, "NamespaceNotFound"); (27, "IndexNotFound"); (28, "PathNotViable"); (31, "RoleNotFound"); (34, "CannotBackfillArray"); (38, "FileNotOpen");
    (40, "ConflictingUpdateOperators"); (43, "CursorNotFound"); (47, "NoMatchingDocument"); (48, "NamespaceExists"); (49, "InvalidRoleModification");
    (50, "MaxTimeMSExpired"); (52, "DollarPrefixedFieldName"); (53, "InvalidIdField"); (54, "NotSingleValueField"); (55, "InvalidDBRef");
    (56, "EmptyFieldName"); (57, "DottedFieldName"); (59, "CommandNotFound"); (64, "WriteConcernTimeout"); (66, "ImmutableField"); (67, "CannotCreateIndex");
    (68, "IndexAlreadyExists"); (72, "InvalidOptions"); (73, "InvalidNamespace"); (76, "NoReplicationEnabled"); (79, "UnknownReplWriteConcern");
    (85, "IndexOptionsConflict"); (86, "IndexKeySpecsConflict"); (89, "NetworkTimeout"); (91, "ShutdownInProgress"); (93, "InvalidReplicaSetConfig");
    (94, "NotYetInitialized"); (95, "NotSecondary"); (96, "OperationFailed"); (100, "UnsatisfiableWriteConcern");
    (103, "NewReplicaSetConfigurationIncompatible"); (111, "NotExactValueField"); (112, "WriteConflict"); (115, "CommandNotSupported");
    (117, "ConflictingOperationInProgress"); (121, "DocumentValidationFailure"); (123, "NotAReplicaSet"); (125, "CommandFailed");
    (133, "FailedToSatisfyReadPreference"); (134, "ReadConcernMajorityNotAvailableYet"); (136, "CappedPositionLost"); (140, "InvalidSSLConfiguration");
    (143, "CursorInUse"); (146, "ExceededMemoryLimit"); (150, "StaleEpoch"); (159, "DurationOverflow"); (165, "ViewDepthLimitExceeded");
    (166, "CommandNotSupportedOnView"); (167, "OptionNotSupportedOnView"); (168, "InvalidPipelineOperator"); (171, "CannotIndexParallelArrays");
    (175, "QueryPlanKilled"); (181, "AmbiguousIndexKeyPattern"); (182, "InvalidViewDefinition"); (183, "ClientMetadataMissingField");
    (184, "ClientMetadataAppNameTooLarge"); (185, "ClientMetadataDocumentTooLarge"); (186, "ClientMetadataCannotBeMutated"); (189, "PrimarySteppedDown");
    (197, "InvalidIndexSpecificationOption"); (201, "CannotBuildIndexKeys"); (203, "ShardingStateNotInitialized"); (205, "ClusterTimeFailsRateLimiter"); (206, "NoSuchSession");
    (207, "InvalidUUID"); (211, "KeyNotFound"); (217, "IncompleteTransactionHistory"); (222, "CloseChangeStream"); (223, "IllegalOpMsgFlag");
    (224, "QueryFeatureNotAllowed"); (225, "TransactionTooOld"); (234, "RetryChangeStream"); (237, "CursorKilled"); (238, "NotImplemented");
    (239, "SnapshotTooOld"); (241, "ConversionFailure"); (246, "SnapshotUnavailable"); (251, "NoSuchTransaction"); (256, "TransactionCommitted");
    (257, "TransactionTooLarge"); (260, "InvalidResumeToken"); (261, "TooManyLogicalSessions"); (262, "ExceededTimeLimit");
    (263, "OperationNotSupportedInTransaction"); (264, "TooManyFilesOpen"); (266, "FailPointSetFailed"); (267, "PreparedTransactionInProgress"); (276, "IndexBuildAborted");
    (278, "UnsatisfiableCommitQuorum");
    (279, "ClientDisconnect"); (280, "ChangeStreamFatalError"); (286, "ChangeStreamHistoryLost"); (290, "TransactionExceededLifetimeLimitSeconds");
    (291, "NoQueryExecutionPlans"); (292, "QueryExceededMemoryLimitNoDiskUseAllowed"); (317, "ConnectionPoolExpired"); (322, "APIVersionError");
    (323, "APIStrictError"); (324, "APIDeprecationError"); (334, "MechanismUnavailable"); (347, "APIMismatchError");
    (358, "InternalTransactionNotSupported"); (359, "CannotConvertIndexToUnique"); (361, "CollectionUUIDMismatch"); (365, "TemporarilyUnavailable"); (384, "ConnectionError");
    (388, "TransactionTooLargeForCache"); (391, "ReauthenticationRequired"); (412, "UpdatesStillPending"); (462, "IngressRequestRateLimitExceeded");
    (9001, "SocketException");
    (10003, "CannotGrowDocumentInCappedNamespace"); (10058, "LegacyNotPrimary"); (10107, "NotWritablePrimary"); (10334, "BSONObjectTooLarge");
    (11000, "DuplicateKey"); (12587, "BackgroundOperationInProgressForNamespace"); (11600, "InterruptedAtShutdown"); (11601, "Interrupted"); (11602, "InterruptedDueToReplStateChange");
    (13113, "MergeStageNoMatchingDocument"); (13297, "DatabaseDifferCase"); (13435, "NotPrimaryNoSecondaryOk"); (13436, "NotPrimaryOrSecondary");
    (14031, "OutOfDiskSpace"); (31082, "SearchNotEnabled"); (40414, "IDLFailedToParse"); (40415, "IDLUnknownField"); (46841, "ClientMarkedKilled");
    (50768, "NotARetryableWriteCommand") ]

let known = Hashtbl.of_seq (List.to_seq names)
let name code = match Hashtbl.find_opt known code with Some name -> name | None -> Printf.sprintf "Location%d" code
