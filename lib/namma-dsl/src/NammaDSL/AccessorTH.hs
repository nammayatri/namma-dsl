{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module NammaDSL.AccessorTH where

import NammaDSL.Utils
import Text.RawString.QQ

$( makeAccKeysTH
     [r|
    fields
    encryptExisting
    excludedFields
    excludedDefaultQueries
    tableName
    fromTType
    toTType
    beamFields
    queries
    kvFunction
    orderBy
    params
    importPackageOverrides
    intermediateTransformers
    extraOperations
    derives
    beamInstance
    domainInstance
    types
    hideSecretsMapping
    recordType
    imports
    constraints
    sqlType
    beamType
    default
    where
    module
    apis
    endpoint
    auth
    request
    type
    format
    response
    query
    mandatoryQuery
    headers
    name
    typeConstraint
    defaultQueryTypeConstraint
    fullObjectAsParam
    cachedQueries
    withCrossAppRedis
    keyMaker
    keyParams
    dbQuery
    dbQueryParams
    cacheDataType
    returnType
    paramsOrder
    queryType
    validation
    multipart
    helperApi
    helperApiExtra
    apiPrefix
    helperApiPrefix
    appServerHandler
    auditRequestBody
    s2sAccessible
    ownershipcheck
    cloudIdentifier
    from
    field
    resolve
    apiType
    migrate
    extraIndexes
    unique
    columns
    responseHeaders
    configPilot
    configType
    fetchQuery
    filterDimensions
    configDomain
    queryModule
    fetchQueryArgs
    actorInfo
    |]
 )
