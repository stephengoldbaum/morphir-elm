{-
   Copyright 2020 Morgan Stanley

   Licensed under the Apache License, Version 2.0 (the "License");
   you may not use this file except in compliance with the License.
   You may obtain a copy of the License at

       http://www.apache.org/licenses/LICENSE-2.0

   Unless required by applicable law or agreed to in writing, software
   distributed under the License is distributed on an "AS IS" BASIS,
   WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
   See the License for the specific language governing permissions and
   limitations under the License.
-}


module Morphir.IR.FormatVersion.Codec exposing (encodeVersionedDistribution, decodeVersionedDistribution)

{-| Codecs provided for encoding and decoding a versioned distribution.


# VersionedDistribution

@docs encodeVersionedDistribution, decodeVersionedDistribution

-}

import Dict
import Json.Decode as Decode
import Json.Encode as Encode
import Morphir.Codec exposing (decodeUnit)
import Morphir.Compiler.Codec as CompilerCodec
import Morphir.IR.Distribution exposing (Distribution(..))
import Morphir.IR.Distribution.Codec exposing (decodeDistribution, encodeDistribution)
import Morphir.IR.Distribution.CodecV1 as CodecV1
import Morphir.IR.FormatVersion exposing (currentFormatVersion)
import Morphir.IR.Package as Package
import Morphir.IR.Package.Codec as PackageCodec
import Morphir.IR.Path.Codec exposing (decodePath)
import Morphir.IR.SDK as SDK
import Morphir.Type.Infer as Infer


{-| Encode distribution including a version number.
-}
encodeVersionedDistribution : Distribution -> Encode.Value
encodeVersionedDistribution distro =
    Encode.object
        [ ( "formatVersion", Encode.int currentFormatVersion )
        , ( "distribution", encodeDistribution distro )
        ]


{-| Decode distribution including a version number.
-}
decodeVersionedDistribution : Decode.Decoder Distribution
decodeVersionedDistribution =
    Decode.oneOf
        [ Decode.field "formatVersion" Decode.int
            |> Decode.andThen
                (\formatVersion ->
                    if formatVersion == currentFormatVersion then
                        Decode.maybe (Decode.field "encoding" Decode.string)
                            |> Decode.andThen
                                (\encoding ->
                                    case encoding of
                                        Nothing ->
                                            Decode.field "distribution" decodeDistribution

                                        Just "lean" ->
                                            Decode.field "distribution" decodeLeanDistribution

                                        Just other ->
                                            Decode.fail ("Unknown IR encoding: " ++ other)
                                )

                    else if formatVersion == 1 then
                        Decode.field "distribution" CodecV1.decodeDistribution

                    else
                        Decode.fail
                            (String.concat
                                [ "The IR is using format version "
                                , String.fromInt formatVersion
                                , " but the latest format version is "
                                , String.fromInt currentFormatVersion
                                , ". Please regenerate it!"
                                ]
                            )
                )
        , Decode.fail "The IR is in an old format that doesn't have a format version on it. Please regenerate it!"
        ]


{-| The lean encoding of the current format (`"encoding": "lean"`): the same structure, but names may be written as
strings ("Morphir.SDK:Basics:add") and the types of expression nodes are not stored. Definitions keep their input
and output types, so the expression types are inferred again when the IR is read.
-}
decodeLeanDistribution : Decode.Decoder Distribution
decodeLeanDistribution =
    Decode.index 0 Decode.string
        |> Decode.andThen
            (\kind ->
                case kind of
                    "Library" ->
                        Decode.map3 (\a b c -> ( a, b, c ))
                            (Decode.index 1 decodePath)
                            (Decode.index 2
                                (Decode.map Dict.fromList
                                    (Decode.list
                                        (Decode.map2 Tuple.pair
                                            (Decode.index 0 decodePath)
                                            (Decode.index 1 (PackageCodec.decodeSpecification decodeUnit))
                                        )
                                    )
                                )
                            )
                            (Decode.index 3 (PackageCodec.decodeDefinition decodeUnit decodeUnit))
                            |> Decode.andThen
                                (\( packageName, dependencies, untypedPackageDef ) ->
                                    let
                                        thisPackageSpec : Package.Specification ()
                                        thisPackageSpec =
                                            untypedPackageDef
                                                |> Package.definitionToSpecificationWithPrivate
                                                |> Package.mapSpecificationAttributes (\_ -> ())

                                        refs : Distribution
                                        refs =
                                            Library [ [ "empty" ] ]
                                                (dependencies
                                                    |> Dict.insert SDK.packageName SDK.packageSpec
                                                    |> Dict.insert packageName thisPackageSpec
                                                )
                                                Package.emptyDefinition
                                    in
                                    case Infer.inferPackageDefinition refs untypedPackageDef of
                                        Ok typedPackageDef ->
                                            Decode.succeed
                                                (Library packageName
                                                    dependencies
                                                    (typedPackageDef |> Package.mapDefinitionAttributes identity Tuple.second)
                                                )

                                        Err errors ->
                                            Decode.fail
                                                ("Could not infer the types of the IR: "
                                                    ++ Encode.encode 0 (Encode.list CompilerCodec.encodeError errors)
                                                )
                                )

                    other ->
                        Decode.fail <| "Unknown value type: " ++ other
            )

