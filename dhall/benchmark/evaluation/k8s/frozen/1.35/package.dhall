  ./schemas.dhall
    sha256:fc7213f8e1d4fc5ce3fd99b14620d34c2ab998e26690260caca06a6082eeb154
∧ { IntOrString =
      ( ./types.dhall
          sha256:0e5a016f13a9b0f5b86ac3b310f7e69e7de41fe9d4a8a27f5fa02459208d2fa9
      ).IntOrString
  , NatOrString =
      ( ./types.dhall
          sha256:0e5a016f13a9b0f5b86ac3b310f7e69e7de41fe9d4a8a27f5fa02459208d2fa9
      ).NatOrString
  , Resource =
      ./typesUnion.dhall
        sha256:f7c0901fc1e83240596866e0490ead0b92f70f24280882967e40fdf02d0c458a
  }
