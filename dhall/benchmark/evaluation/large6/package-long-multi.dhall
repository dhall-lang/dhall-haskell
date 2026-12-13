-- Eight distinct hash-protected children, each with a medium normalize burden
-- (~60ms). Under `as Source`, preserve pays Code-mode hash-check + Source
-- expand once per child, amplifying remaining hashed-child duplication.
let c1 =
      ./slow/multi/1.dhall
        sha256:98d032797c2c6f2b913365e16b43c4e450753fb00bb8702b73bdee6ddfa9eca8

let c2 =
      ./slow/multi/2.dhall
        sha256:a1c675eccaef7394ea855a7880fadbab932e1107b7fa19c4273a32ad918b7e35

let c3 =
      ./slow/multi/3.dhall
        sha256:a69946eb73bfec24c6bce4dcb3f90b5b3128fc32279f8585825703156447b518

let c4 =
      ./slow/multi/4.dhall
        sha256:fab47684d7ba1c3ea5f90aae2d906d2102fa8c94fa68e281aec2735a5b05f1ab

let c5 =
      ./slow/multi/5.dhall
        sha256:5f8e9e70e30fe600c3365d95fb9af9d1fbc1409f09b2ba56f06065938619c7de

let c6 =
      ./slow/multi/6.dhall
        sha256:f7cf45bb01a704ff2da13905024e0f3de381b9b884e9c17b230219dd0c1ceefd

let c7 =
      ./slow/multi/7.dhall
        sha256:00087127478efccf9b4d78f912c4b0a6f69272960327d60b91651bce76851e8c

let c8 =
      ./slow/multi/8.dhall
        sha256:8dc5af195571907762e7a3effa753577a25dc20981053173df3fd9e224fc2893

in  { result = [ c1, c2, c3, c4, c5, c6, c7, c8 ] }
