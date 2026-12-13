-- Single hash-protected child with normalize-heavy burden
-- (~0.5s to beta-normalize `slow/normalize.dhall` during Code-mode load).
let slow =
      ./slow/normalize.dhall
        sha256:b754f76e24d7a16bb60d5de8448c346d814d4f429b4791ac2a653bd46e58056e

in  { result = slow }
