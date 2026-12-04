# End an IQB Studio Lite session

End an IQB Studio Lite session

## Usage

``` r
logout_studio(login)
```

## Arguments

- login:

  A
  [LoginStudio](https://iqb-research.github.io/eatPrepTBA/reference/LoginStudio-class.md)
  object returned by
  [`login_studio()`](https://iqb-research.github.io/eatPrepTBA/reference/login_studio.md).

## Value

Invisibly returns `TRUE` after Studio confirms the logout.

## Details

Requires Studio Lite 21.0.0 or later and a valid access token for a
known session. All objects using that Studio session lose access when it
ends. The refresh token is discarded at login. If Studio rejects an
expired access token, log in again and pass the new login object to
`logout_studio()`. The session ID is kept in memory so Studio can resume
the session on login.

## See also

[`login_studio()`](https://iqb-research.github.io/eatPrepTBA/reference/login_studio.md)
