module Lainbit.Landing.Sisu (Page, sisuPages) where

import Prelude

import Data.Argonaut.Core (Json, stringify)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmpty
import Data.Foldable (sum)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..))
import Data.String as String
import Data.String.Regex as Regex
import Data.String.Regex.Flags as Flags
import Data.String.Regex.Unsafe (unsafeRegex)
import Lainbit.Dom.Intl as Intl
import Lainbit.Landing.Facts (College, Offer, Sisu)
import Lainbit.Search (fold)
import React.Basic (JSX)
import React.Basic.DOM as R
import React.Basic.DOM.Server (renderToStaticMarkup)

type Page = { file :: String, address :: String, text :: String }

type Entry = { offer :: Offer, college :: College }

type Group = { slug :: String, name :: String, rows :: Array Entry }

type Crumb = { name :: String, address :: String }

type Sheet =
  { address :: String
  , title :: String
  , heading :: String
  , description :: String
  , lead :: String
  , crumbs :: Array Crumb
  , body :: Array JSX
  }

slugOf :: String -> String
slugOf text = Regex.replace edges "" (Regex.replace others "-" (fold text))
  where
  others = unsafeRegex "[^a-z0-9]+" Flags.global
  edges = unsafeRegex "^-+|-+$" Flags.global

branded :: String -> String
branded title = if String.length title <= 51 then title <> ", lainbit" else title

grouped :: Int -> String
grouped amount = Intl.number "pt-BR" (Int.toNumber amount)

score :: Number -> String
score = Intl.fixed "pt-BR"

rowsOf :: Sisu -> Array Entry
rowsOf sisu = Array.mapMaybe (\offer -> { offer, college: _ } <$> Array.index sisu.colleges offer.college) sisu.offers

byCutoff :: Array Entry -> Array Entry
byCutoff = Array.sortBy (comparing (\row -> negate row.offer.cutoff))

groupsBy :: (Entry -> String) -> (Entry -> String) -> Array Entry -> Array Group
groupsBy key name rows = Array.groupAllBy (comparing key) rows <#> \group ->
  let
    first = NonEmpty.head group
  in
    { slug: key first, name: name first, rows: byCutoff (NonEmpty.toArray group) }

courses :: Array Entry -> Array Group
courses = groupsBy (slugOf <<< _.offer.course) _.offer.course

colleges :: Array Entry -> Array Group
colleges = groupsBy (slugOf <<< _.college.short) _.college.short

of_ :: College -> String
of_ college =
  if Array.any (\start -> String.indexOf (Pattern start) college.name == Just 0) [ "Instituto", "Centro", "Colégio" ] then "do " <> college.short
  else "da " <> college.short

seatsOf :: Array Entry -> Int
seatsOf rows = sum (rows <#> _.offer.seats)

edition :: Sisu -> String
edition sisu = "Sisu " <> sisu.edition

sisuPages :: String -> Sisu -> Array Page
sisuPages site sisu =
  [ page site (index sisu all courseList collegeList) ]
    <> (courseList <#> \group -> page site (coursePage sisu courseList group))
    <> (collegeList <#> \group -> page site (collegePage sisu collegeList group))
  where
  all = rowsOf sisu
  courseList = courses all
  collegeList = colleges all

page :: String -> Sheet -> Page
page site sheet =
  { file: String.drop 1 sheet.address <> ".html"
  , address: sheet.address
  , text: "<!doctype html>" <> renderToStaticMarkup (document site sheet)
  }

document :: String -> Sheet -> JSX
document site sheet =
  R.html
    { lang: "pt-BR"
    , children:
        [ R.head_
            [ R.meta { charSet: "utf-8" }
            , R.meta { name: "viewport", content: "width=device-width, initial-scale=1" }
            , R.title_ [ R.text sheet.title ]
            , R.meta { name: "description", content: sheet.description }
            , R.meta { name: "robots", content: "index, follow, max-image-preview:large, max-snippet:-1" }
            , R.meta { name: "theme-color", content: "#14111a" }
            , R.link { rel: "canonical", href: site <> sheet.address }
            , R.link { rel: "icon", href: "/logo.svg", type: "image/svg+xml" }
            , R.link { rel: "alternate icon", href: "/favicon.png" }
            , R.link { rel: "apple-touch-icon", href: "/touch-icon.png" }
            , R.meta { property: "og:type", content: "website" }
            , R.meta { property: "og:site_name", content: "lainbit" }
            , R.meta { property: "og:title", content: sheet.title }
            , R.meta { property: "og:description", content: sheet.description }
            , R.meta { property: "og:url", content: site <> sheet.address }
            , R.meta { property: "og:image", content: site <> "/social/pt.jpg" }
            , R.meta { property: "og:image:width", content: "1200" }
            , R.meta { property: "og:image:height", content: "630" }
            , R.meta { property: "og:locale", content: "pt_BR" }
            , R.meta { name: "twitter:card", content: "summary_large_image" }
            , R.link { rel: "stylesheet", href: "/fonts/gabarito/index.css" }
            , R.link { rel: "stylesheet", href: "/fonts/onest/index.css" }
            , R.link { rel: "stylesheet", href: "/landing.css" }
            , R.script { type: "application/ld+json", dangerouslySetInnerHTML: { __html: stringify (described site sheet) } }
            ]
        , R.body
            { className: "landing"
            , children:
                [ R.header
                    { className: "sheet-top"
                    , children:
                        [ R.a
                            { className: "landing-brand"
                            , href: "/"
                            , children: [ R.img { src: "/logo.svg", alt: "", width: "34", height: "34" }, R.span_ [ R.text "lainbit" ] ]
                            }
                        , R.nav
                            { className: "landing-nav"
                            , children:
                                [ R.a { href: "/sisu", children: [ R.text "Notas de corte" ] }
                                , R.a { className: "landing-button is-small", href: "/app#/vestibular/sisu", children: [ R.text "Abrir o app" ] }
                                ]
                            }
                        ]
                    }
                , R.main
                    { className: "sheet"
                    , children:
                        [ R.nav
                            { className: "sheet-crumbs"
                            , children: Array.intercalate [ R.span_ [ R.text "/" ] ] (sheet.crumbs <#> \crumb -> [ R.a { href: crumb.address, children: [ R.text crumb.name ] } ])
                            }
                        , R.h1_ [ R.text sheet.heading ]
                        , R.p { className: "landing-lead", children: [ R.text sheet.lead ] }
                        ]
                          <> sheet.body
                    }
                , R.footer
                    { className: "landing-bottom"
                    , children:
                        [ R.p_ [ R.text "Notas de corte da chamada regular, ampla concorrência. Fonte, dados abertos do MEC. O corte muda de um ano para o outro." ]
                        , R.nav_
                            [ R.a { href: "/", children: [ R.text "lainbit" ] }
                            , R.a { href: "/sisu", children: [ R.text "Notas de corte do Sisu" ] }
                            , R.a { href: "https://github.com/lainbit/lainbit", children: [ R.text "Código no GitHub" ] }
                            ]
                        ]
                    }
                ]
            }
        ]
    }

described :: String -> Sheet -> Json
described site sheet =
  encodeJson
    { "@context": "https://schema.org"
    , "@graph":
        [ encodeJson
            { "@type": "WebPage"
            , "@id": site <> sheet.address <> "#page"
            , url: site <> sheet.address
            , name: sheet.title
            , description: sheet.description
            , inLanguage: "pt-BR"
            , isPartOf: { "@id": site <> "/#website" }
            , breadcrumb: { "@id": site <> sheet.address <> "#crumbs" }
            }
        , encodeJson
            { "@type": "BreadcrumbList"
            , "@id": site <> sheet.address <> "#crumbs"
            , itemListElement: Array.mapWithIndex
                (\position crumb -> { "@type": "ListItem", position: position + 1, name: crumb.name, item: site <> crumb.address })
                sheet.crumbs
            }
        ]
    }

crumbsOf :: Sisu -> Array Crumb -> Array Crumb
crumbsOf sisu more = [ { name: "lainbit", address: "/" }, { name: "Notas de corte do " <> edition sisu, address: "/sisu" } ] <> more

figures :: Array { value :: String, label :: String } -> JSX
figures list =
  R.ul
    { className: "landing-figures sheet-figures"
    , children: list <#> \figure -> R.li_ [ R.strong_ [ R.text figure.value ], R.span_ [ R.text figure.label ] ]
    }

invite :: String -> String -> JSX
invite title text =
  R.aside
    { className: "sheet-invite tone-purple"
    , children:
        [ R.img { src: "/art/Society.webp", alt: "", width: "480", height: "400", loading: "lazy" }
        , R.div_
            [ R.h2_ [ R.text title ]
            , R.p_ [ R.text text ]
            , R.a { className: "landing-button", href: "/app#/vestibular/sisu", children: [ R.text "Comparar minha nota" ] }
            ]
        ]
    }

weights :: Offer -> JSX
weights offer =
  R.span
    { className: "sheet-weights"
    , children: Array.zipWith (\letter weight -> R.span { title: title letter, children: [ R.text (letter <> " " <> Intl.decimal "pt-BR" weight) ] }) [ "L", "H", "N", "M", "R" ] offer.weights
    }
  where
  title = case _ of
    "L" -> "Linguagens"
    "H" -> "Humanas"
    "N" -> "Natureza"
    "M" -> "Matemática"
    _ -> "Redação"

place :: Entry -> String
place row = row.offer.campus <> ", " <> row.offer.city <> " (" <> row.college.state <> ")"

table :: Array String -> Array (Array JSX) -> JSX
table heads body =
  R.div
    { className: "sheet-table"
    , children:
        [ R.table_
            [ R.thead_ [ R.tr_ (heads <#> \head -> R.th_ [ R.text head ]) ]
            , R.tbody_ (body <#> \cells -> R.tr_ (cells <#> \cell -> R.td_ [ cell ]))
            ]
        ]
    }

block :: String -> Array JSX -> JSX
block title children = R.section { className: "sheet-block", children: [ R.h2_ [ R.text title ] ] <> children }

links :: Array Group -> JSX
links groups =
  R.ul
    { className: "sheet-links"
    , children: groups <#> \group -> R.li_ [ R.a { href: "/sisu/" <> group.slug, children: [ R.text group.name ] } ]
    }

popular :: Array Group -> Array Group
popular = Array.take 24 <<< Array.sortBy (comparing (\group -> negate (Array.length group.rows)))

coursePage :: Sisu -> Array Group -> Group -> Sheet
coursePage sisu all group =
  { address: "/sisu/" <> group.slug
  , title: branded ("Nota de corte de " <> group.name <> " no " <> edition sisu)
  , heading: "Nota de corte de " <> group.name <> " no " <> edition sisu
  , description: "Notas de corte de " <> group.name <> " em " <> show places <> " ofertas do " <> edition sisu <> ", com vagas, turno e pesos." <> maybe "" (\row -> " A maior foi " <> score row.offer.cutoff <> ", " <> of_ row.college <> ".") top
  , lead: group.name <> " teve " <> grouped (seatsOf group.rows) <> " vagas de ampla concorrência em " <> show places <> " ofertas de " <> show (Array.length (Array.nub (group.rows <#> _.college.short))) <> " instituições." <> highest <> lowest
  , crumbs: crumbsOf sisu [ { name: group.name, address: "/sisu/" <> group.slug } ]
  , body:
      [ figures
          [ { value: maybe "" (score <<< _.offer.cutoff) top, label: "maior nota de corte" }
          , { value: maybe "" (score <<< _.offer.cutoff) bottom, label: "menor nota de corte" }
          , { value: grouped (seatsOf group.rows), label: "vagas na ampla" }
          , { value: show places, label: "ofertas" }
          ]
      , invite ("Sua nota passa em " <> group.name <> "?") "Faça um simulado do ENEM no lainbit ou digite suas notas. O app mostra em quais desses cursos você passaria, já com os pesos de cada um."
      , block ("Todas as notas de corte de " <> group.name)
          [ table [ "Instituição", "Local", "Turno", "Vagas", "Pesos", "Corte" ]
              ( group.rows <#> \row ->
                  [ R.a { href: "/sisu/" <> slugOf row.college.short, title: row.college.name, children: [ R.text row.college.short ] }
                  , R.text (place row)
                  , R.text (row.offer.shift <> ", " <> row.offer.degree)
                  , R.text (show row.offer.seats)
                  , weights row.offer
                  , R.strong_ [ R.text (score row.offer.cutoff) ]
                  ]
              )
          ]
      , block "Outros cursos" [ links (Array.filter (\other -> other.slug /= group.slug) (popular all)) ]
      ]
  }
  where
  places = Array.length group.rows
  top = Array.head group.rows
  bottom = Array.last group.rows
  highest = maybe "" (\row -> " A maior nota de corte foi " <> score row.offer.cutoff <> ", " <> of_ row.college <> " em " <> row.offer.city <> ".") top
  lowest = maybe "" (\row -> " A menor foi " <> score row.offer.cutoff <> ", " <> of_ row.college <> " em " <> row.offer.city <> ".") bottom

collegePage :: Sisu -> Array Group -> Group -> Sheet
collegePage sisu all group =
  { address: "/sisu/" <> group.slug
  , title: branded ("Notas de corte " <> named <> " no " <> edition sisu)
  , heading: "Notas de corte " <> named <> " no " <> edition sisu
  , description: "Notas de corte " <> named <> " no " <> edition sisu <> " em " <> show (Array.length group.rows) <> " cursos, com vagas, turno e pesos." <> maybe "" (\row -> " A maior foi " <> score row.offer.cutoff <> ", em " <> row.offer.course <> ".") (Array.head group.rows)
  , lead: college.name <> " (" <> college.state <> ") ofereceu " <> show (Array.length group.rows) <> " cursos com " <> grouped (seatsOf group.rows) <> " vagas de ampla concorrência." <> highest
  , crumbs: crumbsOf sisu [ { name: college.short, address: "/sisu/" <> group.slug } ]
  , body:
      [ figures
          [ { value: show (Array.length group.rows), label: "cursos" }
          , { value: grouped (seatsOf group.rows), label: "vagas na ampla" }
          , { value: maybe "" (score <<< _.offer.cutoff) (Array.head group.rows), label: "maior nota de corte" }
          , { value: maybe "" (score <<< _.offer.cutoff) (Array.last group.rows), label: "menor nota de corte" }
          ]
      , invite ("Sua nota passa " <> if String.take 2 named == "do" then "no " <> college.short <> "?" else "na " <> college.short <> "?") "Faça um simulado do ENEM no lainbit ou digite suas notas. O app mostra em quais cursos você passaria, já com os pesos de cada um."
      , block ("Cursos " <> named)
          [ table [ "Curso", "Local", "Turno", "Vagas", "Pesos", "Corte" ]
              ( group.rows <#> \row ->
                  [ R.a { href: "/sisu/" <> slugOf row.offer.course, children: [ R.text row.offer.course ] }
                  , R.text (row.offer.campus <> ", " <> row.offer.city)
                  , R.text (row.offer.shift <> ", " <> row.offer.degree)
                  , R.text (show row.offer.seats)
                  , weights row.offer
                  , R.strong_ [ R.text (score row.offer.cutoff) ]
                  ]
              )
          ]
      , block ("Outras instituições " <> state college.state) [ links neighbours ]
      ]
  }
  where
  college = maybe { short: group.name, name: group.name, state: "" } _.college (Array.head group.rows)
  named = of_ college
  highest = maybe "" (\row -> " A maior nota de corte foi " <> score row.offer.cutoff <> ", em " <> row.offer.course <> ".") (Array.head group.rows)
  neighbours = Array.filter (\other -> other.slug /= group.slug && map _.college.state (Array.head other.rows) == Just college.state) all

state :: String -> String
state code = "em " <> code

index :: Sisu -> Array Entry -> Array Group -> Array Group -> Sheet
index sisu all courseList collegeList =
  { address: "/sisu"
  , title: "Notas de corte do " <> edition sisu <> " por curso e instituição, lainbit"
  , heading: "Notas de corte do " <> edition sisu
  , description: "Notas de corte de " <> grouped (Array.length all) <> " ofertas da chamada regular do " <> edition sisu <> ", por curso e por instituição, com vagas e pesos. Compare com a sua nota de graça."
  , lead: "As notas de corte da chamada regular do " <> edition sisu <> " na ampla concorrência, de " <> show (Array.length collegeList) <> " instituições. Escolha um curso ou uma instituição para ver todas as notas, vagas e pesos."
  , crumbs: crumbsOf sisu []
  , body:
      [ figures
          [ { value: grouped (Array.length all), label: "ofertas" }
          , { value: grouped (Array.length courseList), label: "cursos" }
          , { value: show (Array.length collegeList), label: "instituições" }
          , { value: grouped (seatsOf all), label: "vagas na ampla" }
          ]
      , invite "Descubra onde sua nota passa" "Faça um simulado do ENEM no lainbit ou digite suas notas, e veja todos os cursos em que você passaria, já com os pesos de cada um."
      , block "Cursos mais oferecidos" [ links (popular courseList) ]
      , block "Todos os cursos" [ links (Array.sortBy (comparing _.slug) courseList) ]
      , block "Instituições por estado"
          ( Array.groupAllBy (comparing stateOf) collegeList <#> \group ->
              R.div
                { className: "sheet-state"
                , children:
                    [ R.h3_ [ R.text (stateOf (NonEmpty.head group)) ]
                    , links (NonEmpty.toArray group)
                    ]
                }
          )
      ]
  }
  where
  stateOf group = fromMaybe "" (_.college.state <$> Array.head group.rows)
