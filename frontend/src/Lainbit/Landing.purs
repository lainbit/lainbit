module Lainbit.Landing (Page, pages) where

import Prelude

import Data.Argonaut.Core (Json, stringify)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Foldable (foldMap)
import Data.Maybe (Maybe(..), maybe)
import Data.String (Pattern(..))
import Data.String as String
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Landing.Facts (Sources, found)
import Lainbit.Landing.Llms (llms, llmsFull)
import Lainbit.Landing.Sisu (sisuPages)
import Lainbit.Tone (trackTone)
import Lainbit.Words.Landing (Card, Stop, Words, english, portuguese)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.DOM.SVG as SVG
import React.Basic.DOM.Server (renderToStaticMarkup)

type Page = { file :: String, text :: String }

site :: String
site = "https://lainbit.com"

source :: String
source = "https://github.com/lainbit/lainbit"

pages :: Sources -> Effect (Array Page)
pages sources = do
  known <- found sources
  let
    sheets = sisuPages site known.sisu
    addresses = [ "/", "/en" ] <> (sheets <#> _.address)
  pure $
    (sheets <#> \{ file, text } -> { file, text })
      <>
        [ { file: "index.html", text: render (portuguese known.facts) }
        , { file: "en.html", text: render (english known.facts) }
        , { file: "llms.txt", text: llms site known }
        , { file: "llms-full.txt", text: llmsFull site known }
        , { file: "robots.txt", text: robots }
        , { file: "sitemap.xml", text: sitemap addresses }
        ]

robots :: String
robots = "User-agent: *\nDisallow: /app\nSitemap: " <> site <> "/sitemap.xml\n"

sitemap :: Array String -> String
sitemap addresses =
  "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\" xmlns:xhtml=\"http://www.w3.org/1999/xhtml\">\n"
    <> foldMap entry addresses
    <> "</urlset>\n"
  where
  entry address =
    "  <url>\n    <loc>" <> site <> address <> "</loc>\n"
      <> (if address == "/" || address == "/en" then alternate "pt-BR" "/" <> alternate "en" "/en" <> alternate "x-default" "/" else "")
      <> "  </url>\n"
  alternate tag address = "    <xhtml:link rel=\"alternate\" hreflang=\"" <> tag <> "\" href=\"" <> site <> address <> "\"/>\n"

render :: Words -> String
render words = "<!doctype html>" <> renderToStaticMarkup (document words)

document :: Words -> JSX
document words =
  R.html
    { lang: words.tag
    , children:
        [ R.head_ (heading words)
        , R.body { className: "landing", children: body words }
        ]
    }

heading :: Words -> Array JSX
heading words =
  [ R.meta { charSet: "utf-8" }
  , R.meta { name: "viewport", content: "width=device-width, initial-scale=1" }
  , R.title_ [ R.text words.title ]
  , R.meta { name: "description", content: words.description }
  , R.meta { name: "robots", content: "index, follow, max-image-preview:large, max-snippet:-1, max-video-preview:-1" }
  , R.meta { name: "theme-color", content: "#14111a" }
  , R.meta { name: "application-name", content: "lainbit" }
  , R.link { rel: "canonical", href: site <> words.address }
  , R.link { rel: "alternate", hrefLang: "pt-BR", href: site <> "/" }
  , R.link { rel: "alternate", hrefLang: "en", href: site <> "/en" }
  , R.link { rel: "alternate", hrefLang: "x-default", href: site <> "/" }
  , R.link { rel: "alternate", type: "text/markdown", title: "llms.txt", href: site <> "/llms.txt" }
  , R.link { rel: "icon", href: "/logo.svg", type: "image/svg+xml" }
  , R.link { rel: "alternate icon", href: "/favicon.png" }
  , R.link { rel: "apple-touch-icon", href: "/touch-icon.png" }
  , R.meta { property: "og:type", content: "website" }
  , R.meta { property: "og:site_name", content: "lainbit" }
  , R.meta { property: "og:title", content: words.title }
  , R.meta { property: "og:description", content: words.description }
  , R.meta { property: "og:url", content: site <> words.address }
  , R.meta { property: "og:image", content: site <> words.social.image }
  , R.meta { property: "og:image:type", content: "image/jpeg" }
  , R.meta { property: "og:image:width", content: "1200" }
  , R.meta { property: "og:image:height", content: "630" }
  , R.meta { property: "og:image:alt", content: words.social.alt }
  , R.meta { property: "og:locale", content: words.social.locale }
  , R.meta { property: "og:locale:alternate", content: if words.social.locale == "pt_BR" then "en_US" else "pt_BR" }
  , R.meta { name: "twitter:card", content: "summary_large_image" }
  , R.meta { name: "twitter:title", content: words.title }
  , R.meta { name: "twitter:description", content: words.description }
  , R.meta { name: "twitter:image", content: site <> words.social.image }
  , R.meta { name: "twitter:image:alt", content: words.social.alt }
  , R.link { rel: "stylesheet", href: "/fonts/gabarito/index.css" }
  , R.link { rel: "stylesheet", href: "/fonts/onest/index.css" }
  , R.link { rel: "stylesheet", href: "/landing.css" }
  , R.script { src: "/door.js" }
  , R.script { type: "application/ld+json", dangerouslySetInnerHTML: { __html: stringify (described words) } }
  ]

described :: Words -> Json
described words =
  encodeJson
    { "@context": "https://schema.org"
    , "@graph":
        [ encodeJson
            { "@type": "Organization"
            , "@id": site <> "/#organization"
            , name: "lainbit"
            , url: site <> "/"
            , logo: site <> "/icon-512.png"
            , sameAs: [ source ]
            }
        , encodeJson
            { "@type": "WebSite"
            , "@id": site <> "/#website"
            , name: "lainbit"
            , url: site <> "/"
            , inLanguage: [ "pt-BR", "en" ]
            , publisher: reference "/#organization"
            }
        , encodeJson
            { "@type": "WebPage"
            , "@id": page <> "#page"
            , url: page
            , name: words.title
            , description: words.description
            , inLanguage: words.tag
            , isPartOf: reference "/#website"
            , primaryImageOfPage: { "@type": "ImageObject", url: site <> words.social.image, width: 1200, height: 630 }
            , mainEntity: reference (words.address <> "#app")
            }
        , encodeJson
            { "@type": "WebApplication"
            , "@id": page <> "#app"
            , name: "lainbit"
            , url: site <> "/app"
            , description: words.description
            , inLanguage: words.tag
            , applicationCategory: "EducationalApplication"
            , operatingSystem: "Web"
            , browserRequirements: "Requires JavaScript"
            , isAccessibleForFree: true
            , image: site <> words.shot.file
            , screenshot: site <> words.shot.file
            , featureList: words.trail.stops <#> _.title
            , publisher: reference "/#organization"
            , offers: { "@type": "Offer", price: "0", priceCurrency: "BRL" }
            }
        , encodeJson
            { "@type": "FAQPage"
            , "@id": page <> "#questions"
            , inLanguage: words.tag
            , mainEntity: words.questions.list <#> \{ question, answer } ->
                { "@type": "Question"
                , name: question
                , acceptedAnswer: { "@type": "Answer", text: answer }
                }
            }
        ]
    }
  where
  page = site <> words.address
  reference address = { "@id": site <> address }

body :: Words -> Array JSX
body words =
  [ R.main_
      [ hero words
      , showcase words
      , trail words
      , R.div_ (words.courses <#> course)
      , questions words
      , closing words
      ]
  , colophon words
  ]

brand :: Words -> JSX
brand words =
  R.a
    { className: "landing-brand"
    , href: words.address
    , children: [ R.img { src: "/logo.svg", alt: "", width: "34", height: "34" }, R.span_ [ R.text "lainbit" ] ]
    }

hero :: Words -> JSX
hero words =
  R.section
    { className: "landing-hero"
    , children:
        [ R.header
            { className: "landing-top"
            , children:
                [ brand words
                , R.nav
                    { className: "landing-nav"
                    , children:
                        [ R.a { href: words.other.address, hrefLang: words.other.tag, children: [ R.text words.other.name ] }
                        , R.a { className: "landing-button is-small", href: "/app", children: [ R.text words.open ] }
                        ]
                    }
                ]
            }
        , R.div
            { className: "landing-hero-text"
            , children:
                [ R.h1_ (marked words.hero.title words.hero.mark)
                , R.p { className: "landing-lead", children: [ R.text words.hero.lead ] }
                , R.div
                    { className: "landing-actions"
                    , children:
                        [ R.a { className: "landing-button", href: "/app", children: [ R.text words.hero.start ] }
                        , R.a { className: "landing-button is-source", href: source, children: [ github, R.text words.hero.source ] }
                        ]
                    }
                , if words.hero.logos then logos else empty
                ]
            }
        , R.div
            { className: "landing-props"
            , _aria: Object.singleton "hidden" "true"
            , children: props <#> \name -> R.img { className: "is-" <> name, src: "/props/" <> name <> ".webp", alt: "" }
            }
        ]
    }

props :: Array String
props = [ "calendar", "pencil", "clock", "flask", "globe", "cards", "plant", "flame" ]

showcase :: Words -> JSX
showcase words =
  R.section
    { className: "landing-showcase"
    , children:
        [ R.div
            { className: "landing-showcase-stage"
            , children:
                [ R.p { className: "landing-note is-next", children: [ R.span_ [ R.text words.notes.next ], arrow ] }
                , R.figure
                    { className: "landing-shot"
                    , children: [ R.img { src: words.shot.file, alt: words.shot.alt, width: "1456", height: "817" } ]
                    }
                , R.p { className: "landing-note is-finish", children: [ R.span_ [ R.text words.notes.finish ], arrow ] }
                , R.div { className: "landing-petals", _aria: Object.singleton "hidden" "true", children: Array.replicate 14 (R.i_ []) }
                , R.img { className: "landing-friend", src: "/scenery/night-friend.webp", alt: "", width: "340", height: "300" }
                ]
            }
        ]
    }

marked :: String -> String -> Array JSX
marked title mark = case String.indexOf (Pattern mark) title of
  Nothing -> [ R.text title ]
  Just at ->
    [ R.text (String.take at title)
    , R.img { className: "landing-buddy", src: "/art/bit.webp", alt: "", width: "480", height: "400" }
    , R.span
        { className: "landing-mark"
        , children:
            [ R.text mark
            , SVG.svg
                { viewBox: "0 0 200 20"
                , preserveAspectRatio: "none"
                , _aria: Object.singleton "hidden" "true"
                , children: [ SVG.path { d: "M4 13 C 50 5, 120 3, 196 10", pathLength: "1" } ]
                }
            ]
        }
    , R.text (String.drop (at + String.length mark) title)
    ]

github :: JSX
github =
  SVG.svg
    { viewBox: "0 0 16 16"
    , width: "20"
    , height: "20"
    , _aria: Object.singleton "hidden" "true"
    , children:
        [ SVG.path
            { fill: "currentColor"
            , d: "M8 0C3.58 0 0 3.58 0 8c0 3.54 2.29 6.53 5.47 7.59.4.07.55-.17.55-.38 0-.19-.01-.82-.01-1.49-2.01.37-2.53-.49-2.69-.94-.09-.23-.48-.94-.82-1.13-.28-.15-.68-.52-.01-.53.63-.01 1.08.58 1.23.82.72 1.21 1.87.87 2.33.66.07-.52.28-.87.51-1.07-1.78-.2-3.64-.89-3.64-3.95 0-.87.31-1.59.82-2.15-.08-.2-.36-1.02.08-2.12 0 0 .67-.21 2.2.82.64-.18 1.32-.27 2-.27.68 0 1.36.09 2 .27 1.53-1.04 2.2-.82 2.2-.82.44 1.1.16 1.92.08 2.12.51.56.82 1.27.82 2.15 0 3.07-1.87 3.75-3.65 3.95.29.25.54.73.54 1.48 0 1.07-.01 1.93-.01 2.2 0 .21.15.46.55.38A8.013 8.013 0 0016 8c0-4.42-3.58-8-8-8z"
            }
        ]
    }

arrow :: JSX
arrow =
  SVG.svg
    { className: "landing-arrow"
    , viewBox: "0 0 120 60"
    , _aria: Object.singleton "hidden" "true"
    , children:
        [ SVG.path { d: "M6 10 C 30 44, 70 54, 108 40" }
        , SVG.path { d: "M94 30 L 109 40 L 95 52" }
        ]
    }

titled :: String -> String -> JSX
titled title prop = R.h2_ [ R.text title, R.img { className: "landing-inline", src: prop, alt: "", width: "200", height: "280" } ]

trail :: Words -> JSX
trail words =
  R.section
    { className: "landing-section landing-trail"
    , children:
        [ titled words.trail.title words.trail.prop
        , R.p { className: "landing-lead", children: [ R.text words.trail.lead ] }
        , R.ol
            { className: "landing-steps"
            , children: Array.mapWithIndex stop words.trail.stops
            }
        ]
    }

stop :: Int -> Stop -> JSX
stop index { tone, art, title, text, shot } =
  R.li
    { className: "landing-step tone-" <> tone
    , children:
        [ R.div
            { className: "landing-step-text"
            , children:
                [ R.span { className: "landing-step-number", children: [ R.text ("0" <> show (index + 1)) ] }
                , R.h3_ [ R.text title ]
                , R.p_ [ R.text text ]
                ]
            }
        , R.div
            { className: "landing-step-scene" <> maybe " is-art" (const "") shot
            , children: case shot of
                Just { file, alt } ->
                  [ R.figure_ [ R.img { src: file, alt, width: "1456", height: "817", loading: "lazy" } ]
                  , R.img { className: "landing-step-friend", src: art, alt: "", width: "480", height: "400", loading: "lazy" }
                  ]
                Nothing ->
                  [ R.img { className: "landing-step-art", src: art, alt: "", width: "480", height: "400", loading: "lazy" } ]
            }
        ]
    }

course :: { title :: String, prop :: String, lead :: String, cards :: Array Card } -> JSX
course { title, prop, lead, cards } =
  R.section
    { className: "landing-section landing-course"
    , children:
        [ titled title prop
        , R.p { className: "landing-lead", children: [ R.text lead ] }
        , R.ol
            { className: "landing-cards"
            , children: cards <#> card
            }
        ]
    }

card :: Card -> JSX
card { name, note, summary, track } =
  R.li
    { className: "landing-card tone-" <> trackTone track
    , children:
        [ R.img { className: "landing-card-prop", src: "/props/" <> track <> ".webp", alt: "", width: "200", height: "280", loading: "lazy" }
        , R.span_ [ R.text note ]
        , R.h3_ [ R.text name ]
        , R.p_ [ R.text summary ]
        ]
    }

logos :: JSX
logos =
  R.ul
    { className: "landing-hero-logos"
    , children: exams <#> \(Tuple file name) ->
        R.li_ [ R.img { src: "/exams/" <> file, alt: name, height: "40" } ]
    }
  where
  exams = [ Tuple "enem.svg" "ENEM", Tuple "fuvest.webp" "Fuvest", Tuple "unicamp.svg" "Unicamp" ]

questions :: Words -> JSX
questions words =
  R.section
    { className: "landing-section landing-questions"
    , id: "faq"
    , children:
        [ titled words.questions.title "/props/cards.webp"
        , R.div
            { className: "landing-answers"
            , children: words.questions.list <#> \{ question, answer } ->
                R.details_
                  [ R.summary_ [ R.h3_ [ R.text question ] ]
                  , R.p_ [ R.text answer ]
                  ]
            }
        ]
    }

closing :: Words -> JSX
closing words =
  R.section
    { className: "landing-closing"
    , children:
        [ R.div
            { className: "landing-closing-stage"
            , children:
                [ R.h2_ [ R.text words.closing.title ]
                , R.p { className: "landing-lead", children: [ R.text words.closing.text ] }
                , R.a { className: "landing-button", href: "/app", children: [ R.text words.closing.start ] }
                , R.img { className: "landing-closing-friend", src: "/scenery/evening-friend.webp", alt: "", width: "340", height: "300", loading: "lazy" }
                ]
            }
        ]
    }

colophon :: Words -> JSX
colophon words =
  R.footer
    { className: "landing-bottom"
    , children:
        [ brand words
        , R.p_ [ R.text words.footer.made ]
        , R.nav_ $
            (words.footer.links <#> \link -> R.a { href: link.address, children: [ R.text link.name ] })
              <>
                [ R.a { href: source, children: [ R.text words.footer.source ] }
                , R.a { href: "/llms.txt", children: [ R.text "llms.txt" ] }
                , R.a { href: words.other.address, hrefLang: words.other.tag, children: [ R.text words.other.name ] }
                ]
        ]
    }
