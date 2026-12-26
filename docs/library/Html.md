# Html

In the package elm/html. To use it: `dotelm install elm/html`

This file is organized roughly in order of popularity. The tags which you'd
expect to use frequently will be closer to the top.

## Html

```elm
type alias Html msg = VirtualDom.Node msg
```

The core building block used to build up HTML. Here we create an `Html`
value with no attributes and one child:

    hello : Html msg
    hello =
      div [] [ text "Hello!" ]

## Attribute

```elm
type alias Attribute msg = VirtualDom.Attribute msg
```

Set attributes on your `Html`. Learn more in the
[`Html.Attributes`](Html.Attributes.md) module.

## text

```elm
text : String -> Html msg
```

Just put plain text in the DOM. It will escape the string so that it appears
exactly as you specify.

    text "Hello World!"

## node

```elm
node : String -> List (Attribute msg) -> List (Html msg) -> Html msg
```

General way to create HTML nodes. It is used to define all of the helper
functions in this library.

    div : List (Attribute msg) -> List (Html msg) -> Html msg
    div attributes children =
        node "div" attributes children

You can use this to create custom nodes if you need to create something that
is not covered by the helper functions in this library.

## map

```elm
map : (a -> msg) -> Html a -> Html msg
```

Transform the messages produced by some `Html`. In the following example,
we have `viewButton` that produces `()` messages, and we transform those values
into `Msg` values in `view`.

    type Msg = Left | Right

    view : model -> Html Msg
    view model =
      div []
        [ map (\_ -> Left) (viewButton "Left")
        , map (\_ -> Right) (viewButton "Right")
        ]

    viewButton : String -> Html ()
    viewButton name =
      button [ onClick () ] [ text name ]

If you are growing your project as recommended in [the official
guide](https://guide.elm-lang.org/), this should not come in handy in most
projects. Usually it is easier to just pass things in as arguments.

**Note:** Some folks have tried to use this to make “components” in their
projects, but they run into the fact that components are objects. Both are
local mutable state with methods. Elm is not an object-oriented language, so
you run into all sorts of friction if you try to use it like one. I definitely
recommend against going down that path! Instead, make the simplest function
possible and repeat.

## h1

```elm
h1 : List (Attribute msg) -> List (Html msg) -> Html msg
```

## h2

```elm
h2 : List (Attribute msg) -> List (Html msg) -> Html msg
```

## h3

```elm
h3 : List (Attribute msg) -> List (Html msg) -> Html msg
```

## h4

```elm
h4 : List (Attribute msg) -> List (Html msg) -> Html msg
```

## h5

```elm
h5 : List (Attribute msg) -> List (Html msg) -> Html msg
```

## h6

```elm
h6 : List (Attribute msg) -> List (Html msg) -> Html msg
```

## div

```elm
div : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a generic container with no special meaning.

## p

```elm
p : List (Attribute msg) -> List (Html msg) -> Html msg
```

Defines a portion that should be displayed as a paragraph.

## hr

```elm
hr : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a thematic break between paragraphs of a section or article or
any longer content.

## pre

```elm
pre : List (Attribute msg) -> List (Html msg) -> Html msg
```

Indicates that its content is preformatted and that this format must be
preserved.

## blockquote

```elm
blockquote : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a content that is quoted from another source.

## span

```elm
span : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents text with no specific meaning. This has to be used when no other
text-semantic element conveys an adequate meaning, which, in this case, is
often brought by global attributes like `class`, `lang`, or `dir`.

## a

```elm
a : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a hyperlink, linking to another resource.

## code

```elm
code : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents computer code.

## em

```elm
em : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents emphasized text, like a stress accent.

## strong

```elm
strong : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents especially important text.

## i

```elm
i : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents some text in an alternate voice or mood, or at least of
different quality, such as a taxonomic designation, a technical term, an
idiomatic phrase, a thought, or a ship name.

## b

```elm
b : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a text which to which attention is drawn for utilitarian
purposes. It doesn't convey extra importance and doesn't imply an alternate
voice.

## u

```elm
u : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a non-textual annotation for which the conventional
presentation is underlining, such labeling the text as being misspelt or
labeling a proper name in Chinese text.

## sub

```elm
sub : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represent a subscript.

## sup

```elm
sup : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represent a superscript.

## br

```elm
br : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a line break.

## ol

```elm
ol : List (Attribute msg) -> List (Html msg) -> Html msg
```

Defines an ordered list of items.

## ul

```elm
ul : List (Attribute msg) -> List (Html msg) -> Html msg
```

Defines an unordered list of items.

## li

```elm
li : List (Attribute msg) -> List (Html msg) -> Html msg
```

Defines a item of an enumeration list.

## dl

```elm
dl : List (Attribute msg) -> List (Html msg) -> Html msg
```

Defines a definition list, that is, a list of terms and their associated
definitions.

## dt

```elm
dt : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a term defined by the next `dd`.

## dd

```elm
dd : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents the definition of the terms immediately listed before it.

## img

```elm
img : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents an image.

## iframe

```elm
iframe : List (Attribute msg) -> List (Html msg) -> Html msg
```

Embedded an HTML document.

## canvas

```elm
canvas : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a bitmap area for graphics rendering.

## math

```elm
math : List (Attribute msg) -> List (Html msg) -> Html msg
```

Defines a mathematical formula.

## form

```elm
form : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a form, consisting of controls, that can be submitted to a
server for processing.

## input

```elm
input : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a typed data field allowing the user to edit the data.

## textarea

```elm
textarea : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a multiline text edit control.

## button

```elm
button : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a button.

## select

```elm
select : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a control allowing selection among a set of options.

## option

```elm
option : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents an option in a `select` element or a suggestion of a `datalist`
element.

## section

```elm
section : List (Attribute msg) -> List (Html msg) -> Html msg
```

Defines a section in a document.

## nav

```elm
nav : List (Attribute msg) -> List (Html msg) -> Html msg
```

Defines a section that contains only navigation links.

## article

```elm
article : List (Attribute msg) -> List (Html msg) -> Html msg
```

Defines self-contained content that could exist independently of the rest
of the content.

## aside

```elm
aside : List (Attribute msg) -> List (Html msg) -> Html msg
```

Defines some content loosely related to the page content. If it is removed,
the remaining content still makes sense.

## header

```elm
header : List (Attribute msg) -> List (Html msg) -> Html msg
```

Defines the header of a page or section. It often contains a logo, the
title of the web site, and a navigational table of content.

## footer

```elm
footer : List (Attribute msg) -> List (Html msg) -> Html msg
```

Defines the footer for a page or section. It often contains a copyright
notice, some links to legal information, or addresses to give feedback.

## address

```elm
address : List (Attribute msg) -> List (Html msg) -> Html msg
```

Defines a section containing contact information.

## main_

```elm
main_ : List (Attribute msg) -> List (Html msg) -> Html msg
```

Defines the main or important content in the document. There is only one
`main` element in the document.

## figure

```elm
figure : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a figure illustrated as part of the document.

## figcaption

```elm
figcaption : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents the legend of a figure.

## table

```elm
table : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents data with more than one dimension.

## caption

```elm
caption : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents the title of a table.

## colgroup

```elm
colgroup : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a set of one or more columns of a table.

## col

```elm
col : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a column of a table.

## tbody

```elm
tbody : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents the block of rows that describes the concrete data of a table.

## thead

```elm
thead : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents the block of rows that describes the column labels of a table.

## tfoot

```elm
tfoot : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents the block of rows that describes the column summaries of a table.

## tr

```elm
tr : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a row of cells in a table.

## td

```elm
td : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a data cell in a table.

## th

```elm
th : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a header cell in a table.

## fieldset

```elm
fieldset : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a set of controls.

## legend

```elm
legend : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents the caption for a `fieldset`.

## label

```elm
label : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents the caption of a form control.

## datalist

```elm
datalist : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a set of predefined options for other controls.

## optgroup

```elm
optgroup : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a set of options, logically grouped.

## output

```elm
output : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents the result of a calculation.

## progress

```elm
progress : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents the completion progress of a task.

## meter

```elm
meter : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a scalar measurement (or a fractional value), within a known
range.

## audio

```elm
audio : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a sound or audio stream.

## video

```elm
video : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a video, the associated audio and captions, and controls.

## source

```elm
source : List (Attribute msg) -> List (Html msg) -> Html msg
```

Allows authors to specify alternative media resources for media elements
like `video` or `audio`.

## track

```elm
track : List (Attribute msg) -> List (Html msg) -> Html msg
```

Allows authors to specify timed text track for media elements like `video`
or `audio`.

## embed

```elm
embed : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a integration point for an external, often non-HTML,
application or interactive content.

## object

```elm
object : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents an external resource, which is treated as an image, an HTML
sub-document, or an external resource to be processed by a plug-in.

## param

```elm
param : List (Attribute msg) -> List (Html msg) -> Html msg
```

Defines parameters for use by plug-ins invoked by `object` elements.

## ins

```elm
ins : List (Attribute msg) -> List (Html msg) -> Html msg
```

Defines an addition to the document.

## del

```elm
del : List (Attribute msg) -> List (Html msg) -> Html msg
```

Defines a removal from the document.

## small

```elm
small : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a side comment, that is, text like a disclaimer or a
copyright, which is not essential to the comprehension of the document.

## cite

```elm
cite : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents the title of a work.

## dfn

```elm
dfn : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a term whose definition is contained in its nearest ancestor
content.

## abbr

```elm
abbr : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents an abbreviation or an acronym; the expansion of the
abbreviation can be represented in the title attribute.

## time

```elm
time : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a date and time value; the machine-readable equivalent can be
represented in the datetime attribute.

## var

```elm
var : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a variable. Specific cases where it should be used include an
actual mathematical expression or programming context, an identifier
representing a constant, a symbol identifying a physical quantity, a function
parameter, or a mere placeholder in prose.

## samp

```elm
samp : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents the output of a program or a computer.

## kbd

```elm
kbd : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents user input, often from the keyboard, but not necessarily; it
may represent other input, like transcribed voice commands.

## s

```elm
s : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents content that is no longer accurate or relevant.

## q

```elm
q : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents an inline quotation.

## mark

```elm
mark : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents text highlighted for reference purposes, that is for its
relevance in another context.

## ruby

```elm
ruby : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents content to be marked with ruby annotations, short runs of text
presented alongside the text. This is often used in conjunction with East Asian
language where the annotations act as a guide for pronunciation, like the
Japanese furigana.

## rt

```elm
rt : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents the text of a ruby annotation.

## rp

```elm
rp : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents parenthesis around a ruby annotation, used to display the
annotation in an alternate way by browsers not supporting the standard display
for annotations.

## bdi

```elm
bdi : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents text that must be isolated from its surrounding for
bidirectional text formatting. It allows embedding a span of text with a
different, or unknown, directionality.

## bdo

```elm
bdo : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents the directionality of its children, in order to explicitly
override the Unicode bidirectional algorithm.

## wbr

```elm
wbr : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a line break opportunity, that is a suggested point for
wrapping text in order to improve readability of text split on several lines.

## details

```elm
details : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a widget from which the user can obtain additional information
or controls.

## summary

```elm
summary : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a summary, caption, or legend for a given `details`.

## menuitem

```elm
menuitem : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a command that the user can invoke.

## menu

```elm
menu : List (Attribute msg) -> List (Html msg) -> Html msg
```

Represents a list of commands.
