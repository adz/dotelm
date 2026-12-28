foreign module Control.Question exposing (Question, answer, ask, now, question)

import Task exposing (Task)


type Question answer


question : Task x (Question answer)


ask : Question answer -> Task String answer -> Task String ()


answer : Question answer -> Task String (Maybe (Result String answer))


now : Task x Int
