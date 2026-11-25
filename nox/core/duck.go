package core

import "fmt"

const (
	EUnknownError int = iota
	// Parser errors
	EStructInStruct
	EParseArrayInitExpectDot
	EParseArrayBodyExpectComma
	EParseStructInitExpectDot
	EParseStructBodyExpectDot
	EParseStructBodyExpectComma
)

func Duck(code int) []string {
	e, h := Buck(code)
	s := append(e, "")
	s = append(s, e...)
	s = append(s, "")
	s = append(s, h...)
	return s
}

func Buck(code int) ([]string, []string) {
	e := []string{}
	h := []string{}
	switch code {
	case EUnknownError:
		e = []string{
			Damn("Unable to uhh ... wait ... uhh. [UnknownError]"),
			"",
			Hint("Learn to speak, please."),
		}
	case EStructInStruct:
		e = []string{
			Damn("Unable to parse struct entity nested inside another struct."),
		}
		h = []string{
			Info("Members inside a struct must be variables or functions."),
			Info("Nested struct entities are not allowed."),
			"",
			Info("Such as,"),
			Line(1, "struct Missile {"),
			Line(2, "    location struct { // Allowed: Since this struct is a data member."),
			Line(3, "        ..."),
			Line(4, "    },"),
			Line(5, "    struct Location { // Error: Since this struct is an entity."),
			Line(6, "        ..."),
			Line(7, "    }"),
			Line(8, "}"),
			Hint("Either store the struct inside a variable,"),
			Hint("or outside as a separate struct."),
		}
	case EParseArrayBodyExpectComma:
		e = []string{
			Damn("Unable to parse array as an expected comma is missing."),
		}
		h = []string{
			Info("Members inside an array must be separated by commas."),
			"",
			Info("Such as,"),
			Line(1, "primes = [4]int.{1, 2, 3, 5}"),
			Mark(1, "                    ^^^"),
		}
	case EParseStructInitExpectDot:
		e = []string{
			Damn("Unable to parse struct as an expected dot is missing."),
		}
		h = []string{
			Info("Structs must be initialized with a dot."),
			"",
			Info("Such as,"),
			Line(1, "blimpy = Pet.{.legs = 2, .says = \"quack\"}"),
			Mark(1, "           ^^^"),
		}
	case EParseStructBodyExpectDot:
		e = []string{
			Damn("Unable to parse struct as an expected dot is missing."),
		}
		h = []string{
			Info("Members inside a struct must be initialized with dot."),
			"",
			Info("Such as,"),
			// The cat is grumpy because he only has 3 legs
			Line(1, "grumpy = Pet.{.legs = 3, .says = \"meow\"}"),
			Mark(1, "                        ^^^"),
		}
	case EParseStructBodyExpectComma:
		e = []string{
			Damn("Unable to parse struct as an expected comma is missing."),
		}
		h = []string{
			Info("Elements inside a struct must be separated by commas."),
			"",
			Info("Such as,"),
			Line(1, "bessie = Pet.{.legs = 4, .says = \"moo\"}"),
			Mark(1, "                      ^^^"),
		}
	default:
		e = []string{
			Damn(fmt.Sprintf("Unknown error code: %d", code)),
		}
	}
	return e, h
}
