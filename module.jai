
#import "Basic";
#import "String";

is_ascii_uppercase :: inline (c: u8) -> bool {
    return c >= #char "A" && c <= #char "Z";
}

is_ascii_lowercase :: inline (c: u8) -> bool {
    return c >= #char "a" && c <= #char "z";
}

is_ascii_letter :: inline (c: u8) -> bool {
    return is_ascii_uppercase(c) || is_ascii_lowercase(c);
}

to_ascii_lowercase :: inline (c: u8) -> u8 {
    if is_ascii_uppercase(c) return c + (#char "a" - #char "A");
    return c;
}

to_ascii_uppercase :: inline (c: u8) -> u8 {
    if is_ascii_lowercase(c) return c - (#char "a" - #char "A");
    return c;
}

/*
Pluralizes an English noun, preserving lowercase, title case and uppercase.
Recognizes common irregular forms, invariant nouns and existing plurals.
Unknown words ending in s are treated as plural, except the ss ending.
English has ambiguous forms, so this is not a general number detector.

The result uses temporary storage.
*/
pluralize_word :: (word: string) -> string {
    if word.count == 0 return "";
    lowercase := copy_temporary_string(word);
    has_letter := false;
    uppercase := true;
    for c, i: word {
        lowercase.data[i] = to_ascii_lowercase(c);
        if !is_ascii_letter(c) continue;
        has_letter = true;
        if !is_ascii_uppercase(c) uppercase = false;
    }
    if !has_letter return lowercase;
    plural := pluralize_lowercase_word(lowercase);
    result := copy_temporary_string(plural);
    if uppercase {
        for c, i: result result.data[i] = to_ascii_uppercase(c);
    } else {
        // Retain the original case of the unchanged prefix, including iPhone.
        for i: 0..min(word.count, result.count)-1 {
            if lowercase[i] != result[i] break;
            result.data[i] = word[i];
        }
    }
    return result;
}

// Pluralize the last word of a snake_case, camelCase or PascalCase identifier.
// The result uses temporary storage.
pluralize_identifier :: (identifier: string) -> string {
    word_start := 0;
    for c, i: identifier {
        if c == #char "_" {
            word_start = i+1;
        } else if i > word_start && is_ascii_uppercase(c) {
            previous := identifier[i-1];
            follows_word := is_ascii_lowercase(previous) || (previous >= #char "0" && previous <= #char "9");
            starts_word := is_ascii_uppercase(previous) && i+1 < identifier.count && is_ascii_lowercase(identifier[i+1]);
            if follows_word || starts_word word_start = i;
        }
    }

    if word_start == 0 return pluralize_word(identifier);
    if word_start == identifier.count return copy_temporary_string(identifier);
    return tprint("%%", slice(identifier, 0, word_start), pluralize_word(advance(identifier, word_start)));
}

#scope_module

Plural_Form :: struct { singular, plural: string; }

IRREGULAR_PLURALS :: Plural_Form.[
    .{"index", "indices"}, .{"vertex", "vertices"}, .{"matrix", "matrices"},
    .{"person", "people"}, .{"man", "men"}, .{"woman", "women"},
    .{"child", "children"}, .{"mouse", "mice"}, .{"louse", "lice"},
    .{"goose", "geese"}, .{"tooth", "teeth"}, .{"foot", "feet"},
    .{"ox", "oxen"}, .{"die", "dice"}, .{"quiz", "quizzes"},
    .{"analysis", "analyses"}, .{"axis", "axes"}, .{"basis", "bases"},
    .{"crisis", "crises"}, .{"thesis", "theses"}, .{"hypothesis", "hypotheses"},
    .{"diagnosis", "diagnoses"}, .{"oasis", "oases"}, .{"ellipsis", "ellipses"},
    .{"parenthesis", "parentheses"}, .{"criterion", "criteria"},
    .{"phenomenon", "phenomena"}, .{"datum", "data"}, .{"medium", "media"},
    .{"cactus", "cacti"}, .{"focus", "foci"}, .{"radius", "radii"},
    .{"nucleus", "nuclei"}, .{"stimulus", "stimuli"},
    .{"leaf", "leaves"}, .{"life", "lives"}, .{"knife", "knives"},
    .{"wife", "wives"}, .{"wolf", "wolves"}, .{"calf", "calves"},
    .{"half", "halves"}, .{"loaf", "loaves"}, .{"shelf", "shelves"},
    .{"self", "selves"}, .{"thief", "thieves"}, .{"elf", "elves"},
    .{"scarf", "scarves"}
];

INVARIANT_NOUNS :: string.[
    "aircraft", "deer", "equipment", "fish", "hardware", "information",
    "metadata", "money", "moose", "news", "offspring", "police", "rice",
    "series", "sheep", "software", "species", "traffic"
];

// Singular s-endings cannot be distinguished from ordinary plurals by suffix.
ES_NOUNS :: string.[
    "alias", "apparatus", "atlas", "bias", "bonus", "bus", "campus",
    "canvas", "census", "gas", "iris", "lens", "octopus", "prospectus",
    "status", "virus", "walrus",
    "echo", "hero", "potato", "tomato", "torpedo", "veto"
];

HARD_CH_NOUNS :: string.["epoch", "matriarch", "monarch", "oligarch", "patriarch", "stomach"];

pluralize_lowercase_word :: (word: string) -> string {
    for noun: INVARIANT_NOUNS if word == noun return word;
    for form: IRREGULAR_PLURALS {
        if word == form.singular return form.plural;
        if word == form.plural return word;
    }
    for noun: ES_NOUNS if word == noun return tprint("%es", word);
    for noun: HARD_CH_NOUNS if word == noun return tprint("%s", word);
    if word.count == 1 return tprint("%s", word);
    if ends_with(word, "s") && !ends_with(word, "ss") return word;
    if ends_with(word, "y") {
        previous := word[word.count-2];
        if previous != #char "a" && previous != #char "e" && previous != #char "i"
            && previous != #char "o" && previous != #char "u"
            return tprint("%ies", slice(word, 0, word.count-1));
    }
    if ends_with(word, "s") || ends_with(word, "x") || ends_with(word, "z")
        || ends_with(word, "ch") || ends_with(word, "sh") return tprint("%es", word);
    return tprint("%s", word);
}
