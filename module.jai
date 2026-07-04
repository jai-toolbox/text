
#import "Basic";
#import "String";

pluralize_word :: (word: string) -> string {
    if word == "index" return "indices";
    if word == "vertex" return "vertices";
    if ends_with(word, "indices") return copy_string(word);
    if ends_with(word, "vertices") return copy_string(word);
    if ends_with(word, "s") return copy_string(word);
    return tprint("%s", word);
}

pluralize_identifier :: (identifier: string) -> string {
    last_separator := -1;
    for i: 0..identifier.count-1 {
        if identifier[i] == #char "_" last_separator = i;
    }

    if last_separator < 0 return pluralize_word(identifier);

    prefix := slice(identifier, 0, last_separator + 1);
    last := advance(identifier, last_separator + 1);
    return tprint("%%", prefix, pluralize_word(last));
}
