using DotElm.Client;

// What `dotelm` starts. It never loads the compiler, so that it can ask one that runs already within milliseconds. What
// it cannot answer that way, it leaves to the tool, in its place.
return Quick.Answer(args) ?? Piped.Answer(args) ?? Tool.Become(args);
