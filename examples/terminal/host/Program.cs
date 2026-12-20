using Example.Terminal;
using Termacy.Elm;

// A direct reference keeps the generated image visible to the native linker.
using var terminal = new SystemTerminal(args);
return await Host.Run(new Image(), Services.None.With<ITerminal>(terminal));
