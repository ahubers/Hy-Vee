# Hy-Vee recipe search
Command-line application that reads `.recipe` and `.recipe.md` files then opens one Firefox tab for each distinct ingredient on Hy-Vee's online store. E.g., the .recipe file

```recipe  
milk[3 cups] | I like milk
```

will open the following search:

https://www.hy-vee.com/aisles-online/search?search=milk

Prefix an ingredient with `!` to look it up in `.items.recipe-db`. A matching keyword opens its Hy-Vee product page; an unmapped keyword falls back to a normal search. For example, with this database:

```text
milk:1415789
```

the recipe ingredient `!milk` opens `https://www.hy-vee.com/aisles-online/p/1415789`. Database entries use one `keyword:item-id` pair per line.

You can also provide a product ID directly in braces, for example `Peanut Butter Granola {68757} | granola`. This opens `https://www.hy-vee.com/aisles-online/p/68757/` without a database lookup.

An `.order` file can list multiple recipes, one path per line. Paths in the order file are relative to the `recipes` directory; blank lines are ignored. For example, `orders/10-17-26.order` can be passed directly to the executable:

```text
cabal run hyvee-shop -- orders/2026/12/05.order
```

## Build and run

Install GHC and Cabal, then run from the repository root:

```powershell
cabal run hyvee-shop -- recipes/chicken-khao-soi.recipe.md
```
