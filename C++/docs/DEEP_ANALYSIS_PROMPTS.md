# Codebase Cleanse Prompt

Copy-paste this to Claude for thorough cleanup:

```
Rydd i prosjektet mitt. Gå gjennom HVER mappe systematisk:

For hver .cpp og .h fil:
1. Les filen
2. List alle funksjoner/klasser
3. Søk om de brukes andre steder (Grep)
4. Marker ubrukte som "SLETT" eller "BEHOLD (grunn)"

For CMakeLists.txt:
1. List alle targets
2. Sjekk om source-filene eksisterer
3. Finn dupliserte regler
4. Marker unødvendige targets

Mapper å sjekke:
- core/
- trading/
- optimizations/
- adapters/
- tests/
- oms/

Ikke stopp før HVER fil er sjekket.
Rapporter i format:
"[mappe/fil.cpp] SLETT: funksjon1, funksjon2 | BEHOLD: funksjon3"

Til slutt: gi meg EN kommando som sletter alt ubrukt.
```
