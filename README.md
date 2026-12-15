# Cretto

Promesse sulle porte di un [Cartone](https://github.com/avit-io/cartone), e RED come loro
misura. Si promette su una porta, come Cartone la scrive; che cosa misurare, quando svegliare
qualcuno e se un piano può andare avanti sono letture delle promesse, e ciò che non torna si
dice nelle parole del sistema. È scritto in Emacs Lisp sopra
[Sinopia](https://github.com/avit-io/sinopia) e Cartone.

Il cretto è la rete di crepe sottili di un dipinto vecchio: il restauratore la legge per capire
dove il dipinto soffre, e le crepe seguono come è stato fatto. Qui si leggono le richieste, e
seguono i fili.

```elisp
(cretto* shop-system
  :measure 'linkerd
  :promises '(((shop) www :ok 99.9 :p99 300)                ; al mondo, sulla scatola
              ((shop payments) api :ok 99.95 :p99 200)      ; i pagamenti, sulla loro scatola
              ((shop pg) sql :ok 99.95 :p99 20 :given t)))  ; il database: lo tiene chi lo gestisce
```

Una promessa più alta di ciò su cui poggia si dice nel termine, con il rimedio:

```
-- a promise higher than what it rests on ------------------------- shop

The promise at shop, port www (which is shop/web, port http) is 99.99%
of the requests, and it rests on:

    shop/payments/api, port http         99.95%

In series the good requests multiply: 99.95% is the most it can
promise. Lower the promise, or say, with :without, which of them it does
without.

Mended, the promise has:

    :ok 99.95
```

E così il piano che vorrebbe andare avanti a budget finito:

```
-- a budget spent ------------------------------------------------- shop

The promise at shop, port www, 99.9% of the requests without errors, has
spent 130% of its budget of 30 days: 1300 requests of 1000000 were
errors, and 1000 were allowed.

The plan stops here: what goes out now could only spend more. What mends
it goes out by hand, or the plan waits for the budget to come back.
```

## L'idea

Una promessa sta su una porta, e si misura sui fili.

1. **Che cosa misurare non si indovina.** RED è il metodo dei fili: una richiesta va da chi
   chiede a chi risponde. Ogni filo che il dialetto vede ha le sue tre serie; quelli che non
   vede si dicono.
2. **Le promesse si compongono.** In serie le richieste buone si moltiplicano e i tempi si
   sommano; `:without` dice su che cosa una promessa non poggia, `:given` quali promesse tiene
   qualcun altro. Una promessa su una scatola è quella della porta dentro: nascondere non la
   cambia.
3. **Niente rumore.** Ogni promessa mantenuta ha i suoi sei allarmi (errori e lentezza, su tre
   coppie di finestre del budget che brucia), e nessun allarme è per altro.
4. **Il budget entra nel piano.** Il cancello dice se un piano può andare avanti, e perché no.

Il disegno è in [docs/design.org](docs/design.org). Il libro, *Leggere il cretto*, con gli
esempi valutati, è in [libro/](libro/README.org) e sul sito <https://avit-io.github.io/cretto/>;
che cosa scrivere, caso per caso, lo dice [la guida](libro/guida.org).

## I moduli

| modulo          | che cosa                                                                 |
|-----------------|--------------------------------------------------------------------------|
| `cretto`        | i termini, le percentuali, dove atterra una promessa, su che cosa poggia |
| `cretto-check`  | i problemi come valori, il loro testo, il rimedio                        |
| `cretto-red`    | i fili da guardare, le serie, gli allarmi, la PrometheusRule, il quadro  |
| `cretto-budget` | il budget speso, e il cancello di un piano                               |

## Provarlo

Serve Emacs 30.1 o più recente, e Sinopia e Cartone clonati accanto. La CI lo prova su Emacs
31.1 (nixos-26.11).

```
make test       # le leggi, come test di ERT, e il libro aggiornato
make compile    # nessun avviso passa
make libro      # rivaluta gli esempi del libro
make site       # il libro come sito, in _build/cretto (i colori sono di ../ocra)
nix flake check # tutto, da zero
```

Con Nix, il flake dà un overlay che aggiunge `cretto` ai pacchetti di ogni Emacs:

```nix
inputs.cretto.url = "github:avit-io/cretto";
# nixpkgs.overlays = [ cretto.overlays.default ];
emacs.pkgs.withPackages (epkgs: [ epkgs.cretto ])
```

## Che cosa non c'è ancora

- Due dialetti: Linkerd, che vede ogni filo ma conta per Deployment, e Traefik, che conta per
  porta ma vede solo ciò che entra dal mondo. Il dialetto di OpenTelemetry è il prossimo.
- Gli allarmi sono provati come valori (`cretto-fires-p`), non ancora con `promtool test rules`.
- Cretto non chiede niente a nessuno: chi legge i conteggi da Prometheus e chi applica è al
  bordo, e sarà un oggetto di [Concione](https://github.com/avit-io/concione).
- La saturazione, il metodo USE, è dei nodi e non dei fili: verrà come seconda lettura.

## I parenti

- [Sinopia](https://github.com/avit-io/sinopia): le somme e le leggi.
- [Cartone](https://github.com/avit-io/cartone): i sistemi per cablaggio, che Cretto legge.
- [Concione](https://github.com/avit-io/concione): messaggi a repository; il bordo.
- [Ocra](https://github.com/avit-io/ocra): i colori del sito.
