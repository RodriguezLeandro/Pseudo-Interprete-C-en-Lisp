# Pseudointérprete de C en Common Lisp

Ejercicio de INSPT · UTN. El intérprete recibe instrucciones como listas y mantiene en memoria los nombres de las variables y sus valores. Implementa un subconjunto didáctico de operaciones aritméticas, asignaciones, entrada y salida, condiciones y ciclos.

## Ejemplo para SBCL

```bash
sbcl --script ejemplo.lisp
```

El [ejemplo](ejemplo.lisp) declara dos variables, imprime su suma, cambia la primera y repite la operación. La salida esperada es `(6 24)`. El script incluye una aserción para que un resultado distinto falle.

[Implementación](interprete.lisp) · [Entrega histórica](https://github.com/RodriguezLeandro/Pseudo-Interprete-C-en-Lisp/tree/fc092f1589ba2e2566a761830e5b9872466ef1da)

Los programas se expresan como listas dentro del paquete `pseudo-c`. El lenguaje admite una gramática acotada y su convención histórica para comparaciones usa 0 para verdadero y NIL para falso. Para los ejemplos, usar únicamente listas de confianza y ciclos con condición de salida.
