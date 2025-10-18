import caseros.*

object pepita{
  var energia = 100
  var posicion = caseros

  method volar(kilometro) {                                 // cuando vuela, consume un joule por cada kilómetro que vuela, más 10 joules de "costo fijo" en cada vuelo.
    energia = energia - kilometro * 3 - 10                  // cuando come, adquiere 4 joules por cada gramo que come.
  }

  method comer(gramos) {
    energia = energia + 4 * gramos
  }

  method ir(lugar) {                                      // le pueda decir a pepita que vaya a un lugar, eso cambia el lugar y la hace volar la distancia.
    posicion = lugar
    self.volar(lugar.kilometro())
  }

  method posicion(){                                      // pepita sepa dónde está (vale indicarle un lugar inicial al inicializarla).
    return posicion
  }

  method energiaNecesaria(lugar){
    return (posicion.kilometro() - lugar.kilometro()) * 3 - 10
  }

  method puedeIr(lugar) {                               //pueda preguntar si pepita puede o no ir a un lugar, puede ir si le da la energía para hacer la distancia entre donde está y donde le piden ir.  
    return self.energiaNecesaria(lugar) <= energia  // esto ya devuelve un valor de verdad
  }
}


