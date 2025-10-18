import celular.*
import linea.*

object catalina{
    const celular = iphone
    const linea = movistar

    method cantidadDeBateria(){
        return celular.bateria()
    }
    method apagado(){
        return celular.bateria() == 0
    }
    method recargar(){
        celular.recargar()
    }

    method gastoLlamada(minutos){
        return linea.costoLlamada(minutos)
    }
}

object juliana {

    const celular = samsungS21
    const linea = personal

    method cantidadDeBateria(){
        return celular.bateria()
    }

    method apagado(){
        return celular.bateria() == 0
    }

    method recargar(){
        celular.recargar()
    }

    method gastoLlamada(minutos){
        return linea.costoLlamada(minutos)
    }

}