object claro {
    method costoLlamada(minutos){
        const costoSinImpuesto = minutos *50
        return costoSinImpuesto + (costoSinImpuesto * 0.21)
    }
}

object movistar{
    method costoLlamada(minutos){
        return 60  minutos
    }
}

object personal{
    method costoLlamada(minutos){
        var primerosMinutos = 0
        var restoMinutos = 0

        if(minutos>= 10){
            primerosMinutos = 10
            restoMinutos = minutos - 10
        } else{
            primerosMinutos = minutos
            restoMinutos = 0
        }

        return 70 * primerosMinutos + 40 * restoMinutos
    }
}