object iphone{
    var bateria = 5
    method perderBateria(duracionDeLlamada){
        bateria = bateria - (bateria * 0.1)
    }
    
    method bateria() {
        return bateria
    }

    method recargar(){
        bateria = 5
    }
}

object samsungS21 {
    var bateria = 5
    method perderBateria(duracionDeLlamada){
        bateria -= 0.25
    }

    method bateria() {
        return bateria
    }

    method recargar(){
        bateria = 5
    }
}