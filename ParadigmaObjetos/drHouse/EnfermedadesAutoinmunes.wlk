class EnfermedadAutoinmune {
    const cantidadAmenaza

    var diasAfectado = 0

    method afectar(persona){
        persona.destruirCelulas(cantidadAmenaza)
        diasAfectado+=1
    }

    method esAgresiva(_persona){
        // afecto a la persona por mas de un mes. COMO IMPLEMENTO ESTO???? tengo que hacer un contador
        return diasAfectado > 30
    }

    method cantidadAmenaza() = cantidadAmenaza 
}

const lupus10000 = new EnfermedadAutoinmune( cantidadAmenaza = 10000)