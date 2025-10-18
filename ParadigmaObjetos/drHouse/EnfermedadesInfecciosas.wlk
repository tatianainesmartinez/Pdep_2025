class EnfermedadInfecciosa{
    var cantidadAmenaza

    method afectar(persona){
        persona.aumentarTemperatura(cantidadAmenaza/1000)
    }

    method reproducir(){
        cantidadAmenaza *= 2
    }

    method esAgresiva(persona){
        return cantidadAmenaza >= persona.cantCelulas()
    }

    method cantidadAmenaza() = cantidadAmenaza 
}

const malaria500 = new EnfermedadInfecciosa(cantidadAmenaza = 500)
const otitis100 = new EnfermedadInfecciosa(cantidadAmenaza = 100)
const malaria800 = new EnfermedadInfecciosa(cantidadAmenaza = 800)