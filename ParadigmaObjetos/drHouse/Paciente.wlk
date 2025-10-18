import EnfermedadesInfecciosas.*
import EnfermedadesAutoinmunes.*

class Paciente{

    const enfermedades = #{}
    var temperatura = 36
    var cantCelulas

    method contraerEnfermedad(enfermedad){
        enfermedades.add(enfermedad)
    }

    method vivirUnDia(){
        // que las enfermedades tengan efecto
        enfermedades.forEach({enfermedad => enfermedad. afectar(self)})               // !!!!!!!!!!!!!!!!!!!!!!!
    }

    method aumentarTemperatura(cantidad){
        temperatura = (temperatura + cantidad).min(45)
    }

    method enComa(){
        return temperatura == 45 or (cantCelulas < 1000000)
    }

    method destruirCelulas(cantidad){
        cantCelulas = (cantCelulas - cantidad).max(0)
    }

    method temperatura() = temperatura

// estos dos estan mal y no se pq
    method cantCelulasAfectadasPorAgresivas() {
        // aca no necesito que tenga efecto, solo quiero que devuelva algo
        return enfermedades.filter({enfermedad => enfermedad.esAgresiva(self)}).sum({enfermedad => enfermedad.cantidadAmenaza()})
    }

    method enfermedadQueMasAfecta(){
        // aca no necesito que tenga efecto, solo quiero que devuelva algo
        return enfermedades.max({enfermedad => enfermedad.cantidadAmenaza()})
    }

    method cantCelulas()= cantCelulas
}

const logan = new Paciente(enfermedades = #{malaria500, otitis100, lupus10000}, cantCelulas = 30000000)
const frank = new Paciente(cantCelulas = 3500000)