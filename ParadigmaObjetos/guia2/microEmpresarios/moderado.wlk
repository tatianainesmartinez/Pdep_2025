class Moderado{

    const lugaresDeseados

    method seSube(micro){
        return micro.lugaresLibres() >= lugaresDeseados
    }
    
    method subir(micro){
        micro.hacerQueSuba(self)   
    }
}