class Fiaca{

    method seSube(micro){
        return micro.lugaresLibresSentado() > 0
    }
    
    method subir(micro){
        micro.hacerQueSuba(self)   
    }
}
