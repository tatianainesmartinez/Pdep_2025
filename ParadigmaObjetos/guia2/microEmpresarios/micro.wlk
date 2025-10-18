import apurado.*
import claustrofobico.*
import fiaca.*
import moderado.*
import obsecuentes.*
class Micro{
    const entranParados
    const entranSentados
    const volumen

    var genteParada
    var genteSentada

    method lugaresLibres(){
        return self.lugaresLibresParado() + self.lugaresLibresSentado()
    }

    method lugaresLibresParado(){
        return entranParados - genteParada
    }

    method lugaresLibresSentado(){
        return entranSentados - genteSentada
    }

    method vacio(){
        return genteParada == 0 and genteSentada == 0
    }

    method hacerQueSuba(persona){
        if(persona.seSube(self) and entranSentados - genteSentada > 0){
            genteSentada +=1
        } else if(persona.seSube(self) and entranParados - genteParada > 0){
            genteParada +=1
        } else{
            self.error("error")
        }
    }

    method volumen(){
        return volumen
    }

    method hacerBajar(){
        if(self.lugaresLibres() == 0){
            self.error("error")
        }else{
            if(genteParada>0){
                genteParada-=1
            }else{
                genteSentada-=1
            }
        }
    }
}