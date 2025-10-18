import bonoPresentismo.*
import categoria.*
import bonoResultado.*

object pepe{
    var categoria = gerente
    var faltas = 3
    var bonoPresentismo = bonoPresentismoPorFaltas
    var bonoResultado = bonoResultadoFijo

    method sueldo(){
        return self.neto() + self.bonoPresentismo() + self.bonoResultado()
    }

    method neto(){
        return categoria.sueldoNeto()
    }

    method bonoPresentismo(){
        return bonoPresentismo.sueldo(self)
    }

    method faltas(){
        return faltas
    }

    method bonoResultado(){
        return bonoResultado.sueldo(self.neto())
    }

    method categoria(){
        return categoria
    }

    method categoria(_categoria){
        categoria = _categoria
    }

    method faltas(_faltas){
        faltas = _faltas
    }

    method bonoPresentismo(_bonoPresentismo){
        bonoPresentismo = _bonoPresentismo
    }

    method bonoResultado(_bonoResultado){
        bonoResultado = _bonoResultado
    }

}