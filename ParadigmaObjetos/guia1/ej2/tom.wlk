import raton.*

object tom {
    var energia = 100
    var velocidad = 0

    method comer(raton){
        energia = energia + 12 + raton.peso()                  // Cuando tom come un ratón, su energía aumenta en (12 joules + el peso del ratón en gramos). 
    }

    method correr(tiempo){
        velocidad = 5 * tiempo + energia / 10                 // La velocidad de tom es 5 metros x segundo + (energia medida en joules / 10). 
        energia = energia - 0.5 * (tiempo * 5)                // Cuando tom corre, su energía disminuye en (0.5 x cantidad de metros que corrió).
    }

    method meConvieneComerRatonA(unRaton, unaDistancia){
        const energiaGanada = 12 + self.energiaGanada(unRaton)
        const energiaPerdida = 0.5 * unaDistancia
        return energiaGanada - energiaPerdida > 0
    }

    method energiaGanada(unRaton){
        return 12 + unRaton.peso()
    }
}