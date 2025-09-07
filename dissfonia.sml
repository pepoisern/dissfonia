open Ssf

signature DISSFONIA =
  sig
    datatype scale = EDO of int | CENTS of real list
    datatype waveform = SAW | SINE | TRIANGLE

    type wavetable = { sampleRate     : int
                     , bytesPerSample : int
                     , baseNoteFreq   : real
                     , scale          : scale
                     , waveform       : waveform
                     }

    val getScaleRatios: scale -> real list
    val getScaleFrequencies: scale -> real -> real list
    val writeWavetable: string -> wavetable -> unit
  end

structure Dissfonia :> DISSFONIA =
  struct
    exception Todo of string

    datatype scale = EDO of int | CENTS of real list
    datatype waveform = SAW | SINE | TRIANGLE

    type wavetable = { sampleRate     : int
                     , bytesPerSample : int
                     , baseNoteFreq   : real
                     , scale          : scale
                     , waveform       : waveform
                     }

    fun waveSaw n x = 2.0 * (Real.fromInt x) / (Real.fromInt n) - 1.0

    fun getWaveFun inWaveform =
      case inWaveform
        of SAW => waveSaw
         | SINE => raise Todo "Implement SINE function"
         | TRIANGLE => raise Todo "Implement TRIANGLE function"

    fun genNote sampleRate bytesPerSample waveFun noteFreq =
      let val numOfSamples = Real.floor ((Real.fromInt sampleRate) / noteFreq)
          val scalingFactor = Math.pow (2.0, (Real.fromInt (bytesPerSample * 8)))
          fun toSample realSample =
            Word32.fromInt (Real.floor (Real.* ((realSample + 1.0) / 2.0, scalingFactor)))
      in  List.tabulate (numOfSamples, fn i => (toSample (waveFun numOfSamples i)))
      end

    fun getScaleRatios inScale =
      case inScale
        of EDO n => List.tabulate (n, fn i => Math.pow (2.0, (Real.fromInt i)/(Real.fromInt n)))
         | _ => raise Todo "Support other scale types"

    fun getScaleFrequencies inScale baseNoteFreq =
      List.map (fn x => x * baseNoteFreq) (getScaleRatios inScale)

    fun genNotes (inWavetable : wavetable) =
      let val sampleRate = #sampleRate inWavetable
          val bytesPerSample = #bytesPerSample inWavetable
          val waveFun = getWaveFun (#waveform inWavetable)
          val frequencies = getScaleFrequencies (#scale inWavetable) (#baseNoteFreq inWavetable)
      in  List.map (genNote sampleRate bytesPerSample waveFun) frequencies
      end

    fun writeWavetable fileName (inWavetable : wavetable) =
      let val outStream = BinIO.openOut fileName
          val notes = genNotes inWavetable
          val numOfNotes = List.length notes
          val fileHeader = { sampleRate     = (#sampleRate inWavetable)
                           , sampleFormat   = UNSIGNED
                           , bytesPerSample = (#bytesPerSample inWavetable)
                           , numOfSounds    = numOfNotes
                           } : header
      in  writeHeader fileHeader outStream;
          List.map (fn x => writeSound (#bytesPerSample inWavetable, x) outStream) notes;
          print "Done.\n"
      end
  end
