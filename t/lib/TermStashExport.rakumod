need TermStashRoutines;
need Test;

package EXPORT::DEFAULT {
    OUR::{'&term:<seven>'} := &TermStashRoutines::term:<seven>;
    OUR::{'&term:<&_>'}    := &TermStashRoutines::term:<&_>;
}
package EXPORT::ALL {
    OUR::{'&term:<seven>'} := &TermStashRoutines::term:<seven>;
    OUR::{'&term:<&_>'}    := &TermStashRoutines::term:<&_>;
}
