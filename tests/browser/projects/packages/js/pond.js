// A package as one might be, which knows nothing of Duckstruct.
export class Pond {
  constructor(size) {
    this.size = size;
    this.ducks = [];
  }
  static ofDucks(count) {
    const pond = new Pond(count);
    for (let i = 0; i < count; i++) pond.add(`duck ${i}`);
    return pond;
  }
  add(...names) {
    this.ducks.push(...names);
    return this;
  }
  get howMany() {
    return this.ducks.length;
  }
  async later(works) {
    if (!works) throw new RangeError("a dry pond");
    return this.size;
  }
}
export const depth = 3;
export function quackAll(pond, each) {
  pond.ducks.forEach((name, i) => each(name, i));
}
export default (name) => `hello ${name}`;
