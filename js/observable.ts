/* Observable containers */

export type ObservableCell<T> = {
  get(): T;
  set(value: T): void;
} & { __brand: 'ObservableCell' };


export function createObservableCell<T>(init: T, onChange: (self: T) => void): ObservableCell<T> {
  let cell = init;
  return {
    get()  {
      onChange(cell)
      return cell
    },
    set(value: T) {
      cell = value
      onChange(cell)
    },
    __brand: 'ObservableCell'
  };
}
