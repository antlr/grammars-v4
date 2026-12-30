import React from 'react';

class Counter extends React.Component {
  constructor(props) {
    super(props);
    this.state = { count: 0 };
    this.increment = this.increment.bind(this);
  }

  increment() {
    this.setState({ count: this.state.count + 1 });
  }

  render() {
    const { count } = this.state;
    const label = count === 1 ? "time" : "times";

    return (
      <div>
        {count > 0 ? <p>Clicked {count} {label}</p> : <p>Not clicked yet</p>}
        <button onClick={this.increment}>Increment</button>
      </div>
    );
  }
}

export default Counter;
