grammar Extended with Base

import './base';
import './shared';

entry ExtendedModel:
    'extended' base=BaseRule;

terminal ID: /[_a-zA-Z][\w_]*/;
hidden terminal WS: /\s+/;
