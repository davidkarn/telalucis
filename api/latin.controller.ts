// A Latin word's entries in the dictionaries (see api/latin.service.ts); a
// page's words are read under /books (api/books.controller.ts).
import { Controller, Get, Inject, Param } from '@nestjs/common';
import { lookupKey } from '../core/latin_words.ts';
import { LatinService } from './latin.service';

@Controller('latin')
export class LatinController {
  constructor(@Inject(LatinService) private readonly latin: LatinService) {}

  @Get('words/:key')
  getWord(@Param('key') key: string) {
    return this.latin.getWord(lookupKey(key));
  }
}
